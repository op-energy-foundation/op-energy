{--
 - This module defines data type that keep all the state, used by backend
 -}
{-# LANGUAGE TemplateHaskell #-}
module OpEnergy.Offer.Server.V1.Class where

import           Data.Text(Text)
import qualified Data.Text as Text
import           Data.Map(Map)
import           Data.Word (Word64)
import qualified Control.Concurrent.STM.TVar as TVar
import           Control.Concurrent.STM.TVar (TVar)
import qualified Control.Concurrent.STM.TChan as TChan
import           Control.Concurrent.STM.TChan (TChan)
import qualified Control.Concurrent.STM.TMVar as TMVar
import           Control.Concurrent.STM.TMVar (TMVar)
import           Control.Monad.Trans.Reader (runReaderT, ReaderT, ask, asks, local)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Trans(lift)
import           Control.Monad.Logger (runLoggingT, filterLogger, LoggingT, MonadLoggerIO, Loc, LogSource, LogLevel, LogStr, logError, NoLoggingT)
import           Servant (Handler)
import           Data.Pool(Pool)
import           Database.Persist.Postgresql (SqlBackend, runSqlPersistMPool)
import           Control.Monad.Trans.Resource

import           Prometheus(MonadMonitor(..))
import qualified Prometheus as P
import           Control.Exception.Safe (SomeException)
import qualified Control.Exception.Safe as E

import           Data.OpEnergy.API.V1.Block(BlockHeight)
import           Data.OpEnergy.API.V1.Positive(fromPositive)

import           OpEnergy.Error(CallstackError, dbQueryError)
import           OpEnergy.Offer.Server.V1.Config
import           OpEnergy.Offer.Server.V1.Metrics
import           OpEnergy.Offer.Server.V1.LiveEvent (LiveEvent)
import           Telegram.Client
                 ( newTelegramManager
                 )
import           Network.HTTP.Client (Manager, newManager)
import           Network.HTTP.Client.TLS (tlsManagerSettings)

instance MonadMonitor Handler where
  doIO = liftIO

type LogFunc = Loc -> LogSource -> LogLevel -> LogStr -> IO ()

-- | defines the whole state used by backend
data State = State
  { config :: Config
  , offerDBPool :: Pool SqlBackend
  , logFunc :: LogFunc
  , logLevel :: TVar LogLevel
  , metrics :: MetricsState
  , currentUnconfirmedTip :: TVar (Maybe BlockHeight)
    -- ^ chain tip height (blockspan service's newest confirmed block plus the
    -- amount of blocks it waits for confirmation), followed from its
    -- websocket by "OpEnergy.Offer.Server.V1.BlockspanClient". 'Nothing'
    -- until the first tip arrives
  , currentTipMediantime :: TVar (Maybe Word64)
    -- ^ mediantime of the block at 'currentTip', 'Nothing' while blockspan
    -- service has not reported that block's header. Written and read
    -- together with 'currentTip', in one transaction
  , liveEvents :: TChan (Maybe Word64, LiveEvent)
    -- ^ broadcast channel of published live events, each with its sequence
    -- number where it has one: every websocket connection reads its own
    -- copy of it. An event, which broadcasts nothing and only carries
    -- payloads addressed to one account, has no number -- it is not part
    -- of the run a connection checks for holes. Events written while there
    -- are no connections are dropped
  , liveEventSeq :: TVar Word64
    -- ^ sequence number of the last live event, which was broadcast, 0
    -- before the first one. Changed only together with a write to
    -- 'liveEvents', in one transaction, see
    -- "OpEnergy.Offer.Server.V1.WebSocketService"
  , liveEventOrder :: TMVar ()
    -- ^ held by every change of offers, contracts or balances while it is
    -- made and its live events are published, see
    -- 'OpEnergy.Offer.Server.V1.WebSocketService.withLiveEventOrder'
  , telegramChatOrder :: TMVar ()
    -- ^ held by every change of the mirrored chat while it is made and its
    -- live event is published, see
    -- 'OpEnergy.Offer.Server.V1.WebSocketService.withTelegramChatOrder'.
    -- Its own lock and not 'liveEventOrder': the chat has to be ordered
    -- against the chat, and taking the lock, which offers and balances
    -- take, would have a slow poll of the group hold up accepting an offer
  , telegramManager :: Manager
    -- ^ the connection manager every telegram call shares. Built here even
    -- where no telegram group is configured, as it costs nothing unused
    -- and saves every call site having to ask whether there is one
  , accountManager :: Manager
    -- ^ the connection manager every call to the account service shares
  , callStack :: Text
  }

type AppT = ReaderT State
type AppM = ReaderT State Handler

-- | constructs default state with given config and DB pool
defaultState :: (MonadLoggerIO m ) => Config-> MetricsState-> LogFunc-> Pool SqlBackend-> m State
defaultState config metrics logFunc offerDBPool = do
  logLevelV <- liftIO $ TVar.newTVarIO (configLogLevelMin config)
  currentUnconfirmedTipV <- liftIO $ TVar.newTVarIO Nothing
  currentTipMediantimeV <- liftIO $ TVar.newTVarIO Nothing
  liveEventsV <- liftIO $ TChan.newBroadcastTChanIO
  liveEventSeqV <- liftIO $ TVar.newTVarIO 0
  liveEventOrderV <- liftIO $ TMVar.newTMVarIO ()
  telegramChatOrderV <- liftIO $ TMVar.newTMVarIO ()
  telegramManagerV <- liftIO $ newTelegramManager
    (fromPositive (configTelegramPollTimeoutSecs config))
  accountManagerV <- liftIO $ newManager tlsManagerSettings
  return $ State
    { config = config
    , offerDBPool = offerDBPool
    , logFunc = logFunc
    , logLevel = logLevelV
    , metrics = metrics
    , currentUnconfirmedTip = currentUnconfirmedTipV
    , currentTipMediantime = currentTipMediantimeV
    , liveEvents = liveEventsV
    , liveEventSeq = liveEventSeqV
    , liveEventOrder = liveEventOrderV
    , telegramChatOrder = telegramChatOrderV
    , telegramManager = telegramManagerV
    , accountManager = accountManagerV
    , callStack = ""
    }

-- | Runs app transformer with given context
runAppT :: (Monad m) => State-> AppT m a-> m a
runAppT s x = runReaderT x s

runLoggingIO :: State -> LoggingT IO a -> IO ()
runLoggingIO state loggingAction = do
  let
      State{ logFunc = logFunc, config = Config{ configLogLevelMin = logLevelMin}} = state
  let filterUnwantedLevels _source level = level >= logLevelMin
  _ <- runLoggingT (filterLogger filterUnwantedLevels loggingAction) logFunc
  return ()

runLogging :: MonadIO m => LoggingT m a -> AppT m ()
runLogging loggingAction = do
  State{ logFunc = logFunc, config = Config{ configLogLevelMin = logLevelMin}} <- ask
  let filterUnwantedLevels _source level = level >= logLevelMin
  _ <- lift $ runLoggingT (filterLogger filterUnwantedLevels loggingAction) logFunc
  return ()

profile
  :: ( MonadIO m
     , MonadMonitor m
     )
  => Text
  -> AppT m r
  -> AppT m r
profile name next = do
  metricsV <- asks metrics
  callstackV <- asks callStack
  let
      newCallStack = callstackV <> "." <> name
  local (\r-> r{ callStack = newCallStack}) $ do
    profileM newCallStack (dynamicHistograms metricsV) next

profileM
  :: ( MonadIO m
     , MonadMonitor m
     )
  => Text
  -> TVar (Map Text P.Histogram)
  -> m r
  -> m r
profileM callstackV metricsV next = do
  histogram <- liftIO $ dynamicHistogram metricsV callstackV
  P.observeDuration histogram next

withDBTransactionIO
  :: State
  -> Text
  -> (ReaderT SqlBackend (Control.Monad.Logger.NoLoggingT (ResourceT IO))) r
  -> IO (Either CallstackError r)
withDBTransactionIO state header next = profileM newHeader metricsV $ do
  -- E is Control.Exception.Safe, so an asynchronous exception -- the
  -- cancellation a scheduler is shut down with -- passes through rather
  -- than being reported here as a failed query
  E.handle (\(err::SomeException) -> do
               runLoggingIO state $ $(logError) (newHeader <> ": " <> Text.pack (show err))
               return $! Left dbQueryError
           ) $ flip runSqlPersistMPool pool (Right <$> next)
  where
    newHeader = header <> ".DBT"
    metricsV = dynamicHistograms (metrics state)
    pool = offerDBPool state

withDBTransaction
  :: ( MonadIO m
     , MonadMonitor m
     )
  => Text
  -> (ReaderT SqlBackend (Control.Monad.Logger.NoLoggingT (ResourceT IO))) r
  -> AppT m (Either CallstackError r)
withDBTransaction name next = profile name $ do
  header <- asks callStack
  state <- ask
  liftIO $ withDBTransactionIO state header next
