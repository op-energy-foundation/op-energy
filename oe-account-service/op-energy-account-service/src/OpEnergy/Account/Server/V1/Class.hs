{--
 - This module defines data type that keep all the state, used by backend
 -}
{-# LANGUAGE TemplateHaskell #-}
module OpEnergy.Account.Server.V1.Class where

import           Data.ByteString(ByteString)
import           Data.Text(Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Map(Map)
import qualified Control.Concurrent.STM as STM
import           Control.Concurrent.STM.TVar (TVar)
import qualified Control.Concurrent.STM.TVar as TVar
import           Control.Monad(join)
import           Control.Monad.Trans.Except(runExceptT, ExceptT(..))
import           Control.Monad.Trans.Reader (runReaderT, ReaderT, ask, asks, local)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Trans(lift)
import           Control.Monad.Logger (runLoggingT, filterLogger, LoggingT, MonadLoggerIO, Loc, LogSource, LogLevel, LogStr, logError, NoLoggingT)
import           Servant (Handler )
import           Data.Pool(Pool)
import           Database.Persist.Postgresql (SqlBackend, runSqlPersistMPool)
import           Control.Monad.Trans.Resource

import qualified Crypto.Hash.SHA256 as SHA256

import           Prometheus(MonadMonitor(..))
import qualified Prometheus as P
import           Control.Exception.Safe (SomeException)
import qualified Control.Exception.Safe as E

import           Data.OpEnergy.Account.API.V1.Account
import           Data.OpEnergy.API.V1.Block(BlockHeight, BlockHeader)
import           OpEnergy.Error
import           OpEnergy.ExceptMaybe(exceptTMaybeT)
import qualified OpEnergy.BlockTimeStrike.Server.V1.Class as BlockTime
import           OpEnergy.Account.Server.V1.Wallet
                 ( WalletBackend, newWalletBackend
                 )
import           OpEnergy.Account.Server.V1.WalletRateLimit
                 ( WalletAttempts, newWalletAttempts
                 )
import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Metrics

instance MonadMonitor Handler where
  doIO = liftIO

type LogFunc = Loc -> LogSource -> LogLevel -> LogStr -> IO ()

type AccountsCache = Map AccountToken Person
-- | defines the whole state used by backend
data State = State
  { config :: Config
  -- ^ app config, loaded from file
  , accountDBPool :: Pool SqlBackend
  -- ^ DB connection pool to BlockHeadersDB
  , logFunc :: LogFunc
  , logLevel :: TVar LogLevel
  , metrics :: MetricsState
  -- ^ contains metrics handlers
  , blockTimeState :: BlockTime.State
  -- ^ block time strike state
  , wallet :: WalletBackend
  -- ^ the lightning wallet this service talks to, built from config at
  -- startup: handlers call it without knowing which backend it is
  , walletAttempts :: WalletAttempts
  -- ^ how many payments each account has attempted in the window, which
  -- counts them, so one account can not decide how often this service
  -- calls the wallet
  , internalServiceSecretHash :: ByteString
  -- ^ SHA256 of 'configInternalServiceSharedSecret', taken once here
  -- rather than on every internal call: the configured secret does not
  -- change while the service runs. The comparison, which guards the
  -- service-to-service endpoints, is of two hashes rather than of the
  -- secrets themselves, so what the time it takes can tell a caller is a
  -- prefix of a hash rather than a prefix of the secret
  , callStack :: Text
  -- ^ dot separated labels
  }

type AppT = ReaderT State
type AppM = ReaderT State Handler

-- | constructs default state with given config and DB pool
defaultState :: (MonadLoggerIO m ) => Config-> MetricsState-> LogFunc-> Pool SqlBackend-> m State
defaultState config metrics logFunc accountDBPool = do
  logLevelV <- liftIO $ TVar.newTVarIO (configLogLevelMin config)
  blockTimeState <- BlockTime.defaultState config
  walletV <- newWalletBackend config accountDBPool
  walletAttemptsV <- newWalletAttempts
  return $ State
    { config = config
    , accountDBPool = accountDBPool
    , logFunc = logFunc
    , logLevel = logLevelV
    , metrics = metrics
    , blockTimeState = blockTimeState
    , wallet = walletV
    , walletAttempts = walletAttemptsV
    , internalServiceSecretHash = SHA256.hash $! TE.encodeUtf8
        $! configInternalServiceSharedSecret config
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

-- | runs the given transaction, reporting a failed query as
-- 'dbQueryError' and logging it.
--
-- The one place the pool, the exception handler and the histogram are
-- written down; 'withDBTransactionIO' is this with the error dropped.
withDBTransactionEitherIO
  :: State
  -> Text
  -> (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> IO (Either CallstackError r)
withDBTransactionEitherIO state header next = profileM newHeader metricsV $ do
  -- E is Control.Exception.Safe, so an asynchronous exception -- the
  -- cancellation used to shut a scheduler down -- passes through rather
  -- than being reported here as a failed query
  E.handle (\(err::SomeException) -> do
               runLoggingIO state
                 $ $(logError) (newHeader <> ": " <> Text.pack (show err))
               return $! Left dbQueryError
           ) $ flip runSqlPersistMPool pool (Right <$> next)
  where
    newHeader = header <> ".DBT"
    metricsV = dynamicHistograms (metrics state)
    pool = accountDBPool state

withDBTransactionIO
  :: State
  -> Text
  -> (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> IO (Maybe r)
withDBTransactionIO state header next =
  fmap (either (const Nothing) Just)
    $ withDBTransactionEitherIO state header next

withDBTransaction
  :: ( MonadIO m
     , MonadMonitor m
     )
  => Text
  -> (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> AppT m (Maybe r)
withDBTransaction name next = profile name $ do
  header <- asks callStack
  state <- ask
  liftIO $ withDBTransactionIO state header next

-- | as 'withDBTransaction', but a failed query is 'dbQueryError' rather
-- than 'Nothing'.
--
-- 'withDBTransaction' reports a failure as 'Nothing', which a caller has
-- to give a meaning of its own, and which nests when the block's own
-- answer is a 'Maybe' too. This reports it as the error it is, so the
-- result composes with @ExceptT CallstackError@ directly.
--
-- 'withDBTransaction' is kept: every caller of it reads its 'Nothing' as
-- "nothing found", which is what it wants, so converting them all would be
-- a large change for no gain.
--
-- Example:
--
-- > mcounted <- ExceptT $ withDBTransactionEither "raiseLoginsCount" $ do
-- >   raised <- updateWhereCount [ ... ] [ ... ]
-- >   if raised /= 1 then return Nothing else fmap (fmap personLoginsCount) (get key)
withDBTransactionEither
  :: ( MonadIO m
     , MonadMonitor m
     )
  => Text
  -> (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> AppT m (Either CallstackError r)
withDBTransactionEither name next = profile name $ do
  header <- asks callStack
  state <- ask
  liftIO $ withDBTransactionEitherIO state header next

-- | 'withDBTransactionEither' for a transaction, which answers an
-- @Either CallstackError@ of its own, so that its error and a failed query
-- reach the caller the same way.
--
-- Note that a 'throwE' inside the block is a value and not an exception,
-- so the transaction still commits: put the checks, which can fail,
-- before anything is written.
--
-- Example:
--
-- > balance <- withDBTransactionExceptT "creditBalanceTx" $ do
-- >   (Entity key _) <- exceptTMaybeT accountNotFound
-- >     $ selectFirst [ PersonUuid ==. uuid ] []
-- >   ExceptT $ adjustBalanceTx key Credit sats reason ref now
withDBTransactionExceptT
  :: ( MonadIO m
     , MonadMonitor m
     )
  => Text
  -> ExceptT CallstackError
       (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> ExceptT CallstackError (AppT m) r
withDBTransactionExceptT name next =
  ExceptT $ fmap join $ withDBTransactionEither name $ runExceptT next

getCurrentHeaderTip
  :: MonadIO m
  => AppT m (Either CallstackError (BlockHeight, BlockHeader))
getCurrentHeaderTip =
    let name = "getCurrentHeaderTip"
    in runExceptPrefixT name $ do
  latestUnconfirmedBlockHeightV <- lift $ asks (BlockTime.latestUnconfirmedBlockHeight . blockTimeState)
  latestConfirmedBlockV <- lift $ asks (BlockTime.latestConfirmedBlock . blockTimeState)
  ExceptT $ liftIO $ STM.atomically $ runExceptT $ (,)
    <$> exceptTMaybeT
        latestUnconfirmedBlockHeightMissing
        (TVar.readTVar latestUnconfirmedBlockHeightV)
    <*> exceptTMaybeT
        latestConfirmedBlockMissing
        (TVar.readTVar latestConfirmedBlockV)

