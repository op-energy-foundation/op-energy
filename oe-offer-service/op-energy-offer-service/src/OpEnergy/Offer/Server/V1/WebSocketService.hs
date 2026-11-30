{-- | Websocket with live notifications about offers, contracts, new blocks,
 - and, for the connection's own account, its balance and the
 - notifications written for it. See
 - 'Data.OpEnergy.Offer.API.V1.LiveMessage'.
 -}
{-# LANGUAGE TemplateHaskell #-}
module OpEnergy.Offer.Server.V1.WebSocketService
  ( webSocketConnection
  , publishLiveEvent
  , withLiveEventOrder
  , withLiveEventOrderE
  ) where

import           Control.Monad (forever, forM_)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Logger (logDebug, logWarn)
import qualified Control.Concurrent.Async as Async
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Concurrent.STM as STM
import qualified Control.Concurrent.STM.TChan as TChan
import           Control.Concurrent.STM.TChan (TChan)
import qualified Control.Concurrent.STM.TVar as TVar
import           Control.Concurrent.STM.TVar (TVar)
import qualified Control.Exception.Safe as E
import qualified Data.ByteString.Lazy as BL
import qualified Data.Aeson as Aeson
import           Data.Word (Word64)

import qualified Network.WebSockets as WS

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import qualified Data.OpEnergy.Account.API.V2.WhoAmIResult as AccountV2
import           Data.OpEnergy.Offer.API.V1.LiveMessage
                 ( LiveRequest(..)
                 , LiveMessage(..)
                 , SequencedMessage(..)
                 )
import           Data.Text.Show (tshow)

import           OpEnergy.Offer.Server.V1.Class
                 ( AppT
                 , State(..)
                 , runAppT
                 , runLogging
                 )
import           OpEnergy.Offer.Server.V1.LiveEvent (LiveEvent(..))
import qualified OpEnergy.Offer.Server.V1.AccountClient as AccountClient
import           OpEnergy.Error (describeError)

-- | interval of websocket ping frames, which keep idle connections open
-- through proxies
keepAlivePingSecs :: Int
keepAlivePingSecs = 30

-- | queues the given event for every websocket connection.
--
-- An event, which carries a message for everyone, takes the next sequence
-- number; the number is taken and the event is queued in one transaction,
-- so every connection receives those events in the order of their
-- numbers. An event, which only carries payloads addressed to one account,
-- takes no number: a client reads the numbers as a run with no holes in it
-- and reloads everything it holds when it finds one, so a number spent on
-- something sent to a single connection would read to every other client
-- as a broadcast it had missed.
--
-- Should be called only after the change has been committed to the DB,
-- and, for a change of offers, contracts or balances, inside the change's
-- 'withLiveEventOrder'
publishLiveEvent :: MonadIO m => LiveEvent -> AppT m ()
publishLiveEvent event = do
  State{ liveEvents = liveEventsV, liveEventSeq = liveEventSeqV } <- ask
  liftIO $ STM.atomically $ do
    mseqNo <- case liveEventMessage event of
      -- reads no TVar, so a notification does not make every concurrent
      -- broadcast retry its transaction
      Nothing -> return Nothing
      Just _ -> do
        next <- (+ 1) <$> TVar.readTVar liveEventSeqV
        TVar.writeTVar liveEventSeqV $! next
        return (Just next)
    TChan.writeTChan liveEventsV (mseqNo, event)

-- | Runs the given part of a change of offers, contracts or balances -- the
-- part, which changes them and publishes the change's live events -- while
-- no other such part runs. So changes publish their events in the order
-- they are made, and a connection never receives an older state of an
-- offer, a contract or a balance after a newer one, which the sequence
-- numbers alone can't prevent: they are taken when an event is published,
-- not when its change is committed.
--
-- Reads, which change nothing, are made before: verifying the token, the
-- checks of a request (except cancel's, which go with its update) and the
-- mediantime of a contract's target block, so a slow one does not hold up
-- other changes. The account service calls, which change a balance, are
-- inside, as their order matters. The conditional DB updates of accept,
-- cancel, expiry and settlement stay: accept reads the offer before taking
-- the lock, so its conditional update is what keeps two accepts from taking
-- the same slot, and all of them keep the data consistent with more than
-- one instance of the service. Must not be nested: the lock is not
-- reentrant.
withLiveEventOrder :: MonadIO m => AppT IO a -> AppT m a
withLiveEventOrder change = do
  state@State{ liveEventOrder = liveEventOrderV } <- ask
  liftIO $ MVar.withMVar liveEventOrderV $ \_ -> runAppT state change

-- | 'withLiveEventOrder' for a change, which can fail
withLiveEventOrderE
  :: MonadIO m
  => ExceptT e (AppT IO) a
  -> ExceptT e (AppT m) a
withLiveEventOrderE = ExceptT . withLiveEventOrder . runExceptT

-- | This procedure is the mainloop of every websocket connection, which:
--
-- - sends 'LiveMessageHello' and the current chain tip, if it is known;
-- - handles requests from the frontend;
-- - forwards live events to the frontend.
-- It returns when the connection is closed.
webSocketConnection :: MonadIO m => WS.Connection -> AppT m ()
webSocketConnection conn = do
  state@State{ liveEvents = liveEventsV
             , liveEventSeq = liveEventSeqV
             , currentTip = currentTipV
             , currentTipMediantime = currentTipMediantimeV
             } <- ask
  liftIO $ do
    -- subscribes and reads the state it starts from in one transaction, so
    -- the connection receives every event published after that state. A
    -- chain tip, which is stored but not published yet, comes twice: in the
    -- state and as the next block.new, which the frontend can apply again
    (eventsV, lastSeqNo, mtip, mmediantime) <- STM.atomically $ (,,,)
      <$> TChan.dupTChan liveEventsV
      <*> TVar.readTVar liveEventSeqV
      <*> TVar.readTVar currentTipV
      <*> TVar.readTVar currentTipMediantimeV
    personV <- TVar.newTVarIO Nothing
    sendLock <- MVar.newMVar ()
    let send :: SequencedMessage -> IO ()
        send message = MVar.withMVar sendLock $ \_ ->
          WS.sendTextData conn (Aeson.encode message)
    runAppT state $ runLogging $ $(logDebug)
      "webSocketConnection: new connection"
    eresult <- E.tryAny $ WS.withPingThread conn keepAlivePingSecs (return ())
      $ do
        -- sent before any event is forwarded, so nothing can overtake them
        send (SequencedMessage (Just lastSeqNo) LiveMessageHello)
        forM_ mtip $ \tip ->
          send (SequencedMessage Nothing (LiveMessageBlockNew tip mmediantime))
        Async.race_
          (forever $ handleRequest state conn send personV)
          (forever $ forwardEvent send personV eventsV)
    runAppT state $ runLogging $ $(logDebug)
      ( "webSocketConnection: connection closed: "
      <> either tshow (const "") eresult
      )

-- | receives and handles one request from the frontend
handleRequest
  :: State
  -> WS.Connection
  -> (SequencedMessage -> IO ())
  -> TVar (Maybe (AccountAPI.UUID AccountAPI.Person))
  -> IO ()
handleRequest state conn send personV = do
  (request :: BL.ByteString) <- WS.receiveData conn
  case Aeson.decode request of
    Nothing -> runAppT state $ runLogging $ $(logDebug)
      ( "handleRequest: ignoring unexpected request: " <> tshow request )
    Just LiveRequestPing -> send (SequencedMessage Nothing LiveMessagePong)
    -- the chain tip has already been sent when the connection opened
    Just LiveRequestInit -> return ()
    Just (LiveRequestAuth token) -> authenticate state personV token

-- | remembers the account of the given token, so the connection receives
-- what is addressed to this account -- 'LiveMessageMyBalance' and
-- 'LiveMessageMyNotification'. If the account service can't
-- verify the token, for any reason, the connection has no account anymore:
-- it must not keep receiving notifications of a previous account after a
-- later auth, e.g. with a token, which a later login has invalidated
authenticate
  :: State
  -> TVar (Maybe (AccountAPI.UUID AccountAPI.Person))
  -> AccountAPI.AccountToken
  -> IO ()
authenticate state personV token = runAppT state $ do
  eperson <- AccountClient.verifyAccountToken token
  case eperson of
    Right (AccountV2.WhoAmIResult personUUIDV _displayName _balance
            _freeSats _role) ->
      liftIO $ STM.atomically $ TVar.writeTVar personV (Just personUUIDV)
    Left err -> do
      liftIO $ STM.atomically $ TVar.writeTVar personV Nothing
      -- a warning, so an account service outage, which leaves connections
      -- without their account, is visible
      runLogging $ $(logWarn)
        ( "authenticate: token not verified, the connection has no account: "
        <> describeError err
        )

-- | waits for the next live event and sends the connection what it is
-- owed of it: the broadcast message with its sequence number, where the
-- event has one, then whatever the event addressed to this connection's
-- account -- its new balance, and any notification written for it
forwardEvent
  :: (SequencedMessage -> IO ())
  -> TVar (Maybe (AccountAPI.UUID AccountAPI.Person))
  -> TChan (Maybe Word64, LiveEvent)
  -> IO ()
forwardEvent send personV eventsV = do
  ((mseqNo, LiveEvent mmessage balances notifications), mperson) <-
    STM.atomically $ do
      event <- TChan.readTChan eventsV
      mperson <- TVar.readTVar personV
      return (event, mperson)
  forM_ mmessage $ \message ->
    send (SequencedMessage mseqNo message)
  forM_ (mperson >>= (`lookup` balances)) $ \balance ->
    send (SequencedMessage Nothing (LiveMessageMyBalance balance))
  -- every notification this event wrote for this account, not only the
  -- first: nothing publishes two of them today, but the field is a list
  -- and a lookup would drop the rest in silence if anything ever did
  forM_ [ n | (person, n) <- notifications, Just person == mperson ] $
    \notification ->
      send (SequencedMessage Nothing (LiveMessageMyNotification notification))
