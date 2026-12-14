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
  , withTelegramChatOrder
  , withTelegramChatOrderE
  ) where

import           Control.Monad (forever, forM_, when)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Logger (logDebug, logWarn)
import qualified Control.Concurrent.Async as Async
import qualified Control.Concurrent.STM.TMVar as TMVar
import           Control.Concurrent.STM.TMVar (TMVar)
import qualified Control.Concurrent.STM as STM
import qualified Control.Concurrent.STM.TChan as TChan
import           Control.Concurrent.STM.TChan (TChan)
import qualified Control.Concurrent.STM.TVar as TVar
import           Control.Concurrent.STM.TVar (TVar)
import qualified Control.Exception.Safe as E
import qualified Data.ByteString.Lazy as BL
import           Data.Maybe (isNothing)
import qualified Data.Aeson as Aeson
import           Data.Word (Word64)
import           System.Timeout (timeout)

import qualified Network.WebSockets as WS

import           Data.OpEnergy.API.V1.Positive (fromPositive)
import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))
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
import           OpEnergy.Offer.Server.V1.Config (Config(..))
import           OpEnergy.Offer.Server.V1.LiveEvent (LiveEvent(..))
import qualified OpEnergy.Offer.Server.V1.AccountClient as AccountClient
import           OpEnergy.Error (describeError)

-- | runs the given action while it holds the given lock. The lock is a
-- 'TMVar', so a thread, which waits for it, waits in a transaction, which
-- can be composed with other transactions, as 'MVar' can not. The lock is
-- released when the action throws, as 'Control.Concurrent.MVar.withMVar'
-- also does.
withLock :: TMVar () -> IO a -> IO a
withLock lockV = E.bracket_
  (STM.atomically $ TMVar.takeTMVar lockV)
  (STM.atomically $ TMVar.putTMVar lockV ())

-- | how long one message may take to reach a connection before it is
-- closed. A connection, which is not read, takes its events no further than
-- its socket buffers, while every event published meanwhile is kept for it,
-- so without this a single such connection grows the service's memory for
-- as long as it stays open. The frontend reads the state it needs again
-- when it reconnects, so closing it loses nothing.
sendTimeoutSecs :: Int
sendTimeoutSecs = 30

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
  liftIO $ withLock liveEventOrderV $ runAppT state change

-- | 'withLiveEventOrder' for a change, which can fail
withLiveEventOrderE
  :: MonadIO m
  => ExceptT e (AppT IO) a
  -> ExceptT e (AppT m) a
withLiveEventOrderE = ExceptT . withLiveEventOrder . runExceptT

-- | Runs the given part of a change of the mirrored chat -- the part, which
-- writes it and publishes its live event -- while no other such part runs.
--
-- Two things change the chat: the mirror, which follows the group, and a
-- moderator's delete. Each writes its row and then publishes what it
-- wrote, and without this the two interleave: the mirror can commit a
-- message, be descheduled before announcing it, and have the delete commit
-- and publish 'chat.deleted' first -- so the message arrives after the
-- deletion and a connection puts back text, which has been removed.
--
-- The message ids cannot sort that out, which is why a lock is needed and
-- not an ordering rule: both events name the same message, so the id says
-- they are about one thing and nothing about which came later.
--
-- Its own lock and not 'withLiveEventOrder': what the chat has to be
-- ordered against is the chat, and taking the lock, which offers,
-- contracts and balances take, would have a slow poll of the group hold up
-- accepting an offer.
--
-- Telegram's own calls stay outside it. The poll holds a request open for
-- as long as it is configured to, and a delete asks telegram first and
-- only writes once telegram has agreed, so holding this across either
-- would serialise the chat behind a network round trip. Must not be
-- nested: the lock is not reentrant.
withTelegramChatOrder :: MonadIO m => AppT IO a -> AppT m a
withTelegramChatOrder change = do
  state@State{ telegramChatOrder = telegramChatOrderV } <- ask
  liftIO $ withLock telegramChatOrderV $ runAppT state change

-- | 'withTelegramChatOrder' for a change, which can fail
withTelegramChatOrderE
  :: MonadIO m
  => ExceptT e (AppT IO) a
  -> ExceptT e (AppT m) a
withTelegramChatOrderE = ExceptT . withTelegramChatOrder . runExceptT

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
             , currentUnconfirmedTip = currentUnconfirmedTipV
             , currentTipMediantime = currentTipMediantimeV
             , config = Config
                 { configWebsocketKeepAlivePingSecs = keepAlivePingSecs
                 }
             } <- ask
  liftIO $ do
    -- subscribes and reads the state it starts from in one transaction, so
    -- the connection receives every event published after that state. A
    -- chain tip, which is stored but not published yet, comes twice: in the
    -- state and as the next block.new, which the frontend can apply again
    (eventsV, lastSeqNo, mtip, mmediantime) <- STM.atomically $ (,,,)
      <$> TChan.dupTChan liveEventsV
      <*> TVar.readTVar liveEventSeqV
      <*> TVar.readTVar currentUnconfirmedTipV
      <*> TVar.readTVar currentTipMediantimeV
    personV <- TVar.newTVarIO Nothing
    -- the account of the connection is changed and is read while nothing,
    -- which is addressed to it, is being sent, see 'forwardEvent'
    accountLock <- TMVar.newTMVarIO ()
    sendLock <- TMVar.newTMVarIO ()
    let send :: SequencedMessage -> IO ()
        send message = do
          sent <- withLock sendLock
            $ timeout (sendTimeoutSecs * 1000000)
            $ WS.sendTextData conn (Aeson.encode message)
          -- closes the connection, as 'sendTimeoutSecs' says
          when (isNothing sent) $ E.throwString
            ( "send: the connection did not take a message within "
            <> show sendTimeoutSecs <> " seconds"
            )
    runAppT state $ runLogging $ $(logDebug)
      "webSocketConnection: new connection"
    eresult <- E.tryAny
      $ WS.withPingThread conn (fromPositive keepAlivePingSecs) (return ())
      $ do
        -- sent before any event is forwarded, so nothing can overtake them
        send (SequencedMessage (Just lastSeqNo) LiveMessageHello)
        forM_ mtip $ \tip ->
          send (SequencedMessage Nothing (LiveMessageBlockNew tip mmediantime))
        Async.race_
          (forever $ handleRequest state conn send accountLock personV)
          (forever $ forwardEvent send accountLock personV eventsV)
    runAppT state $ runLogging $ $(logDebug)
      ( "webSocketConnection: connection closed: "
      <> either tshow (const "") eresult
      )

-- | receives and handles one request from the frontend
handleRequest
  :: State
  -> WS.Connection
  -> (SequencedMessage -> IO ())
  -> TMVar ()
  -> TVar (Maybe (AccountAPI.UUID AccountAPI.Person))
  -> IO ()
handleRequest state conn send accountLock personV = do
  (request :: BL.ByteString) <- WS.receiveData conn
  case Aeson.decode request of
    -- the request itself is not logged: an auth request carries an account
    -- token, and a request, which did not decode, can still hold one
    Nothing -> runAppT state $ runLogging $ $(logDebug)
      ( "handleRequest: ignoring a request of " <> tshow (BL.length request)
      <> " bytes, which did not decode" )
    Just LiveRequestPing -> send (SequencedMessage Nothing LiveMessagePong)
    -- the chain tip has already been sent when the connection opened
    Just LiveRequestInit -> return ()
    Just (LiveRequestAuth token) ->
      authenticate state accountLock personV token

-- | remembers the account of the given token, so the connection receives
-- what is addressed to this account -- 'LiveMessageMyBalance' and
-- 'LiveMessageMyNotification'. If the account service can't
-- verify the token, for any reason, the connection has no account anymore:
-- it must not keep receiving notifications of a previous account after a
-- later auth, e.g. with a token, which a later login has invalidated.
--
-- The account is changed while nothing, which is addressed to it, is being
-- sent, so that holds for an event, which is already on its way, too, see
-- 'forwardEvent'. The account service is asked before the lock is taken,
-- so a slow answer does not hold up what the connection is being sent.
authenticate
  :: State
  -> TMVar ()
  -> TVar (Maybe (AccountAPI.UUID AccountAPI.Person))
  -> AccountAPI.AccountToken
  -> IO ()
authenticate state accountLock personV token = runAppT state $ do
  eperson <- AccountClient.verifyAccountToken token
  case eperson of
    Right (AccountV2.WhoAmIResult personUUIDV _displayName _balance _role) ->
      liftIO $ setAccount (Just personUUIDV)
    Left err -> do
      liftIO $ setAccount Nothing
      -- a warning, so an account service outage, which leaves connections
      -- without their account, is visible
      runLogging $ $(logWarn)
        ( "authenticate: token not verified, the connection has no account: "
        <> describeError err
        )
  where
    setAccount
      :: Maybe (AccountAPI.UUID AccountAPI.Person)
      -> IO ()
    setAccount maccount = withLock accountLock
      $ STM.atomically $ TVar.writeTVar personV maccount

-- | waits for the next live event and sends the connection what it is
-- owed of it: the broadcast message with its sequence number, where the
-- event has one, then whatever the event addressed to this connection's
-- account -- its new balance, and any notification written for it
--
-- The account is read, and what is addressed to it is sent, while no auth
-- request can change it. Otherwise an auth, which commits in between,
-- leaves the connection being sent what the account before it was owed,
-- which the Haddock of 'authenticate' says it must not be. The broadcast
-- message is sent before the lock is taken, as it is owed to every
-- account, so an auth request waits only behind what is addressed to one.
forwardEvent
  :: (SequencedMessage -> IO ())
  -> TMVar ()
  -> TVar (Maybe (AccountAPI.UUID AccountAPI.Person))
  -> TChan (Maybe Word64, LiveEvent)
  -> IO ()
forwardEvent send accountLock personV eventsV = do
  (mseqNo, LiveEvent mmessage balances notifications) <-
    STM.atomically $ TChan.readTChan eventsV
  forM_ mmessage $ \message ->
    send (SequencedMessage mseqNo message)
  withLock accountLock $ do
    mperson <- STM.atomically $ TVar.readTVar personV
    forM_ (mperson >>= (`lookup` balances)) $ \(Sats balance) ->
      send (SequencedMessage Nothing (LiveMessageMyBalance balance))
    -- every notification this event wrote for this account, not only the
    -- first: nothing publishes two of them today, but the field is a list
    -- and a lookup would drop the rest in silence if anything ever did
    forM_ [ n | (person, n) <- notifications, Just person == mperson ] $
      \notification ->
        send (SequencedMessage Nothing (LiveMessageMyNotification notification))
