{-- | Telling an account, through oe-account-service, that something has
 - happened to an offer or a contract of theirs.
 -
 - The rows live in the account service, which owns accounts, so this is a
 - call and not a statement in the caller's transaction -- the two services
 - keep separate databases, and no transaction spans both.
 -
 - That has a consequence worth being explicit about: a notification is
 - best-effort. Every caller here has already done the thing it is
 - describing -- the stake is refunded, the contract is settled, the winner
 - is paid -- and none of that may be undone because the telling did not
 - land. 'notify' therefore answers (), logs its own failures, and gives a
 - caller nothing to handle. What it reports can always be read from what
 - it reports on: the wallet history has the refund, the trade list has the
 - settlement. A notification, which was never written, costs the telling
 - and not the fact.
 -}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell     #-}
module OpEnergy.Offer.Server.V1.NotificationClient
  ( notifyAboutOffer
  , notifyAboutContract
  , whenCredited
  ) where

import           Control.Exception.Safe (SomeException)
import qualified Control.Exception.Safe as E
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Logger (logError)
import           Control.Monad.Trans.Reader (ask)
import           System.Timeout (timeout)
import qualified Data.ByteString.Short as BS (fromShort)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Text.Show (tshow)
import           Servant.Client
                 ( ClientError(..)
                 )
import           Servant.Client.Core (responseStatusCode)
import           Network.HTTP.Types.Status (statusCode)

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import           Data.OpEnergy.Account.API.V2.CreateNotificationRequest
                 ( CreateNotificationRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind
                 , notificationKindToText
                 )
import           Data.OpEnergy.Account.API.V2.CreateNotificationResult
                 ( CreateNotificationResult(..)
                 )
import qualified Data.OpEnergy.Account.Client as Client

import           OpEnergy.Offer.Server.V1.Class
                 ( AppT, State(..), runLogging
                 )
import           OpEnergy.Offer.Server.V1.Config
                 ( configAccountServiceURL
                 , configInternalServiceSharedSecret
                 )
import           OpEnergy.Offer.Server.V1.LiveEvent (notificationFor)
import           OpEnergy.Offer.Server.V1.Offer
                 ( ContractId, OfferId
                 , contractReference, offerLink, offerReference
                 )
import           OpEnergy.Offer.Server.V1.WebSocketService
                 ( publishLiveEvent
                 )

-- | tells the given account that something has happened, and carries on
-- whether or not it worked.
--
-- A failure is logged with the account and the kind, so a notification,
-- which an account says it never got, can be found in this service's log
-- rather than guessed at.
--
-- Example:
--
-- > notify makerUUID OfferExpired "Offer expired"
-- >   "Your offer for block 880500 has expired." Nothing
-- >   (Just (offerReference offerId))
notify
  :: MonadIO m
  => AccountAPI.UUID AccountAPI.Person
  -> NotificationKind
  -> Text -- ^ title
  -> Text -- ^ body
  -> Maybe Text -- ^ link into the frontend, when there is somewhere to go
  -> Maybe Text -- ^ the record it is about, eg "contract:17"
  -> AppT m ()
notify personUUIDV kindV titleV bodyV mlink mreference = do
  State{ config = config } <- ask
  let url = configAccountServiceURL config
      secret = configInternalServiceSharedSecret config
      request = CreateNotificationRequest
        { personUUID = personUUIDV
        , kind = kindV
        , title = titleV
        , body = bodyV
        , link = mlink
        , reference = mreference
        }
  -- bounded, because the callers are the scheduler's sweeps and they call
  -- this inline, once per account, after the change it describes. The
  -- client builds a connection of its own per call with the default
  -- thirty second timeout, so an account service, which accepts
  -- connections and does not answer, would hold a settlement sweep for
  -- thirty seconds times every contract it settled -- and the expiries
  -- behind it wait for that
  eresult <- liftIO $! E.handle onConnectException $ do
    mclientResult <- timeout notifyTimeoutMicroseconds
      $ Client.withClientEither url
          (Client.createNotification secret request)
    return $! case mclientResult of
      Nothing -> Left "the account service did not answer in time"
      Just eclientResult ->
        either (Left . describeClientError) (Right . notification)
          eclientResult
  case eresult of
    -- announced on this service's websocket as well as written, so a
    -- client, which is connected, is shown it at once rather than at its
    -- next poll. The row announced is the one the account service stored
    Right stored -> publishLiveEvent $! notificationFor personUUIDV stored
    Left err -> runLogging $ $(logError) $ Text.concat
      [ "V1.NotificationClient.notify: failed to notify "
      , TE.decodeUtf8 (BS.fromShort (AccountAPI.unUUID personUUIDV))
      , " of "
      , notificationKindToText kindV
      , ": "
      , err
      ]
  where
    onConnectException
      :: SomeException -> IO (Either Text NotificationInfo)
    onConnectException err = return $! Left (describeException err)

-- | tells the given account about one of its offers.
--
-- Where it links and what it refers to are both that offer, so a caller
-- gives neither: every notification about an offer names it the same way,
-- and six call sites repeating the pair is six chances to pass the
-- contract's reference with the offer's link
notifyAboutOffer
  :: MonadIO m
  => AccountAPI.UUID AccountAPI.Person
  -> OfferId
  -> NotificationKind
  -> Text -- ^ title
  -> Text -- ^ body
  -> AppT m ()
notifyAboutOffer person offerId kindV titleV bodyV =
  notify person kindV titleV bodyV
    (Just (offerLink offerId))
    (Just (offerReference offerId))

-- | tells the given account about one of its contracts.
--
-- It refers to the contract but links to the page of the offer it came
-- from, as that is the page, which exists: a contract is shown on its
-- offer's page, which is how the trade lists reach it
notifyAboutContract
  :: MonadIO m
  => AccountAPI.UUID AccountAPI.Person
  -> OfferId -- ^ the offer the contract came from, which the link goes to
  -> ContractId
  -> NotificationKind
  -> Text -- ^ title
  -> Text -- ^ body
  -> AppT m ()
notifyAboutContract person offerId contractId kindV titleV bodyV =
  notify person kindV titleV bodyV
    (Just (offerLink offerId))
    (Just (contractReference contractId))

-- | tells the account only where the money the telling describes actually
-- moved.
--
-- A refund or a payout, which failed, is already logged for
-- reconciliation by whoever attempted it, and telling an account that
-- sats came back when they did not is worse than not telling it at all --
-- the offer or the contract leaves their list either way.
--
-- Example:
--
-- > whenCredited ecredited $ notifyAboutOffer person offerId ...
whenCredited :: Applicative f => Either e a -> f () -> f ()
whenCredited (Left _) _ = pure ()
whenCredited (Right _) act = act

-- | how long one notification may take before it is given up on.
--
-- Short, and deliberately shorter than the client's own thirty seconds:
-- what waits behind it is the rest of a scheduler tick -- the other
-- settlements of the same sweep, and the expiries after them -- and none
-- of those should be held up by an account service, which is not
-- answering. A notification, which is given up on, is logged and lost,
-- which is the trade every notification here already makes: the thing it
-- describes has happened and can be read from what it happened to.
notifyTimeoutMicroseconds :: Int
notifyTimeoutMicroseconds = 5 * 1000000

-- | describes a failed call by its status alone.
--
-- Never the ClientError itself and never the exception. A
-- 'FailureResponse' carries the request it was made from, whose headers
-- carry X-Internal-Service-Secret -- the secret, which also authorises a
-- balance adjustment -- and showing either would write it into this
-- service's log. What is left is enough for the one thing this log line
-- is for: telling an account service, which refused, from one, which
-- could not be reached.
describeClientError :: ClientError -> Text
describeClientError (FailureResponse _ response) =
  "the account service answered "
  <> tshow (statusCode (responseStatusCode response))
describeClientError (DecodeFailure _ _) =
  "the account service's answer could not be read"
describeClientError (UnsupportedContentType _ _) =
  "the account service answered in an unexpected format"
describeClientError (InvalidContentTypeHeader _) =
  "the account service answered in an unexpected format"
describeClientError (ConnectionError _) =
  "could not reach the account service"

-- | describes an exception from a call without repeating it.
--
-- An exception thrown out of a client call carries the request too --
-- http-client's own exceptions hold it -- so nothing of the exception is
-- written. What it would add is the reason the connection failed, and a
-- notification, which did not reach the account service, is already the
-- whole of what this log line has to say.
describeException :: SomeException -> Text
describeException _ = "could not reach the account service"
