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
import qualified Data.ByteString.Short as BS (fromShort)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE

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
  eresult <- liftIO $! E.handle onConnectException $ do
    eclientResult <- Client.withClientEither url
      (Client.createNotification secret request)
    return $! either (Left . Text.pack . show) (Right . notification)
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
    onConnectException err = return $! Left (Text.pack (show err))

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
