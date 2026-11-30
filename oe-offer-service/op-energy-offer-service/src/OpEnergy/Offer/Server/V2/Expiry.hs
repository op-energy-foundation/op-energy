{-- | Offer expiry sweep, run per scheduler tick.
 -}
{-# LANGUAGE TemplateHaskell #-}
module OpEnergy.Offer.Server.V2.Expiry
  ( expireStaleOffers
  ) where

import           Control.Monad(forM, forM_)
import           Control.Monad.IO.Class(MonadIO)
import           Data.Maybe(fromMaybe)
import qualified Data.Text as Text

import           Database.Persist.Postgresql
import           Prometheus(MonadMonitor)

import           Data.OpEnergy.API.V1.Block(BlockHeight)
import           Data.OpEnergy.API.V1.Natural(fromNatural)
import           Data.OpEnergy.Offer.API.V1.OfferStatus(OfferStatus(..))
import           Data.OpEnergy.Offer.API.V1.LiveMessage(LiveMessage(..))
import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))
import           Data.OpEnergy.Account.API.V2.NotificationKind
                   ( NotificationKind(..)
                   )
import           Data.OpEnergy.Account.API.V2.NotificationText
                 ( groupedNumber
                 )

import           OpEnergy.Offer.Server.V1.Time(getCurrentTimeDB)
import           OpEnergy.Offer.Server.V1.Class(AppT, profile, withDBTransaction)
import           OpEnergy.Offer.Server.V1.Offer
import           OpEnergy.Offer.Server.V1.OfferService
                   ( refundAndCloseOffer
                   , notAcceptableAtFilter
                   )
import           OpEnergy.Offer.Server.V1.LiveEvent
                   ( broadcastWithBalances
                   , changedBalance
                   )
import           OpEnergy.Offer.Server.V1.WebSocketService
                   ( publishLiveEvent
                   , withLiveEventOrder
                   )
import qualified OpEnergy.Offer.Server.V1.NotificationClient
                   as NotificationClient

-- | Expires the open offers, which can not be accepted anymore at the given
-- chain tip (see 'notAcceptableAtFilter'): once the tip has passed an
-- offer's validTillBlock or has reached its target block. Each is closed
-- with the matchedCount it has when it is closed, and its creator refunded
-- the stake of its unmatched contracts. An offer, whose matchedCount an
-- accept changes while it is being closed, is left to the next call; a
-- cancelled one is not expired; a failed refund is logged by
-- 'refundAndCloseOffer'. Returns the number of offers closed by this call.
expireStaleOffers :: (MonadIO m, MonadMonitor m) => BlockHeight -> AppT m Int
expireStaleOffers tipHeight =
  let name = "V2.Expiry.expireStaleOffers"
  in profile name $ do
  now <- getCurrentTimeDB
  -- a failed query is logged by withDBTransaction; the sweep retries next tick
  staleOfferIds <- fromMaybe [] <$> withDBTransaction "selectKeysList"
    ( selectKeysList
      ( [ OfferStatus ==. Open ] ++ notAcceptableAtFilter tipHeight )
      []
    )
  results <- forM staleOfferIds $ \offerId -> do
    mclosed <- withLiveEventOrder $ do
      mclosedV <- refundAndCloseOffer offerId Expired now
      forM_ mclosedV $ \(offerVal, _refunded, ecredited) ->
        publishLiveEvent $! broadcastWithBalances
          (LiveMessageOfferChanged
            (offerInfoFromEntity (Entity offerId offerVal)))
          (changedBalance (offerPersonUUID offerVal) ecredited)
      return mclosedV
    -- told after the offer is closed and the event is published, and
    -- outside the order lock: the notification is a call to the account
    -- service, and holding the lock across it would stop every other
    -- change of this service for as long as that call takes
    forM_ mclosed $ \(offerVal, refunded, ecredited) ->
      notifyExpired offerId offerVal refunded ecredited
    return mclosed
  return $! length [ () | Just _ <- results ]

-- | tells an offer's creator that it expired and what came back.
--
-- The prototype's wording, which has two forms: an offer nobody took at
-- all reads differently from one, which was partly matched and expired
-- with slots left.
--
-- Only when the refund landed. A refund, which failed, has already been
-- logged for reconciliation by 'refundAndCloseOffer', and telling the
-- account that sats were returned when they were not is worse than not
-- telling it at all -- the offer still leaves the list either way
notifyExpired
  :: MonadIO m
  => OfferId
  -> Offer
  -> Sats
  -> Either e Sats
  -> AppT m ()
notifyExpired offerId offerVal (Sats refunded) ecredited =
  NotificationClient.whenCredited ecredited
    $ NotificationClient.notifyAboutOffer
        (offerPersonUUID offerVal)
        offerId
        OfferExpired
        "Offer expired"
        body
  where
    total = fromNatural (offerTotalContracts offerVal)
    matched = fromNatural (offerMatchedCount offerVal)
    remaining = total - matched
    offerName = "Offer " <> offerLabel offerId
    refundText = Text.concat
      [ " contract(s) refunded (+"
      , groupedNumber refunded
      , " sats)."
      ]
    body
      | matched > 0 = Text.concat
        [ offerName, " expired. ", Text.pack (show remaining)
        , " of ", Text.pack (show total), " remaining", refundText
        ]
      | otherwise = Text.concat
        [ offerName, " expired with no takers. "
        , Text.pack (show remaining), refundText
        ]
