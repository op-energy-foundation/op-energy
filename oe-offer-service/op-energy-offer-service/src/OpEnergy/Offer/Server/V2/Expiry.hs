{-- | Offer expiry sweep, run per scheduler tick.
 -}
module OpEnergy.Offer.Server.V2.Expiry
  ( expireStaleOffers
  ) where

import           Control.Monad(forM, forM_)
import           Control.Monad.IO.Class(liftIO, MonadIO)
import           Control.Monad.Trans(lift)
import           Control.Monad.Trans.Except(ExceptT(..))
import qualified Data.List as List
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

import           OpEnergy.Error
                 ( CallstackError, runExceptPrefixT
                 , catchBadRequest
                 )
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
                   , withLiveEventOrderE
                   )
import qualified OpEnergy.Offer.Server.V1.NotificationClient
                   as NotificationClient

-- | Closes every offer, whose target block the chain tip has passed, and
-- answers with the number closed.
--
-- A failure is returned rather than counted as nothing to do: the sweep
-- runs again on the next tick either way, but the scheduler is told the
-- difference between a tick, which found no stale offers, and a tick,
-- which could not look.
expireStaleOffers
  :: (MonadIO m, MonadMonitor m)
  => BlockHeight
  -> AppT m (Either CallstackError Int)
expireStaleOffers tipHeight =
    let name = "V2.Expiry.expireStaleOffers"
    in profile name $ runExceptPrefixT name $ do
  now <- liftIO getCurrentTimeDB
  -- the sweep has nothing to work from when this fails, so it stops here
  -- instead of reading a failed query as "no offer is stale"
  staleOfferIds <- ExceptT $ withDBTransaction "selectKeysList"
    ( selectKeysList
      ( ( OfferStatus ==. Open ) : notAcceptableAtFilter tipHeight )
      []
    )
  results <- forM staleOfferIds $ \offerId -> do
    mclosed <- withLiveEventOrderE $ do
      emclosed <- ExceptT $ catchBadRequest $ refundAndCloseOffer offerId Expired now
      case emclosed of
        (Left _badRequestError) -> profileBadRequestHitBranch
          where
          profileBadRequestHitBranch = lift $ profile "badRequest" $! return Nothing
        Right mclosedV -> do
          forM_ mclosedV $ \(offerVal, _refunded, ecredited) ->
            lift $ publishLiveEvent $! broadcastWithBalances
              (LiveMessageOfferChanged
                (offerInfoFromEntity (Entity offerId offerVal)))
              (changedBalance (offerPersonUUID offerVal) ecredited)
          return mclosedV
    -- told after the offer is closed and the event is published, and
    -- outside the order lock: the notification is a call to the account
    -- service, and holding the lock across it would stop every other
    -- change of this service for as long as that call takes
    forM_ mclosed $ \(offerVal, refunded, ecredited) ->
      lift $ notifyExpired offerId offerVal refunded ecredited
    return mclosed
  -- the offers, which were closed, are the Just answers: counted with a
  -- strict fold, which forces the running total, rather than through a
  -- second list built only to be measured
  return $! List.foldl' (\acc -> maybe acc (const (acc + 1))) 0 results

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
