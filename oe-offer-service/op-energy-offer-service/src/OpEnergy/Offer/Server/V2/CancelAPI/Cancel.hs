{-- | POST /api/v1/offer/:id/cancel
 -
 - Cancellation behaviour depends on matched state:
 -
 - * @matchedCount == 0@: full cancel — refund @makerStakeSats * totalContracts@,
 -   set status to @Cancelled@.
 - * @matchedCount > 0@: partial cancel — reduce @totalContracts@ to
 -   @matchedCount@, refund the unfilled portion, set status to @Filled@.
 -   Existing contracts remain @Live@.
 -}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE BangPatterns               #-}
module OpEnergy.Offer.Server.V2.CancelAPI.Cancel
  ( cancel
  , cancelHandler
  ) where

import           Control.Monad.Trans(lift)
import           Control.Monad.Trans.Except(ExceptT(..), runExceptT, throwE)
import           Control.Monad.IO.Class(MonadIO)
import           Prometheus(MonadMonitor)
import           Control.Monad.Logger(logError)
import           Data.Text(Text)
import qualified Data.Text as Text
import           Data.Time.Clock(UTCTime)
import           Data.Word(Word64)

import           Database.Persist.Postgresql

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import qualified Data.OpEnergy.Account.API.V2.WhoAmIResult as AccountV2
import           Data.OpEnergy.API.V1.Natural(fromNatural)
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 )
import           Data.OpEnergy.Account.API.V2.NotificationText
                 ( groupedNumber
                 )
import           Data.OpEnergy.Offer.API.V1.OfferID(OfferID(..))
import           Data.OpEnergy.Offer.API.V1.OfferInfo(OfferInfo)
import           Data.OpEnergy.Offer.API.V1.OfferStatus(OfferStatus(..))
import           Data.OpEnergy.Offer.API.V1.LiveMessage(LiveMessage(..))
import           Data.Text.Show(tshow)

import           OpEnergy.Offer.Server.V1.Time(getCurrentTimeDB)
import           OpEnergy.Offer.Server.V1.Class
                   ( AppM, AppT, profile, runLogging
                   , withDBTransaction
                   )
import qualified OpEnergy.Offer.Server.V1.AccountClient as AccountClient
import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))
import           OpEnergy.Offer.Server.V1.Offer
import           Data.OpEnergy.Account.API.V2.LedgerReason (LedgerReason(..))
import           OpEnergy.Offer.Server.V1.LiveEvent
                   ( broadcastWithBalances
                   , changedBalance
                   )
import qualified OpEnergy.Offer.Server.V1.NotificationClient
                   as NotificationClient
import           OpEnergy.Offer.Server.V1.WebSocketService
                   ( publishLiveEvent
                   , withLiveEventOrderE
                   )
import           Control.Monad(when)

import           OpEnergy.Error
                   ( eitherThrowJSON, runExceptPrefixT
                   , exceptTMaybeT, describeError
                   , CallstackError, invalidRequest, offerNotFound
                   , notOfferOwner, offerNotOpen
                   )

cancelHandler :: OfferID -> AccountAPI.AccountToken -> AppM OfferInfo
cancelHandler (OfferID idText) token =
  let name = "V2.CancelAPI.Cancel.cancelHandler"
  in profile name $ eitherThrowJSON (runLogging . $(logError)) $ cancel idText token

cancel :: Text -> AccountAPI.AccountToken -> AppM (Either CallstackError OfferInfo)
cancel idText token =
  let name = "V2.CancelAPI.Cancel.cancel"
  in profile name $ runExceptPrefixT name $ do
  key <- exceptTMaybeT (invalidRequest "invalid offer id")
    $ return (offerKeyFromIDText idText)

  (AccountV2.WhoAmIResult personUUIDV _displayName _balance _freeSats
     _role) <-
    ExceptT $ AccountClient.verifyAccountToken token

  -- balances and offers change from here on: in withLiveEventOrder, so the
  -- change's events are published in the order of the changes
  (offerInfo, unfilled, refundAmount, ecredited) <- withLiveEventOrderE $ do
    now <- getCurrentTimeDB
    (updatedVal, unfilled, refundAmount) <-
      closeForCancel key personUUIDV now

    -- refund unfilled stake, into the pocket which paid for it: a stake,
    -- which the gift paid for, is the gift's again
    ecredited <- lift
      $ AccountClient.creditBalance personUUIDV (Sats refundAmount)
        (Sats refundAmount) (offerFundsKind updatedVal) Refund
        (Just (offerReference key))

    -- the offer is closed whether or not its refund went through, so its new
    -- state is published before the error of a failed refund: a connection
    -- would otherwise go on showing an offer, which can not be cancelled
    -- again, until it reloads the list
    let offerInfo = offerInfoFromEntity (Entity key updatedVal)
    lift $ publishLiveEvent $! broadcastWithBalances
      (LiveMessageOfferChanged offerInfo)
      (changedBalance personUUIDV ecredited)
    case ecredited of
      Right _ -> return $! (offerInfo, unfilled, refundAmount, ecredited)
      Left err -> do
        lift $ runLogging $ $(logError)
          ( "cancel: offer " <> tshow (fromSqlKey key)
          <> " closed but stake refund of " <> tshow refundAmount
          <> " sats failed, needs manual reconciliation: " <> describeError err
          )
        throwE $ invalidRequest
          ( "offer cancelled but refund of " <> tshow refundAmount
          <> " sats failed — contact support"
          )

  -- told after the offer is closed and its event is published, and
  -- outside the order lock: that lock is one MVar for the whole service,
  -- and a notification is a call to the account service, so holding it
  -- across one would stop every other change here for as long as that
  -- call takes -- a whole HTTP timeout, where the account service is
  -- unreachable
  lift $ notifyCancelled personUUIDV key unfilled (Sats refundAmount) ecredited
  return $! offerInfo

-- | closes the given account's open offer: fully when nothing is matched
-- yet, otherwise down to its matched contracts. Returns the closed offer,
-- how many of its contracts were never taken, and the refund due to its
-- creator for them.
--
-- The count goes back with it because the offer it returns no longer
-- holds it: a partial cancel writes totalContracts down to what was
-- matched, so subtracting afterwards gives nothing every time.
closeForCancel
  :: (MonadIO m, MonadMonitor m)
  => OfferId
  -> AccountAPI.UUID AccountAPI.Person
  -> UTCTime
  -> ExceptT CallstackError (AppT m) (Offer, Int, Word64)
closeForCancel key personUUIDV now = do
  eclosed <- ExceptT $ withDBTransaction "closeForCancel"
    $ closeForCancelTx key personUUIDV now
  ExceptT $! return eclosed

-- | the read, the checks and the update of a cancel, in one transaction.
-- The offer is read FOR UPDATE, so an accept or the expiry sweep that wants
-- the same row waits for this transaction to commit instead of changing the
-- row in between. The checks therefore still hold when the update runs, which
-- lets the update address the offer by its primary key alone.
--
-- The refund itself is a call into the account service, so it stays outside
-- this transaction, in 'cancel'.
closeForCancelTx
  :: (MonadIO m)
  => OfferId
  -> AccountAPI.UUID AccountAPI.Person
  -> UTCTime
  -> SqlPersistT m (Either CallstackError (Offer, Int, Word64))
closeForCancelTx key personUUIDV now = runExceptT $ do
  offerVal <- exceptTMaybeT offerNotFound $! getOfferForUpdate key
  when (offerPersonUUID offerVal /= personUUIDV) $ throwE notOfferOwner
  when (offerStatus offerVal /= Open) $ throwE offerNotOpen
  let matched = offerMatchedCount offerVal
      total   = offerTotalContracts offerVal
      !unfilled = fromNatural (total - matched)
      refundAmount = offerMakerStakeSats offerVal * fromIntegral unfilled
      (updates, updatedVal) = if fromNatural matched == (0 :: Int)
        then -- full cancel
          ( [ OfferStatus =. Cancelled
            , OfferRefundedAt =. Just now
            ]
          , offerVal { offerStatus = Cancelled, offerRefundedAt = Just now }
          )
        else -- partial cancel: reduce totalContracts to matchedCount, mark Filled
          ( [ OfferTotalContracts =. matched
            , OfferStatus =. Filled
            , OfferRefundedAt =. Just now
            ]
          , offerVal
            { offerTotalContracts = matched
            , offerStatus = Filled
            , offerRefundedAt = Just now
            }
          )
  lift $ update key updates
  return $! (updatedVal, unfilled, refundAmount)

-- | reads an offer and keeps its row locked until the current transaction
-- ends. 'get' takes no lock, so a concurrent accept could raise matchedCount
-- between the read and the update and the refund would then cover a slot that
-- is already matched.
getOfferForUpdate
  :: (MonadIO m)
  => OfferId
  -> SqlPersistT m (Maybe Offer)
getOfferForUpdate key = do
  offers <- rawSql "SELECT ?? FROM offer WHERE id = ? FOR UPDATE"
    [ toPersistValue key ]
  return $! case offers of
    (Entity _ offerVal : _) -> Just offerVal
    _ -> Nothing

-- | tells an offer's creator that they cancelled it and what came back.
--
-- Only when the refund landed, which is the only way this is reached:
-- 'cancel' logs a failed refund for reconciliation and answers an error
-- rather than going on. The guard is here so that stays true of this
-- function on its own -- telling an account that sats were returned when
-- they were not is worse than not telling it at all
notifyCancelled
  :: MonadIO m
  => AccountAPI.UUID AccountAPI.Person
  -> Key Offer
  -> Int -- ^ contracts of it, which were never taken
  -> Sats
  -> Either e Sats
  -> AppT m ()
notifyCancelled person key unfilled (Sats refunded) ecredited =
  NotificationClient.whenCredited ecredited
    $ NotificationClient.notifyAboutOffer person key OfferCancelled
        "Offer cancelled"
        ( Text.concat
          [ "Offer ", offerLabel key
          , " cancelled. "
          , Text.pack (show unfilled)
          , " unmatched contract(s) refunded (+"
          , groupedNumber refunded
          , " sats)."
          ]
        )
