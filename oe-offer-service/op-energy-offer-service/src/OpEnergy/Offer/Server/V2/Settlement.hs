{-- | Contract settlement sweep, run per scheduler tick.
 -}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
module OpEnergy.Offer.Server.V2.Settlement
  ( settleContracts
  ) where

import           Control.Monad (forM, when)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import           Control.Monad.IO.Class (MonadIO)
import           Control.Monad.Logger (logError, logInfo)

import           Database.Persist.Postgresql
import           Prometheus (MonadMonitor)

import           Data.Word (Word64)
import qualified Data.Text as Text

import           Data.OpEnergy.API.V1.Block (BlockHeight)
import           Data.OpEnergy.API.V1.Natural
                 ( verifyNatural, fromNatural
                 )
import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 )
import           Data.OpEnergy.Account.API.V2.NotificationText
                 ( groupedNumber
                 )
import           Data.OpEnergy.Offer.API.V1.ContractStatus (ContractStatus(..))
import           Data.OpEnergy.Offer.API.V1.OfferSide (OfferSide(..))
import qualified Data.OpEnergy.Offer.API.V1.Constants as C
import           Data.OpEnergy.Offer.API.V1.LiveMessage (LiveMessage(..))
import           Data.Text.Show (tshow)

import           OpEnergy.Offer.Server.V1.Time (getCurrentTimeDB)
import           OpEnergy.Offer.Server.V1.Class
                 ( AppT
                 , State(..)
                 , profile
                 , runLogging
                 , withDBTransaction
                 )
import           OpEnergy.Offer.Server.V1.Config (Config(..))
import           OpEnergy.Offer.Server.V1.Offer
import           OpEnergy.Offer.Server.V1.PlatformStats (addCollectedFeeTx)
import qualified OpEnergy.Offer.Server.V1.NotificationClient
                 as NotificationClient
import           OpEnergy.Offer.Server.V1.LiveEvent
                 ( broadcastWithBalances
                 , changedBalance
                 )
import           OpEnergy.Offer.Server.V1.WebSocketService
                 ( publishLiveEvent
                 , withLiveEventOrderE
                 )
import qualified OpEnergy.Offer.Server.V1.BlockspanClient as BlockspanClient
import qualified OpEnergy.Offer.Server.V1.AccountClient as AccountClient
import           OpEnergy.Error
                   ( runExceptPrefixT, exceptTMaybeT, describeError
                   , CallstackError, dbQueryError, potDoesNotCoverFee
                   )

-- | Settles every live contract, whose target block has got
-- 'C.settlementConfirmations' confirmations at the given chain tip, ie
-- @targetBlock + settlementConfirmations <= tip@.
-- Returns the amount of contracts settled during this call.
settleContracts :: (MonadIO m, MonadMonitor m) => BlockHeight -> AppT m Int
settleContracts tipHeight =
  let name = "V2.Settlement.settleContracts"
  in profile name $ do
  contracts <- either
    (\err -> runLogging ($(logError) (describeError err)) >> return [])
    return
    =<< selectSettleableContracts tipHeight
  results <- forM contracts $ \contract@(Entity contractId _) -> either
    (\err -> do
      -- the contract stays live and will be retried on the next tick
      runLogging $ $(logError)
        ( "contract " <> tshow (fromSqlKey contractId) <> ": " <> describeError err )
      return False
    )
    return
    =<< settleContract contract
  return $! length (filter id results)

-- | returns live contracts, whose target block has got
-- 'C.settlementConfirmations' confirmations at the given chain tip
selectSettleableContracts
  :: (MonadIO m, MonadMonitor m)
  => BlockHeight
  -> AppT m (Either CallstackError [Entity Contract])
selectSettleableContracts tipHeight =
  let name = "V2.Settlement.selectSettleableContracts"
  in profile name $ runExceptPrefixT name $ do
  let maxTargetBlock =
        fromNatural tipHeight - fromIntegral C.settlementConfirmations
  if maxTargetBlock < 0
    then return [] -- chain is shorter than the confirmation depth
    else exceptTMaybeT dbQueryError $ withDBTransaction "selectList" $ selectList
      [ ContractStatus ==. Live
      , ContractTargetBlock <=. verifyNatural maxTargetBlock
      ]
      [ Asc ContractId ]

-- | settles the given contract:
--
-- - determines the winning side from the mediantime of the contract's
--   target block: BEFORE wins if it is earlier than the contract's cutoff,
--   AFTER wins otherwise;
-- - in one transaction, marks the contract as settled and adds the platform
--   fee to the platform's total. The transaction changes nothing if the
--   contract is no longer live, so a contract is never paid twice;
-- - credits the winner with both stakes minus the platform fee;
-- - publishes the settled contract as 'LiveMessageContractSettled'.
-- Returns 'False' if the contract was no longer live.
settleContract
  :: (MonadIO m, MonadMonitor m)
  => Entity Contract
  -> AppT m (Either CallstackError Bool)
settleContract (Entity contractId contract@Contract{..}) =
  let name = "V2.Settlement.settleContract"
  in profile name $ runExceptPrefixT name $ do
  State{ config = Config{ configPlatformFeeSats = platformFeeSats } } <- lift ask
  let potSats = contractMakerStakeSats + contractTakerStakeSats
  when (potSats <= platformFeeSats) $
    throwE $ potDoesNotCoverFee potSats platformFeeSats
  actualMtpEpoch <- ExceptT $ BlockspanClient.getBlockMediantime contractTargetBlock
  let winnerSide = if actualMtpEpoch < contractMtpCutoffEpoch
        then Before
        else After
      (winnerUUID, loserUUID, winnerStakeSats, winnerFundsKind) =
        if winnerSide == contractMakerSide
          then ( contractMakerUUID, contractTakerUUID, contractMakerStakeSats
               , contractMakerFundsKind )
          else ( contractTakerUUID, contractMakerUUID, contractTakerStakeSats
               , contractTakerFundsKind )
      payoutSats = potSats - platformFeeSats
      -- the winner gets their own stake back in the pocket they staked it
      -- from, and the profit on top of it in the pocket that one wins
      -- into: the gift wins into what the gift won, which has limits to
      -- clear before it can be sent, and an account's own money wins into
      -- its own money, which has none. So nothing turns a gift into
      -- somebody's own money except clearing those limits
      stakeOfPayout = Sats (min winnerStakeSats payoutSats)
  -- the contract and the winner's balance change from here on: in
  -- withLiveEventOrder, so the change's events are published in order
  (settled, creditLanded) <- withLiveEventOrderE $ do
    now <- getCurrentTimeDB
    -- the contract as the transaction below leaves it: keep both in sync
    let settledContract = contract
          { contractStatus = Settled
          , contractWinnerSide = Just winnerSide
          , contractActualMtpEpoch = Just actualMtpEpoch
          , contractSettledAt = Just now
          }
    settled <- exceptTMaybeT dbQueryError $ withDBTransaction "markSettled" $ do
      updated <- updateWhereCount
        [ ContractId ==. contractId, ContractStatus ==. Live ]
        [ ContractStatus =. Settled
        , ContractWinnerSide =. Just winnerSide
        , ContractActualMtpEpoch =. Just actualMtpEpoch
        , ContractSettledAt =. Just now
        ]
      when (updated == 1) $ addCollectedFeeTx platformFeeSats now
      return $! updated == 1
    creditLandedV <- if settled
      then do
        ecredited <- lift
          $ AccountClient.creditWinnings winnerUUID (Sats payoutSats)
            stakeOfPayout winnerFundsKind loserUUID
            (Just (contractReference contractId))
        lift $ runLogging $ case ecredited of
          Right _ -> $(logInfo)
            ( "contract " <> tshow (fromSqlKey contractId) <> " settled: "
            <> tshow winnerSide <> " won, " <> tshow payoutSats
            <> " sats credited to " <> tshow winnerUUID
            )
          Left err -> $(logError)
            ( "contract " <> tshow (fromSqlKey contractId) <> " settled ("
            <> tshow winnerSide <> " won) but its payout of " <> tshow payoutSats
            <> " sats was NOT credited to " <> tshow winnerUUID
            <> " -- creditBalance failed, needs manual reconciliation: "
            <> describeError err
            )
        -- sent to every connection, so without yourRole. No chain tip is
        -- needed: a settled contract's confirmations don't depend on it
        -- only the winner's balance has changed
        lift $ publishLiveEvent $! broadcastWithBalances
          (LiveMessageContractSettled
            (contractInfoFromEntity Nothing Nothing
              (Entity contractId settledContract))
          )
          (changedBalance winnerUUID ecredited)
        return $! either (const False) (const True) ecredited
      else return False
    return (settled, creditLandedV)

  -- both sides are told after the contract is settled and its event is
  -- published, and outside the order lock: a notification is a call to
  -- the account service, and holding the lock across two of them would
  -- stop every other change of this service for as long as they take
  when settled $ lift $ notifySettled contractId contract winnerSide
    payoutSats creditLanded
  return settled

-- | tells both sides of a settled contract how it went.
--
-- The prototype's wording, which splits the two by their side rather than
-- by their outcome: the account, which posted the offer, reads about an
-- offer settling and the account, which took it, about a trade, and the
-- title carries the WIN or the LOSS. So one contract writes an
-- 'OfferSettled' and a 'TradeSettled', either of which may be either.
--
-- The winner is told only when the payout actually landed. A payout,
-- which failed, has already been logged for reconciliation by
-- 'settleContract', and "+99,000 sats credited" against a balance, which
-- did not move, reads as the service losing the money rather than owing
-- it.
--
-- The loser is told either way: they lost whether or not the winner was
-- paid, and the contract has left their live trades regardless
notifySettled
  :: forall m. MonadIO m
  => ContractId
  -> Contract
  -> OfferSide -- ^ the side, which won
  -> Word64 -- ^ payout
  -> Bool -- ^ whether the payout landed
  -> AppT m ()
notifySettled contractId contractVal winnerSide payoutSats creditLanded = do
  tell (contractMakerUUID contractVal) OfferSettled "Offer settled"
    (winnerSide == contractMakerSide contractVal) "maker"
  tell (contractTakerUUID contractVal) TradeSettled "Trade settled"
    (winnerSide /= contractMakerSide contractVal) "taker"
  where
    contractName = contractLabel contractId
    -- read off the contract rather than taken as an argument: it is the
    -- same block, and two ways of saying it is one way too many
    blockText =
      groupedNumber (fromNatural (contractTargetBlock contractVal))

    tell
      :: MonadIO m
      => AccountAPI.UUID AccountAPI.Person
      -> NotificationKind
      -> Text.Text -- ^ the label the title is built from
      -> Bool -- ^ whether this side won
      -> Text.Text -- ^ how this side is named in the body
      -> AppT m ()
    tell personUUID kindV label won role
      | won && not creditLanded = return ()
      | otherwise = NotificationClient.notifyAboutContract
          personUUID
          (contractOfferId contractVal)
          contractId
          kindV
          (label <> (if won then " — WIN" else " — LOSS"))
          ( if won
              then Text.concat
                [ contractName, " (", role, ") won. +"
                , groupedNumber payoutSats
                , " sats credited. Block ", blockText, "."
                ]
              else Text.concat
                [ contractName, " (", role, ") lost. Block "
                , blockText, "."
                ]
          )

