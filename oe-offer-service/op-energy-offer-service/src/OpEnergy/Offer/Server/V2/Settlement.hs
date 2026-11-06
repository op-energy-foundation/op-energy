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
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import           Data.Maybe (catMaybes)
import           Data.Time.Clock (UTCTime)
import           Data.Word (Word64)

import           Database.Persist.Postgresql
import           Prometheus (MonadMonitor)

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
import           OpEnergy.Offer.Server.V1.PlatformStats
                 ( addCollectedFeeTx
                 , removeCollectedFeeTx
                 )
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
                   ( runExceptPrefixT, describeError
                   , CallstackError, potDoesNotCoverFee
                   , isAccountServiceRefused
                   , isAccountUnknown
                   )

-- | Settles every live contract, whose target block has got
-- 'C.settlementConfirmations' confirmations at the given chain tip, ie
-- @targetBlock + settlementConfirmations <= tip@.
-- Returns the amount of contracts settled during this call, or the error,
-- which kept the sweep from looking for them at all, so its caller can tell
-- a tick, which found nothing to settle, from a tick, which could not look.
-- A single contract, which could not be settled, is logged and left live
-- for a later tick instead.
settleContracts
  :: (MonadIO m, MonadMonitor m)
  => BlockHeight
  -> AppT m (Either CallstackError Int)
settleContracts tipHeight =
    let name = "V2.Settlement.settleContracts"
    in profile name $ runExceptPrefixT name $ do
  -- the sweep has nothing to work from when this fails, so it stops here
  -- instead of reading a failed query as "no contract is settleable"
  contracts <- ExceptT $ selectSettleableContracts tipHeight
  mediantimes <- lift $ getTargetBlockMediantimes contracts
  settled <- lift $ forM contracts $ settleContractLogging mediantimes
  return $! length (filter id settled)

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
    else ExceptT $ withDBTransaction "selectList" $ selectList
      [ ContractStatus ==. Live
      , ContractTargetBlock <=. verifyNatural maxTargetBlock
      ]
      [ Asc ContractId ]

-- | mediantime of each distinct target block of the given contracts, as
-- reported by blockspan service's HTTP API. Every contract of one offer
-- carries the same target block and a sweep settles them together, so one
-- request per distinct block saves up to 'C.maxContracts' - 1 requests per
-- offer. A block, whose request failed, is logged and left out of the
-- result: the contracts, which target it, are settled on a later tick.
getTargetBlockMediantimes
  :: (MonadIO m, MonadMonitor m)
  => [Entity Contract]
  -> AppT m (Map BlockHeight Word64)
getTargetBlockMediantimes contracts =
    let name = "V2.Settlement.getTargetBlockMediantimes"
    in profile name $ do
  mentries <- forM targetBlocks $ \height -> either
    (\err -> do
      runLogging $ $(logError)
        ( "target block " <> tshow height <> ": " <> describeError err )
      return Nothing
    )
    (return . Just . (,) height)
    =<< BlockspanClient.getBlockMediantime height
  return $! Map.fromList (catMaybes mentries)
  where
    targetBlocks = Set.toList $! Set.fromList
      $! map (contractTargetBlock . entityVal) contracts

-- | settles the given contract with 'settleContract', logging whatever kept
-- it from being settled: the mediantime of its target block is missing from
-- the given mediantimes, or its settlement itself failed. The contract
-- stays live in both cases, so a later tick settles it -- except for a
-- payout, whose rollback failed itself: that one is left settled with an
-- unpaid winner, which 'settleContract' logs for reconciliation.
settleContractLogging
  :: (MonadIO m, MonadMonitor m)
  => Map BlockHeight Word64
  -> Entity Contract
  -> AppT m Bool
settleContractLogging mediantimes contract@(Entity contractId contractVal) =
  -- a failed mediantime request is logged by getTargetBlockMediantimes
  maybe (return False) settleWithMediantime
    $! Map.lookup (contractTargetBlock contractVal) mediantimes
  where
    settleWithMediantime actualMtpEpoch = either
      (\err -> do
        -- the contract stays live and will be retried on the next tick
        runLogging $ $(logError)
          ( "contract " <> tshow (fromSqlKey contractId) <> ": "
          <> describeError err )
        return False
      )
      return
      =<< settleContract actualMtpEpoch contract

-- | takes the settlement of the given contract back: brings the contract to
-- 'Live' and takes the given fee back out of the platform's total, both in
-- one transaction and only while the contract is still settled, so a later
-- tick settles it again. Returns 'False' if it was not settled anymore.
rollbackSettlement
  :: (MonadIO m, MonadMonitor m)
  => ContractId
  -> Word64
     -- ^ the platform fee of the settlement, in sats
  -> UTCTime
  -> AppT m (Either CallstackError Bool)
rollbackSettlement contractId feeSats now =
    let name = "V2.Settlement.rollbackSettlement"
    in profile name $ withDBTransaction "rollbackSettlement" $ do
  updated <- updateWhereCount
    [ ContractId ==. contractId, ContractStatus ==. Settled ]
    [ ContractStatus =. Live
    , ContractWinnerSide =. Nothing
    , ContractActualMtpEpoch =. Nothing
    , ContractSettledAt =. Nothing
    ]
  when (updated == 1) $ removeCollectedFeeTx feeSats now
  return $! updated == 1

-- | settles the given contract:
--
-- - determines the winning side from the given mediantime of the contract's
--   target block: BEFORE wins if it is earlier than the contract's cutoff,
--   AFTER wins otherwise;
-- - in one transaction, marks the contract as settled and adds the platform
--   fee to the platform's total. The transaction changes nothing if the
--   contract is no longer live, so a contract is never paid twice;
-- - credits the winner with both stakes minus the platform fee;
-- - publishes the settled contract as 'LiveMessageContractSettled';
-- - tells both sides how it went, through the account service.
--
-- When the account service answers that it has not credited the winner, the
-- settlement is taken back with 'rollbackSettlement' and a later tick
-- settles the contract again. A credit, whose outcome the account service
-- did not report -- a lost connection above all -- is not repeated: the
-- contract stays settled and its payout is logged for reconciliation, as
-- crediting again could pay the winner a second time. Making that payout
-- durable, rather than a log line, needs the two sides of this change to be
-- a record of their own, which a later tick can finish.
--
-- Returns 'False' if the contract was no longer live, or if its settlement
-- was taken back.
settleContract
  :: (MonadIO m, MonadMonitor m)
  => Word64
     -- ^ mediantime of the contract's target block
  -> Entity Contract
  -> AppT m (Either CallstackError Bool)
settleContract actualMtpEpoch (Entity contractId contract@Contract{..}) =
    let name = "V2.Settlement.settleContract"
    in profile name $ runExceptPrefixT name $ do
  State{ config = Config{ configPlatformFeeSats = platformFeeSats } } <- lift ask
  let potSats = contractMakerStakeSats + contractTakerStakeSats
  when (potSats <= platformFeeSats) $
    throwE $ potDoesNotCoverFee potSats platformFeeSats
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
    settled <- ExceptT $ withDBTransaction "markSettled" $ do
      updated <- updateWhereCount
        [ ContractId ==. contractId, ContractStatus ==. Live ]
        [ ContractStatus =. Settled
        , ContractWinnerSide =. Just winnerSide
        , ContractActualMtpEpoch =. Just actualMtpEpoch
        , ContractSettledAt =. Just now
        ]
      when (updated == 1) $ addCollectedFeeTx platformFeeSats now
      return $! updated == 1
    if not settled
      then return (False, False)
      else do
        -- the winner's own stake goes back to the pocket it was staked
        -- from, and the profit on top of it into the pocket, which that
        -- one wins into. The loser is named so the account service can
        -- count how many different accounts a winner has won against
        ecredited <- lift
          $ AccountClient.creditWinnings winnerUUID (Sats payoutSats)
              stakeOfPayout winnerFundsKind loserUUID
              (Just (contractReference contractId))
        case ecredited of
          -- the account service has credited nothing and can credit it
          -- later, so the settlement is taken back and a later tick
          -- settles the contract again. A payout, which it can not credit
          -- later either -- an account it does not have -- is not taken
          -- back: the contract would return to Live for the next tick to
          -- try the same payout, and every tick after that, for good
          Left err | isAccountServiceRefused err -> do
            -- the rollback is answered before it is reported, so a rollback,
            -- which fails itself, is logged as what it leaves behind: a
            -- settled contract with an unpaid winner, which no later tick
            -- looks at again
            erolledBack <- lift
              $ rollbackSettlement contractId platformFeeSats now
            lift $ runLogging $ $(logError)
              ( "contract " <> tshow (fromSqlKey contractId)
              <> ": the account service refused the payout of "
              <> tshow payoutSats <> " sats to " <> tshow winnerUUID
              <> ", so its settlement was "
              <> ( case erolledBack of
                     Right True ->
                       "taken back and a later tick settles it again"
                     Right False ->
                       "left in place, as it was not settled anymore"
                     Left rollbackErr ->
                       "left settled, as taking it back failed: the winner is "
                       <> "unpaid and a settled contract is not swept again, "
                       <> "so this needs manual reconciliation: "
                       <> describeError rollbackErr
                 )
              <> ": " <> describeError err
              )
            either throwE (const (return (False, False))) erolledBack
          _ -> do
            lift $ runLogging $ case ecredited of
              Right _ -> $(logInfo)
                ( "contract " <> tshow (fromSqlKey contractId) <> " settled: "
                <> tshow winnerSide <> " won, " <> tshow payoutSats
                <> " sats credited to " <> tshow winnerUUID
                )
              Left err
                | isAccountUnknown err -> $(logError)
                  ( "contract " <> tshow (fromSqlKey contractId)
                  <> " settled (" <> tshow winnerSide <> " won) but the "
                  <> "account service does not have " <> tshow winnerUUID
                  <> ", so its payout of " <> tshow payoutSats
                  <> " sats was not made and can not be made by a later "
                  <> "tick either: the contract is left settled with its "
                  <> "winner unpaid, which needs manual reconciliation: "
                  <> describeError err
                  )
                | otherwise -> $(logError)
                  ( "contract " <> tshow (fromSqlKey contractId)
                  <> " settled (" <> tshow winnerSide
                  <> " won) but it is not known whether its payout of "
                  <> tshow payoutSats <> " sats reached " <> tshow winnerUUID
                  <> " -- crediting again could pay it twice, so this needs "
                  <> "manual reconciliation: " <> describeError err
                  )
            -- sent to every connection, so without yourRole. No chain tip is
            -- needed: a settled contract's confirmations don't depend on it
            lift $ publishLiveEvent $! broadcastWithBalances
              (LiveMessageContractSettled
                (contractInfoFromEntity Nothing Nothing
                  (Entity contractId settledContract))
              )
              -- only the winner's balance has changed
              (changedBalance winnerUUID ecredited)
            return $! (True, either (const False) (const True) ecredited)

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

