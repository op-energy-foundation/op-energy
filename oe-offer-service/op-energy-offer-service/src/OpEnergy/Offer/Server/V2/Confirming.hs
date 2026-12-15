{-- | Telling both sides of a contract that its target block has been
 - mined, run per scheduler tick.
 -
 - This has a sweep of its own, where expiry and settlement each hang off
 - a change they were already making, because "confirming" is not a state
 - this service stores. A contract is 'Live' or 'Settled', and its
 - confirmations are worked out when somebody reads it, from the chain tip
 - against its target block ('contractInfoFromEntity'). So there is no
 - moment in the code where a contract becomes confirming, and nothing to
 - hang the telling off: it has to be looked for.
 -
 - Looking for it needs somewhere to record that it has been done, or
 - every tick would find the same contracts and tell both accounts again.
 - That is 'contractConfirmingNotifiedAt', which is set in the same
 - statement that selects on it being unset, so two ticks overlapping
 - cannot both claim the same contract.
 -}
{-# LANGUAGE TemplateHaskell #-}
module OpEnergy.Offer.Server.V2.Confirming
  ( notifyConfirmingContracts
  ) where

import           Control.Monad(forM, when)
import           Control.Monad.IO.Class(liftIO, MonadIO)
import           Control.Monad.Trans(lift)
import           Control.Monad.Trans.Except(ExceptT(..), throwE)
import qualified Data.Text as Text

import           Database.Persist.Postgresql
import           Prometheus(MonadMonitor)

import           Data.OpEnergy.API.V1.Block(BlockHeight)
import           Data.OpEnergy.API.V1.Natural(fromNatural)
import           Data.OpEnergy.Account.API.V2.NotificationKind
                   ( NotificationKind(..)
                   )
import           Data.OpEnergy.Account.API.V2.NotificationText
                 ( groupedNumber
                 )
import           Data.OpEnergy.Offer.API.V1.ContractStatus
                 ( ContractStatus(..)
                 )
import qualified Data.OpEnergy.Offer.API.V1.Constants as C

import           OpEnergy.Error
                 ( CallstackError, runExceptPrefixT
                 )
import           OpEnergy.Offer.Server.V1.Class
                 ( AppT, profile, withDBTransaction
                 )
import qualified OpEnergy.Offer.Server.V1.NotificationClient
                 as NotificationClient
import           OpEnergy.Offer.Server.V1.Offer
import           OpEnergy.Offer.Server.V1.Time(getCurrentTimeDB)

-- | tells both sides of every live contract, whose target block the chain
-- has now reached and which has not been told yet, that it is confirming.
--
-- Answers how many contracts were told about by this call.
--
-- A contract is claimed before it is told about, not after, so a tick,
-- which overlaps the one before it, finds nothing left to claim rather
-- than telling both accounts a second time. The cost of that order is
-- that a notification lost to a failed call is not retried -- which is
-- the trade every notification here makes, as the contract is confirming
-- whether or not anybody was told, and the trade list says so.
notifyConfirmingContracts
  :: (MonadIO m, MonadMonitor m)
  => BlockHeight
  -> AppT m (Either CallstackError Int)
notifyConfirmingContracts tipHeight =
    let name = "V2.Confirming.notifyConfirmingContracts"
    in profile name $ runExceptPrefixT name $ do
  now <- liftIO getCurrentTimeDB
  -- the sweep has nothing to work from when this fails, so it stops here
  -- instead of reading a failed query as "no contract is confirming"
  contracts <- ExceptT $ withDBTransaction "selectConfirming"
    ( selectList
      [ ContractStatus ==. Live
      , ContractTargetBlock <=. tipHeight
      , ContractConfirmingNotifiedAt ==. Nothing
      ]
      -- same order the settlement sweep reads in, so two sweeps of the
      -- same tick work through the contracts the same way
      [ Asc ContractId ]
    )
  results <- forM contracts $ \(Entity contractId contractVal) -> do
    -- claimed by the update, which spends the claim: the predicate names
    -- the unclaimed state, so of two ticks reaching the same contract
    -- only one changes a row and only that one tells anybody
    --
    -- A failed claim does not stop the sweep: one contract, which could
    -- not be claimed, is no reason to tell nobody about the rest, so the
    -- failure is carried to the end and the contracts after it are still
    -- claimed and told. What it must not do is vanish -- see
    -- 'countClaimed'
    eclaimed <- lift $ withDBTransaction "claimConfirming"
      ( updateWhereCount
        [ ContractId ==. contractId
        -- the status is named again here, not only in the select above:
        -- a contract, which settled in between, must not be announced as
        -- starting to confirm
        , ContractStatus ==. Live
        , ContractConfirmingNotifiedAt ==. Nothing
        ]
        [ ContractConfirmingNotifiedAt =. Just now ]
      )
    case eclaimed of
      Left err -> return (Left err)
      Right claimed -> do
        when (claimed == 1)
          $ lift $ notifyConfirming tipHeight contractId contractVal
        return (Right (claimed == 1))
  either throwE return $! countClaimed results

-- | how many contracts a sweep claimed, or the first failure it met.
--
-- A claim, which returned 0, is not a failure: the contract settled, or
-- another tick claimed it, in between the select and the update. A claim,
-- which could not be made at all, is, and counting it as "not claimed"
-- would leave the caller unable to tell a sweep, which claimed nothing,
-- from a tick with nothing to claim
countClaimed :: [Either CallstackError Bool] -> Either CallstackError Int
countClaimed results = fmap (length . filter id) $! sequence results

-- | tells both accounts of one contract that its target block was mined.
--
-- The two are told different things, as the prototype tells them
-- different things: the account, which posted the offer, reads about an
-- offer confirming, and the account, which took it, about a trade. Which
-- of them is which is the only difference -- neither has won yet
notifyConfirming
  :: MonadIO m
  => BlockHeight
  -> ContractId
  -> Contract
  -> AppT m ()
notifyConfirming tipHeight contractId contractVal
  -- a contract, which is somehow still live past its sixth confirmation,
  -- is not starting to confirm: saying "Awaiting 6 confirmations (6/6)"
  -- reads as broken. The prototype says nothing in that case either
  | confirmations >= required = return ()
  | otherwise = do
      tell (contractMakerUUID contractVal) OfferConfirming "Offer confirming"
      tell (contractTakerUUID contractVal) TradeConfirming "Trade confirming"
  where
    tell person kindV titleV =
      NotificationClient.notifyAboutContract person
        (contractOfferId contractVal) contractId kindV titleV body
    required = C.settlementConfirmations
    -- the same count the contract itself reports, from 'liveConfirmations':
    -- a user told one number here and shown another on the trade would be
    -- reading about two different things
    confirmations =
      liveConfirmations tipHeight (contractTargetBlock contractVal)
    body = Text.concat
      [ contractLabel contractId
      , " — block "
      , groupedNumber
          (fromNatural (contractTargetBlock contractVal))
      , " reached. Awaiting ", Text.pack (show required)
      , " confirmations (", Text.pack (show confirmations)
      , "/", Text.pack (show required), ")."
      ]
