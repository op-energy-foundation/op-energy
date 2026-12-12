{-- | Platform constants for the offer/contract financial model.
 -
 - These are hardcoded in both backend and frontend. If they change,
 - update both together.
 -}
module Data.OpEnergy.Offer.API.V1.Constants
  ( totalPotSats
  , platformFeeSats
  , winnerPayoutSats
  , settlementConfirmations
  , maxContracts
  , minStakeSats
  , maxStakeSats
  ) where

import           Data.Word                  (Word64)

-- | Total sats in the pot of a contract written from here on
-- (makerStake + takerStake). A contract, which was written when this
-- held another number, keeps the pot its own stakes make: settlement
-- adds them up rather than reading this.
totalPotSats :: Word64
totalPotSats = 1000

-- | Platform fee deducted from the pot on settlement.
platformFeeSats :: Word64
platformFeeSats = 10

-- | Sats credited to the winner at the default fee: 'totalPotSats' -
-- 'platformFeeSats'. What settlement actually pays is the contract's
-- own pot less the fee the deployment is configured with, which this
-- matches only while that fee is left at the default: see
-- 'OpEnergy.Offer.Server.V1.Config.configPlatformFeeSats'.
winnerPayoutSats :: Word64
winnerPayoutSats = 990

-- | Confirmations required before a contract can be settled.
settlementConfirmations :: Word64
settlementConfirmations = 6

-- | Maximum number of contracts per offer group.
maxContracts :: Word64
maxContracts = 20

-- | How far above the platform fee the smallest maker stake sits. The
-- stake a caller must actually meet is 'platformFeeSats' + this, which is
-- 11 sats at the defaults, so it follows the fee when a deployment sets
-- its own: a stake, which does not clear the fee, leaves the taker's side
-- the whole payout and nothing to win.
minStakeSats :: Word64
minStakeSats = 1

-- | Maximum maker stake per contract: 'totalPotSats' - 1, so the taker,
-- whose stake is the rest of the pot, is always left a sat to stake.
maxStakeSats :: Word64
maxStakeSats = 999
