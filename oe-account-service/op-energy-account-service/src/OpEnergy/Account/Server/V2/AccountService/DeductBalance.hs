{-- | V2 internal balance deduction handler: atomically deducts amountSats
 - from the given account's balance, failing (400) if it would go negative.
 - Internal-only -- see the X-Internal-Service-Secret header.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.DeductBalance
  ( deductBalanceHandler
  , deductBalance
  ) where

import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import           Data.Maybe(fromMaybe)
import           Data.Text(Text)
import           Data.Time.Clock(getCurrentTime)
import           Data.Time.Clock.POSIX(utcTimeToPOSIXSeconds)

import           Database.Persist.Postgresql

import           Data.OpEnergy.Account.API.V2.LedgerReason
                 ( LedgerReason(..)
                 )
import           Data.OpEnergy.Account.API.V2.LedgerReference
                 ( LedgerReference(..)
                 )
import           Data.OpEnergy.Account.API.V2.BalanceAdjustRequest
                 ( BalanceAdjustRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.BalanceAdjustResult
                 ( BalanceAdjustResult(..)
                 )

import           Data.OpEnergy.Account.API.V2.FundsKind
                 ( FundsKind(..)
                 )
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile)
import           OpEnergy.Account.Server.V1.LedgerEntry
                 ( LedgerDirection(..), adjustBalanceTx
                 )
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)

import           OpEnergy.Account.Server.V2.AccountService.CheckInternalSecret
                 ( checkInternalServiceSecret
                 )


-- | V2 internal/balance/deduct endpoint
deductBalanceHandler
  :: Text
  -> BalanceAdjustRequest
  -> AppM BalanceAdjustResult
deductBalanceHandler secret request =
    let name = "V2.deductBalanceHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ deductBalance secret request

-- | business logic for V2 balance deduction. Free sats are spent first,
-- and a stake is paid for out of one pocket -- free when the account's free
-- sats cover the whole of it, real otherwise -- so the answer can say which
-- pocket it took, and a refund or a payout of that stake can be returned to
-- the same one.
--
-- Deducts through
-- 'adjustBalanceTx', which rejects underflow, records why the balance
-- changed and returns the balance after the deduction, read in the same
-- transaction as the update. A request without a reason records a stake,
-- which is what a caller predating the ledger deducts for.
deductBalance
  :: Text
  -> BalanceAdjustRequest
  -> AppM (Either CallstackError BalanceAdjustResult)
deductBalance secret request =
    let name = "V2.deductBalance"
    in profile name $ runExceptPrefixT name $ do
  checkInternalServiceSecret secret
  State{ accountDBPool = pool } <- lift ask
  let modelUUID = modelApiUUIDPerson (personUUID request)
      amount = amountSats request
  nowUTC <- liftIO getCurrentTime
  -- the account is looked up in the same transaction as the change, so it
  -- cannot be gone between finding it and deducting from it
  (balance, taken) <- ExceptT $ liftIO $ flip runSqlPersistMPool pool
      $ runExceptT $ do
    (Entity key person) <- exceptTMaybeT accountNotFound
      $ selectFirst [ PersonUuid ==. modelUUID ] []
    -- a stake spends the gift first, then what the gift won, and the
    -- account's own money last, so what somebody paid in is the last thing
    -- at risk. One stake comes out of one pocket: a pocket, which does not
    -- cover the whole of it, is skipped rather than mixed with the next
    let funds
          | personFreeSats person >= amount = FreeSats
          | personGiftWonSats person >= amount = GiftWonSats
          | otherwise = RealSats
    balanceAfter <- ExceptT $ adjustBalanceTx
        key
        Debit
        amount
        funds
        (fromMaybe Stake (reason request))
        (fmap unLedgerReference (reference request))
        Nothing -- a stake has no other side yet: the contract is made of two
        (utcTimeToPOSIXSeconds nowUTC)
    return (balanceAfter, funds)
  return $! BalanceAdjustResult balance taken
