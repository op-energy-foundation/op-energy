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

import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans.Except (ExceptT(..))
import           Data.Maybe(fromMaybe)
import           Data.Text(Text)
import           Data.Time.Clock(getCurrentTime)
import           Data.Time.Clock.POSIX(utcTimeToPOSIXSeconds)

import           Database.Persist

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

import           OpEnergy.Account.Server.V1.Class
                 ( AppM, runLogging, profile
                 , withDBTransactionExceptT
                 )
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
                 , Verified
                 , InternalSecret(..)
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

-- | business logic for V2 balance deduction. Deducts through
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
  verified <- checkInternalServiceSecret (InternalSecret secret)
  deductBalanceVerified verified request

-- | the body of 'deductBalance'. It takes the checked secret, so its own
-- signature says the check has happened.
deductBalanceVerified
  :: Verified InternalSecret
  -> BalanceAdjustRequest
  -> ExceptT CallstackError AppM BalanceAdjustResult
deductBalanceVerified _verified request = do
  let modelUUID = modelApiUUIDPerson (personUUID request)
  nowUTC <- liftIO getCurrentTime
  -- the account is looked up in the same transaction as the change, so it
  -- cannot be gone between finding it and deducting from it
  balance <- withDBTransactionExceptT "deductBalanceTx" $ do
    (Entity key _) <- exceptTMaybeT accountNotFound
      $ selectFirst [ PersonUuid ==. modelUUID ] []
    ExceptT $ adjustBalanceTx
        key
        Debit
        (amountSats request)
        (fromMaybe Stake (reason request))
        (fmap unLedgerReference (reference request))
        (utcTimeToPOSIXSeconds nowUTC)
  return $! BalanceAdjustResult balance
