{-- | V2 internal balance credit handler: unconditionally credits amountSats
 - to the given account's balance. Internal-only -- see the
 - X-Internal-Service-Secret header.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.CreditBalance
  ( creditBalanceHandler
  , creditBalance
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


-- | V2 internal/balance/credit endpoint
creditBalanceHandler
  :: Text
  -> BalanceAdjustRequest
  -> AppM BalanceAdjustResult
creditBalanceHandler secret request =
    let name = "V2.creditBalanceHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ creditBalance secret request

-- | business logic for V2 balance credit. Credits through
-- 'adjustBalanceTx', which records why the balance changed and returns the
-- balance after the credit, read in the same transaction as the update. A
-- request without a reason records a refund, which is what a caller
-- predating the ledger credits for.
creditBalance
  :: Text
  -> BalanceAdjustRequest
  -> AppM (Either CallstackError BalanceAdjustResult)
creditBalance secret request =
    let name = "V2.creditBalance"
    in profile name $ runExceptPrefixT name $ do
  verified <- checkInternalServiceSecret (InternalSecret secret)
  creditBalanceVerified verified request

-- | the body of 'creditBalance'. It takes the checked secret, so its own
-- signature says the check has happened.
creditBalanceVerified
  :: Verified InternalSecret
  -> BalanceAdjustRequest
  -> ExceptT CallstackError AppM BalanceAdjustResult
creditBalanceVerified _verified request = do
  let modelUUID = modelApiUUIDPerson (personUUID request)
  nowUTC <- liftIO getCurrentTime
  -- the account is looked up in the same transaction as the change, so it
  -- cannot be gone between finding it and crediting it
  balance <- withDBTransactionExceptT "creditBalanceTx" $ do
    (Entity key _) <- exceptTMaybeT accountNotFound
      $ selectFirst [ PersonUuid ==. modelUUID ] []
    ExceptT $ adjustBalanceTx
        key
        Credit
        (amountSats request)
        (fromMaybe Refund (reason request))
        (fmap unLedgerReference (reference request))
        (utcTimeToPOSIXSeconds nowUTC)
  return $! BalanceAdjustResult balance
