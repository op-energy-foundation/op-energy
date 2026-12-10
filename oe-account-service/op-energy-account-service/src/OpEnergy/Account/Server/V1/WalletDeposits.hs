{-- | Crediting of an incoming payment, exactly once.
 -
 - Marking an invoice settled and crediting the balance for it are separate
 - transactions, and more than one path can arrive at the same settled
 - payment: the settle handler, a retry of it, and -- once the wallet is
 - asked what it has settled -- the scheduler. 'creditDepositOnceTx' is what
 - makes the credit happen once between them: it claims the payment by
 - writing its creditedAt, and only the claim, which wins, moves the
 - balance.
 -
 - Claiming through the same condition is also what recovers a credit, which
 - was lost: a payment, which is settled but whose creditedAt is unset, is
 - still waiting to be credited, so the next caller credits it.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V1.WalletDeposits
  ( creditDepositOnceTx
  , creditWaitingDeposits
  ) where

import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Logger (logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (runExceptT, throwE)
import           Control.Monad.Trans.Reader (ReaderT, ask)
import           Data.Int (Int64)
import           Data.Text.Show (tshow)
import           Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import           Prometheus (MonadMonitor)

import           Database.Persist
import           Database.Persist.Sql
                 ( SqlBackend, fromSqlKey, transactionUndo, updateWhereCount
                 )

import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.LedgerReason (LedgerReason(..))
import           Data.OpEnergy.Account.API.V1.UUID (generateRandomUUID)
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 )
import           Data.OpEnergy.Account.API.V2.NotificationText
                 ( groupedNumber
                 )
import           Data.OpEnergy.Account.API.V2.PaymentHash (PaymentHash(..))

import           Data.OpEnergy.Account.API.V2.FundsKind
                 ( FundsKind(..)
                 )
import           OpEnergy.Account.Server.V1.Class
                 ( AppT, State(..), profile, runLogging, withDBTransaction
                 )
import           OpEnergy.Account.Server.V1.Config (Config(..))
import           OpEnergy.Account.Server.V1.Notification
                 ( Notification(..)
                 )
import           OpEnergy.Account.Server.V1.Person (PersonId)
import           OpEnergy.Account.Server.V1.LedgerEntry
                 ( LedgerDirection(..), adjustBalanceTx
                 , ledgerReference
                 )
import           OpEnergy.Account.Server.V1.WalletPayment
import           OpEnergy.Error
                 ( CallstackError, describeError
                 )

-- | credits the account of an incoming payment, unless it has been credited
-- already. Returns the balance it produced, or Nothing when somebody else
-- had credited it first.
--
-- The claim and the balance move happen in one transaction, and the claim
-- only succeeds while creditedAt is unset, so two callers arriving at the
-- same payment together credit it once between them. Only an incoming
-- payment is ever credited: an outgoing one is money, which has left.
--
-- Example:
--
-- > creditDepositOnceTx personKey paymentHash now
creditDepositOnceTx
  :: MonadIO m
  => PersonId
     -- ^ the account the payment was made to. A hash alone does not name
     -- one row: the hash is unique per account and direction, so two
     -- accounts may each hold a row of the same hash, and crediting by
     -- hash alone could claim the other account's
  -> PaymentHash
  -> POSIXTime
  -> ReaderT SqlBackend m (Either CallstackError (Maybe Sats))
creditDepositOnceTx personKey paymentHash now = runExceptT $ do
  -- the row is read before it is claimed and the claim names its id, so
  -- what is credited is the row, which was claimed. Deriving it again
  -- from the hash afterwards would not: a payment, which is credited,
  -- records the second it happened in, so a second read can not tell two
  -- of them apart
  mwaiting <- lift $ selectFirst
    [ WalletPaymentPaymentHash ==. Just paymentHash
    -- with the account, so this names the one row, which
    -- UniqueWalletPaymentHashPersonDirection makes unique
    , WalletPaymentPersonId ==. personKey
    , WalletPaymentDirection ==. Incoming
    -- only a payment, which has been paid: the status is what says the
    -- sats arrived, and crediting one, which has not, invents them
    , WalletPaymentStatus ==. Settled
    , WalletPaymentCreditedAt ==. Nothing
    ]
    []
  case mwaiting of
    Nothing -> return Nothing
    Just (Entity key payment) -> do
      claimed <- lift $ updateWhereCount
        [ WalletPaymentId ==. key
        , WalletPaymentCreditedAt ==. Nothing
        ]
        [ WalletPaymentCreditedAt =. Just now
        , WalletPaymentUpdatedAt =. now
        ]
      if claimed /= (1 :: Int64)
        -- another caller claimed it between the read and the write, and
        -- it is that caller, which credits it
        then return Nothing
        else do
          ebalance <- lift $ adjustBalanceTx
            (walletPaymentPersonId payment)
            Credit
            (walletPaymentAmountSats payment)
            RealSats
            Deposit
            (Just (ledgerReference "payment" (unPaymentHash paymentHash)))
            Nothing
            now
          case ebalance of
            -- the claim goes back with it, so the payment stays waiting
            -- and is credited by a later tick. Left marked as credited
            -- with the balance never moved, nothing would look at it
            -- again and the sats would be lost to the account
            Left err -> do
              lift transactionUndo
              throwE err
            Right balance -> do
              -- told in the same transaction as the credit, so the
              -- account either has the sats and the telling or has
              -- neither. The offer service's notifications cannot be
              -- written this way -- they are a call to this service --
              -- but a deposit is credited here, in this database
              lift $ notifyFundedTx
                (walletPaymentPersonId payment)
                (walletPaymentAmountSats payment)
                now
              return $! Just balance

-- | credits the incoming payments, which are settled and not yet credited.
-- Run from the scheduler.
--
-- Marking an invoice settled and crediting the balance for it are separate
-- transactions, so a credit can be lost between them -- a pool failure, the
-- process going down. Until now only a retry of the settle recovered one,
-- which needs somebody to retry; this credits them without being asked.
--
-- It asks this service's own database which payments are waiting, rather
-- than asking the wallet what it has settled since a remembered time. That
-- is deliberate: "settled, creditedAt unset" is exactly the condition a
-- credit is owed for, so there is no window to miss and nothing to
-- remember, and a restart resumes with the same answer. Asking a wallet
-- what it settled since a time is a different job -- finding payments this
-- service was never told about -- and belongs with the backend, which can
-- answer it.
creditWaitingDeposits :: (MonadIO m, MonadMonitor m) => AppT m ()
creditWaitingDeposits =
    let name = "V1.creditWaitingDeposits"
    in profile name $ do
  State{ config = config } <- ask
  -- withDBTransaction, as this runs on the scheduler thread and the process
  -- waits on any of its threads ending: an exception here would take the
  -- API down with it rather than skipping a tick. It logs the one it
  -- catches and answers Nothing, so a tick, which could not read, skips
  mwaiting <- withDBTransaction ""
    $ selectList
      [ WalletPaymentDirection ==. Incoming
      , WalletPaymentStatus ==. Settled
      , WalletPaymentCreditedAt ==. Nothing
      -- a payment is credited against its hash, so a row without one can
      -- not be credited. Only a row, which is still being created, has
      -- none, and such a row is CreationPending rather than Settled: this
      -- says so to the reader and to the type checker rather than relying
      -- on it
      , WalletPaymentPaymentHash !=. Nothing
      ]
      [ Asc WalletPaymentUpdatedAt
      , LimitTo (configWalletMaxDepositsPerTick config)
      ]
  case mwaiting of
    Nothing -> return ()
    Just waiting -> mapM_ creditOne waiting
  where
    creditOne
      :: (MonadIO m, MonadMonitor m)
      => Entity WalletPayment
      -> AppT m ()
    creditOne (Entity key payment) =
      case walletPaymentPaymentHash payment of
        -- the read above asks for a hash, so this is unreachable. It is
        -- answered rather than left out, as a row, which did arrive here
        -- without one, would otherwise be read again at the head of every
        -- tick: it is named and sent to the back, like the payments, which
        -- could not be credited
        Nothing -> do
          now <- liftIO getPOSIXTime
          runLogging $ $(logError)
            ( "creditWaitingDeposits: a settled payment carries no payment "
            <> "hash, so it is left for a hand. Its row is "
            <> tshow (fromSqlKey key)
            )
          sendToBack key now
        Just paymentHash -> do
          now <- liftIO getPOSIXTime
          -- one transaction per payment, so one, which cannot be
          -- credited, is skipped and the rest of the tick still runs
          mcredited <- withDBTransaction ""
            $ creditDepositOnceTx (walletPaymentPersonId payment)
                paymentHash now
          case mcredited of
            -- the inner Nothing means somebody else claimed it first,
            -- which is not news
            Just (Right _) -> return ()
            Just (Left err) -> do
              runLogging $ $(logError)
                ( "creditWaitingDeposits: a settled payment could not be "
                <> "credited, needs manual reconciliation: "
                <> describeError err
                )
              sendToBack key now
            -- the transaction itself failed, which withDBTransaction has
            -- logged: the payment still needs a hand
            Nothing -> do
              runLogging $ $(logError)
                ( "creditWaitingDeposits: crediting a settled payment "
                <> "failed, needs manual reconciliation"
                )
              sendToBack key now
    -- a payment, which could not be credited, keeps its place in the
    -- queue: its transaction was undone, so it is still settled and still
    -- uncredited, and every tick reads the same oldest rows. Enough of
    -- them, which need a hand, and no deposit behind them is ever tried.
    -- Noting when it was last tried moves it behind the ones, which have
    -- not been. A note, which itself fails, only leaves it where it was
    sendToBack
      :: (MonadIO m, MonadMonitor m)
      => Key WalletPayment
      -> POSIXTime
      -> AppT m ()
    sendToBack key now = do
      mnoted <- withDBTransaction ""
        $ update key [ WalletPaymentUpdatedAt =. now ]
      case mnoted of
        Just () -> return ()
        -- withDBTransaction has logged what went wrong; a note, which
        -- failed, only leaves the payment where it was
        Nothing -> runLogging $ $(logError)
          ( "creditWaitingDeposits: could not note when the payment was "
          <> "last tried"
          )


-- | tells an account that sats arrived in its wallet.
--
-- The prototype's wording, and its link: the wallet page is where the
-- payment itself can be read, so that is where the row goes.
--
-- The prototype says two things here -- its seeded page calls this
-- "Wallet funded" and the code behind its receive button calls it "Sats
-- received". The seeded one is what the page shows, and the page is what
-- this has to match.
--
-- Written in the caller's transaction, so a deposit, which is rolled
-- back, takes its telling with it
notifyFundedTx
  :: MonadIO m
  => PersonId
  -> Sats
  -> POSIXTime
  -> ReaderT SqlBackend m ()
notifyFundedTx key (Sats amount) now = do
  notificationUUID <- liftIO generateRandomUUID
  insert_ $ Notification
    { notificationPersonId = key
    , notificationUuid = notificationUUID
    , notificationKind = WalletFunded
    , notificationTitle = "Wallet funded"
    , notificationBody =
        "+" <> groupedNumber amount <> " sats received."
    , notificationLink = Just "/wallet"
    , notificationReference = Nothing
    , notificationReadAt = Nothing
    , notificationCreatedAt = now
    }
