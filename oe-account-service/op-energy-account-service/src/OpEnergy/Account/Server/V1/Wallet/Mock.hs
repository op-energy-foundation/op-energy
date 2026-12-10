{-- | Wallet backend, which needs no lightning node: invoices and payments
 - are kept in this service's own database.
 -
 - It exists so the wallet can be built, deployed and tested before the node
 - and the LNBits instance are available. It behaves like the real one from
 - the outside: an invoice has to be created before it can be paid, a
 - payment is recorded once, and an invoice this service issued for another
 - account is settled as a transfer inside the service rather than over
 - lightning.
 -}
{-# LANGUAGE OverloadedStrings          #-}
-- the guard, which binds the hash of a payable invoice, is a pattern
-- guard, and -Wall refuses one without this
{-# LANGUAGE PatternGuards              #-}
{-# LANGUAGE ScopedTypeVariables        #-}
module OpEnergy.Account.Server.V1.Wallet.Mock
  ( mockWalletBackend
  , invoiceIsPayable
  , payableInvoiceHash
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.Int (Int64)
import           Data.Maybe (isJust, isNothing)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import           Data.Word (Word64)
import qualified System.IO as IO

import           Control.Monad (when)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)

import           Database.Persist
import           Database.Persist.Sql
                 ( fromSqlKey, transactionUndo, updateWhereCount
                 )

import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.LedgerReason (LedgerReason(..))
import           Data.OpEnergy.Account.API.V2.Bolt11Invoice
                 ( Bolt11Invoice(..), everifyBolt11Invoice
                 )
import           Data.OpEnergy.Account.API.V2.PaymentHash
                 ( PaymentHash(..), everifyPaymentHash
                 )
import           Data.OpEnergy.Account.API.V2.WalletMode (WalletMode(..))

import           OpEnergy.Account.Server.V1.LedgerEntry
                 ( LedgerDirection(..), adjustBalanceTx
                 )
import           OpEnergy.Account.Server.V1.DBTransaction
                 ( DBContext, withDBTransactionEitherIO
                 , withDBTransactionExceptTIO
                 )
import           OpEnergy.Account.Server.V1.Person (PersonId)
import           OpEnergy.Account.Server.V1.Wallet.Class
import           OpEnergy.Account.Server.V1.WalletPayment
import           OpEnergy.ExceptMaybe (exceptTMaybeT)
import           OpEnergy.Error
                 ( CallstackError, dbQueryError, eitherException
                 , walletAmountRequired
                 , walletInvoiceAlreadyPaid, walletInvoiceNotFound
                 , walletSelfPaymentNotAllowed
                 )

-- | wallet backend, which keeps invoices and payments in the given database
mockWalletBackend :: DBContext -> WalletBackend
mockWalletBackend ctx = WalletBackend
  { walletKind = WalletModeMock
  -- one name for every mock wallet: they are all the same database, and a
  -- payment made here is recognisable as not having been made at a real
  -- one if the deployment is later pointed at a lightning node
  , walletIdentity = mockWalletIdentity
  -- this backend issues and pays invoices in its own database, so it can
  -- do both; no sats move over lightning either way
  , walletCanSend = True
  , walletCanReceive = True
  , walletCreateInvoice = createInvoice ctx
  , walletResolveInvoice = resolveInvoice ctx
  , walletPayInvoice = payInvoice ctx
  -- this backend settles its own payments, so what it would answer is
  -- what the asking service wrote in the first place: there is nothing to
  -- ask it
  , walletReadPayment = Nothing
  , walletSettleInvoice = Just (settleInvoice ctx)
  }

-- | records an invoice, which anyone may settle through the mock's settle
-- procedure. The invoice is not a payable lightning invoice: no node issued
-- it, so it is marked as this service's own
createInvoice
  :: DBContext
  -> CreateInvoiceParams
  -> IO (Either CallstackError CreatedInvoice)
createInvoice ctx params = runExceptT $ do
  entropy <- liftIO secureEntropy
  let personKey = createInvoicePersonId params
      amount = createInvoiceAmountSats params
      now = createInvoiceNow params
      expiresAt =
        now + fromIntegral (createInvoiceExpirySecs params)
      paymentHashV = mockPaymentHash personKey amount now entropy
      invoiceV = mockInvoice paymentHashV
  -- insertUnique rather than insert: it is what tells a payment hash,
  -- which is already recorded, apart from a query, which failed. An
  -- insert would raise a constraint violation for it, and the transaction
  -- wrapper reports that as the generic dbQueryError, while the answer
  -- this backend owes is that the invoice is already there
  minserted <- withDBTransactionExceptTIO ctx "createInvoice"
    $ lift
    $ insertUnique
    $ WalletPayment
      { walletPaymentPersonId = personKey
      , walletPaymentDirection = Incoming
      , walletPaymentStatus = Pending
      , walletPaymentAmountSats = amount
      , walletPaymentFeeSats = Sats 0
      , walletPaymentPaymentHash = Just paymentHashV
      , walletPaymentInvoice = Just invoiceV
      , walletPaymentNote = createInvoiceNote params
      , walletPaymentExpiresAt = Just expiresAt
      , walletPaymentCreditedAt = Nothing
      , walletPaymentMadeAtWallet = Just mockWalletIdentity
      , walletPaymentUnknownSince = Nothing
      , walletPaymentCheckingId = Nothing
      , walletPaymentCreatedAt = now
      , walletPaymentUpdatedAt = now
      }
  _ <- exceptTMaybeT walletInvoiceAlreadyPaid $! return minserted
  return $! CreatedInvoice
    { createdInvoicePaymentHash = paymentHashV
    , createdInvoiceBolt11 = invoiceV
    , createdInvoiceAmountSats = amount
    , createdInvoiceExpiresAt = expiresAt
    }

-- | the name this backend records against the payments it makes
mockWalletIdentity :: Text
mockWalletIdentity = "mock"

-- | whether an invoice can still be paid: it is waiting for a payment, and
-- its expiry, if it was given one, has not passed.
--
-- An expiry was recorded for every invoice this backend issued and then
-- never read, so an invoice stayed payable for good -- which the wallet it
-- stands in for would not do, and which is what the paths here are written
-- against. Expiry is counted the way the reconciler counts it: an invoice
-- is gone once its expiry is behind the clock, so one expiring exactly now
-- is still payable. An invoice without an expiry is payable while it waits
invoiceIsPayable :: POSIXTime -> WalletPayment -> Bool
invoiceIsPayable now payment =
  walletPaymentStatus payment == Pending
    && maybe True (>= now) (walletPaymentExpiresAt payment)

-- | the hash of an invoice, which can be paid right now, and 'Nothing'
-- for one, which can not.
--
-- The hash of an invoice is the wallet's answer, so a row, which is still
-- being created, carries none. Such a row is not payable either -- it is
-- CreationPending rather than Pending -- so answering the hash and
-- answering whether it is payable are one question. Asking it once gives
-- the payable branch the hash it needs to report what it paid
payableInvoiceHash :: POSIXTime -> WalletPayment -> Maybe PaymentHash
payableInvoiceHash now payment
  | invoiceIsPayable now payment = walletPaymentPaymentHash payment
  | otherwise = Nothing

-- | an invoice this service issued is known by its own row; anything else
-- can not be read without a node
resolveInvoice
  :: DBContext
  -> PersonId
  -> Bolt11Invoice
  -> IO (Either CallstackError (Maybe ResolvedInvoice))
resolveInvoice ctx asker invoiceV = runExceptT $ do
  now <- liftIO getPOSIXTime
  (mours, mpaidByAsker) <- ExceptT
    $ withDBTransactionEitherIO ctx "resolveInvoice"
    $ do
      ours <- selectFirst
        [ WalletPaymentInvoice ==. Just invoiceV
        , WalletPaymentDirection ==. Incoming
        ]
        [ Desc WalletPaymentId ]
      -- scoped to the account, which asked: what another account has paid
      -- is not something this backend answers
      paidByAsker <- selectFirst
        [ WalletPaymentInvoice ==. Just invoiceV
        , WalletPaymentDirection ==. Outgoing
        , WalletPaymentPersonId ==. asker
        ]
        []
      return (ours, paidByAsker)
  let paidByAsker = isJust mpaidByAsker
  return $! case mours of
    Nothing
      -- not an invoice of this service, but this account has paid it, which
      -- is enough for the caller to refuse it before taking the balance
      | paidByAsker -> Just $! ResolvedInvoice
          { resolvedInvoiceAmountSats = Sats 0
          , resolvedInvoicePersonId = Nothing
          , resolvedInvoicePayable = False
          , resolvedInvoicePaidByAsker = True
          }
      | otherwise -> Nothing
    Just (Entity _ payment) -> Just $! ResolvedInvoice
      { resolvedInvoiceAmountSats = walletPaymentAmountSats payment
      , resolvedInvoicePersonId = Just (walletPaymentPersonId payment)
      , resolvedInvoicePayable = invoiceIsPayable now payment
      , resolvedInvoicePaidByAsker = paidByAsker
      }

-- | pays an invoice: one this service issued for another account becomes a
-- transfer inside the service, anything else is recorded as having left.
-- The balance is this backend's to move: it takes the amount in the
-- transaction, which records the payment, so a 'Left' leaves the balance
-- as it was and the caller has nothing to give back
payInvoice
  :: DBContext
  -> PayInvoiceParams
  -> IO (Either CallstackError PaidInvoice)
payInvoice ctx params =
  -- every way this can fail is reported as an error value, including one,
  -- which would otherwise leave as an exception. The balance moves in the
  -- same transaction as the payment it belongs to, so a failure takes the
  -- two back together and a Left means the balance stands as it did, with
  -- nothing for the caller to give back. An exception instead leaves the
  -- caller with no answer at all. This backend can answer honestly, as a
  -- payment of its own, which did not reach its database, did not happen
  -- -- a backend with a node can not assume that and brings its own
  -- answer.
  --
  -- Every query below runs through the transaction wrapper, which reports
  -- a failed one as dbQueryError and logs it, so what is left for this
  -- guard is the work done outside a transaction: reading the clock and
  -- the system's random source. Neither carries its text into the error --
  -- the caller is answered with whatever this returns -- and the callstack
  -- the handler prepends says which procedure it came from
  fmap (either (const (Left dbQueryError)) id)
    $ eitherException $ payInvoiceOrThrow ctx params

-- | 'payInvoice' without the guard: every failure here is either an error
-- value already or an exception, which 'payInvoice' turns into one.
--
-- Each transaction below answers a failed query as an error value of its
-- own, so the guard in 'payInvoice' covers only the work done outside a
-- transaction, such as reading the system's random source
payInvoiceOrThrow
  :: DBContext
  -> PayInvoiceParams
  -> IO (Either CallstackError PaidInvoice)
payInvoiceOrThrow ctx params = runExceptT $ do
  entropy <- liftIO secureEntropy
  let payer = payInvoicePersonId params
      invoiceV = payInvoiceBolt11 params
      now = payInvoiceNow params
  mours <- ExceptT $ withDBTransactionEitherIO ctx "payInvoiceFindInvoice"
    $ selectFirst
      [ WalletPaymentInvoice ==. Just invoiceV
      , WalletPaymentDirection ==. Incoming
      ]
      [ Desc WalletPaymentId ]
  case mours of
    Just (Entity key payment)
      | walletPaymentPersonId payment == payer ->
          throwE walletSelfPaymentNotAllowed
      | Just ourHash <- payableInvoiceHash now payment -> do
          let amount = walletPaymentAmountSats payment
          -- the balance moves in the transaction, which settles the
          -- invoice, so the two are recorded together or not at all. No
          -- reserve is taken: this backend charges no fee
          withDBTransactionExceptTIO ctx "payOwnInvoiceTx" $ do
            balanceAfter <- ExceptT $ adjustBalanceTx payer Debit amount
              Withdrawal Nothing now
            settled <- lift $ updateWhereCount
              [ WalletPaymentId ==. key
              , WalletPaymentStatus ==. Pending
              ]
              [ WalletPaymentStatus =. Settled
              , WalletPaymentUpdatedAt =. now
              ]
            when (settled /= (1 :: Int64)) $ do
              lift transactionUndo
              throwE walletInvoiceNotFound
            -- the payer's side of it, so the sats, which left the
            -- account, are in its history
            _ <- lift $ insertUnique $ WalletPayment
              { walletPaymentPersonId = payer
              , walletPaymentDirection = Outgoing
              , walletPaymentStatus = Settled
              , walletPaymentAmountSats = amount
              , walletPaymentFeeSats = Sats 0
              , walletPaymentPaymentHash = Just ourHash
              , walletPaymentInvoice = Just invoiceV
              , walletPaymentNote = walletPaymentNote payment
              , walletPaymentExpiresAt = Nothing
              , walletPaymentCreditedAt = Nothing
              , walletPaymentMadeAtWallet = Just mockWalletIdentity
              , walletPaymentUnknownSince = Nothing
              , walletPaymentCreatedAt = now
              , walletPaymentCheckingId = Nothing
              , walletPaymentUpdatedAt = now
              }
            return $! PaidInvoice
              { paidInvoicePaymentHash = ourHash
              , paidInvoiceBalanceAfter = balanceAfter
              , paidInvoiceAmountSats = amount
              , paidInvoiceFeeSats = Sats 0
              , paidInvoiceProgress = PaymentSettled
              , paidInvoiceRecipientPersonId =
                  Just (walletPaymentPersonId payment)
              }
      -- the row is this service's own invoice, and it can not be paid:
      -- it has been paid already, its expiry has passed, or it is still
      -- being created and has no invoice to pay yet
      | otherwise -> throwE walletInvoiceNotFound
    Nothing -> do
      -- scoped to the payer, as this wallet can only honestly answer for
      -- what this account has paid: a node refuses an invoice anyone has
      -- paid, but it knows that from the chain, while this backend would be
      -- reading somebody else's row. Asking globally let one account both
      -- learn that another had paid a given invoice and, by paying any
      -- string for the smallest allowed amount, leave a row, which refused
      -- that string to everybody else
      malreadyPaid <- ExceptT
        $ withDBTransactionEitherIO ctx "payInvoiceFindPaid"
        $ selectFirst
          [ WalletPaymentInvoice ==. Just invoiceV
          , WalletPaymentDirection ==. Outgoing
          , WalletPaymentPersonId ==. payer
          ]
          []
      -- this account has paid this invoice already
      when (isJust malreadyPaid) $ throwE walletInvoiceAlreadyPaid
      -- an invoice, which this service did not issue, can not be decoded
      -- without a node, so the amount has to be given and is checked
      -- against the account's balance by the caller
      amount <- exceptTMaybeT walletAmountRequired
        $! return (payInvoiceAmountSats params)
      let paymentHashV = mockPaymentHash payer amount now entropy
      -- insertUnique rather than insert, as the lookup above and this
      -- write are separate transactions: two requests, which arrive
      -- together, both read no row and both reach here, and
      -- UniqueWalletPaymentPersonDirectionInvoice is what refuses the
      -- second rather than recording the same invoice as paid twice.
      -- The balance moves in the transaction, which records the payment,
      -- so neither is ever written without the other
      withDBTransactionExceptTIO ctx "payForeignInvoiceTx" $ do
        balanceAfter <- ExceptT $ adjustBalanceTx payer Debit amount
          Withdrawal Nothing now
        minserted <- lift $ insertUnique $ WalletPayment
          { walletPaymentPersonId = payer
          , walletPaymentDirection = Outgoing
          , walletPaymentStatus = Settled
          , walletPaymentAmountSats = amount
          , walletPaymentFeeSats = Sats 0
          , walletPaymentPaymentHash = Just paymentHashV
          , walletPaymentInvoice = Just invoiceV
          , walletPaymentNote = Nothing
          , walletPaymentExpiresAt = Nothing
          , walletPaymentCreditedAt = Nothing
          , walletPaymentMadeAtWallet = Just mockWalletIdentity
          , walletPaymentUnknownSince = Nothing
          , walletPaymentCreatedAt = now
          , walletPaymentCheckingId = Nothing
          , walletPaymentUpdatedAt = now
          }
        -- the payment, which uniqueness refused, is this account's own
        -- payment of this invoice, recorded by whichever request got
        -- there first, so the caller is told what a second attempt is.
        -- The balance it took goes back by undoing the transaction
        when (isNothing minserted) $ do
          lift transactionUndo
          throwE walletInvoiceAlreadyPaid
        return $! PaidInvoice
          { paidInvoicePaymentHash = paymentHashV
          , paidInvoiceBalanceAfter = balanceAfter
          , paidInvoiceAmountSats = amount
          , paidInvoiceFeeSats = Sats 0
          , paidInvoiceProgress = PaymentSettled
          , paidInvoiceRecipientPersonId = Nothing
          }

-- | marks an invoice of the given account paid, as a payer would. Reports
-- whether this call was the one, which settled it, so its account is
-- credited exactly once.
--
-- The invoice is looked up by its payment hash together with the account,
-- which asks, so an invoice of another account matches nothing: a payment
-- hash of somebody else can not settle their invoice, nor tell the caller
-- that it exists
settleInvoice
  :: DBContext
  -> PersonId
  -> PaymentHash
  -> IO (Either CallstackError SettledInvoice)
settleInvoice ctx personKey paymentHashV = runExceptT $ do
  mpayment <- ExceptT
    $ withDBTransactionEitherIO ctx "settleInvoiceFindInvoice"
    $ selectFirst
      [ WalletPaymentPaymentHash ==. Just paymentHashV
      , WalletPaymentPersonId ==. personKey
      , WalletPaymentDirection ==. Incoming
      ]
      []
  (Entity key payment) <- exceptTMaybeT walletInvoiceNotFound
    $! return mpayment
  now <- liftIO getPOSIXTime
  let settled = SettledInvoice
        { settledInvoicePersonId = walletPaymentPersonId payment
        , settledInvoicePaymentHash = paymentHashV
        , settledInvoiceAmountSats = walletPaymentAmountSats payment
        }
  -- the row was written by another wallet, which settles elsewhere, so
  -- this one must not settle it: the mock takes any pending invoice of
  -- the caller, and an invoice a real wallet issued would be credited
  -- here without a payment ever arriving, then withdrawn through that
  -- wallet as real sats. Only reachable where two instances share a
  -- database, which the config of one host cannot see. The mock's own
  -- invoices carry this identity too, so it is the wallet named, not
  -- merely that one is named, which decides
  when (maybe False (/= mockWalletIdentity) (walletPaymentMadeAtWallet payment))
    $ throwE walletInvoiceNotFound
  -- whether this call was the one, which settled the invoice, is not
  -- reported: the caller credits from creditedAt, so a settle, whose
  -- credit was lost after it, still credits when it is retried
  if walletPaymentStatus payment == Settled
    then return $! settled
    else do
      -- the wallet this stands in for would no longer take a payment for
      -- an invoice, whose expiry has passed, so neither does this.
      -- Answering with the invoice settled would say sats arrived, while
      -- the row stays Pending and nothing is ever credited for it, so
      -- the caller is told it failed
      when (not (invoiceIsPayable now payment)) $ throwE walletInvoiceNotFound
      -- the count is not read. A settle, which changed no row, lost a
      -- race with another settle of the same invoice, and the caller
      -- credits from creditedAt either way. A failed query, on the other
      -- hand, leaves the invoice Pending and is reported, so the caller
      -- does not credit an invoice, which was never settled
      _ <- ExceptT $ withDBTransactionEitherIO ctx "settleInvoiceTx"
        $ updateWhereCount
          [ WalletPaymentId ==. key
          , WalletPaymentPersonId ==. personKey
          , WalletPaymentStatus ==. Pending
          ]
          [ WalletPaymentStatus =. Settled
          , WalletPaymentUpdatedAt =. now
          ]
      return $! settled

-- | eight bytes from the system's own random source.
--
-- System.Random's global generator was used here, which is SplitMix seeded
-- from the clock: its output inverts to its state, so one payment hash of
-- an attacker's own is enough to follow the sequence, and two processes
-- starting together draw the same one. A payment hash is what stands
-- between an invoice and somebody who wants to learn it exists, so it is
-- drawn from /dev/urandom instead. No new dependency: bytestring is
-- already one
secureEntropy :: IO Word64
secureEntropy = IO.withBinaryFile "/dev/urandom" IO.ReadMode $ \handle -> do
  bytes <- BS.hGet handle 8
  return $! BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0 bytes

-- | payment hash of a mock payment: the hash of what the payment is, so two
-- payments never share one.
--
-- The hash is this service's own, hex of a SHA-256 digest, so the shape the
-- check asks for is the shape it is built in and the 'Left' is unreachable.
-- It is this caller, which decides that an unreachable one is a bug here
-- rather than something to report
mockPaymentHash :: PersonId -> Sats -> POSIXTime -> Word64 -> PaymentHash
mockPaymentHash personKey (Sats amount) now entropy =
  either (error . Text.unpack) id $ everifyPaymentHash $ TE.decodeUtf8
    $ B16.encode $ SHA256.hash $ BS8.pack
    $ show (fromSqlKey personKey) <> ":" <> show amount
      <> ":" <> show (realToFrac now :: Double) <> ":" <> show entropy

-- | invoice of a mock payment. It is marked as belonging to this service, so
-- nobody mistakes it for an invoice a node would pay.
--
-- As with 'mockPaymentHash' the 'Left' is unreachable: the string is built
-- from a payment hash, which has already been checked, behind a prefix of
-- this service's own
mockInvoice :: PaymentHash -> Bolt11Invoice
mockInvoice (PaymentHash hashText) =
  either (error . Text.unpack) id $ everifyBolt11Invoice
    $ "lntbsmock" <> hashText
