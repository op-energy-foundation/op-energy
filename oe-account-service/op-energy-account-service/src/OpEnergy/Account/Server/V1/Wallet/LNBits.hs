{-- | Wallet backend, which talks to an LNBits instance in front of a
 - lightning node, so the sats it reports are real ones.
 -
 - An invoice is issued by LNBits and paid over lightning, and this service
 - learns that it was paid by asking, which the scheduler does through
 - 'walletReadPayment'.
 -
 - A payment out of the wallet is not instant: LNBits may still be trying
 - when it answers. Such a payment is reported as 'PaymentInFlight' and is
 - never treated as failed, as refunding one, which is still travelling,
 - pays it twice. A failure is an answer, which says the payment failed,
 - or one the wallet refused before it acted on the request at all.
 -
 - Every account of this service shares the one LNBits wallet, so an
 - invoice this service issued is paid from the same wallet it was issued
 - by. LNBits settles such a payment inside itself, charges nothing for it
 - and refuses a second payment of it, so it is paid through the wallet
 - like any other rather than settled here: settling it here would leave
 - it unpaid at the wallet, and so still payable by anyone else holding it.
 -
 - LNBits is asked for amounts in satoshi and answers in millisatoshi;
 - every amount, which crosses this module, is converted here so nothing
 - outside it sees a millisatoshi.
 -
 - The API keys are secrets, which are sent as a header on every call. No
 - error or log line in this module renders a request or a 'ClientError',
 - as both carry the key. The admin key, which can spend the wallet, is
 - used by one procedure only.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE ScopedTypeVariables        #-}
module OpEnergy.Account.Server.V1.Wallet.LNBits
  ( lnbitsWalletBackend
  , everifyKeysNameOneWallet
  -- * exported to be tested
  , msatsToSats
  ) where

import           Control.Monad (unless, when)
import           System.Timeout (timeout)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.Text.Encoding as TE

import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except
                 ( ExceptT(..), runExceptT, throwE
                 )
import           Control.Monad.Trans.Reader (ReaderT)
import           Data.Int (Int64)
import           Data.Maybe (fromMaybe, isJust)
import           Data.Pool (Pool)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock.POSIX
                 (POSIXTime, getPOSIXTime, utcTimeToPOSIXSeconds)

import           Database.Persist
import           Database.Persist.Sql
                 ( SqlBackend, transactionUndo, updateWhereCount
                 )
import           Database.Persist.Postgresql (runSqlPersistMPool)
import           Data.Aeson (decode)
import           Servant.Client
                 ( BaseUrl, ClientError(..), ClientM, responseBody
                 , responseStatusCode, showBaseUrl
                 )
import           Network.HTTP.Types.Status (statusCode)

import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.Bolt11Invoice
                 ( Bolt11Invoice, everifyBolt11Invoice, unBolt11Invoice
                 )
import           Data.OpEnergy.Account.API.V2.PaymentHash
                 ( PaymentHash(..), everifyPaymentHash
                 )
import           Data.OpEnergy.Account.API.V2.LedgerReason (LedgerReason(..))
import           Data.OpEnergy.Account.API.V2.WalletMode (WalletMode(..))
import           Data.OpEnergy.Account.Client (withClientEither)

import           Data.OpEnergy.Account.API.V2.FundsKind
                 ( FundsKind(..)
                 )
import           OpEnergy.Account.Server.V1.LedgerEntry
                 ( LedgerDirection(..), adjustBalanceTx
                 )
import qualified OpEnergy.Account.Server.V1.Config
                 as Config (walletCallDeadlineSecs)
import           OpEnergy.Account.Server.V1.Person (PersonId)
import           OpEnergy.Account.Server.V1.Wallet.Class
import           OpEnergy.Account.Server.V1.WalletInvoiceReservation
                 ( lockPersonTx
                 )
import qualified OpEnergy.Account.Server.V1.Wallet.LNBits.Client
                 as LNBits
                 ( CreateInvoiceRequest(..), DecodeRequest(..)
                 , DecodedInvoice(..), FeeReserveResponse(..)
                 , PayInvoiceRequest(..)
                 , PaymentResponse(..), PaymentStateResponse(..)
                 , RefusedPayment(..), WalletInfoResponse(..)
                 , createInvoice, decodeInvoice, payInvoice
                 , readFeeReserve, readPaymentState, readWalletInfo
                 )
import           OpEnergy.Account.Server.V1.WalletPayment
import           OpEnergy.Error
                 ( CallstackError, dbQueryError, eitherException
                 , invoiceCreationWrittenOff
                 , walletAPIError, walletFeeAboveReserve
                 , walletInvoiceAlreadyPaid
                 , walletInvoicePaidByAnother
                 , walletPaymentNotMade
                 , walletSelfPaymentNotAllowed, walletUnreachable
                 )

-- | 'Config.walletCallDeadlineSecs' as 'timeout' takes it
walletCallDeadlineMicros :: Int
walletCallDeadlineMicros =
  fromIntegral Config.walletCallDeadlineSecs * 1000 * 1000

-- | gives a call a deadline of its own, answering as a call, which failed,
-- where it is not met.
--
-- The startup check is given one because nothing is served until it is
-- done. A call, which creates an invoice, is given one because the slot,
-- which is held for it, stops counting against the invoices an account
-- holds once its ttl is up: a call, which outlasted that, would leave
-- the slot to another request while it is still being made, and the
-- account would hold more invoices at once than it may
withDeadline :: IO (Either CallstackError r) -> IO (Either CallstackError r)
withDeadline call = do
  manswer <- timeout walletCallDeadlineMicros call
  return $! fromMaybe (Left walletUnreachable) manswer

-- | wallet backend, which issues its invoices through the LNBits instance
-- at the given URL.
--
-- The invoice key reads and creates, and is the one every reading path
-- is given. The admin key spends and is used in one call only, the one
-- 'sendPayment' makes, so a path, which does not pay, is never given it
-- | answers a complaint when the two keys are keys of different wallets.
--
-- everifyWalletConfig checks both keys are set and differ, which can not
-- tell whether they address one wallet: that is only known by asking.
-- With keys of two wallets this service reads its invoices from one and
-- spends the other, so a withdrawal, which was made, is looked for in a
-- wallet, which never made it.
--
-- Only a definite mismatch is a complaint. A wallet has one name, so two
-- names, which differ, are two wallets; where either call does not answer
-- nothing is claimed, so starting this service never waits on LNBits
everifyKeysNameOneWallet
  :: BaseUrl
  -> Text
  -> Text
  -> IO (Maybe Text)
everifyKeysNameOneWallet url invoiceKey adminKey = do
  -- bounded, and the second call is only made where the first answered:
  -- this runs before the API is served, so an LNBits, which is reachable
  -- but slow to answer, would otherwise hold the service down for as long
  -- as the client waits -- twice. A check, which does not finish, claims
  -- nothing, which is what an unreachable LNBits already does
  einvoice <- withDeadline $ callLNBits url $ LNBits.readWalletInfo invoiceKey
  eadmin <- case einvoice of
    Right _ -> withDeadline $ callLNBits url $ LNBits.readWalletInfo adminKey
    Left err -> return $! Left err
  return $! case (einvoice, eadmin) of
    (Right invoiceWallet, Right adminWallet)
      | LNBits.walletInfoResponseName invoiceWallet
          /= LNBits.walletInfoResponseName adminWallet ->
          Just
            "LNBITS_INVOICE_KEY and LNBITS_ADMIN_KEY are keys of different \
            \wallets: the invoices this service creates would be read from \
            \one wallet while its payments are made from the other, so a \
            \payment, which was made, is looked for where it never was"
    _ -> Nothing

lnbitsWalletBackend
  :: BaseUrl
  -> Text
  -> Text
  -> Pool SqlBackend
  -> WalletBackend
lnbitsWalletBackend url invoiceKey adminKey pool = WalletBackend
  { walletKind = WalletModeLNBits
  , walletIdentity = lnbitsWalletIdentity url invoiceKey
  , walletCanSend = True
  , walletCanReceive = True
  , walletCreateInvoice =
      createInvoice url invoiceKey (lnbitsWalletIdentity url invoiceKey) pool
  , walletResolveInvoice = resolveInvoice url invoiceKey pool
  , walletPayInvoice =
      payInvoice url invoiceKey adminKey
        (lnbitsWalletIdentity url invoiceKey) pool
  , walletReadPayment = Just (readPayment url invoiceKey)
  -- an invoice of a real wallet is paid over lightning or not at all:
  -- there is no payer here, which could be asked to pretend
  , walletSettleInvoice = Nothing
  }

-- | asks LNBits for an invoice and records it, so the scheduler knows
-- there is a payment to ask about and the history has it.
--
-- The row is written before the wallet is asked, as a 'CreationPending'
-- payment, and is settled to 'Pending' with the hash and the invoice once
-- LNBits has answered with them. Neither is something this service can
-- choose, so the row carries neither until then.
--
-- Written afterwards instead, a database, which could not take the row,
-- left an invoice only the wallet knew about: it stayed payable, and the
-- sats of a payer, who paid it, arrived against nothing to credit and
-- needed crediting by hand. Written first:
--
-- * a database, which can not take the row, fails the request with the
--   wallet never asked,
-- * a wallet, which refuses the request or does not answer it, leaves the
--   row behind for the write-off: a call, which was answered by nothing,
--   may still have made an invoice, and
-- * a database, which fails once the wallet has answered, leaves the row
--   behind as well, naming the account, the amount and the note of the
--   invoice the wallet made
createInvoice
  :: BaseUrl
  -> Text
  -> Text
  -> Pool SqlBackend
  -> CreateInvoiceParams
  -> IO (Either CallstackError CreatedInvoice)
createInvoice url invoiceKey identity pool params = runExceptT $ do
  let now = createInvoiceNow params
  -- before the wallet is asked, so an invoice, which it makes, always has
  -- a row of its own to be settled onto or to be written off
  key <- ExceptT $ beginInvoice identity pool params
  -- given a deadline, as the slot, which is held while this call is made,
  -- stops counting once its ttl is up: without one the call could outlast
  -- the slot and the account would hold more invoices than it may. The
  -- deadline is also what keeps the call inside the grace the row it has
  -- just written is written off after
  answer <- ExceptT $ withDeadline $ callLNBits url
    $ LNBits.createInvoice invoiceKey
    $ LNBits.CreateInvoiceRequest
      { LNBits.createInvoiceRequestAmountSats = createInvoiceAmountSats params
      , LNBits.createInvoiceRequestMemo = createInvoiceNote params
      , LNBits.createInvoiceRequestExpirySecs = createInvoiceExpirySecs params
      }
  (paymentHashV, invoiceV) <- ExceptT $ return $! readInvoiceAnswer answer
  -- the wallet's own expiry where it reports one: the invoice stops being
  -- payable a set time after LNBits made it, not after this service asked
  -- for it, and the reservation and the call itself sit between the two.
  -- Taking the time this handler started would report an invoice expired
  -- while it was still payable, and stop counting its slot early
  let expiresAt = maybe
        (now + fromIntegral (createInvoiceExpirySecs params))
        utcTimeToPOSIXSeconds
        (LNBits.paymentResponseExpiresAt answer)
  ExceptT
    $ recordInvoiceAnswer pool params key paymentHashV invoiceV expiresAt

-- | the hash and the invoice of an answer, verified as this service's own
-- types rather than trusted as the text they arrived as
readInvoiceAnswer
  :: LNBits.PaymentResponse
  -> Either CallstackError (PaymentHash, Bolt11Invoice)
readInvoiceAnswer answer = do
  paymentHashV <- orAnswerError
    $ everifyPaymentHash (LNBits.paymentResponsePaymentHash answer)
  invoiceV <- orAnswerError
    $ everifyBolt11Invoice (LNBits.paymentResponseBolt11 answer)
  return (paymentHashV, invoiceV)
  where
    -- the reason is the validator's own, which describes the shape it
    -- refused and does not carry the request
    orAnswerError = either
      (\reason-> Left $! walletAPIError
        ("the wallet answered with an invoice this service can not read: "
         <> reason))
      Right

-- | writes the row of an invoice, which is about to be asked for, and
-- answers its key.
--
-- The row carries what this service already knows -- the account, the
-- amount and the note -- and neither a hash nor an invoice, as both are
-- the wallet's answer. It is 'CreationPending' until that answer settles
-- it, so nothing counts it, credits it or asks the wallet about it in the
-- meantime.
--
-- The wallet is named here rather than at the answer, so a row, which is
-- written off, says which wallet holds the invoice it stands for
beginInvoice
  :: Text
  -> Pool SqlBackend
  -> CreateInvoiceParams
  -> IO (Either CallstackError (Key WalletPayment))
beginInvoice identity pool params = do
  -- read inside the transaction rather than taken from the request: the
  -- row is written off a grace after the moment it carries, so that
  -- moment has to be the one it was written in. Read before the
  -- transaction it would still be the moment this call reached the pool,
  -- and a connection, which was waited for, would be spent out of the
  -- grace before the wallet had been asked anything
  einserted <- eitherException $ flip runSqlPersistMPool pool $ do
    now <- liftIO getPOSIXTime
    insert $ WalletPayment
      { walletPaymentPersonId = createInvoicePersonId params
      , walletPaymentDirection = Incoming
      , walletPaymentStatus = CreationPending
      , walletPaymentAmountSats = createInvoiceAmountSats params
      , walletPaymentFeeSats = Sats 0
      -- both are the wallet's answer, which has not been asked for yet
      , walletPaymentPaymentHash = Nothing
      , walletPaymentInvoice = Nothing
      , walletPaymentNote = createInvoiceNote params
      -- the expiry is the wallet's answer as well: an invoice, which does
      -- not exist yet, stops being payable at no time at all
      , walletPaymentExpiresAt = Nothing
      , walletPaymentCreditedAt = Nothing
      , walletPaymentMadeAtWallet = Just identity
      , walletPaymentUnknownSince = Nothing
      , walletPaymentCheckingId = Nothing
      , walletPaymentCreatedAt = now
      , walletPaymentUpdatedAt = now
      }
  -- the request fails and the wallet is never asked, so there is no
  -- invoice to be left behind
  return $! either (const $! Left dbQueryError) Right einserted

-- | records the wallet's answer onto the row, which was begun: the hash,
-- the invoice and the expiry are written and the row becomes 'Pending',
-- which is what makes the scheduler ask about it.
--
-- Named for the answer rather than for settling, as a settled payment is
-- one, which has been paid, and this one has only been made.
--
-- The row is claimed out of 'CreationPending' by the write itself, so a
-- row, which has since been written off, is not written onto afterwards
recordInvoiceAnswer
  :: Pool SqlBackend
  -> CreateInvoiceParams
  -> Key WalletPayment
  -> PaymentHash
  -> Bolt11Invoice
  -> POSIXTime
  -> IO (Either CallstackError CreatedInvoice)
recordInvoiceAnswer pool params key paymentHashV invoiceV expiresAt = do
  let amount = createInvoiceAmountSats params
  -- the moment is read inside the transaction as well, so what the
  -- scheduler orders by is the moment the row was written onto
  eclaimed <- eitherException $ flip runSqlPersistMPool pool $ do
    now <- liftIO getPOSIXTime
    -- the account's row is locked first, so the answers of one account
    -- are recorded one after another. Without it two of them read the
    -- same count, both go on to write, and the second breaks a unique key
    -- -- which rolls its transaction back, the write-off below with it,
    -- and leaves the row for the scheduler to report as a lost invoice
    _ <- lockPersonTx (createInvoicePersonId params)
    -- counted before it is written, rather than left to the unique keys:
    -- a write, which breaks one, raises a constraint violation as an
    -- exception and answers the request with a bare 500, while the answer
    -- this service owes is that the invoice is already recorded.
    --
    -- Both keys are counted, as either can hold the answer: the hash is
    -- unique per account and direction, and so is the invoice
    taken <- count
      [ WalletPaymentPersonId ==. createInvoicePersonId params
      , WalletPaymentDirection ==. Incoming
      -- the row, which is being written onto, is not one of the rows,
      -- which would collide with it
      , WalletPaymentId !=. key
      , FilterOr
        [ WalletPaymentPaymentHash ==. Just paymentHashV
        , WalletPaymentInvoice ==. Just invoiceV
        ]
      ]
    if taken > (0 :: Int)
      then do
        -- the invoice is recorded, on the row, which already holds it, so
        -- this row stands for nothing. Written off here rather than left
        -- for the scheduler, which has no way of telling it from a row,
        -- whose invoice was lost, and would report it as one
        _ <- updateWhereCount
          [ WalletPaymentId ==. key
          , WalletPaymentStatus ==. CreationPending
          ]
          [ WalletPaymentStatus =. Failed
          , WalletPaymentUpdatedAt =. now
          ]
        return Nothing
      else fmap Just $ updateWhereCount
        [ WalletPaymentId ==. key
        , WalletPaymentStatus ==. CreationPending
        ]
        [ WalletPaymentStatus =. Pending
        , WalletPaymentPaymentHash =. Just paymentHashV
        , WalletPaymentInvoice =. Just invoiceV
        , WalletPaymentExpiresAt =. Just expiresAt
        , WalletPaymentUpdatedAt =. now
        ]
  return $! case eclaimed of
    -- the invoice exists at the wallet and its row is still
    -- CreationPending. Its hash is named so a payment, which arrives for
    -- it, can be found, and the row itself names the account it is owed
    -- to, so writeOffStaleInvoiceCreations reports it as well
    Left _ -> Left $! walletAPIError
      ( "an invoice was created but could not be recorded, so a payment "
     <> "of it needs crediting by hand. Its payment hash is "
     <> unPaymentHash paymentHashV
      )
    Right Nothing -> Left walletInvoiceAlreadyPaid
    -- the row was not claimed: it had been written off, as the whole call
    -- took longer than a row, which is being created, is waited on for.
    -- The hash is carried by the error, so the invoice, which the wallet
    -- made, can be found there
    Right (Just claimed) | claimed /= (1 :: Int64) ->
      Left $! invoiceCreationWrittenOff (unPaymentHash paymentHashV)
    Right (Just _) -> Right $! CreatedInvoice
      { createdInvoicePaymentHash = paymentHashV
      , createdInvoiceBolt11 = invoiceV
      , createdInvoiceAmountSats = amount
      -- the expiry this service asked for, rather than the one in the
      -- answer: LNBits reports it as a local time without a zone, which
      -- can not be read as an instant, and it is the requested one
      , createdInvoiceExpiresAt = expiresAt
      }


-- | what can be said about an invoice before paying it.
--
-- An invoice this service issued is known from its own row, as it is this
-- service, which will settle it. Anything else is read by the wallet, and
-- its amount is the wallet's answer: an amount a client sent is never what
-- is paid
resolveInvoice
  :: BaseUrl
  -> Text
  -> Pool SqlBackend
  -> PersonId
  -> Bolt11Invoice
  -> IO (Either CallstackError (Maybe ResolvedInvoice))
resolveInvoice url invoiceKey pool asker invoiceV = do
  (mours, mpaidByAsker) <- flip runSqlPersistMPool pool $ do
    ours <- selectFirst
      [ WalletPaymentInvoice ==. Just invoiceV
      , WalletPaymentDirection ==. Incoming
      ]
      [ Desc WalletPaymentId ]
    -- scoped to the account, which asked: what another account has paid is
    -- not something this service answers. An attempt, which did not pay --
    -- the wallet had no route, or no liquidity -- is not counted: its sats
    -- are back and the account is free to try the same invoice again
    paidByAsker <- selectFirst
      [ WalletPaymentInvoice ==. Just invoiceV
      , WalletPaymentDirection ==. Outgoing
      , WalletPaymentPersonId ==. asker
      , WalletPaymentStatus <-. [ Pending, Settled ]
      ]
      []
    return (ours, paidByAsker)
  let paidByAsker = isJust mpaidByAsker
  case mours of
    Just (Entity _ payment) -> return $! Right $! Just $! ResolvedInvoice
      { resolvedInvoiceAmountSats = walletPaymentAmountSats payment
      , resolvedInvoicePersonId = Just (walletPaymentPersonId payment)
      , resolvedInvoicePayable = walletPaymentStatus payment == Pending
      , resolvedInvoicePaidByAsker = paidByAsker
      }
    -- the string did not name one of ours, which does not mean it is
    -- another wallet's: what names a payment is its hash, and one hash
    -- can be carried by more than one invoice. So the wallet reads it and
    -- the hash it answers is looked for as well
    Nothing -> runExceptT $ do
      decoded <- ExceptT $ callLNBits url $ LNBits.decodeInvoice invoiceKey
        $ LNBits.DecodeRequest (unBolt11Invoice invoiceV)
      paymentHashV <- ExceptT $ return $! readDecodedHash decoded
      mbyHash <- lift $ flip runSqlPersistMPool pool $ selectFirst
        [ WalletPaymentPaymentHash ==. Just paymentHashV
        , WalletPaymentDirection ==. Incoming
        ]
        [ Desc WalletPaymentId ]
      return $! Just $! case mbyHash of
        -- an invoice of this service under a string it was not issued as.
        -- The account, which is owed it, is named -- which is what refuses
        -- an account paying its own invoice.
        --
        -- The amount is the one the invoice at hand carries, not the one
        -- the row was created for: the hash is chosen by whoever writes an
        -- invoice, so a second invoice can be signed with this hash for
        -- another amount, and it is the invoice at hand, which would be
        -- sent. Answering the stored amount for it would check the limit
        -- against one figure and debit it, while the wallet paid another
        Just (Entity _ payment) -> ResolvedInvoice
          { resolvedInvoiceAmountSats =
              if walletPaymentInvoice payment == Just invoiceV
                then walletPaymentAmountSats payment
                else msatsToSats (LNBits.decodedInvoiceAmountMsats decoded)
          , resolvedInvoicePersonId = Just (walletPaymentPersonId payment)
          , resolvedInvoicePayable = walletPaymentStatus payment == Pending
          , resolvedInvoicePaidByAsker = paidByAsker
          }
        Nothing -> resolved paidByAsker decoded
  where
    resolved paidByAsker decoded = ResolvedInvoice
      { resolvedInvoiceAmountSats =
          msatsToSats (LNBits.decodedInvoiceAmountMsats decoded)
      , resolvedInvoicePersonId = Nothing
      -- an invoice, which somebody else has paid already, is refused by
      -- the wallet itself, which knows the chain; this service does not
      -- and does not guess
      , resolvedInvoicePayable = True
      , resolvedInvoicePaidByAsker = paidByAsker
      }

-- | pays an invoice.
--
-- Every invoice is paid through the wallet, this service's own included.
-- An invoice of this service was settled here instead, which left it
-- unpaid at the wallet and so still payable: anyone else holding it could
-- pay it afterwards, and those sats arrived against a payment, which was
-- already credited, so they reached nobody. An invoice, which was paid
-- from outside a moment before, left the payer charged for one, which had
-- already been paid.
--
-- The wallet settles an invoice of its own itself, charges nothing for it
-- and refuses a second payment of it, so paying through the wallet costs
-- the same as settling it here and closes that window.
--
-- The payment is recorded as pending before the wallet is asked, so one,
-- which is in flight when the call ends, is already written down with the
-- hash it can be asked about
payInvoice
  :: BaseUrl
  -> Text
  -> Text
  -> Text
  -> Pool SqlBackend
  -> PayInvoiceParams
  -> IO (Either CallstackError PaidInvoice)
payInvoice = payOverLightning

-- | pays an invoice, which is not this service's own, over lightning
payOverLightning
  :: BaseUrl
  -> Text
  -> Text
  -> Text
  -> Pool SqlBackend
  -> PayInvoiceParams
  -> IO (Either CallstackError PaidInvoice)
payOverLightning url invoiceKey adminKey identity pool params =
    runExceptT $ do
  decoded <- ExceptT $ callLNBits url $ LNBits.decodeInvoice invoiceKey
    $ LNBits.DecodeRequest (unBolt11Invoice (payInvoiceBolt11 params))
  paymentHashV <- ExceptT $ return $! readDecodedHash decoded
  -- the hash names the payment, the string it arrived as does not: an
  -- invoice of this service, which was handed in under another encoding
  -- of its hash, is still recognised as its own
  mours <- lift $ flip runSqlPersistMPool pool $ selectFirst
    [ WalletPaymentPaymentHash ==. Just paymentHashV
    , WalletPaymentDirection ==. Incoming
    ]
    [ Desc WalletPaymentId ]
  -- an account paying its own invoice would be debited and credited for
  -- one payment, and the wallet, which holds both sides, would allow it
  case mours of
    Just (Entity _ ourInvoice)
      | walletPaymentPersonId ourInvoice == payInvoicePersonId params ->
          throwE walletSelfPaymentNotAllowed
    _ -> return ()
  -- LNBits takes no fee cap on a payment: what it holds back for routing
  -- is worked out from its own settings. So it is asked what that would
  -- be and compared with the reserve, which the account is charged on top
  -- of the amount. Where LNBits would hold back more, the payment could
  -- cost more than the account paid for and the difference would come out
  -- of the wallet every other account is paid from, so it is refused.
  -- Asked before the balance is taken, so a refusal costs nothing.
  --
  -- Only for a payment, which leaves the wallet. An invoice of this
  -- service is settled inside LNBits and is routed nowhere, so it costs
  -- no fee at all: holding it to a routing reserve would refuse a
  -- transfer between two accounts here for a cost it can never have.
  --
  -- The invoice, which was handed in, has to be the one this service
  -- issued, not merely carry its hash: the hash is chosen by whoever
  -- writes the invoice, so a second one can be signed with the same hash
  -- for another amount or payee. Paying that is a payment, which leaves
  -- the wallet, and it is what would be sent
  let isOurOwnInvoice = maybe False
        (\(Entity _ ourInvoice)->
           walletPaymentInvoice ourInvoice == Just (payInvoiceBolt11 params))
        mours
  unless isOurOwnInvoice $ do
    reserveAnswer <- ExceptT $ callLNBits url $ LNBits.readFeeReserve
      (unBolt11Invoice (payInvoiceBolt11 params))
    when (msatsToSats (LNBits.feeReserveResponseMsats reserveAnswer)
          > payInvoiceFeeReserveSats params)
      $ throwE walletFeeAboveReserve
  balanceAfterDebit <- ExceptT
    $ recordPendingPayment identity pool params paymentHashV
  paid <- ExceptT
    $ sendPayment url adminKey pool params paymentHashV balanceAfterDebit
  -- the wallet settled an invoice of this service inside itself, so the
  -- row, which stands for that invoice here, is settled with it and the
  -- caller credits the account it was created for. Left to the scheduler
  -- the credit would wait for a reconcile pass, while the payer has
  -- already been told the payment went
  -- isOurOwnInvoice as well as the row: mours was found by hash alone, so
  -- a different invoice, which carries the same hash, reaches this with a
  -- row, which stands for an invoice nobody paid. That payment left the
  -- wallet, and settling the row for it would credit its owner a deposit,
  -- which never arrived
  case mours of
    Just (Entity ourKey ourInvoice)
      | isOurOwnInvoice
        && paidInvoiceProgress paid == PaymentSettled -> do
          esettled <- lift $ settleOwnInvoice pool ourKey (payInvoiceNow params)
          -- the recipient is only named where its invoice was settled:
          -- the caller credits from a row, which is Settled, so naming
          -- one, which is still Pending, asks for a credit, which quietly
          -- does nothing. Left unnamed the reconcile pass settles it and
          -- the scheduler credits it on a later tick
          return $! case esettled of
            Left _ -> paid
            Right () -> paid
              { paidInvoiceRecipientPersonId =
                  Just (walletPaymentPersonId ourInvoice)
              }
    _ -> return paid

-- | marks an invoice of this service settled, once the wallet has settled
-- it inside itself. Only a pending one is claimed, so a reconcile pass,
-- which got there first, is not written over
settleOwnInvoice
  :: MonadIO m
  => Pool SqlBackend
  -> Key WalletPayment
  -> POSIXTime
  -> m (Either CallstackError ())
settleOwnInvoice pool key now = do
  eupdated <- liftIO $ eitherException $ flip runSqlPersistMPool pool
    $ updateWhereCount
      [ WalletPaymentId ==. key, WalletPaymentStatus ==. Pending ]
      [ WalletPaymentStatus =. Settled, WalletPaymentUpdatedAt =. now ]
  -- answered rather than dropped: the row stays Pending when this fails,
  -- so nothing credits the account it was created for, and a caller,
  -- which was told the payment went, would otherwise report a recipient
  -- it had not managed to settle for
  return $! either (const (Left dbQueryError)) (const (Right ())) eupdated

-- | names the wallet, which an instance and a key together address, so a
-- payment records the wallet it was made at.
--
-- Both parts matter: the same key at another instance, and another key at
-- the same instance, are different wallets, and a payment of one of them
-- is not one the other has lost. Hashed rather than stored as it is: the
-- key is a secret, and the name is written to every payment row.
--
-- Example:
--
-- > lnbitsWalletIdentity url key == lnbitsWalletIdentity url key
lnbitsWalletIdentity :: BaseUrl -> Text -> Text
lnbitsWalletIdentity url invoiceKey =
  "lnbits:" <> (TE.decodeUtf8 $ B16.encode $ BS.take 8 $ SHA256.hash
    $ TE.encodeUtf8 (Text.pack (showBaseUrl url) <> ":" <> invoiceKey))

-- | the hash of a decoded invoice, as this service's own type
readDecodedHash
  :: LNBits.DecodedInvoice
  -> Either CallstackError PaymentHash
readDecodedHash decoded = either
  (\reason-> Left $! walletAPIError
    ("the wallet read an invoice this service can not: " <> reason))
  Right
  (everifyPaymentHash (LNBits.decodedInvoicePaymentHash decoded))

-- | writes the payment down before it is made, so one, which is in flight
-- when the call ends, is already recorded with the hash it is asked about.
-- The reserve is kept in the fee column until the real fee is known
recordPendingPayment
  :: Text
  -> Pool SqlBackend
  -> PayInvoiceParams
  -> PaymentHash
  -> IO (Either CallstackError Sats)
recordPendingPayment identity pool params paymentHashV = do
  let now = payInvoiceNow params
      amount = fromMaybe (Sats 0) (payInvoiceAmountSats params)
      reserve = payInvoiceFeeReserveSats params
  erecorded <- eitherException $ flip runSqlPersistMPool pool $ do
    -- taken in the transaction, which records the payment, so a payment,
    -- which is recorded, has always been paid for, and a balance, which
    -- is taken, always has the payment it was taken for to answer for it
    edebited <- adjustBalanceTx (payInvoicePersonId params) Debit
      (amount + reserve) RealSats Withdrawal Nothing Nothing now
    case edebited of
      -- nothing has been written, so there is nothing to undo
      Left err -> return $! Left err
      Right balanceAfter -> fmap (fmap (const balanceAfter))
        $ recordPendingPaymentTx identity params paymentHashV amount reserve now
  return $! either (const (Left dbQueryError)) id erecorded

-- | writes the payment down, in the transaction, which has already taken
-- the balance for it
recordPendingPaymentTx
  :: MonadIO m
  => Text
  -> PayInvoiceParams
  -> PaymentHash
  -> Sats
  -> Sats
  -> POSIXTime
  -> ReaderT SqlBackend m (Either CallstackError ())
recordPendingPaymentTx identity params paymentHashV amount reserve now = do
  -- the hash is unique per account, so two accounts may each hold an
  -- outgoing row of one hash. The wallet is asked about a hash rather
  -- than about a row, so its answer about one account's payment could be
  -- read as the other's and charge an account for a payment it never
  -- made. The first account to record the hash claims it wallet wide;
  -- the second is refused here, before the sats it was charged are kept
  claimedElsewhere <- count
    [ WalletPaymentPaymentHash ==. Just paymentHashV
    , WalletPaymentDirection ==. Outgoing
    , WalletPaymentStatus <-. [ Pending, Settled ]
    , WalletPaymentPersonId !=. payInvoicePersonId params
    ]
  -- insertUnique, as the uniqueness of the hash and of the account's own
  -- payment of this invoice is what refuses a second attempt, which
  -- arrives while the first is still in flight
  recorded <- if claimedElsewhere > (0 :: Int) then return False else do
    minserted <- insertUnique $ WalletPayment
      { walletPaymentPersonId = payInvoicePersonId params
      , walletPaymentDirection = Outgoing
      , walletPaymentStatus = Pending
      , walletPaymentAmountSats = amount
      , walletPaymentFeeSats = reserve
      , walletPaymentPaymentHash = Just paymentHashV
      , walletPaymentInvoice = Just (payInvoiceBolt11 params)
      , walletPaymentNote = Nothing
      , walletPaymentExpiresAt = Nothing
      , walletPaymentCreditedAt = Nothing
      , walletPaymentMadeAtWallet = Just identity
      , walletPaymentUnknownSince = Nothing
      , walletPaymentCheckingId = Nothing
      , walletPaymentCreatedAt = now
      , walletPaymentUpdatedAt = now
      }
    case minserted of
      Just _ -> return True
      -- the row is already there. An attempt, which did not pay, is taken
      -- up again rather than refused: its sats are back with the account,
      -- so the invoice is still unpaid and still this account's to pay.
      -- The status is matched in the write itself, so of two attempts,
      -- which arrive together, only one takes it up
      Nothing -> fmap (== 1) $ updateWhereCount
        [ WalletPaymentPaymentHash ==. Just paymentHashV
        , WalletPaymentPersonId ==. payInvoicePersonId params
        , WalletPaymentDirection ==. Outgoing
        , WalletPaymentStatus <-. [ Failed, Expired ]
        ]
        [ WalletPaymentStatus =. Pending
        , WalletPaymentAmountSats =. amount
        , WalletPaymentFeeSats =. reserve
        -- the row is this attempt's now, so the grace, which decides when
        -- a payment the wallet never had is given back, runs from here
        -- rather than from the attempt, which failed before it
        , WalletPaymentCreatedAt =. now
        , WalletPaymentUpdatedAt =. now
        -- these describe the attempt, which has just been taken up, so
        -- they are written as the insert writes them rather than left as
        -- the attempt before set them. An unknownSince, which is kept, is
        -- already past its grace, so the first Unknown answer about this
        -- attempt would give the sats back while the payment is still in
        -- flight; a wallet identity, which is kept, names the wallet the
        -- attempt before went to; and a checking id, which is kept, names
        -- a payment, which failed, so the wallet would be asked about the
        -- old attempt and its failure given back against this one
        , WalletPaymentUnknownSince =. Nothing
        , WalletPaymentMadeAtWallet =. Just identity
        , WalletPaymentCheckingId =. Nothing
        -- the invoice of this attempt, as the hash does not name one: a
        -- retry can carry a second invoice signed with the same hash, for
        -- another amount or payee, and it is this invoice, which is sent.
        -- Left as the attempt before set it, the row would name an
        -- invoice nobody paid and every lookup by invoice would read it
        , WalletPaymentInvoice =. Just (payInvoiceBolt11 params)
        ]
  if recorded
    then return $! Right ()
    -- the account's own payment of this invoice is recorded and is either
    -- still in flight or has already paid, so the balance, which was
    -- taken for this attempt, is given back by undoing the transaction
    else do
      transactionUndo
      return $! Left
        $! if claimedElsewhere > (0 :: Int)
             then walletInvoicePaidByAnother
             else walletInvoiceAlreadyPaid

-- | asks the wallet to pay, and records what it answered
sendPayment
  :: BaseUrl
  -> Text
  -> Pool SqlBackend
  -> PayInvoiceParams
  -> PaymentHash
  -> Sats
  -> IO (Either CallstackError PaidInvoice)
sendPayment url adminKey pool params paymentHashV balanceAfterDebit = do
  let now = payInvoiceNow params
      amount = fromMaybe (Sats 0) (payInvoiceAmountSats params)
      reserve = payInvoiceFeeReserveSats params
      inFlight = Right $! PaidInvoice
        { paidInvoicePaymentHash = paymentHashV
        , paidInvoiceBalanceAfter = balanceAfterDebit
        , paidInvoiceAmountSats = amount
        -- the reserve, as no fee has been charged yet. Whoever settles the
        -- payment gives back what the fee did not use
        , paidInvoiceFeeSats = reserve
        , paidInvoiceProgress = PaymentInFlight
        , paidInvoiceRecipientPersonId = Nothing
        }
      -- a payment, which this call did not take out of Pending, is still
      -- the scheduler's to finish, and the balance it took is still taken:
      -- reported as in flight, so nothing is given back for it twice
      notMade err mbalance = case mbalance of
        Nothing -> inFlight
        Just _ -> Left err
  outcome <- callLNBitsOutcome url $ LNBits.payInvoice adminKey
    $ LNBits.PayInvoiceRequest (unBolt11Invoice (payInvoiceBolt11 params))
  case outcome of
    -- the wallet says it did not make the payment, so everything, which
    -- was taken for it, goes back with the recording of that
    CallRefused err -> do
      mbalance <- recordFailed pool (payInvoicePersonId params) paymentHashV
        now (amount + reserve)
        balanceAfterDebit now
      return $! notMade err mbalance
    -- no answer: the wallet may have taken the payment before the call
    -- failed, so it is left pending rather than failed. The scheduler asks
    -- again, and nothing gives the balance back on a payment, which may
    -- still go
    CallUnknown _ -> return inFlight
    CallAnswered answer -> do
      -- LNBits has named this attempt, so the name is kept on the row
      -- before anything is made of the answer: asking about a hash
      -- answers about any payment of that hash -- an invoice of this
      -- service somebody else paid, or the attempt of another account --
      -- while asking about this name answers about this attempt alone.
      -- Written whatever the answer says, as a payment, which is still
      -- going, is the one the scheduler has to ask about
      recordCheckingId pool (payInvoicePersonId params) paymentHashV
        (payInvoiceNow params) (LNBits.paymentResponseCheckingId answer)
      case LNBits.paymentResponseStatus answer of
        "success" -> do
          let fee = msatsToSats (LNBits.paymentResponseFeeMsats answer)
          mbalance <- recordSettled pool (payInvoicePersonId params)
            paymentHashV now fee reserve
            balanceAfterDebit now
          return $! case mbalance of
            Nothing -> inFlight
            Just balanceAfter -> Right $! PaidInvoice
              { paidInvoicePaymentHash = paymentHashV
              , paidInvoiceBalanceAfter = balanceAfter
              , paidInvoiceAmountSats = amount
              , paidInvoiceFeeSats = fee
              , paidInvoiceProgress = PaymentSettled
              , paidInvoiceRecipientPersonId = Nothing
              }
        "failed" -> do
          mbalance <- recordFailed pool (payInvoicePersonId params)
            paymentHashV now (amount + reserve)
            balanceAfterDebit now
          return $! notMade walletPaymentNotMade mbalance
        _ -> return inFlight

-- | writes LNBits' own name for this attempt onto the row, so the payment
-- can be asked about later as the attempt it is rather than by its hash.
--
-- A hash names an invoice, and more than one payment can carry it: an
-- invoice of this service, which somebody else paid, and the attempt of
-- another account at the same invoice both answer when the hash is asked
-- about. This name answers for one attempt.
--
-- An answer without one -- a version of LNBits, which does not report it
-- -- leaves the name unset, so reconciliation falls back to the hash as
-- it did before. The moment the answer arrived is still written: that is
-- what bounds how often the payment is asked about, and it is owed to
-- the row whether or not the answer named the attempt.
recordCheckingId
  :: Pool SqlBackend
  -> PersonId
  -> PaymentHash
  -> POSIXTime
     -- ^ when the attempt this answer belongs to started
  -> Text
  -> IO ()
recordCheckingId pool personKey paymentHashV startedAt checkingId = do
      -- the moment this answer arrived, rather than the moment the
      -- payment was asked for: updatedAt is what the reconcile pass
      -- measures its interval from, and the request is older than the
      -- answer by however long the wallet took. Written as the request
      -- time, the clock moves backwards -- a payment, which was polled
      -- while the wallet was still answering, becomes due again before
      -- the interval has passed
      now <- getPOSIXTime
      _ <- eitherException $ flip runSqlPersistMPool pool $ updateWhereCount
        [ WalletPaymentPaymentHash ==. Just paymentHashV
        , WalletPaymentPersonId ==. personKey
        , WalletPaymentDirection ==. Outgoing
        -- the attempt this answer belongs to, not merely the row: an
        -- answer, which arrives late, would otherwise write its name onto
        -- a retry, which has since taken the row up, and that retry would
        -- then be asked about as the attempt before it
        , WalletPaymentCreatedAt ==. startedAt
        , WalletPaymentStatus ==. Pending
        ]
        ( [ WalletPaymentUpdatedAt =. now ]
       ++ if Text.null checkingId
            then []
            else [ WalletPaymentCheckingId =. Just checkingId ]
        )
      return ()

-- | records a payment as made, with the fee it cost. Answers whether this
-- call is the one, which took the payment out of Pending
recordSettled
  :: Pool SqlBackend
  -> PersonId
  -> PaymentHash
  -> POSIXTime
  -> Sats
  -> Sats
  -> Sats
  -> POSIXTime
  -> IO (Maybe Sats)
recordSettled pool personKey paymentHashV startedAt fee reserve
    balanceAfterDebit now =
  -- a fee above the reserve is recorded rather than taken further: the
  -- sats are already gone and the account was told what it would pay. It
  -- is asked rather than subtracted, as Sats counts upwards only
  finishPayment pool personKey paymentHashV startedAt Settled (Just fee)
    (if fee > reserve then Sats 0 else reserve - fee)
    "the fee reserve, which the payment did not use" balanceAfterDebit now

-- | records a payment, which the wallet says it did not make, and gives
-- back everything, which was taken for it. Answers the balance, which is
-- the account's once that is done, or 'Nothing' for a call, which is not
-- the one, which took the payment out of Pending
recordFailed
  :: Pool SqlBackend
  -> PersonId
  -> PaymentHash
  -> POSIXTime
  -> Sats
  -> Sats
  -> POSIXTime
  -> IO (Maybe Sats)
recordFailed pool personKey paymentHashV startedAt taken balanceAfterDebit now =
  finishPayment pool personKey paymentHashV startedAt Failed Nothing taken
    "a payment, which the wallet did not make" balanceAfterDebit now

-- | takes a payment out of Pending and gives back the sats, which are no
-- longer needed for it, in one transaction, so a payment, which is
-- finished, has always had its balance moved with it.
--
-- Answers the balance for the caller, which took the payment out of
-- Pending, and 'Nothing' for one, which did not: a payment, which is
-- still Pending -- because another call finished it, or because this
-- write never landed -- is the scheduler's to finish, and nothing is
-- given back for it twice
finishPayment
  :: Pool SqlBackend
  -> PersonId
  -> PaymentHash
  -> POSIXTime
  -> WalletPaymentStatus
  -> Maybe Sats
  -> Sats
  -> Text
  -> Sats
  -> POSIXTime
  -> IO (Maybe Sats)
finishPayment pool personKey paymentHashV startedAt status mfee back reason
    balanceUnchanged
    now = do
  edone <- eitherException $ flip runSqlPersistMPool pool $ do
    -- claimed in one write rather than read and then written: a read,
    -- which takes no lock, lets the payment be finished and taken up
    -- again between the two, and the write would then land on the new
    -- attempt.
    --
    -- Scoped to the account, as two accounts may each be paying the same
    -- invoice of another wallet, and to when the attempt started, as a
    -- payment, which failed and was tried again, is the same row holding
    -- another attempt with another amount and another reserve. The hash
    -- with the account and the direction is unique, so this is one row
    claimed <- updateWhereCount
      [ WalletPaymentPaymentHash ==. Just paymentHashV
      , WalletPaymentPersonId ==. personKey
      , WalletPaymentDirection ==. Outgoing
      , WalletPaymentCreatedAt ==. startedAt
      , WalletPaymentStatus ==. Pending
      ]
      ( [ WalletPaymentStatus =. status
        , WalletPaymentUpdatedAt =. now
        ]
     ++ maybe [] (\fee-> [ WalletPaymentFeeSats =. fee ]) mfee
      )
    if claimed /= (1 :: Int64)
      then return Nothing
      else if back == Sats 0
        -- claimed, and nothing to give back: the balance stands as the
        -- debit left it
        then return (Just balanceUnchanged)
        else do
          egiven <- adjustBalanceTx personKey
            Credit back RealSats Refund (Just reason) Nothing now
          case egiven of
            -- the claim goes back with it, so the payment stays Pending
            -- and the scheduler finishes it rather than it being left
            -- finished with the account short
            Left _ -> do
              transactionUndo
              return Nothing
            Right balanceAfter -> return (Just balanceAfter)
  return $! either (const Nothing) id edone

-- | satoshi of a millisatoshi amount, rounded away from zero, so an
-- amount, which is not a whole satoshi, is never reported as less than it
-- is. LNBits reports what left the wallet as negative
msatsToSats :: Int64 -> Sats
msatsToSats msats =
  -- worked out as Integer: adding the 999, which rounds up, overflows
  -- Int64 near its largest amount and answers something negative, and
  -- abs of the smallest Int64 is itself, which is negative as well
  Sats (fromIntegral ((abs (toInteger msats) + 999) `div` 1000))

-- | what became of a call, for a caller, which has to tell the wallet
-- refusing a payment from not hearing back about one
data CallOutcome r
  = CallAnswered r
  | CallRefused CallstackError
    -- ^ the wallet refused the request, so nothing happened
  | CallUnknown CallstackError
    -- ^ no answer, so whether it happened is not known

-- | performs one call, saying whether a failure was a refusal. Used by
-- the paying path, where the two can not be treated alike
callLNBitsOutcome :: BaseUrl -> ClientM r -> IO (CallOutcome r)
callLNBitsOutcome url call = do
  eresult <- eitherException $ withClientEither url call
  return $! case eresult of
    Left _ -> CallUnknown $! walletUnreachable
    Right (Left clientError)
      | refusalSaysNotPaid clientError ->
          CallRefused $! walletAPIError (describeClientError clientError)
      | otherwise ->
          CallUnknown $! walletAPIError (describeClientError clientError)
    Right (Right result) -> CallAnswered result

-- | whether a failed call is the wallet saying it did not make the
-- payment, rather than one, which may have been made anyway.
--
-- LNBits refuses a payment it can not make with a status of its own --
-- 520 for a balance, which does not cover it -- and says so in the body,
-- which is read here rather than guessed at from the status code. A
-- refusal before the request was acted on at all, which is what a 4xx is,
-- says the same thing -- except for the few, which a hop in front of the
-- wallet answers once it has already passed the request on. Those say
-- nothing about whether the wallet went on to pay, so they are not read
-- as a refusal: giving the balance back on one would pay it twice
refusalSaysNotPaid :: ClientError -> Bool
refusalSaysNotPaid (FailureResponse _request response) =
  bodySaysFailed || requestWasRefused
  where
    code = statusCode (responseStatusCode response)
    requestWasRefused =
      code >= 400 && code < 500 && notElem code requestWasDropped
    -- 408 and 429 are answered by a proxy as much as by the wallet, and
    -- 499 only ever by one
    requestWasDropped = [ 408, 429, 499 ]
    bodySaysFailed = case decode (responseBody response) of
      Just refused -> LNBits.refusedPaymentStatus refused == "failed"
      Nothing -> False
refusalSaysNotPaid _ = False

-- | asks LNBits what has become of a payment
readPayment
  :: BaseUrl
  -> Text
  -> Text
     -- ^ what names the payment: the name LNBits gave the attempt where
     -- this service has one, and the payment hash otherwise. The route
     -- answers to either
  -> IO (Either CallstackError ObservedPayment)
readPayment url invoiceKey namesPayment = do
  eanswer <- callLNBitsMaybe url
    $ LNBits.readPaymentState invoiceKey namesPayment
  return $! fmap (maybe ObservedUnknown observe) eanswer
  where
    -- "paid" is the explicit answer and is what a settlement is read
    -- from: a status of "success" without it describes the request, which
    -- was accepted, rather than sats, which arrived, so settling on that
    -- alone would credit an invoice nobody paid and finish a withdrawal,
    -- which never went. A status, which is not one of the words below, is
    -- reported as pending, so an answer this service does not understand
    -- never credits an account
    observe answer
      | LNBits.paymentStateResponsePaid answer = settled answer
      | otherwise = case LNBits.paymentStateResponseStatus answer of
          "failed" -> ObservedFailed
          _ -> ObservedPending
    settled answer =
      ObservedSettled (msatsToSats (LNBits.paymentStateResponseFeeMsats answer))

-- | performs one call against the LNBits instance, turning every way it
-- can fail into an error value. An answer of "not there" is an error here
-- as well: 'callLNBitsMaybe' is for the caller, which has something to
-- make of it
callLNBits :: BaseUrl -> ClientM r -> IO (Either CallstackError r)
callLNBits url call = do
  eresult <- callLNBitsMaybe url call
  return $! case eresult of
    Left err -> Left err
    Right Nothing -> Left $! walletAPIError notFoundReason
    Right (Just result) -> Right result

-- | 'callLNBits', which reports an answer of "not there" as 'Nothing'
-- rather than as an error, for a caller, which asks about something, which
-- may not be the wallet's.
--
-- The reason of a failure is built from the status code alone. A
-- 'ClientError' renders the request, which carries the API key, so it is
-- never shown
callLNBitsMaybe
  :: BaseUrl
  -> ClientM r
  -> IO (Either CallstackError (Maybe r))
callLNBitsMaybe url call = do
  -- guarded as well as mapped: a manager, which can not be built, and a
  -- host, which can not be resolved, leave as exceptions rather than as a
  -- Left, and the caller has to answer the request either way
  eresult <- eitherException $ withClientEither url call
  return $! case eresult of
    Left _ -> Left $! walletUnreachable
    Right (Left clientError)
      | isNotFound clientError -> Right Nothing
      | otherwise -> Left $! walletAPIError (describeClientError clientError)
    Right (Right result) -> Right (Just result)

-- | whether the wallet answered that what was asked about is not there
isNotFound :: ClientError -> Bool
isNotFound (FailureResponse _request response) =
  statusCode (responseStatusCode response) == notFoundStatus
isNotFound _ = False

notFoundStatus :: Int
notFoundStatus = 404

notFoundReason :: Text
notFoundReason = "the wallet answered with status 404"

-- | what may be said about a failed call without naming the request
describeClientError :: ClientError -> Text
describeClientError (FailureResponse _request response) =
  "the wallet answered with status "
    <> Text.pack (show (statusCode (responseStatusCode response)))
describeClientError (DecodeFailure _reason _response) =
  "the wallet answered with something this service can not read"
describeClientError (UnsupportedContentType _mediaType _response) =
  "the wallet answered in a format this service can not read"
describeClientError (InvalidContentTypeHeader _response) =
  "the wallet answered without a format this service can read"
describeClientError (ConnectionError _exception) =
  "the wallet could not be reached"
