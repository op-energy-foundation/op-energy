{-- | This module defines the WalletPayment entity: one row per lightning
 - payment of an account, incoming (an invoice this service issued) or
 - outgoing (an invoice this service paid).
 -
 - An invoice exists before it is paid and a withdrawal can fail, so a
 - payment carries a status, while the ledger carries only what has already
 - moved a balance.
 -}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE EmptyDataDecls             #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE UndecidableInstances       #-}
module OpEnergy.Account.Server.V1.WalletPayment
  where

import           Data.Text (Text)
import           Data.Time.Clock.POSIX (POSIXTime)
import           GHC.Generics

import           Database.Persist
import           Database.Persist.Sql (PersistFieldSql(..))
import           Database.Persist.TH

import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.Bolt11Invoice
                 ( Bolt11Invoice(..)
                 )
import           Data.OpEnergy.Account.API.V2.PaymentHash
                 ( PaymentHash(..), everifyPaymentHash
                 )

import           OpEnergy.Account.Server.V1.Person

-- | which way sats moved, or are expected to move
data WalletPaymentDirection
  = Incoming -- ^ an invoice this service issued, to be paid by someone else
  | Outgoing -- ^ an invoice this service paid on an account's behalf
  deriving (Show, Eq, Ord, Generic, Enum, Bounded)

-- | how far a payment has got
data WalletPaymentStatus
  = Pending -- ^ issued or in flight, the balance has not moved yet
  | Settled -- ^ paid, the balance has moved and the ledger has its entry
  -- | the payment did not go through, any stake is already back. An
  -- invoice, whose creation was written off, is recorded as this as well:
  -- no invoice of it was ever answered to the account, and nothing was
  -- taken for it
  | Failed
  | Expired -- ^ nobody paid the invoice in time
  | CreationPending
    -- ^ incoming only: the row of an invoice, which is being asked for
    -- right now. It is written before the wallet is called, so a wallet,
    -- which answers an invoice this service then fails to record, leaves
    -- a row naming the account and the amount rather than an invoice only
    -- the wallet knows about. It carries no hash and no invoice, as both
    -- are the wallet's answer, and both are written onto it once the
    -- wallet has given them, which is what makes it 'Pending'.
    --
    -- Two things read such a row: the call, which began it, writes the
    -- wallet's answer onto it, and
    -- 'OpEnergy.Account.Server.V1.WalletReconcile.writeOffStaleInvoiceCreations'
    -- writes it off once the call can no longer be running. Nothing
    -- counts it against the invoices an account may hold, credits it, or
    -- asks the wallet about it.
    --
    -- Last of the constructors, so the derived 'Ord' of the ones before
    -- it is unchanged; the status itself is stored as text rather than by
    -- index
  deriving (Show, Eq, Ord, Generic, Enum, Bounded)

walletPaymentDirectionToText :: WalletPaymentDirection -> Text
walletPaymentDirectionToText Incoming = "incoming"
walletPaymentDirectionToText Outgoing = "outgoing"

walletPaymentDirectionFromText :: Text -> Either Text WalletPaymentDirection
walletPaymentDirectionFromText "incoming" = Right Incoming
walletPaymentDirectionFromText "outgoing" = Right Outgoing
walletPaymentDirectionFromText other      =
  Left $ "WalletPaymentDirection: unknown direction: " <> other

walletPaymentStatusToText :: WalletPaymentStatus -> Text
walletPaymentStatusToText Pending = "pending"
walletPaymentStatusToText Settled = "settled"
walletPaymentStatusToText Failed  = "failed"
walletPaymentStatusToText Expired = "expired"
walletPaymentStatusToText CreationPending = "creation_pending"

walletPaymentStatusFromText :: Text -> Either Text WalletPaymentStatus
walletPaymentStatusFromText "pending"          = Right Pending
walletPaymentStatusFromText "settled"          = Right Settled
walletPaymentStatusFromText "failed"           = Right Failed
walletPaymentStatusFromText "expired"          = Right Expired
walletPaymentStatusFromText "creation_pending" = Right CreationPending
walletPaymentStatusFromText other              =
  Left $ "WalletPaymentStatus: unknown status: " <> other

-- | UniqueWalletPaymentHashPersonDirection: one account records one
-- payment once each way round.
--
-- The hash alone is not the key. An invoice of this service, which one of
-- its accounts pays, is both sides of one hash: the account, which is
-- paid, has the incoming row and the account, which pays, the outgoing
-- one. Nor is the hash with the direction: two accounts may each try to
-- pay the same invoice of another wallet, and the one, which tries
-- second, must not be refused because the first has a row -- lightning
-- itself refuses an invoice, which has been paid, so a second attempt
-- fails there and is refunded.
--
-- That one account can not pay one invoice twice is kept by
-- UniqueWalletPaymentPersonDirectionInvoice, not by this
share [mkPersist sqlSettings, mkMigrate "migrateWalletPayment"] [persistLowerCase|
WalletPayment
  personId PersonId
  direction WalletPaymentDirection
  status WalletPaymentStatus
  amountSats Sats
  feeSats Sats -- what the payment cost on top of its amount, 0 for incoming
  paymentHash PaymentHash Maybe -- the wallet's own name for the invoice, which only the wallet can choose: Nothing until it has answered, so a CreationPending row has none yet
  invoice Bolt11Invoice Maybe -- the invoice itself, which is the wallet's answer as well: Nothing until it has answered
  note Text Maybe
  expiresAt POSIXTime Maybe -- incoming only: when the invoice stops being payable
  creditedAt POSIXTime Maybe -- incoming only: when the balance was credited for it, so that happens exactly once
  madeAtWallet Text Maybe -- which wallet the payment was made at, so one of a wallet used before this one is not taken for a payment this wallet has lost
  unknownSince POSIXTime Maybe -- outgoing only: when the wallet first answered that it does not have this payment, so the wait before giving its sats back is counted from then rather than from when it was made
  checkingId Text Maybe -- outgoing only: LNBits' own name for this attempt, which names the attempt rather than the invoice, so a payment is asked about as the one it is. Nothing where the wallet never answered, or for a row, which predates this
  createdAt POSIXTime
  updatedAt POSIXTime
  UniqueWalletPaymentHashPersonDirection paymentHash personId direction !force -- forced, as the hash can be absent: a row, which is still being created, has no hash yet, and two NULLs do not collide, so an account can have more than one invoice being created at once. A row, which has a hash, is held to the key as it always was
  UniqueWalletPaymentPersonDirectionInvoice personId direction invoice !force -- one account pays one invoice once, whatever two requests race. Forced for the same reason as the key above: an invoice, which is still being created, carries none yet
  deriving Eq Show Generic
|]

-- PersistField instances of the API types live in the service layer, as API
-- types should carry no Persist instances
instance PersistField WalletPaymentDirection where
  toPersistValue = toPersistValue . walletPaymentDirectionToText
  fromPersistValue v = fromPersistValue v >>= walletPaymentDirectionFromText
instance PersistFieldSql WalletPaymentDirection where
  sqlType _ = SqlString

instance PersistField WalletPaymentStatus where
  toPersistValue = toPersistValue . walletPaymentStatusToText
  fromPersistValue v = fromPersistValue v >>= walletPaymentStatusFromText
instance PersistFieldSql WalletPaymentStatus where
  sqlType _ = SqlString

instance PersistField PaymentHash where
  toPersistValue = toPersistValue . unPaymentHash
  fromPersistValue v = fromPersistValue v >>= everifyPaymentHash
instance PersistFieldSql PaymentHash where
  sqlType _ = SqlString

-- a stored invoice is taken as it is, rather than verified again. The API
-- boundary is where a value is checked -- FromJSON and FromHttpApiData both
-- run everifyBolt11Invoice -- and a row is already a fact by the time it is
-- read. Verifying on the way out instead means that tightening the check
-- makes rows, which an earlier build wrote and accepted, undecodable, and a
-- failing fromPersistValue leaves persistent as an exception rather than an
-- error value: the request is answered with a bare 500 carrying no JSON
-- body, and no migration can repair it, as the row is what it is
instance PersistField Bolt11Invoice where
  toPersistValue = toPersistValue . unBolt11Invoice
  fromPersistValue v = Bolt11Invoice <$> fromPersistValue v
instance PersistFieldSql Bolt11Invoice where
  sqlType _ = SqlString
