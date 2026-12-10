{-- | One line of an account's wallet history.
 -
 - The record fields are spelled as the JSON names them, so no label
 - modifier is needed. The names are unprefixed and common -- "id" shadows
 - Prelude's -- so this module holds this one type only, hides the Prelude
 - name, and is meant to be imported qualified by anything, which names a
 - field of it.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.WalletTransaction
  ( WalletTransaction(..)
  , defaultWalletTransaction
  ) where

-- the field below is named "id" because that is the JSON name; Prelude's
-- id is hidden so the name is free
import           Prelude hiding (id)

import           Data.Swagger
import           Control.Lens
import           GHC.Generics
import           Data.Aeson
import           Data.Default
import           Data.Int (Int64)
import           Data.Time.Clock.POSIX (POSIXTime)
import           Data.Typeable (Typeable)

import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.LedgerReason
                 ( LedgerReason(..), defaultLedgerReason
                 )
import           Data.OpEnergy.Account.API.V2.LedgerReference
                 ( LedgerReference, defaultLedgerReference
                 )
import           Data.OpEnergy.Account.API.V2.WalletTransactionId
                 ( WalletTransactionId, defaultWalletTransactionId
                 )

-- | one change of an account's balance, as its owner sees it
data WalletTransaction = WalletTransaction
  { id :: WalletTransactionId
  , amountSats :: Int64
    -- ^ signed: negative when the balance went down. Sats itself is
    -- unsigned, as a balance can not be negative, so a change carries its
    -- own sign here
  , reason :: LedgerReason
  , balanceAfter :: Sats
  , reference :: Maybe LedgerReference
    -- ^ what the change relates to, eg "offer:42"
  , createdAt :: POSIXTime
  }
  deriving (Show, Generic, Typeable)

defaultWalletTransaction :: WalletTransaction
defaultWalletTransaction = WalletTransaction
  { id = defaultWalletTransactionId
  , amountSats = -5000
  , reason = defaultLedgerReason
  , balanceAfter = Sats 295000
  , reference = Just defaultLedgerReference
  , createdAt = 1790000000
  }

instance Default WalletTransaction where
  def = defaultWalletTransaction

instance ToJSON WalletTransaction where
  toJSON = genericToJSON defaultOptions
  toEncoding = genericToEncoding defaultOptions
instance FromJSON WalletTransaction where
  parseJSON = genericParseJSON defaultOptions
instance ToSchema WalletTransaction where
  declareNamedSchema proxy = genericDeclareNamedSchema
    defaultSchemaOptions
    proxy
    & mapped.schema.description ?~ "WalletTransaction schema"
    & mapped.schema.example ?~ toJSON defaultWalletTransaction
