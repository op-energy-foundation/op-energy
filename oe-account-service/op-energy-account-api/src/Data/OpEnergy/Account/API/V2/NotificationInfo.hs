{-- | One notification, as a client reads it.
 -
 - The identifier is a UUID of the row rather than its key. The key is a
 - sequence shared by every account, so from the gap between two of its own
 - notifications an account could read how many every other account had
 - been sent in between, which is a platform-wide activity oracle. The same
 - reasoning the wallet history's opaque identifier is built on -- except
 - that this one is looked up again when a notification is marked read, so
 - it is a stored random value rather than a hash, which nothing can
 - reverse.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.NotificationInfo
  ( NotificationInfo(..)
  , defaultNotificationInfo
  ) where

import           Data.Aeson
import           Data.Swagger
import           Control.Lens
import           Data.Text                  (Text)
import           Data.Time.Clock.POSIX      (POSIXTime)
import           Data.Typeable              (Typeable)
import           GHC.Generics

import           Data.OpEnergy.Account.API.V1.UUID (UUID(..), defaultUUID)
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 , defaultNotificationKind
                 )

-- | one notification of the authenticated account
data NotificationInfo = NotificationInfo
  { uuid :: UUID NotificationInfo
    -- ^ identifies this notification when it is marked read
  , kind :: NotificationKind
    -- ^ what happened, which the frontend renders an icon and a label from
  , title :: Text
  , body :: Text
  , link :: Maybe Text
    -- ^ where in the frontend this is about, eg \"\/trades\/17\", when
    -- there is somewhere to go
  , reference :: Maybe Text
    -- ^ the record it is about, eg \"offer:42\" or \"contract:17\", in the
    -- same shape a ledger entry's reference uses
  , readAt :: Maybe POSIXTime
    -- ^ when it was read, and 'Nothing' while it has not been
  , createdAt :: POSIXTime
  }
  deriving (Eq, Show, Generic, Typeable)

defaultNotificationInfo :: NotificationInfo
defaultNotificationInfo = NotificationInfo
  { uuid = defaultUUID
  , kind = defaultNotificationKind
  , title = "Welcome to Op Energy!"
  , body = "Your account is ready. Start exploring offers or create your own."
  , link = Nothing
  , reference = Nothing
  , readAt = Nothing
  , createdAt = 1735689600
  }

instance ToJSON NotificationInfo
instance FromJSON NotificationInfo
instance ToSchema NotificationInfo where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "NotificationInfo schema"
    & mapped.schema.example ?~ toJSON defaultNotificationInfo
