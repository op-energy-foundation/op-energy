{-- | What the internal endpoint answers when it has notified an account:
 - the row it wrote, as a client reads it.
 -
 - The whole row rather than its identifier, because the caller announces
 - it over its websocket: sending what came back means a client is shown
 - the notification, which was stored, rather than one the caller built a
 - second time from the same parts and a clock of its own.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.CreateNotificationResult
  ( CreateNotificationResult(..)
  , defaultCreateNotificationResult
  ) where

import           Data.Aeson
import           Data.Swagger
import           Control.Lens
import           Data.Typeable              (Typeable)
import           GHC.Generics

import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 , defaultNotificationInfo
                 )

-- | result of the internal/notifications API call
data CreateNotificationResult = CreateNotificationResult
  { notification :: NotificationInfo
  }
  deriving (Show, Generic, Typeable)

defaultCreateNotificationResult :: CreateNotificationResult
defaultCreateNotificationResult =
  CreateNotificationResult defaultNotificationInfo

instance ToJSON CreateNotificationResult
instance FromJSON CreateNotificationResult
instance ToSchema CreateNotificationResult where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "CreateNotificationResult schema"
    & mapped.schema.example ?~ toJSON defaultCreateNotificationResult
