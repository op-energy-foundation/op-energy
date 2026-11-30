{-- | What the internal endpoint answers when it has notified an account:
 - the notification it wrote, so a caller can name it in its log when it
 - later has to explain what an account was told.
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

import           Data.OpEnergy.Account.API.V1.UUID (UUID, defaultUUID)
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )

-- | result of the internal/notifications API call
data CreateNotificationResult = CreateNotificationResult
  { uuid :: UUID NotificationInfo
  }
  deriving (Show, Generic, Typeable)

defaultCreateNotificationResult :: CreateNotificationResult
defaultCreateNotificationResult = CreateNotificationResult defaultUUID

instance ToJSON CreateNotificationResult
instance FromJSON CreateNotificationResult
instance ToSchema CreateNotificationResult where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "CreateNotificationResult schema"
    & mapped.schema.example ?~ toJSON defaultCreateNotificationResult
