{-- | Body of the internal endpoint, which another service notifies an
 - account with.
 -
 - One account per call, as the balance endpoints beside it take one: a
 - settlement, which tells a winner and a loser different things, makes two
 - calls, and each either lands or is logged and dropped without taking the
 - other with it.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.CreateNotificationRequest
  ( CreateNotificationRequest(..)
  , defaultCreateNotificationRequest
  ) where

import           Data.Aeson
import           Data.Swagger
import           Control.Lens
import           Data.Text                  (Text)
import           Data.Typeable              (Typeable)
import           GHC.Generics

import           Data.OpEnergy.Account.API.V1.Account (Person)
import           Data.OpEnergy.Account.API.V1.UUID (UUID, defaultUUID)
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 , defaultNotificationKind
                 )

-- | body of the internal/notifications API call
data CreateNotificationRequest = CreateNotificationRequest
  { personUUID :: UUID Person
    -- ^ the account to notify. The calling service knows accounts by UUID
    -- and not by this service's key, as the two keep separate databases
  , kind :: NotificationKind
  , title :: Text
  , body :: Text
  , link :: Maybe Text
    -- ^ where in the frontend this is about, when there is somewhere to go
  , reference :: Maybe Text
    -- ^ the record it is about, eg "offer:42" or "contract:17"
  }
  deriving (Show, Generic, Typeable)

defaultCreateNotificationRequest :: CreateNotificationRequest
defaultCreateNotificationRequest = CreateNotificationRequest
  { personUUID = defaultUUID
  , kind = defaultNotificationKind
  , title = "Offer accepted!"
  , body = "alice accepted your offer for block 880500. Trade is now live."
  , link = Just "/trades/17"
  , reference = Just "contract:17"
  }

instance ToJSON CreateNotificationRequest
instance FromJSON CreateNotificationRequest
instance ToSchema CreateNotificationRequest where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "CreateNotificationRequest schema"
    & mapped.schema.example ?~ toJSON defaultCreateNotificationRequest
