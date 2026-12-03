{-- | How many notifications of an account have not been read.
 -
 - Its own endpoint, and its own small answer, because this is what the
 - frontend asks for on a timer when its websocket is not connected. The
 - full page carries the same number, so a client, which has just read a
 - page, does not need this as well.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.UnreadCountResult
  ( UnreadCountResult(..)
  , defaultUnreadCountResult
  ) where

import           Data.Aeson
import           Data.Swagger
import           Control.Lens
import           Data.Typeable              (Typeable)
import           Data.Word                  (Word64)
import           GHC.Generics

-- | unread notifications of the authenticated account
data UnreadCountResult = UnreadCountResult
  { unreadCount :: Word64
  }
  deriving (Show, Generic, Typeable)

defaultUnreadCountResult :: UnreadCountResult
defaultUnreadCountResult = UnreadCountResult 3

instance ToJSON UnreadCountResult
instance FromJSON UnreadCountResult
instance ToSchema UnreadCountResult where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "UnreadCountResult schema"
    & mapped.schema.example ?~ toJSON defaultUnreadCountResult
