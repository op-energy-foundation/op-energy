{-- | Typed wrapper for the ids telegram gives accounts.
 -
 - Extracted to its own module, as 'TelegramMessageID' is, so the feed, the
 - link and a moderator's ban can each name one without importing the
 - other.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Offer.API.V1.TelegramUserID
  ( TelegramUserID(..)
  ) where

import           Data.Proxy                 (Proxy(..))
import           Data.Swagger
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)
import           Servant.API                (FromHttpApiData(..), ToHttpApiData(..))

-- | telegram's own id for an account: what the mirror records as the sender
-- of a message and what a moderator's ban names.
--
-- A number rather than text, which is how telegram speaks it and how it is
-- stored, so that this carries the same value over the API and in the
-- database as the bare 'Int64' it replaces. Its purpose is the type: a
-- chat id and a message id are 'Int64' too, and nothing but the name of
-- the argument used to say which of them a function wanted.
newtype TelegramUserID = TelegramUserID { unTelegramUserID :: Int64 }
  deriving (Show, Eq, Ord, Generic, Typeable)

-- | serialised as the plain number it wraps, in JSON and in a URL alike:
-- the wrapper is for this service's own types and is not something a
-- client has to know about
instance ToJSON TelegramUserID where
  toJSON (TelegramUserID i) = toJSON i
instance FromJSON TelegramUserID where
  parseJSON v = TelegramUserID <$> parseJSON v
instance ToSchema TelegramUserID where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Int64)
instance ToParamSchema TelegramUserID where
  toParamSchema _ = toParamSchema (Proxy :: Proxy Int64)
instance FromHttpApiData TelegramUserID where
  parseQueryParam raw = TelegramUserID <$> parseQueryParam raw
  parseUrlPiece raw = TelegramUserID <$> parseUrlPiece raw
instance ToHttpApiData TelegramUserID where
  toQueryParam (TelegramUserID i) = toQueryParam i

