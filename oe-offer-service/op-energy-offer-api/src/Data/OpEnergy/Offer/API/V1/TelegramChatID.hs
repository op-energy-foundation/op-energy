{-- | Typed wrapper for the ids telegram gives chat.
 -
 - Extracted to its own module, as 'TelegramMessageID' is, so the mirror,
 - the config and the models can each name one without importing the other.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Offer.API.V1.TelegramChatID
  ( TelegramChatID(..)
  ) where

import           Data.Proxy                 (Proxy(..))
import           Data.Swagger
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)
import           Servant.API                (FromHttpApiData(..), ToHttpApiData(..))

-- | telegram's own id for a group, which telegram numbers with a negative id.
--
-- A number rather than text, which is how telegram speaks it and how it is
-- stored, so that this carries the same value over the API, in config and
-- in the database as the bare 'Int64' it replaces. Its purpose is the
-- type: a chat id, an update id, a message id and an account id are all
-- 'Int64', and nothing but the name of the argument used to say which of
-- them a function wanted.
newtype TelegramChatID = TelegramChatID { unTelegramChatID :: Int64 }
  deriving (Show, Eq, Ord, Generic, Typeable)

-- | serialised as the plain number it wraps, in JSON and in a URL alike:
-- the wrapper is for this service's own types and is not something a
-- client or a config file has to know about
instance ToJSON TelegramChatID where
  toJSON (TelegramChatID i) = toJSON i
instance FromJSON TelegramChatID where
  parseJSON v = TelegramChatID <$> parseJSON v
instance ToSchema TelegramChatID where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Int64)
instance ToParamSchema TelegramChatID where
  toParamSchema _ = toParamSchema (Proxy :: Proxy Int64)
instance FromHttpApiData TelegramChatID where
  parseQueryParam raw = TelegramChatID <$> parseQueryParam raw
  parseUrlPiece raw = TelegramChatID <$> parseUrlPiece raw
instance ToHttpApiData TelegramChatID where
  toQueryParam (TelegramChatID i) = toQueryParam i

