{-- | Typed wrapper for the ids telegram gives update.
 -
 - Extracted to its own module, as 'TelegramMessageID' is, so the mirror,
 - the config and the models can each name one without importing the other.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Offer.API.V1.TelegramUpdateID
  ( TelegramUpdateID(..)
  , nextTelegramUpdateID
  ) where

import           Data.Proxy                 (Proxy(..))
import           Data.Swagger
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)
import           Servant.API                (FromHttpApiData(..), ToHttpApiData(..))

-- | telegram's own id for one update of the stream telegram hands out.
--
-- A number rather than text, which is how telegram speaks it and how it is
-- stored, so that this carries the same value over the API, in config and
-- in the database as the bare 'Int64' it replaces. Its purpose is the
-- type: a chat id, an update id, a message id and an account id are all
-- 'Int64', and nothing but the name of the argument used to say which of
-- them a function wanted.
newtype TelegramUpdateID = TelegramUpdateID { unTelegramUpdateID :: Int64 }
  deriving (Show, Eq, Ord, Generic, Typeable)

-- | the offset of the next poll: one past the update this names.
--
-- A function rather than a 'Num' instance, which would also allow two
-- update ids to be multiplied: "one past the last one I saw" is the only
-- arithmetic telegram's offset has.
nextTelegramUpdateID :: TelegramUpdateID -> TelegramUpdateID
nextTelegramUpdateID (TelegramUpdateID i) = TelegramUpdateID (i + 1)

-- | serialised as the plain number it wraps, in JSON and in a URL alike:
-- the wrapper is for this service's own types and is not something a
-- client or a config file has to know about
instance ToJSON TelegramUpdateID where
  toJSON (TelegramUpdateID i) = toJSON i
instance FromJSON TelegramUpdateID where
  parseJSON v = TelegramUpdateID <$> parseJSON v
instance ToSchema TelegramUpdateID where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Int64)
instance ToParamSchema TelegramUpdateID where
  toParamSchema _ = toParamSchema (Proxy :: Proxy Int64)
instance FromHttpApiData TelegramUpdateID where
  parseQueryParam raw = TelegramUpdateID <$> parseQueryParam raw
  parseUrlPiece raw = TelegramUpdateID <$> parseUrlPiece raw
instance ToHttpApiData TelegramUpdateID where
  toQueryParam (TelegramUpdateID i) = toQueryParam i

