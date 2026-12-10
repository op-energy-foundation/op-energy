{-- | Typed wrapper for the id telegram gives a chat.
 -
 - Extracted to its own module, as 'TelegramMessageID' is, so the mirror,
 - the config and the models can each name one without importing one
 - another.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
module Data.OpEnergy.Offer.API.V1.TelegramChatID
  ( TelegramChatID(..)
  ) where

import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)

-- | telegram's own id for a chat: the group the trade chat mirrors, or the
-- one to one conversation somebody presses Start in. A group's id is
-- negative and a conversation's is positive, so the sign is what tells
-- them apart.
--
-- Held as the number telegram speaks, which is also what the deployment
-- writes in TELEGRAM_CHAT_ID and what the database stores, so this carries
-- the same value everywhere the bare 'Int64' it replaces did.
--
-- The point of the wrapper is the type: an update id and an account id are
-- 'Int64' too, and before this nothing but the name of an argument said
-- which of them a function wanted.
newtype TelegramChatID = TelegramChatID { unTelegramChatID :: Int64 }
  deriving (Eq, Ord, Generic, Typeable)

-- | shown as the bare number, which is what a log line of one reads as.
-- Derived, it would print the constructor and the field name.
instance Show TelegramChatID where
  show (TelegramChatID i) = show i

-- | read from the config file and written to telegram's own requests as
-- the plain number it wraps. There is no schema or URL instance: no
-- endpoint takes a chat id, and an unused one would be a trap for whoever
-- first wrote a route, which did.
instance ToJSON TelegramChatID where
  toJSON (TelegramChatID i) = toJSON i
instance FromJSON TelegramChatID where
  parseJSON v = TelegramChatID <$> parseJSON v
