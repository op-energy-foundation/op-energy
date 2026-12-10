{-- | Typed wrapper for the id telegram gives an update.
 -
 - Extracted to its own module, as 'TelegramMessageID' is, so the mirror
 - and the poll state can each name one without importing one another.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
module Data.OpEnergy.Offer.API.V1.TelegramUpdateID
  ( TelegramUpdateID(..)
  , nextTelegramUpdateID
  ) where

import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)

-- | telegram's own id for one update of the stream it hands out: what the
-- mirror records as the update a row was first written from, and what the
-- next poll's offset is worked out from.
--
-- Held as the number telegram speaks, which is also what the database
-- stores, so this carries the same value as the bare 'Int64' it replaces.
--
-- The point of the wrapper is the type: a chat id and an account id are
-- 'Int64' too, and before this nothing but the name of an argument said
-- which of them a function wanted.
newtype TelegramUpdateID = TelegramUpdateID { unTelegramUpdateID :: Int64 }
  deriving (Eq, Ord, Generic, Typeable)

-- | shown as the bare number, which is what a log line of one reads as.
-- Derived, it would print the constructor and the field name.
instance Show TelegramUpdateID where
  show (TelegramUpdateID i) = show i

-- | read from telegram's answer as the plain number it wraps. There is no
-- schema or URL instance: no endpoint takes an update id, and an unused
-- one would be a trap for whoever first wrote a route, which did.
instance ToJSON TelegramUpdateID where
  toJSON (TelegramUpdateID i) = toJSON i
instance FromJSON TelegramUpdateID where
  parseJSON v = TelegramUpdateID <$> parseJSON v

-- | the offset of the next poll: one past the update this id names.
--
-- A function of its own rather than an instance: 'Num' would also allow
-- two update ids to be multiplied, and 'Enum' would allow a range of them
-- to be built, where "one past the last one I saw" is the only arithmetic
-- telegram's offset has.
--
-- At 'maxBound' this wraps to a negative, which telegram reads as "the
-- last few updates" rather than refusing. Unreachable in practice --
-- telegram's update ids are around a billion -- so it is left to wrap
-- rather than guarded.
nextTelegramUpdateID :: TelegramUpdateID -> TelegramUpdateID
nextTelegramUpdateID (TelegramUpdateID i) = TelegramUpdateID (i + 1)
