{-- | Typed wrapper for the id telegram gives an account.
 -
 - Extracted to its own module, as 'TelegramMessageID' is, so the feed, the
 - link and a moderator's ban can each name one without importing one
 - another.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Offer.API.V1.TelegramUserID
  ( TelegramUserID(..)
  , everifyTelegramUserID
  , defaultTelegramUserID
  ) where

import           Data.Proxy                 (Proxy(..))
import           Data.Swagger
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)
import           Data.Text                  (Text)
import           Servant.API
                 ( FromHttpApiData(..)
                 , ToHttpApiData(..)
                 )

-- | telegram's own id for an account: what the mirror records as the sender
-- of a message and what a moderator's ban names.
--
-- Held as the number telegram speaks, rather than as the text 'OfferID' and
-- 'TelegramMessageID' use, because the field this replaces was already a
-- bare number on the wire and a client reads it as one.
--
-- The point of the wrapper is the type: a chat id and an update id are
-- 'Int64' too, and before this nothing but the name of an argument said
-- which of them a function wanted.
newtype TelegramUserID = TelegramUserID { unTelegramUserID :: Int64 }
  deriving (Eq, Ord, Generic, Typeable)

-- | shown as the bare number, which is what a log line of one reads as.
-- Derived, it would print the constructor and the field name.
instance Show TelegramUserID where
  show (TelegramUserID i) = show i

-- | the id telegram would recognise, or the reason it is not one.
--
-- telegram numbers accounts from one upward, so nothing it ever issued is
-- named by zero or by a negative.
--
-- Applied to what a caller supplies, in 'FromHttpApiData', and not to what
-- this service reads back: see the JSON instances below.
--
-- Example:
--
-- > everifyTelegramUserID 775566 -- Right (TelegramUserID 775566)
-- > everifyTelegramUserID 0 -- Left "..."
-- > everifyTelegramUserID (-1) -- Left "..."
everifyTelegramUserID :: Int64 -> Either Text TelegramUserID
everifyTelegramUserID raw
  | raw > 0 = Right $! TelegramUserID raw
  | otherwise = Left
      "TelegramUserID: telegram numbers its accounts from one, so this is\
      \ not one"

-- | carried as the plain number it wraps, in JSON and in a URL alike: the
-- wrapper is this service's own and is not something a client has to know
-- about.
--
-- The JSON instances take whatever number they are given. This type is the
-- sender of a mirrored message as well as the subject of a ban, and the
-- mirror records the sender telegram named without a second opinion, so a
-- verifying 'FromJSON' would refuse a feed this service itself had served.
-- The verification belongs where a caller's own input arrives, which is
-- 'FromHttpApiData' below.
instance ToJSON TelegramUserID where
  toJSON (TelegramUserID i) = toJSON i
instance FromJSON TelegramUserID where
  parseJSON v = TelegramUserID <$> parseJSON v
instance ToSchema TelegramUserID where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Int64)
instance ToParamSchema TelegramUserID where
  toParamSchema _ = toParamSchema (Proxy :: Proxy Int64)
-- | a path or query, which a caller wrote, so it is verified here: an id,
-- which names no account, is refused where it arrives rather than reaching
-- telegram and coming back as a refusal, which reads as the bot not being
-- allowed to ban
instance FromHttpApiData TelegramUserID where
  parseQueryParam raw = parseQueryParam raw >>= everifyTelegramUserID
  parseUrlPiece raw = parseUrlPiece raw >>= everifyTelegramUserID
instance ToHttpApiData TelegramUserID where
  toQueryParam (TelegramUserID i) = toQueryParam i

defaultTelegramUserID :: TelegramUserID
defaultTelegramUserID = TelegramUserID 775566
