{-- | Typed wrapper for the ids telegram gives the messages of a group.
 -
 - Extracted to its own module, as 'OfferID' is, so the feed and the message
 - can each name one without importing the other.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Offer.API.V1.TelegramMessageID
  ( TelegramMessageID(..)
  , everifyTelegramMessageID
  , telegramMessageIDNumber
  , telegramMessageNumber
  , defaultTelegramMessageID
  ) where

import           Data.Swagger
import           Control.Lens               ((&), (?~))
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)
import           Data.Text                  (Text)
import qualified Data.Text as Text
import           Servant.API                (FromHttpApiData(..), ToHttpApiData(..))
import           Text.Read                  (readMaybe)

-- | telegram's own id for a message, which is what a moderator's delete
-- names. Held as text, as 'OfferID' and every other id of this API is, so a
-- client never has to care what a given service numbers things with.
newtype TelegramMessageID = TelegramMessageID { unTelegramMessageID :: Text }
  deriving (Show, Eq, Generic, Typeable)

-- | the number telegram would recognise, or the reason it is not one.
--
-- The text of a 'TelegramMessageID' has been verified on the way in, so a
-- handler, which has one, can take the number out of it without a second
-- opinion about what to do when it is not a number.
--
-- Example:
--
-- > everifyTelegramMessageID "4211" -- Right (TelegramMessageID "4211")
-- > everifyTelegramMessageID "4211x" -- Left "..."
-- > everifyTelegramMessageID "0" -- Left "..."
-- > everifyTelegramMessageID "-1" -- Left "..."
everifyTelegramMessageID :: Text -> Either Text TelegramMessageID
everifyTelegramMessageID raw = case telegramMessageNumber raw of
  Nothing -> Left notANumber
  Just _ -> Right $! TelegramMessageID raw
  where
    notANumber =
      "TelegramMessageID: telegram numbers its messages from one, so this\
      \ is not one"

-- | the one place the text of a message id is turned into a number.
--
-- Read as an 'Integer' and then checked against the bounds of an 'Int64',
-- rather than read as an 'Int64' directly: that reading wraps instead of
-- refusing, so a number past the top of an 'Int64' comes back as an
-- unrelated small one -- "18446744073709555827" reads as 4211 -- and a
-- delete asked for under a number telegram could never have used would
-- remove message 4211 instead of being refused.
--
-- telegram numbers from one upward, so nothing it ever sent is named by
-- zero or by a negative. Refused here rather than carried: an id, which
-- names no message, reaches telegram and comes back as a refusal, which
-- reads as a message too old to delete -- a different thing entirely.
telegramMessageNumber :: Text -> Maybe Int64
telegramMessageNumber raw
  -- the length first, before anything is read as a number. This is a
  -- query parameter of the feed, which anybody may call, and an Integer
  -- is arbitrary precision: a megabyte of digits would otherwise be read
  -- in full, and the number built from it held, just to be refused for
  -- being too large. No id telegram ever issues is longer than an Int64
  -- can be written, so the bound costs nothing real: it also refuses an
  -- id padded with leading zeros past that length, and nothing, which
  -- produces one of these, writes them that way
  | Text.length raw > maxDigits = Nothing
  | otherwise = case readMaybe (Text.unpack raw) :: Maybe Integer of
      Just n
        | n > 0 && n <= fromIntegral (maxBound :: Int64) ->
            Just $! fromIntegral n
      _ -> Nothing
  where
    maxDigits = length (show (maxBound :: Int64))

-- | the id as the number telegram speaks in, where it is one.
--
-- Every id, which arrived over the API, has been through
-- 'everifyTelegramMessageID', so this answers 'Just' for all of them. It
-- is a 'Maybe' rather than a plain 'Int64' because the constructor is
-- exported -- the mirror builds ids from telegram's own numbers -- and a
-- fallback number here would quietly name whatever message it happened to
-- pick.
telegramMessageIDNumber :: TelegramMessageID -> Maybe Int64
telegramMessageIDNumber (TelegramMessageID raw) = telegramMessageNumber raw

instance ToJSON TelegramMessageID where
  toJSON (TelegramMessageID t) = toJSON t
-- deserialisation verifies, so an id, which no message could have, is
-- refused where it arrives rather than where it is used
instance FromJSON TelegramMessageID where
  parseJSON = withText "TelegramMessageID"
    $ either (fail . Text.unpack) pure . everifyTelegramMessageID
instance ToSchema TelegramMessageID where
  declareNamedSchema _ = pure $ NamedSchema (Just "TelegramMessageID") $ mempty
    & type_ ?~ SwaggerString
    & example ?~ toJSON defaultTelegramMessageID
instance ToParamSchema TelegramMessageID where
  toParamSchema _ = mempty
    & type_ ?~ SwaggerString
instance FromHttpApiData TelegramMessageID where
  parseQueryParam = everifyTelegramMessageID
  parseUrlPiece = everifyTelegramMessageID
instance ToHttpApiData TelegramMessageID where
  toQueryParam (TelegramMessageID t) = t

defaultTelegramMessageID :: TelegramMessageID
defaultTelegramMessageID = TelegramMessageID "4211"
