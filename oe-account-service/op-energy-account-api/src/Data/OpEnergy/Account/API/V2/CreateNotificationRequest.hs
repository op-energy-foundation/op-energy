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
import           Data.Aeson.Types           (Parser)
import           Data.Swagger
import           Control.Lens
import           Data.Text                  (Text)
import           Data.Char (isControl, isSpace)
import qualified Data.Text as Text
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

-- | the longest a title and a body may be. A notification is a sentence
-- shown in a list, not a document, and these are stored and handed
-- straight back to a browser
maxTitleLength, maxBodyLength :: Int
maxTitleLength = 200
maxBodyLength = 2000

-- | a link is a route of the frontend and is rendered as one, so it has
-- to be a path of this site and not somewhere else: without this a caller
-- could put an absolute URL in it and have the app link to another site.
--
-- Beginning with a slash is not enough on its own. A browser normalises a
-- backslash to a slash and drops tabs and newlines before it resolves a
-- URL, so "/\outside.example/path" and a slash followed by a tab and
-- another slash both end up as protocol-relative URLs pointing somewhere
-- else. Those spellings are refused here with the plain "//" one
everifyNotificationLink :: Text -> Either Text Text
everifyNotificationLink raw
  | Text.null raw = Left "link: must not be empty"
  | not (Text.isPrefixOf "/" raw) = Left "link: must be a path, beginning /"
  -- "//host" is a protocol-relative URL, which leaves this site
  | Text.isPrefixOf "//" raw = Left "link: must not be protocol-relative"
  -- and so is "/\host": a browser reads a backslash in a URL as a
  -- slash, so the prefix above is not the only spelling of it
  | Text.any (== '\\') raw = Left "link: must not contain a backslash"
  -- a tab, a newline or a carriage return is dropped from a URL before it
  -- is resolved, so "/<tab>/host" is read as "//host" as well. Refused
  -- rather than stripped: a link, which has to be rewritten to be safe,
  -- is not a route of this frontend to begin with
  | Text.any isForbidden raw =
      Left "link: must not contain whitespace or control characters"
  | Text.length raw > 200 = Left "link: too long"
  | otherwise = Right raw
  where
    isForbidden c = isSpace c || isControl c

everifyBounded :: Text -> Int -> Text -> Either Text Text
everifyBounded what limit raw
  | Text.null raw = Left (what <> ": must not be empty")
  | Text.length raw > limit = Left (what <> ": too long")
  | otherwise = Right raw

-- | checked as it is read, as the standards require of anything, which
-- arrives from outside: a caller is another service, but the text it
-- sends is stored and shown to an account, and the link is followed
instance ToJSON CreateNotificationRequest
instance FromJSON CreateNotificationRequest where
  parseJSON = withObject "CreateNotificationRequest" $ \v -> do
    personUUIDV <- v .: "personUUID"
    kindV <- v .: "kind"
    titleV <- v .: "title" >>= orFail . everifyBounded "title" maxTitleLength
    bodyV <- v .: "body" >>= orFail . everifyBounded "body" maxBodyLength
    mlink <- v .:? "link"
    linkV <- traverse (orFail . everifyNotificationLink) mlink
    mreference <- v .:? "reference"
    referenceV <- traverse (orFail . everifyBounded "reference" 200) mreference
    return $! CreateNotificationRequest
      { personUUID = personUUIDV
      , kind = kindV
      , title = titleV
      , body = bodyV
      , link = linkV
      , reference = referenceV
      }
    where
      orFail :: Either Text a -> Parser a
      orFail = either (fail . Text.unpack) pure
instance ToSchema CreateNotificationRequest where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "CreateNotificationRequest schema"
    & mapped.schema.example ?~ toJSON defaultCreateNotificationRequest
