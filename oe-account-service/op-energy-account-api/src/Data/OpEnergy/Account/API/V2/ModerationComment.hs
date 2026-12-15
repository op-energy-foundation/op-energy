{-- | What a moderator writes down about an action of theirs, so that the
 - action can be answered for afterwards.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.ModerationComment
  ( ModerationComment(..)
  , defaultModerationComment
  , maxModerationCommentLength
  , everifyModerationComment
  ) where

import           Data.Aeson
import           Data.Text                  (Text)
import qualified Data.Text as Text
import           Data.Typeable              (Typeable)
import           GHC.Generics
import           Control.Lens               ((&), (?~))
import           Data.Swagger

-- | why a moderator acted, in their own words
newtype ModerationComment = ModerationComment
  { unModerationComment :: Text
  }
  deriving (Show, Eq, Ord, Generic, Typeable)

defaultModerationComment :: ModerationComment
defaultModerationComment =
  ModerationComment "spamming the trade chat after a warning"

-- | the longest comment the log will take, the same bound a @Note@
-- carries. The column is unbounded, so without it one call writes a row as
-- large as it was sent
maxModerationCommentLength :: Int
maxModerationCommentLength = 500

-- | checks a comment. 'FromJSON' goes through it, so an unchecked comment
-- can not enter the service through the API. Blank is refused: the field
-- it arrives in is a 'Maybe'
everifyModerationComment :: Text -> Either Text ModerationComment
everifyModerationComment raw
  | Text.length raw > maxModerationCommentLength =
      Left "everifyModerationComment: comment is longer than allowed"
  | Text.null (Text.strip raw) =
      Left "everifyModerationComment: comment is blank"
  | otherwise = Right (ModerationComment raw)

instance ToJSON ModerationComment where
  toJSON = toJSON . unModerationComment
instance FromJSON ModerationComment where
  parseJSON = withText "ModerationComment"
    $ either (fail . Text.unpack) pure . everifyModerationComment
instance ToSchema ModerationComment where
  declareNamedSchema _ =
    pure $ NamedSchema (Just "ModerationComment") $ mempty
    & type_ ?~ SwaggerString
    & description ?~
      ( "why a moderator acted, in their own words, at most "
     <> Text.pack (show maxModerationCommentLength) <> " characters"
      )
    & example ?~ toJSON defaultModerationComment
