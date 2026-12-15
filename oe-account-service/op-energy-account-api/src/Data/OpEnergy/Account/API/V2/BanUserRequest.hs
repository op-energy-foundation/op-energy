{-- | Body of the ban call: why the account is being banned.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.BanUserRequest
  ( BanUserRequest(..)
  , defaultBanUserRequest
  ) where

import           Data.Swagger
import           Control.Lens
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson

import           Data.OpEnergy.Account.API.V2.ModerationComment
                 ( ModerationComment
                 , defaultModerationComment
                 )

-- | what a moderator says about a ban of theirs
data BanUserRequest = BanUserRequest
  { comment :: Maybe ModerationComment
    -- ^ recorded in the moderation log beside the ban. A 'Maybe', so an
    -- account can be banned before its reason is written out
  }
  deriving (Show, Generic, Typeable)

defaultBanUserRequest :: BanUserRequest
defaultBanUserRequest = BanUserRequest (Just defaultModerationComment)

instance ToJSON BanUserRequest
-- | written out, as @WhoAmIResult@ is: a body without @comment@ is one
-- this endpoint takes, so @{}@ bans without one
instance FromJSON BanUserRequest where
  parseJSON = withObject "BanUserRequest" $ \v -> BanUserRequest
    <$> v .:? "comment"
instance ToSchema BanUserRequest where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "BanUserRequest schema"
    & mapped.schema.example ?~ toJSON defaultBanUserRequest
