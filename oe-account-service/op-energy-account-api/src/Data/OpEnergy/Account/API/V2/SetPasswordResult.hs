{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE DuplicateRecordFields      #-}
module Data.OpEnergy.Account.API.V2.SetPasswordResult
  ( SetPasswordResult(..)
  , defaultSetPasswordResult
  ) where

import           Data.Typeable (Typeable)
import           GHC.Generics (Generic)
import           Data.Aeson (ToJSON, FromJSON, toJSON)
import           Data.Swagger
                 ( ToSchema(..), genericDeclareNamedSchema
                 , defaultSchemaOptions, description, example, schema
                 )
import           Control.Lens ((&), (?~), mapped)

import           Data.OpEnergy.Account.API.V1.Account
                 ( AccountToken
                 , defaultAccountToken
                 )

-- | result of the 'password' API call
--
-- Setting a password revokes every account token the account holds, which
-- includes the one the caller used to ask. The replacement is answered here
-- rather than left to a second call, so the caller is not signed out by
-- securing its own account: it stores this token and carries on, while the
-- account's other devices are signed out, which is the point.
data SetPasswordResult = SetPasswordResult
  { accountToken :: AccountToken
    -- ^ replaces the token the caller sent, which this call has revoked
  }
  deriving (Show, Generic, Typeable)

defaultSetPasswordResult :: SetPasswordResult
defaultSetPasswordResult = SetPasswordResult defaultAccountToken

instance ToJSON SetPasswordResult
instance FromJSON SetPasswordResult
instance ToSchema SetPasswordResult where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "SetPasswordResult schema"
    & mapped.schema.example ?~ toJSON defaultSetPasswordResult
