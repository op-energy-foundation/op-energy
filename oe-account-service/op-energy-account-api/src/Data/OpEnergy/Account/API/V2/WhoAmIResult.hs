{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE DuplicateRecordFields      #-}
module Data.OpEnergy.Account.API.V2.WhoAmIResult
  ( WhoAmIResult(..)
  , defaultWhoAmIResult
  ) where

import           Data.Swagger
import           Control.Lens
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson

import           Data.OpEnergy.Account.API.V1.Account
                 ( Person, DisplayName, defaultDisplayName
                 )
import           Data.OpEnergy.Account.API.V1.UUID
                 ( UUID, defaultUUID
                 )
import           Data.OpEnergy.Account.API.V1.Sats
                 ( Sats(..)
                 )
import           Data.OpEnergy.Account.API.V2.PersonRole
                 ( PersonRole
                 , defaultPersonRole
                 )

-- | resolves an account token to the account's stable cross-service
-- identity (personUUID), current display name, current sandbox wallet
-- balance, and what the account is allowed to do
data WhoAmIResult = WhoAmIResult
  { personUUID   :: UUID Person
  , displayName  :: DisplayName
  , balance      :: Sats
  , role         :: Maybe PersonRole
    -- ^ what this account may do beyond acting for itself. A 'Maybe'
    -- because the two services restart one after the other; a caller reads
    -- 'Nothing' as granting nothing
  }
  deriving (Show, Generic, Typeable)

defaultWhoAmIResult :: WhoAmIResult
defaultWhoAmIResult =
  WhoAmIResult defaultUUID defaultDisplayName (Sats 300000)
    (Just defaultPersonRole)

instance ToJSON WhoAmIResult
-- | written out, so that @role@ being optional is stated here rather than
-- resting on the generic instance's treatment of a 'Maybe' field
instance FromJSON WhoAmIResult where
  parseJSON = withObject "WhoAmIResult" $ \v -> WhoAmIResult
    <$> v .: "personUUID"
    <*> v .: "displayName"
    <*> v .: "balance"
    <*> v .:? "role"
instance ToSchema WhoAmIResult where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "WhoAmIResult schema"
    & mapped.schema.example ?~ toJSON defaultWhoAmIResult
