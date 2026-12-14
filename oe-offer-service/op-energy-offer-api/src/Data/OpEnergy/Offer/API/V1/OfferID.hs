{-- | Typed wrapper for offer identifiers.
 -
 - Extracted to its own module to avoid import cycles between
 - 'OfferInfo' and 'ContractInfo'.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE PatternGuards              #-}
module Data.OpEnergy.Offer.API.V1.OfferID
  ( OfferID(..)
  , defaultOfferID
  , everifyOfferID
  , maxOfferID
  ) where

import           Data.Swagger
import           Control.Lens               ((&), (?~))
import           GHC.Generics
import           Data.Typeable              (Typeable)
import           Data.Aeson
import           Data.Int                   (Int64)
import           Data.Text                  (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import           Servant.API                (FromHttpApiData(..), ToHttpApiData(..))

-- | typed wrapper for offer identifiers
newtype OfferID = OfferID { unOfferID :: Text }
  deriving (Show, Eq, Generic, Typeable)
instance ToJSON OfferID where
  toJSON (OfferID t) = toJSON t

-- | the largest number an offer id can carry: the key of the row it names
-- is a 64-bit integer, so a larger one names no offer however well shaped
-- it is, and is refused where the id is read rather than carried as far as
-- the query.
--
-- Read as an 'Integer', which is unbounded, so that a number past the
-- bound is compared rather than silently wrapped into range first.
maxOfferID :: Integer
maxOfferID = toInteger (maxBound :: Int64)

-- | the shape of an offer id: digits only, at least 1, and no larger than
-- 'maxOfferID'.
--
-- An id, which is too large, is told so in its own words: it is a positive
-- integer, so the answer every other refusal gives would deny what it
-- plainly is and leave the caller with nothing to correct
everifyOfferID :: Text -> Either Text OfferID
everifyOfferID t = case TR.decimal t of
  Right (n, rest)
    | T.null rest, (n :: Integer) > 0, n <= maxOfferID -> Right (OfferID t)
    | T.null rest, (n :: Integer) > 0 ->
        Left "OfferID is larger than the largest offer there can be"
  _ -> Left "OfferID must be a positive integer"

instance FromJSON OfferID where
  parseJSON = withText "OfferID" $ \t ->
    either (fail . T.unpack) pure (everifyOfferID t)
instance ToSchema OfferID where
  declareNamedSchema _ = pure $ NamedSchema (Just "OfferID") $ mempty
    & type_ ?~ SwaggerString
    & example ?~ toJSON defaultOfferID
instance ToParamSchema OfferID where
  toParamSchema _ = mempty
    & type_ ?~ SwaggerString
instance FromHttpApiData OfferID where
  parseQueryParam = everifyOfferID
instance ToHttpApiData OfferID where
  toQueryParam (OfferID t) = t

defaultOfferID :: OfferID
defaultOfferID = OfferID "1"
