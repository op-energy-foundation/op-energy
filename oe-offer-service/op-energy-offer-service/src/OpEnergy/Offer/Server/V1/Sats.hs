{-- | Model side instances for 'Sats'.
 -
 - 'Sats' is an API type, declared in the account API package. Its
 - PersistField/PersistFieldSql instances are placed here (service layer)
 - per the API-vs-Model separation convention, not in the API module, and
 - in a module of their own so that every model, which holds an amount,
 - takes them from one place.
 -
 - The account service declares the same instances for its own models, in
 - 'OpEnergy.Account.Server.V1.Person'. Neither service package depends on
 - the other, so the two orphans are never in scope together; both
 - libraries also build with -Wno-orphans, so were a dependency ever added
 - between them this would surface as a duplicate instance error at build
 - time rather than as a warning.
 -}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Offer.Server.V1.Sats
  where

import           Data.Int(Int64)

import           Database.Persist(PersistField(..), PersistValue(PersistInt64))
import           Database.Persist.Sql(PersistFieldSql(..), SqlType(..))

import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))

-- | stored in an int8 column, which is the widest integer postgres has and
-- the same column a bare 'Word64' field was given, so no migration follows
-- from the change of type.
--
-- A write above @maxBound :: Int64@ would reach the column as a negative,
-- and a negative already in the column reads back as an amount near the
-- top of the 'Word64' range. Neither is reachable from this service: every
-- amount it writes is bounded by the pot, which is a hundred thousand
-- sats.
instance PersistField Sats where
  toPersistValue (Sats s) = toPersistValue (fromIntegral s :: Int64)
  fromPersistValue (PersistInt64 v) = Right $! Sats (fromIntegral v)
  fromPersistValue _ = Left "fromPersistValue Sats: expected Int64"

instance PersistFieldSql Sats where
  sqlType _ = SqlInt64
