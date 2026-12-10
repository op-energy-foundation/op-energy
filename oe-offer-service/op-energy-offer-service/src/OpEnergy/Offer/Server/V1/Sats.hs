{-- | Model side instances for 'Sats'.
 -
 - 'Sats' is an API type, declared in the account API package. Its
 - PersistField/PersistFieldSql instances are placed here (service layer)
 - per the API-vs-Model separation convention, not in the API module, and
 - in a module of their own so that every model, which holds an amount,
 - takes them from one place.
 -}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Offer.Server.V1.Sats
  (
  )where

import           Data.Int(Int64)

import           Database.Persist(PersistField(..), PersistValue(PersistInt64))
import           Database.Persist.Sql(PersistFieldSql(..), SqlType(..))

import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))

-- | held as an Int64, which is the widest integer postgres has, and the
-- same int8 column a bare Word64 field is given: a balance can not be
-- negative, so the unsigned range this gives up is never reached.
--
-- Mirrors the instance, which the account service declares for its own
-- models.
instance PersistField Sats where
  toPersistValue (Sats s) = toPersistValue (fromIntegral s :: Int64)
  fromPersistValue (PersistInt64 v) = Right $! Sats (fromIntegral v)
  fromPersistValue _ = Left "fromPersistValue Sats: expected Int64"

instance PersistFieldSql Sats where
  sqlType _ = SqlInt64
