{-- | Model side instances for the telegram id wrappers.
 -
 - 'TelegramChatID', 'TelegramUpdateID' and 'TelegramUserID' are API types,
 - declared in the offer API package. Their PersistField/PersistFieldSql
 - instances are placed here (service layer) per the API-vs-Model
 - separation convention, not in the API modules, and in a module of their
 - own so that every model, which names a telegram chat or account, takes
 - them from one place.
 -}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Offer.Server.V1.TelegramIDs
  where

import           Database.Persist(PersistField(..), PersistValue(PersistInt64))
import           Database.Persist.Sql(PersistFieldSql(..), SqlType(..))

import           Data.OpEnergy.Offer.API.V1.TelegramChatID
                 ( TelegramChatID(..)
                 )
import           Data.OpEnergy.Offer.API.V1.TelegramUpdateID
                 ( TelegramUpdateID(..)
                 )
import           Data.OpEnergy.Offer.API.V1.TelegramUserID
                 ( TelegramUserID(..)
                 )

-- | each stored in the int8 column the bare 'Int64' field it replaces was
-- given, holding the number telegram speaks in, so no migration follows
-- from the change of type.
instance PersistField TelegramChatID where
  toPersistValue (TelegramChatID i) = toPersistValue i
  fromPersistValue (PersistInt64 v) = Right $! TelegramChatID v
  fromPersistValue _ = Left "fromPersistValue TelegramChatID: expected Int64"
instance PersistFieldSql TelegramChatID where
  sqlType _ = SqlInt64

instance PersistField TelegramUpdateID where
  toPersistValue (TelegramUpdateID i) = toPersistValue i
  fromPersistValue (PersistInt64 v) = Right $! TelegramUpdateID v
  fromPersistValue _ =
    Left "fromPersistValue TelegramUpdateID: expected Int64"
instance PersistFieldSql TelegramUpdateID where
  sqlType _ = SqlInt64

instance PersistField TelegramUserID where
  toPersistValue (TelegramUserID i) = toPersistValue i
  fromPersistValue (PersistInt64 v) = Right $! TelegramUserID v
  fromPersistValue _ = Left "fromPersistValue TelegramUserID: expected Int64"
instance PersistFieldSql TelegramUserID where
  sqlType _ = SqlInt64
