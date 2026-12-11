{-- | This module defines the Person persistent entity and related
 - utility functions (UUID conversion, API/model mapping, secret
 - encryption/decryption).
 -}
{-# LANGUAGE RecordWildCards            #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveAnyClass             #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE EmptyDataDecls             #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE DerivingStrategies         #-}
module OpEnergy.Account.Server.V1.Person
  where

import           Data.Time.Clock.POSIX(POSIXTime)
import qualified Data.List as List
import           Data.Int(Int64)
import           Data.Word(Word64)
import           GHC.Generics

import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson as Aeson
import qualified Web.ClientSession as ClientSession

import           Database.Persist
import           Database.Persist.Sql
import           Database.Persist.Pagination
import           Database.Persist.TH


import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.Password as PasswordAPI
import qualified Data.OpEnergy.Account.API.V1.BlockTimeStrikeGuess as API
import qualified Data.OpEnergy.Account.API.V1.FilterRequest as API
import qualified Data.OpEnergy.Account.API.V1.Hash as API
import qualified Data.OpEnergy.Account.API.V1.UUID as API
import           Data.OpEnergy.Account.API.V1.Sats
                 ( Sats(..)
                 )
import           Data.OpEnergy.Account.API.V2.PersonRole
                 ( PersonRole(..)
                 , personRoleToText
                 , personRoleFromText
                 )

-- PersistField instances for EncryptedAccountSecret live here in the
-- service layer, not in the API module, per the API/Model separation
-- guideline (see PR #87 / WellTyped follow-up).
instance PersistField AccountAPI.EncryptedAccountSecret where
  toPersistValue (AccountAPI.EncryptedAccountSecret s) = toPersistValue s
  fromPersistValue (PersistText s) =
    Prelude.Right $! AccountAPI.EncryptedAccountSecret s
  fromPersistValue _ =
    Left "fromPersistValue EncryptedAccountSecret, expected Text"
instance PersistFieldSql AccountAPI.EncryptedAccountSecret where
  sqlType _ = SqlString

share [mkPersist sqlSettings, mkMigrate "migrateAccount"] [persistLowerCase|
Person
  -- data
  uuid (API.UUID Person) -- will be used by other services as foreign key. local relations should use PersonId instead. If you in doubt why not use only Key, then think if you will be able to ensure that Key won't be changed in case of archieving persons, that haven't been seen for a long time.
  hashedSecret (API.Hashed AccountAPI.AccountSecret) -- hash of the secret in order to not to store plain secrets
  hashedPassword PasswordAPI.HashedPassword Maybe -- bcrypt digest of the password, when the person has set one. Nothing means this person can only log in with their AccountSecret
  encryptedSecret AccountAPI.EncryptedAccountSecret Maybe -- encrypted copy of the secret, so that it can be decrypted and shown back to its owner
  loginsCount Word64 -- this field contains an integer value of how many times person had performed login. Default is 0
  tokenGeneration Word64 default=0 -- the number every account token of this person carries, and the only thing that decides whether one is still accepted. Raised to revoke every token at once: by a ban, and by a password being set or changed. A login does NOT raise it, so signing in on one device leaves the others signed in. Rows written before this field existed are backfilled from loginsCount, which is what their tokens carry, so no session is ended by the migration
  email AccountAPI.EMailString Maybe -- can be empty (initially)
  displayName AccountAPI.DisplayName
  role PersonRole default='user' -- what this account may do beyond acting for itself. Rows written before roles existed are users, as that is what they were. Assigned by hand in psql: UPDATE person SET role='moderator' WHERE display_name='...'
  balance Sats default=300000 -- sandbox wallet balance, in sats
  freeSats Sats default=0 -- how much of 'balance' was given rather than paid in. Free sats can be staked, but never withdrawn, so a withdrawal may only spend 'balance' - 'freeSats'. Always <= balance
  giftWonSats Sats default=0 -- how much of 'balance' was won while staking the gift. Real sats, which the gift produced, so they can be withdrawn, but only once the withdrawal limits are cleared: they are the way free sats turn into money. 'freeSats' + 'giftWonSats' is always <= balance
  bannedAt POSIXTime Maybe -- when this account was banned, Nothing while it is not. A ban is permanent: it is cleared by hand in psql or not at all
  secretLoginDisabledAt POSIXTime Maybe -- when this account's AccountSecret stopped being accepted as a way in, Nothing while it is still accepted. Only an account, which has set a password, may set this, as otherwise it would have no way in at all and these accounts have no recovery. Rows written before this field existed are NULL, ie the secret still admits them, which is what it did
  -- metadata
  creationTime POSIXTime
  lastSeenTime POSIXTime -- timestamp of the last seen time. By default the same as creationTime
  lastUpdated POSIXTime -- either CreationTime or last time of the lastest update
  -- constraints
  UniquePersonHashedSecret hashedSecret
  UniqueUUID uuid
  UniqueDisplayName displayName -- it will be confusing if we will allow persons with identical names
  deriving Eq Show Generic
|]

-- HashedPassword PersistField instances -- in service layer per Alex's
-- review (API types should not carry Persist instances)
instance PersistField PasswordAPI.HashedPassword where
  toPersistValue (PasswordAPI.HashedPassword s) = toPersistValue s
  fromPersistValue (PersistText s) = Right $! PasswordAPI.HashedPassword s
  fromPersistValue _ = Left "fromPersistValue HashedPassword: expected Text"
instance PersistFieldSql PasswordAPI.HashedPassword where
  sqlType _ = SqlString

-- PersonRole PersistField instances -- in service layer per Alex's review,
-- same convention as Sats and HashedPassword below
instance PersistField PersonRole where
  toPersistValue = toPersistValue . personRoleToText
  fromPersistValue v = fromPersistValue v >>= personRoleFromText
instance PersistFieldSql PersonRole where
  sqlType _ = SqlString

-- Sats PersistField instances -- in service layer per Alex's review
instance PersistField Sats where
  toPersistValue (Sats s) = toPersistValue (fromIntegral s :: Int64)
  fromPersistValue (PersistInt64 v) = Right $! Sats (fromIntegral v)
  fromPersistValue _ = Left "fromPersistValue Sats: expected Int64"
instance PersistFieldSql Sats where
  sqlType _ = SqlInt64

instance API.BuildFilter Person API.BlockTimeStrikeGuessFilter where
  sortOrder (filter, _) = maybe Descend id (API.blockTimeStrikeGuessFilterSort filter)
  buildFilter ( API.BlockTimeStrikeGuessFilter
                mPersonEQ
                mPersonNEQ
                -- guess
                _
                _
                -- observedResult
                _
                _
                -- strike block height
                _
                _
                _
                _
                -- strike strikeMediantime
                _
                _
                _
                _
                -- sort
                _
                _
                _ -- lines per page
              , _
              ) = List.concat
    [ maybe [] (\v-> [ PersonUuid ==. (API.UUID $! API.unUUID v) ]) mPersonEQ
    , maybe [] (\v-> [ PersonUuid !=. (API.UUID $! API.unUUID v) ]) mPersonNEQ
    ]

apiModelUUIDPerson
  :: API.UUID Person
  -> API.UUID AccountAPI.Person
apiModelUUIDPerson = API.UUID . API.unUUID

modelApiUUIDPerson
  :: API.UUID AccountAPI.Person
  -> API.UUID Person
modelApiUUIDPerson = API.UUID . API.unUUID

modelApiPerson
  :: AccountAPI.Person
  -> Person
modelApiPerson v = Person
  { personUuid = modelApiUUIDPerson $ AccountAPI.uuid v
  , personHashedSecret = AccountAPI.hashedSecret v
  , personHashedPassword = Nothing -- API-level Person does not carry password
  , personEncryptedSecret = Nothing -- API-level Person does not carry recoverable secret
  , personLoginsCount = AccountAPI.loginsCount v
  , personTokenGeneration = 0 -- nor which of its tokens are still accepted
  , personEmail = AccountAPI.email v
  , personDisplayName = AccountAPI.displayName v
  , personRole = User -- API-level Person does not carry a role
  , personBannedAt = Nothing -- nor whether it is banned
  , personSecretLoginDisabledAt = Nothing -- nor whether its secret is still accepted
  , personBalance = Sats 0 -- API-level Person does not carry balance
  , personFreeSats = Sats 0 -- nor how much of it was given
  , personGiftWonSats = Sats 0 -- nor how much of it the gift won
  , personCreationTime = AccountAPI.creationTime v
  , personLastSeenTime = AccountAPI.lastSeenTime v
  , personLastUpdated = AccountAPI.lastUpdated v
  }

apiModelPerson
  :: Person
  -> AccountAPI.Person
apiModelPerson v = AccountAPI.Person
  { AccountAPI.uuid = apiModelUUIDPerson $ personUuid v
  , AccountAPI.hashedSecret = personHashedSecret v
  , AccountAPI.loginsCount = personLoginsCount v
  , AccountAPI.email = personEmail v
  , AccountAPI.displayName = personDisplayName v
  , AccountAPI.creationTime = personCreationTime v
  , AccountAPI.lastSeenTime = personLastSeenTime v
  , AccountAPI.lastUpdated = personLastUpdated v
  }

-- | encrypts an AccountSecret with the given key so it can be stored
-- recoverably (the hash is one-way and cannot be shown back).
encryptSecret
  :: ClientSession.Key
  -> AccountAPI.AccountSecret
  -> IO AccountAPI.EncryptedAccountSecret
encryptSecret key secret = do
  ct <- ClientSession.encryptIO key
    $! LBS.toStrict $! Aeson.encode secret
  return $! AccountAPI.EncryptedAccountSecret $! Text.decodeUtf8 ct

-- | what an account may send over lightning: its balance less the sats it
-- was given, which can be staked, and can be won and lost, but can never be
-- withdrawn.
--
-- Guarded rather than subtracted outright: Sats is unsigned, so free sats
-- above the balance -- which the ledger does not allow -- would wrap around
-- into a very large number instead of nothing.
--
-- Example:
--
-- > withdrawableOf person -- balance 300500, free 300000 -> Sats 500
withdrawableOf :: Person -> Sats
withdrawableOf person
  | personFreeSats person >= personBalance person = Sats 0
  | otherwise = personBalance person - personFreeSats person

-- | what an account may send without clearing any limit: its balance less
-- the gift and less what the gift won.
--
-- Sats, which were paid in, and sats won on top of a stake of those, are
-- the account's own money and leave whenever it asks. The gift can never
-- leave, and what the gift won leaves only once the limits are cleared, so
-- neither is counted here.
--
-- Example:
--
-- > ownOf person -- balance 450000, free 300000, gift won 50000 -> Sats 100000
ownOf :: Person -> Sats
ownOf person
  | spoken >= personBalance person = Sats 0
  | otherwise = personBalance person - spoken
  where
    spoken = personFreeSats person + personGiftWonSats person

-- | decrypts an EncryptedAccountSecret back to the original AccountSecret.
-- Returns Nothing if the ciphertext does not decrypt with this key.
decryptSecret
  :: ClientSession.Key
  -> AccountAPI.EncryptedAccountSecret
  -> Maybe AccountAPI.AccountSecret
decryptSecret key es =
  case ClientSession.decrypt key
    $! Text.encodeUtf8 $! AccountAPI.unEncryptedAccountSecret es of
    Nothing -> Nothing
    Just bs -> Aeson.decodeStrict' bs
