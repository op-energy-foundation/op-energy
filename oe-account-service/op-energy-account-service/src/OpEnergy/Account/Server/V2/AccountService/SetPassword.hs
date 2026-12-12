{-- | V2 set password handler.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.SetPassword
  ( setPasswordHandler
  , setPassword
  ) where

import           Control.Monad (join)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..))
import qualified Data.Text.Encoding as Text
import           Data.Time.Clock(getCurrentTime)
import           Data.Time.Clock.POSIX(utcTimeToPOSIXSeconds)

import           Database.Persist.Postgresql
import qualified Crypto.BCrypt as BCrypt

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.Password
                 ( Password(..), HashedPassword(..)
                 )
import           Data.OpEnergy.Account.API.V2.SetPasswordRequest
                 ( SetPasswordRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.SetPasswordResult
                 ( SetPasswordResult(..)
                 )

import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile
                 , withDBTransactionEither
                 )
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken, encryptAccountToken)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound, accountBanned
                 , unspecified
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | the cost every password is hashed at, and the algorithm it is hashed
-- with.
--
-- Spelled out rather than taken from 'BCrypt.fastBcryptHashingPolicy',
-- which this used to use. That policy hashes at cost 4, around a hundred
-- passwords a second on one core, so a stolen copy of the person table
-- could be worked through offline. Each step of the cost doubles the work,
-- so 10 is 64 times dearer: about a tenth of a second here and in the
-- password login, and 64 times the machine for whoever is guessing.
--
-- The cost is written into the hash, so this is not a migration: every
-- password already stored keeps verifying at the cost it was hashed at,
-- and only a password set or changed from here on is hashed at this one.
passwordHashingPolicy :: BCrypt.HashingPolicy
passwordHashingPolicy = BCrypt.HashingPolicy
  { BCrypt.preferredHashCost = 10
  , BCrypt.preferredHashAlgorithm = "$2b$"
  }

-- | V2 set password endpoint
setPasswordHandler
  :: API.AccountToken
  -> SetPasswordRequest
  -> AppM SetPasswordResult
setPasswordHandler token req =
    let name = "V2.setPasswordHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ setPassword token req

-- | business logic for V2 set password
setPassword
  :: API.AccountToken
  -> SetPasswordRequest
  -> AppM (Either CallstackError SetPasswordResult)
setPassword token (SetPasswordRequest (Password rawPw)) =
    let name = "V2.setPassword"
    in profile name $ runExceptPrefixT name $ do
  State{
       } <- lift ask
  (Entity personKey person) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  hashed <- exceptTMaybeT (unspecified "failed to hash the password")
    $ liftIO $! BCrypt.hashPasswordUsingPolicy
      passwordHashingPolicy
      (Text.encodeUtf8 rawPw)
  -- the generation is raised in the same statement as the password, so
  -- there is no moment where the new password is in force and the tokens
  -- the old one guarded are still accepted. Someone, who sets a password
  -- because they believe another person is in their account, is owed that:
  -- before this, the other person's session simply survived it.
  --
  -- Conditional on the account being unbanned, as every other raise of the
  -- generation is: an unconditional write would raise it past the ban's own
  -- and mint a token carrying a live number, which the lookup refuses only
  -- while bannedAt stands -- so clearing a ban by hand, which is how it is
  -- done here, would bring that token back with it. The condition takes the
  -- row's lock, so the generation read below cannot be one a committed ban
  -- has not yet raised, and no ban can commit before this returns
  --
  -- The generation the caller's own token carries is in the predicate too.
  -- Authentication is a query of its own and the hashing between it and
  -- this write is slow, so a session, which a password change revoked
  -- while this was in flight, would otherwise still commit -- setting the
  -- password again and collecting a token at the new generation, which is
  -- exactly the access that change was meant to end
  generation <- ExceptT $ fmap join $ withDBTransactionEither "setPasswordTx" $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    raised <- updateWhereCount
      [ PersonId ==. personKey
      , PersonBannedAt ==. Nothing
      , PersonTokenGeneration ==. personTokenGeneration person
      ]
      [ PersonHashedPassword =. Just (HashedPassword (Text.decodeUtf8 hashed))
      , PersonTokenGeneration +=. 1
      , PersonLastUpdated =. now
      ]
    if raised /= 1
      then do
        mrow <- get personKey
        return $! Left $! case mrow of
          -- the token is no longer one this account accepts, which is the
          -- answer the lookup itself gives for a token it refuses
          Just row | personTokenGeneration row /= personTokenGeneration person ->
            accountNotFound
          _ -> accountBanned
      else do
        mrow <- get personKey
        return $! maybe (Left accountNotFound)
          (Right . personTokenGeneration) mrow
  -- the caller's own token was revoked a line ago along with the rest, so
  -- it is handed the replacement rather than being signed out of the
  -- account it has just secured
  newToken <- lift $! encryptAccountToken (personUuid person) generation
  return $! SetPasswordResult newToken
