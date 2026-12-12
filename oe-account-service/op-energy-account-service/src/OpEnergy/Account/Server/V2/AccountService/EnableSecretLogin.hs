{-- | V2 secret/enable handler: allows the account secret as a way in
 - again, and issues a fresh one in the same write.
 -
 - A new secret rather than the old one back: the owner disabled it because
 - the old secret was somewhere it should not be, so handing that same
 - secret back would re-open exactly the door they closed.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.EnableSecretLogin
  ( enableSecretLoginHandler
  , enableSecretLogin
  ) where

import           Control.Monad (when, join)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Data.Maybe (isNothing)
import           Data.Time.Clock(getCurrentTime)
import           Data.Time.Clock.POSIX(utcTimeToPOSIXSeconds)

import           Database.Persist.Postgresql

import qualified Data.OpEnergy.Account.API.V1.Hash as API
import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V2.AccountSecretResult
                 ( AccountSecretResult(..)
                 )

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile
                 , withDBTransactionEither
                 )
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound, secretLoginNotDisabled
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | V2 secret/enable endpoint: allows secret login again, with a new secret
enableSecretLoginHandler
  :: API.AccountToken
  -> AppM AccountSecretResult
enableSecretLoginHandler token =
    let name = "V2.enableSecretLoginHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ enableSecretLogin token

-- | business logic for V2 secret/enable
--
-- No password check, unlike 'V2.disableSecretLogin': this call only ever
-- adds a way in, so it cannot be what leaves an account shut out. It does
-- refuse an account whose secret is already a way in, so that it has one
-- job and a retry cannot retire a secret its owner is holding.
enableSecretLogin
  :: API.AccountToken
  -> AppM (Either CallstackError AccountSecretResult)
enableSecretLogin token =
    let name = "V2.enableSecretLogin"
    in profile name $ runExceptPrefixT name $ do
  State{ config = Config { configSalt = configSalt
                         , configAccountTokenEncryptionPrivateKey =
                             configAccountTokenEncryptionPrivateKey
                         }
       } <- lift ask
  (Entity personKey person) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  -- there is nothing to enable, and rotating is not what was asked for: a
  -- new secret here would retire the one its owner is already holding, and
  -- a retried call would retire the secret the first call handed back.
  -- 'V2.regenerateSecret' is the call that rotates a secret still in use
  when (isNothing (personSecretLoginDisabledAt person)) $ throwE secretLoginNotDisabled
  secret <- liftIO $! API.generateAccountSecret configSalt
  encryptedSecret <- liftIO
    $! encryptSecret configAccountTokenEncryptionPrivateKey secret
  let hashedSecret = API.hashSBS configSalt API.unAccountSecret secret
  -- the rotation and the flag go in one statement: a new secret written
  -- while the flag still refused it would be a secret the owner has been
  -- handed and cannot use, and clearing the flag first would re-open the
  -- old secret for as long as the two writes are apart
  --
  -- The check above rides in the predicate too, so that two calls at once
  -- cannot both find the account disabled and both write a secret: the
  -- second matches no row, and its caller is told the state was already
  -- what it asked for rather than handed a secret the row no longer holds
  -- The generation the caller's token carries is in the predicate for the
  -- same reason: authentication is a query of its own, so a session, which
  -- a password change revoked while this was in flight, would otherwise
  -- make the secret a way in again and be handed it -- re-opening the
  -- access that change was meant to end
  _ <- ExceptT $ fmap join $ withDBTransactionEither "enableSecretLoginTx" $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    raised <- updateWhereCount
      [ PersonId ==. personKey
      , PersonSecretLoginDisabledAt !=. Nothing
      , PersonTokenGeneration ==. personTokenGeneration person
      ]
      [ PersonHashedSecret =. hashedSecret
      , PersonEncryptedSecret =. Just encryptedSecret
      , PersonSecretLoginDisabledAt =. Nothing
      , PersonLastUpdated =. now
      ]
    if raised == 1 then return (Right ()) else do
      mrow <- get personKey
      return $! Left $! case mrow of
        Just row | personTokenGeneration row /= personTokenGeneration person ->
          accountNotFound
        _ -> secretLoginNotDisabled
  return $! AccountSecretResult secret
