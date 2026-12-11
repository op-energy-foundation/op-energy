{-- | V2 secret regeneration handler: replaces the caller's account secret
 - with a freshly generated one and returns it. The previous secret stops
 - working immediately, revoking any shared or lost secret link.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.RegenerateSecret
  ( regenerateSecretHandler
  , regenerateSecret
  ) where

import           Control.Monad (when, join)
import           Control.Monad.Trans.Except (throwE)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..))
import           Data.Maybe (isJust)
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
                 , CallstackError, accountNotFound, secretLoginDisabled
                 , secretRotatedConcurrently
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | V2 secret/regenerate endpoint: rotates the account secret and returns
-- the new one
regenerateSecretHandler
  :: API.AccountToken
  -> AppM AccountSecretResult
regenerateSecretHandler token =
    let name = "V2.regenerateSecretHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ regenerateSecret token

-- | business logic for V2 secret regeneration
regenerateSecret
  :: API.AccountToken
  -> AppM (Either CallstackError AccountSecretResult)
regenerateSecret token =
    let name = "V2.regenerateSecret"
    in profile name $ runExceptPrefixT name $ do
  State{ config = Config { configSalt = configSalt
                         , configAccountTokenEncryptionPrivateKey =
                             configAccountTokenEncryptionPrivateKey
                         }
       } <- lift ask
  (Entity personKey person) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  -- a rotation while the secret is refused would hand its owner a
  -- credential that opens nothing, which is the state 'V2.getSecret'
  -- already refuses to show. 'V2.enableSecretLogin' is the way back, and
  -- it rotates in the same write that makes the secret a way in again
  when (isJust (personSecretLoginDisabledAt person)) $ throwE secretLoginDisabled
  secret <- liftIO $! API.generateAccountSecret configSalt
  encryptedSecret <- liftIO
    $! encryptSecret configAccountTokenEncryptionPrivateKey secret
  let hashedSecret = API.hashSBS configSalt API.unAccountSecret secret
  -- the check above rides in the predicate as well: a disable, which
  -- commits in between, would otherwise be followed by this rotation and
  -- its caller handed a secret that opens nothing. So does the generation
  -- the caller's token carries, because authentication is a query of its
  -- own: a session revoked while this was in flight would otherwise rotate
  -- the secret anyway and be handed the replacement
  _ <- ExceptT $ fmap join $ withDBTransactionEither "regenerateSecretTx" $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    raised <- updateWhereCount
      [ PersonId ==. personKey
      , PersonSecretLoginDisabledAt ==. Nothing
      , PersonTokenGeneration ==. personTokenGeneration person
      -- and the secret this call read, which makes the rotation a
      -- compare-and-set: two rotations at once would otherwise both
      -- commit, and the caller of the first would be shown a secret the
      -- row no longer holds
      , PersonHashedSecret ==. personHashedSecret person
      ]
      [ PersonHashedSecret =. hashedSecret
      , PersonEncryptedSecret =. Just encryptedSecret
      , PersonLastUpdated =. now
      ]
    if raised == 1 then return (Right ()) else do
      mrow <- get personKey
      return $! Left $! case mrow of
        Just row | personTokenGeneration row /= personTokenGeneration person ->
          accountNotFound
        Just row | isJust (personSecretLoginDisabledAt row) ->
          secretLoginDisabled
        _ -> secretRotatedConcurrently
  return $! AccountSecretResult secret
