{-- | V2 login handler: authenticates by account secret.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.Login
  ( loginHandler
  , login
  ) where

import           Control.Monad (when)
import           Control.Monad.Trans.Except (throwE)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Data.Maybe (isJust)
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Lazy as LBS

import           Database.Persist.Postgresql
import qualified Data.Aeson as Aeson
import qualified Web.ClientSession as ClientSession
import qualified Prometheus as P

import qualified Data.OpEnergy.Account.API.V1.Hash as API
import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V2.LoginResult
                 ( LoginResult(..)
                 )

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile)
import           OpEnergy.Account.Server.V1.Metrics(MetricsState(..))
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByHashedSecret)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, authenticationFailure, accountBanned
                 , secretLoginDisabled
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | V2 login endpoint
loginHandler
  :: API.AccountSecret
  -> AppM LoginResult
loginHandler secret =
    let name = "V2.loginHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ login secret

-- | business logic for V2 login
login
  :: API.AccountSecret
  -> AppM (Either CallstackError LoginResult)
login secret =
    let name = "V2.login"
    in profile name $ runExceptPrefixT name $ do
  State{ config = Config { configSalt = configSalt
                         , configAccountTokenEncryptionPrivateKey =
                           configAccountTokenEncryptionPrivateKey
                         }
       , accountDBPool = pool
       , metrics = MetricsState { accountTokenEncrypt = accountTokenEncrypt
                                , accountUpdateLoginsCount = accountUpdateLoginsCount
                                }
       } <- lift ask
  let hashedSecret = API.hashSBS configSalt API.unAccountSecret secret
  (Entity personKey person) <- exceptTMaybeT authenticationFailure
    $ mgetPersonByHashedSecret hashedSecret
  -- said plainly rather than as an authentication failure: the secret is
  -- the right one, and its owner is owed the reason they cannot come back
  when (isJust (personBannedAt person)) $ throwE accountBanned
  -- the secret is this account's, and still the one on record, but its
  -- owner has asked that it stop being a way in. Said plainly for the same
  -- reason the ban is: the holder is owed the reason, and the reason here
  -- names the way in that does still work
  when (isJust (personSecretLoginDisabledAt person)) $ throwE secretLoginDisabled
  -- the logins count is raised as a statistic only: what the token carries
  -- is the generation, which signing in does not touch, so this leaves the
  -- account's other devices signed in.
  --
  -- Still conditional on the account being unbanned, and the generation
  -- read back inside the same statement: a ban raises the generation to
  -- revoke the tokens an account holds ('V2.AdminAPI.BanUser'), and the
  -- checks above happen a moment before this. Without the condition a ban
  -- committing in between would be followed by a token carrying the
  -- generation this read saw, which the ban has already moved past. Either
  -- this wins and the ban's own raise leaves the token dead, or the ban
  -- wins and nothing is issued
  mgeneration <- liftIO $! P.observeDuration accountUpdateLoginsCount
    $ flip runSqlPersistMPool pool $ do
      raised <- updateWhereCount
        [ PersonId ==. personKey
        , PersonBannedAt ==. Nothing
        ]
        [ PersonLoginsCount +=. 1 ]
      if raised /= 1 then return Nothing else do
        mrow <- get personKey
        return $! fmap personTokenGeneration mrow
  generation <- exceptTMaybeT accountBanned $! return mgeneration
  token <- liftIO $ P.observeDuration accountTokenEncrypt
    $! ClientSession.encryptIO configAccountTokenEncryptionPrivateKey
    $! LBS.toStrict $! Aeson.encode (personUuid person, generation)
  return $! LoginResult
    (API.verifyAccountToken $! Text.decodeUtf8 token)
    (apiModelUUIDPerson $ personUuid person)
    (personDisplayName person)
    (isJust (personHashedPassword person))
