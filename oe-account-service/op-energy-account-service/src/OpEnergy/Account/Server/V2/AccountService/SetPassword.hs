{-- | V2 set password handler.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.SetPassword
  ( setPasswordHandler
  , setPassword
  ) where

import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import qualified Data.Text.Encoding as Text
import           Data.Time.Clock(getCurrentTime)
import           Data.Time.Clock.POSIX(utcTimeToPOSIXSeconds)

import           Database.Persist.Postgresql
import qualified Crypto.BCrypt as BCrypt
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import qualified Web.ClientSession as ClientSession
import qualified Prometheus as P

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

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile)
import           OpEnergy.Account.Server.V1.Metrics(MetricsState(..))
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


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
  State{ config = Config { configAccountTokenEncryptionPrivateKey =
                             configAccountTokenEncryptionPrivateKey
                         }
       , accountDBPool = pool
       , metrics = MetricsState { accountTokenEncrypt = accountTokenEncrypt
                                }
       } <- lift ask
  (Entity personKey person) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  hashed <- exceptTMaybeT accountNotFound
    $ liftIO $! BCrypt.hashPasswordUsingPolicy
      BCrypt.fastBcryptHashingPolicy
      (Text.encodeUtf8 rawPw)
  -- the generation is raised in the same statement as the password, so
  -- there is no moment where the new password is in force and the tokens
  -- the old one guarded are still accepted. Someone, who sets a password
  -- because they believe another person is in their account, is owed that:
  -- today the other person's session simply survives it.
  --
  -- Read back rather than worked out here, for the reason the logins
  -- handle it: a ban raises the same number, and writing "what I read plus
  -- one" would put it back where the ban moved it from.
  generation <- exceptTMaybeT accountNotFound
    $ liftIO $! flip runSqlPersistMPool pool $ do
      nowUTC <- liftIO getCurrentTime
      let now = utcTimeToPOSIXSeconds nowUTC
      update personKey
        [ PersonHashedPassword =. Just (HashedPassword (Text.decodeUtf8 hashed))
        , PersonTokenGeneration +=. 1
        , PersonLastUpdated =. now
        ]
      mrow <- get personKey
      return $! fmap personTokenGeneration mrow
  -- the caller's own token was revoked a line ago along with the rest, so
  -- it is handed the replacement rather than being signed out of the
  -- account it has just secured
  newToken <- liftIO $! P.observeDuration accountTokenEncrypt
    $! ClientSession.encryptIO configAccountTokenEncryptionPrivateKey
    $! LBS.toStrict $! Aeson.encode (personUuid person, generation)
  return $! SetPasswordResult
    (API.verifyAccountToken $! Text.decodeUtf8 newToken)
