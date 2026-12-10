{-- | V2 login-by-password handler.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.LoginByPassword
  ( loginByPasswordHandler
  , loginByPassword
  ) where

import           Control.Monad (when)
import           Data.Maybe (isJust)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Lazy as LBS
import           Database.Persist
import           Database.Persist.Sql (updateWhereCount)
import qualified Crypto.BCrypt as BCrypt
import qualified Data.Aeson as Aeson
import qualified Web.ClientSession as ClientSession
import qualified Prometheus as P

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.Password
                 ( Password(..), HashedPassword(..)
                 )
import           Data.OpEnergy.Account.API.V2.PasswordLoginRequest
                 ( PasswordLoginRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.LoginResult
                 ( LoginResult(..)
                 )

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile
                 , withDBTransactionEither
                 )
import           OpEnergy.Account.Server.V1.Metrics(MetricsState(..))
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByDisplayName)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, invalidCredentials, passwordNotSet
                 , accountBanned
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | V2 login-by-password endpoint
loginByPasswordHandler
  :: PasswordLoginRequest
  -> AppM LoginResult
loginByPasswordHandler req =
    let name = "V2.loginByPasswordHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ loginByPassword req

-- | business logic for V2 login by password
loginByPassword
  :: PasswordLoginRequest
  -> AppM (Either CallstackError LoginResult)
loginByPassword (PasswordLoginRequest dn pw) =
    let name = "V2.loginByPassword"
    in profile name $ runExceptPrefixT name $ do
  State{ config = Config { configAccountTokenEncryptionPrivateKey =
                           configAccountTokenEncryptionPrivateKey
                         }
       , metrics = MetricsState { accountTokenEncrypt = accountTokenEncrypt
                                , accountUpdateLoginsCount = accountUpdateLoginsCount
                                }
       } <- lift ask
  -- use invalidCredentials for both unknown user and wrong password
  (Entity personKey person) <- exceptTMaybeT invalidCredentials
    $ mgetPersonByDisplayName dn
  (HashedPassword storedHash) <- exceptTMaybeT passwordNotSet
    $! return (personHashedPassword person)
  let valid = BCrypt.validatePassword
        (Text.encodeUtf8 storedHash)
        (Text.encodeUtf8 (unPassword pw))
  when (not valid) $ throwE invalidCredentials
  -- checked after the password, so a wrong password tells a stranger
  -- nothing about whether the account exists or was banned
  when (isJust (personBannedAt person)) $ throwE accountBanned
  -- raised by the statement, which reads it back, and not by writing a
  -- number worked out beforehand: a ban raises the same counter to revoke
  -- the tokens an account holds ('V2.AdminAPI.BanUser'), and a write of
  -- "the value I read plus one" lands on top of it and puts the counter
  -- back where the ban moved it from -- so a token issued here would
  -- match again if the ban were ever lifted
  -- raised only while the account is still unbanned, and read back in
  -- the same transaction. The check above happens a moment before this,
  -- and a ban raises the same counter to revoke the tokens an account
  -- holds: without the condition, a ban committing in between would be
  -- followed by this increment and the token would carry the count the
  -- row then holds, so it would match again if the ban were ever lifted
  -- by hand. Either this wins and the ban's own increment leaves the
  -- token dead, or the ban wins and nothing is issued
  -- as V2.login: the 'Nothing' of this block means "this account is
  -- banned", so a failed query must not arrive as the same answer
  mcounted <- ExceptT $ P.observeDuration accountUpdateLoginsCount
    $ withDBTransactionEither "raiseLoginsCount" $ do
      raised <- updateWhereCount
        [ PersonId ==. personKey
        , PersonBannedAt ==. Nothing
        ]
        [ PersonLoginsCount +=. 1 ]
      if raised /= 1 then return Nothing else do
        mrow <- get personKey
        return $! fmap personLoginsCount mrow
  loginsCount <- exceptTMaybeT accountBanned $! return mcounted
  token <- liftIO $ P.observeDuration accountTokenEncrypt
    $! ClientSession.encryptIO configAccountTokenEncryptionPrivateKey
    $! LBS.toStrict $! Aeson.encode (personUuid person, loginsCount)
  return $! LoginResult
    (API.verifyAccountToken $! Text.decodeUtf8 token)
    (apiModelUUIDPerson $ personUuid person)
    (personDisplayName person)
    True -- password login implies a password is set
