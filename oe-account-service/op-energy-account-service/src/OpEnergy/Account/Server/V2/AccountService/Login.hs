{-- | V2 login handler: authenticates by account secret.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.Login
  ( loginHandler
  , login
  ) where

import           Control.Monad (when)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Data.Maybe (isJust)
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Lazy as LBS
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)

import           Database.Persist
import           Database.Persist.Sql (updateWhereCount)
import qualified Data.Aeson as Aeson
import qualified Web.ClientSession as ClientSession
import qualified Prometheus as P

import qualified Data.OpEnergy.Account.API.V1.Hash as API
import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.UUID
                 ( generateRandomUUID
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
                 ( mgetPersonByHashedSecret)
import           OpEnergy.Account.Server.V1.Notification
                 ( insertSecretLinkSignInTx
                 )
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, authenticationFailure, accountBanned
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
  notificationUUID <- liftIO generateRandomUUID
  nowUTC <- liftIO getCurrentTime
  let now = utcTimeToPOSIXSeconds nowUTC
  -- Uses 'withDBTransactionEither', so that a failed query is reported as
  -- an error rather than as the 'Nothing' this block uses to mean "the
  -- account is banned". The metric still wraps the call, so the timing
  -- stays comparable; a failed query is now timed too, where before the
  -- exception skipped the observation
  mcounted <- ExceptT $ P.observeDuration accountUpdateLoginsCount
    $ withDBTransactionEither "raiseLoginsCount" $ do
      raised <- updateWhereCount
        [ PersonId ==. personKey
        , PersonBannedAt ==. Nothing
        ]
        [ PersonLoginsCount +=. 1 ]
      if raised /= 1 then return Nothing else do
        insertSecretLinkSignInTx personKey notificationUUID now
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
    (isJust (personHashedPassword person))
