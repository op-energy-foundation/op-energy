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
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)

import           Database.Persist.Postgresql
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
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 )

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile)
import           OpEnergy.Account.Server.V1.Metrics(MetricsState(..))
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByHashedSecret)
import           OpEnergy.Account.Server.V1.Notification
                 ( Notification(..)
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
  mcounted <- liftIO $! P.observeDuration accountUpdateLoginsCount
    $ flip runSqlPersistMPool pool $ do
      raised <- updateWhereCount
        [ PersonId ==. personKey
        , PersonBannedAt ==. Nothing
        ]
        [ PersonLoginsCount +=. 1 ]
      if raised /= 1 then return Nothing else do
        -- written in the transaction, which admits the login, as the
        -- welcome of a new account is written in the one, which creates
        -- it: a login, which is admitted and not announced, is the case
        -- this is here to make visible, so the two are not left able to
        -- come apart
        insert_ $ Notification
          { notificationPersonId = personKey
          , notificationUuid = notificationUUID
          , notificationKind = System
          , notificationTitle = "Your secret link was used to sign in"
          , notificationBody =
              "Somebody signed in to this account with its secret link.\
              \ If that was not you, open your profile and generate a new\
              \ link: the one, which was used, stops working as soon as\
              \ you do."
          , notificationLink = Just "/profile"
          , notificationReference = Nothing
          , notificationReadAt = Nothing
          , notificationCreatedAt = now
          }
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
