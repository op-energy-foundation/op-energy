{-- | V2 login handler: authenticates by account secret.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.Login
  ( loginHandler
  , login
  ) where

import           Control.Monad (when, join)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Data.Maybe (isJust)
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)

import           Database.Persist
import           Database.Persist.Sql (updateWhereCount)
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
                 ( mgetPersonByHashedSecret, encryptAccountToken)
import           OpEnergy.Account.Server.V1.Notification
                 ( insertSecretLinkSignInTx
                 )
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, authenticationFailure, accountBanned
                 , secretLoginDisabled, accountNotFound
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
                         }
       , metrics = MetricsState { accountUpdateLoginsCount = accountUpdateLoginsCount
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
  notificationUUID <- liftIO generateRandomUUID
  nowUTC <- liftIO getCurrentTime
  let now = utcTimeToPOSIXSeconds nowUTC
  -- the logins count is raised as a statistic only: what the token carries
  -- is the generation, which signing in does not touch, so this leaves the
  -- account's other devices signed in.
  --
  -- Still conditional on the account being unbanned, and that condition is
  -- what makes the generation read below trustworthy: the statement takes
  -- the row's lock, so no ban can commit between it and the read. A ban
  -- raises the generation to revoke the tokens an account holds
  -- ('V2.AdminAPI.BanUser') and the checks above happen a moment before
  -- this. Either the ban is already committed, the condition matches no row
  -- and nothing is issued, or it commits afterwards and its raise leaves
  -- the token this issues dead. Without the condition the read would simply
  -- pick up the generation the ban had just committed, and the token would
  -- carry a live number
  --
  -- Uses 'withDBTransactionEither', so that a failed query is reported as
  -- an error rather than as the 'Nothing' this block uses to mean "the
  -- account is banned". The metric still wraps the call, so the timing
  -- stays comparable; a failed query is now timed too, where before the
  -- exception skipped the observation
  --
  -- Everything the lookup above established rides in this statement's
  -- predicate, because all of it was read a moment before and any of it
  -- can have changed since: the ban, the disable, and the secret itself --
  -- a rotation ('V2.regenerateSecret', 'V2.enableSecretLogin') commits the
  -- new hash, and the point of rotating is that the old secret stops
  -- opening the account, including inside this window. On no match the row
  -- is read back to say which it was, as the caller is owed the reason and
  -- the three are not the same answer
  generation <- ExceptT $ fmap join $ P.observeDuration accountUpdateLoginsCount
    $ withDBTransactionEither "raiseLoginsCount" $ do
      raised <- updateWhereCount
        [ PersonId ==. personKey
        , PersonBannedAt ==. Nothing
        , PersonSecretLoginDisabledAt ==. Nothing
        , PersonHashedSecret ==. hashedSecret
        ]
        [ PersonLoginsCount +=. 1 ]
      if raised /= 1
        then do
          mrow <- get personKey
          return $! Left $! case mrow of
            Just row | isJust (personSecretLoginDisabledAt row) ->
              secretLoginDisabled
            -- the secret this call carries is no longer the account's, so
            -- it is no more a credential than a wrong one ever was
            Just row | personHashedSecret row /= hashedSecret ->
              authenticationFailure
            _ -> accountBanned
        else do
          insertSecretLinkSignInTx personKey notificationUUID now
          mrow <- get personKey
          return $! maybe (Left accountNotFound)
            (Right . personTokenGeneration) mrow
  token <- lift $! encryptAccountToken (personUuid person) generation
  return $! LoginResult
    token
    (apiModelUUIDPerson $ personUuid person)
    (personDisplayName person)
    (isJust (personHashedPassword person))
