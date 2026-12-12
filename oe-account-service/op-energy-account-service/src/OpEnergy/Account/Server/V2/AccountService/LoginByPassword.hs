{-- | V2 login-by-password handler.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.LoginByPassword
  ( loginByPasswordHandler
  , loginByPassword
  ) where

import           Control.Monad (when, join)
import           Data.Maybe (isJust)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import qualified Data.Text.Encoding as Text
import           Database.Persist
import           Database.Persist.Sql (updateWhereCount)
import qualified Crypto.BCrypt as BCrypt
import qualified Prometheus as P

import           Data.OpEnergy.Account.API.V1.Password
                 ( Password(..), HashedPassword(..)
                 )
import           Data.OpEnergy.Account.API.V2.PasswordLoginRequest
                 ( PasswordLoginRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.LoginResult
                 ( LoginResult(..)
                 )

import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile
                 , withDBTransactionEither
                 )
import           OpEnergy.Account.Server.V1.Metrics(MetricsState(..))
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByDisplayName, encryptAccountToken)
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
  State{ metrics = MetricsState { accountUpdateLoginsCount = accountUpdateLoginsCount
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
  -- as V2.login: the 'Nothing' of this block means "this account is
  -- banned", so a failed query must not arrive as the same answer
  generation <- ExceptT $ fmap join $ P.observeDuration accountUpdateLoginsCount
    $ withDBTransactionEither "raiseLoginsCount" $ do
      raised <- updateWhereCount
        [ PersonId ==. personKey
        , PersonBannedAt ==. Nothing
        -- the password this verified, and not merely some password: the
        -- check above is slow, so a change can commit while it runs, and
        -- without this the holder of the old password would be handed a
        -- token under the generation that change created -- outliving the
        -- change meant to cut it off
        , PersonHashedPassword ==. Just (HashedPassword storedHash)
        ]
        [ PersonLoginsCount +=. 1 ]
      if raised /= 1
        then do
          -- the two reasons this can match nothing are not the same
          -- answer: a ban is a 403 about the account, while a password
          -- changed under this call is the credential being out of date,
          -- which is what a wrong password is told
          mrow <- get personKey
          return $! Left $! case mrow of
            Just row
              | personHashedPassword row /= Just (HashedPassword storedHash) ->
              invalidCredentials
            _ -> accountBanned
        else do
          mrow <- get personKey
          return $! maybe (Left invalidCredentials)
            (Right . personTokenGeneration) mrow
  token <- lift $! encryptAccountToken (personUuid person) generation
  return $! LoginResult
    token
    (apiModelUUIDPerson $ personUuid person)
    (personDisplayName person)
    True -- password login implies a password is set
