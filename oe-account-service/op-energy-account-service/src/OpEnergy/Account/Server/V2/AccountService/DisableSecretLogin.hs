{-- | V2 secret/disable handler: stops this account's AccountSecret being
 - accepted as a way in, leaving the password as the only one. The stored
 - secret is left on the row untouched -- it is refused as a credential and
 - no longer handed back -- and 'V2.enableSecretLogin' replaces it outright
 - when secret login is turned back on.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.DisableSecretLogin
  ( disableSecretLoginHandler
  , disableSecretLogin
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
import           Servant (NoContent(..))

import qualified Data.OpEnergy.Account.API.V1.Account as API

import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile
                 , withDBTransactionEither
                 )
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound, passwordNotSet
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | V2 secret/disable endpoint: refuses the account secret as a credential
--
-- Example: an owner who has set a password and believes their secret link
-- was seen asks for it to stop working. Afterwards 'V2.login' and the V1
-- login both refuse that secret, and 'V2.getSecret' stops handing it back.
disableSecretLoginHandler
  :: API.AccountToken
  -> AppM NoContent
disableSecretLoginHandler token =
    let name = "V2.disableSecretLoginHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ disableSecretLogin token

-- | business logic for V2 secret/disable
--
-- Doing this twice is not an error: the second call writes the value the
-- row already holds, which is what the caller asked for either way.
disableSecretLogin
  :: API.AccountToken
  -> AppM (Either CallstackError NoContent)
disableSecretLogin token =
    let name = "V2.disableSecretLogin"
    in profile name $ runExceptPrefixT name $ do
  State{
       } <- lift ask
  (Entity personKey person) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  -- refused here rather than only in the frontend, and this is the whole
  -- reason the endpoint needs a check at all: these accounts carry no
  -- email and no recovery of any kind, so one that gave up its secret with
  -- no password behind it would have no way in at all, and no operator
  -- could give it one back
  when (isNothing (personHashedPassword person)) $ throwE passwordNotSet
  -- the generation the caller's token carries rides in the predicate, as
  -- it does in this endpoint's siblings: authentication is a query of its
  -- own, so a session, which a password change or a ban revoked while this
  -- was in flight, would otherwise still change the account. Writing the
  -- value the row already holds is left alone -- doing this twice is not an
  -- error, and a disable does not touch the generation
  _ <- ExceptT $ fmap join $ withDBTransactionEither "disableSecretLoginTx" $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    raised <- updateWhereCount
      [ PersonId ==. personKey
      , PersonTokenGeneration ==. personTokenGeneration person
      ]
      [ PersonSecretLoginDisabledAt =. Just now
      , PersonLastUpdated =. now
      ]
    -- the token is not one this account accepts any more, which is the
    -- answer the lookup itself gives for a token it refuses
    return $! if raised == 1 then Right () else Left accountNotFound
  return NoContent
