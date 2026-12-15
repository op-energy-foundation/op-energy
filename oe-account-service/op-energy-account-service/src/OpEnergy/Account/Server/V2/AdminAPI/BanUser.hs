{-- | V2 ban handler: removes an account from the platform.
 -
 - A ban does two things: it records when it happened, so the account is
 - refused from then on, and it bumps the token generation, which is what
 - the account token carries and is matched on, so every token already
 - handed out stops resolving. There is no session table to clear: the
 - generation is the session.
 -
 - What it does not do is touch the account's offers. That service owns the
 - offers and the money staked in them, nothing here can reach across to
 - it, and no sweep on that side reads the ban: a banned account's open
 - offers stay open and can still be matched and settled. Cancelling them
 - and returning the stakes is not built.
 -}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AdminAPI.BanUser
  ( banUserHandler
  , banUser
  ) where

import           Control.Monad (when)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Logger (logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Reader (ReaderT)
import           Control.Monad.Trans.Except (throwE)
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)

import qualified Data.ByteString.Short as BS (fromShort)
import           Data.Text (Text)
import qualified Data.Text.Encoding as TE

import           Database.Persist
import           Database.Persist.Sql (SqlBackend, rawSql)
import           Servant.API (toQueryParam)

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.UUID (UUID, unUUID)
import           Data.OpEnergy.Account.API.V2.BanUserRequest
                 ( BanUserRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.BanUserResult
                 ( BanUserResult(..)
                 )
import           Data.OpEnergy.Account.API.V2.ModerationComment
                 ( ModerationComment(..)
                 )

import           OpEnergy.Account.Server.V1.Class
                 ( AppM, runLogging, profile
                 , withDBTransactionExceptT
                 )
import           OpEnergy.Account.Server.V1.ModerationLog
                 ( ModerationAction(..)
                 , ModerationTarget(..)
                 , recordModerationTx
                 )
import           OpEnergy.Account.Server.V1.Person
import           OpEnergy.Account.Server.V2.AccountService.CheckModerator
                 ( checkModerator)

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound, cannotBanSelf
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | V2 ban endpoint
banUserHandler
  :: UUID API.Person
  -> API.AccountToken
  -> BanUserRequest
  -> AppM BanUserResult
banUserHandler targetUUID token request =
    let name = "V2.banUserHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ banUser targetUUID token request

-- | business logic for V2 ban
banUser
  :: UUID API.Person
  -> API.AccountToken
  -> BanUserRequest
  -> AppM (Either CallstackError BanUserResult)
banUser targetUUID token request =
    let name = "V2.banUser"
    in profile name $ runExceptPrefixT name $ do
  (Entity _ moderator) <- checkModerator token
  let targetKeyUUID = modelApiUUIDPerson targetUUID
  -- a moderator, who bans their own account, locks themselves out with no
  -- way back, as there is no unban
  when (personUuid moderator == targetKeyUUID) $ throwE cannotBanSelf
  -- The account is read FOR UPDATE and banned in one transaction, so a
  -- rename, or another moderator's ban of the same account, waits for this
  -- transaction to commit instead of landing in between. Without the lock
  -- the moderation log could name a display name the ban never saw, and
  -- two moderators could each read the account as unbanned and each raise
  -- its logins counter
  target <- withDBTransactionExceptT "banUserTx" $ do
    (Entity targetKey target) <- exceptTMaybeT accountNotFound
      $ getPersonForUpdate targetKeyUUID
    now <- fmap utcTimeToPOSIXSeconds (liftIO getCurrentTime)
    lift $ update targetKey
      [ PersonBannedAt =. Just now
      -- the token carries this number and is matched on it, so raising it
      -- revokes every token this account already holds. The logins count is
      -- left alone: it says how many times the account signed in, which a
      -- ban does not change
      , PersonTokenGeneration +=. 1
      , PersonLastUpdated =. now
      ]
    -- in the same transaction as the ban, which is what the log is for: an
    -- account, which is banned with no row saying who banned it, cannot be
    -- answered for afterwards, and a row without the ban would say
    -- something happened, which did not
    lift $ recordModerationTx
      (personUuid moderator)
      BanAccount
      AccountTarget
      (uuidText (personUuid target))
      (Just (toQueryParam (personDisplayName target)))
      (fmap unModerationComment (comment request))
      now
    return target
  return $! BanUserResult
    (apiModelUUIDPerson $ personUuid target)
    (personDisplayName target)

-- | the account of the given uuid, read FOR UPDATE so that the rest of the
-- transaction holds: another transaction, which wants the same row, waits
-- for this one to commit rather than changing it in between.
--
-- 'selectFirst' takes no lock, which is why this is written out: the same
-- reason 'OpEnergy.Offer.Server.V2.CancelAPI.Cancel.getOfferForUpdate'
-- exists in the offer service.
getPersonForUpdate
  :: MonadIO m
  => UUID Person
  -> ReaderT SqlBackend m (Maybe (Entity Person))
getPersonForUpdate uuid = do
  rows <- rawSql "SELECT ?? FROM person WHERE uuid = ? FOR UPDATE"
    [ toPersistValue uuid ]
  return $! case rows of
    (row : _) -> Just row
    _ -> Nothing

-- | the text of a uuid, which is what the moderation log names a target
-- by: its ids are text, because the things a moderator acts on are not of
-- one type.
--
-- The model 'Person' and not the API one: this is the uuid as the row
-- carries it
uuidText :: UUID Person -> Text
uuidText = TE.decodeUtf8 . BS.fromShort . unUUID
