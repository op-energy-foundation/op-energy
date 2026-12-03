{-- | V2 internal notification handler: another service tells an account
 - that something it owns has happened.
 -
 - The offer service calls this when an offer expires, when one is
 - accepted, when a contract starts confirming and when one settles. It
 - cannot write the row itself, as the two services keep separate
 - databases, which is also why this cannot be part of the caller's
 - transaction: see the note on failure in the caller.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V2.InternalNotificationAPI.CreateNotification
  ( createNotificationHandler
  , createNotification
  ) where

import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger (logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import           Control.Monad.Trans.Reader (ask)
import           Data.Text (Text)
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Database.Persist
import           Database.Persist.Postgresql (runSqlPersistMPool)

import           Data.OpEnergy.Account.API.V1.UUID (generateRandomUUID)
import           Data.OpEnergy.Account.API.V2.CreateNotificationRequest
                 ( CreateNotificationRequest(..)
                 )
import           Data.OpEnergy.Account.API.V2.CreateNotificationResult
                 ( CreateNotificationResult(..)
                 )

import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), profile, runLogging
                 )
import           OpEnergy.Account.Server.V1.Notification
import           OpEnergy.Account.Server.V1.Person
import           OpEnergy.Account.Server.V2.AccountService.CheckInternalSecret
                 ( checkInternalServiceSecret
                 )
import           OpEnergy.Error
                 ( CallstackError, accountNotFound
                 , eitherThrowJSON, runExceptPrefixT
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | V2 internal/notifications endpoint
createNotificationHandler
  :: Text
  -> CreateNotificationRequest
  -> AppM CreateNotificationResult
createNotificationHandler secret request =
    let name = "V2.createNotificationHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ createNotification secret request

-- | business logic for the V2 internal/notifications endpoint.
--
-- The account is looked up in the same transaction as the insert, so it
-- cannot be gone between finding it and notifying it, which is what the
-- balance endpoints beside this do for the same reason.
--
-- The row is given a random uuid of its own, which is what a client names
-- it by afterwards. Its key is never published: the key is a sequence
-- shared by every account, so the gap between two of an account's own
-- notifications would tell it how many every other account had been sent
-- in between
createNotification
  :: Text
  -> CreateNotificationRequest
  -> AppM (Either CallstackError CreateNotificationResult)
createNotification secret request =
    let name = "V2.createNotification"
    in profile name $ runExceptPrefixT name $ do
  checkInternalServiceSecret secret
  State{ accountDBPool = pool } <- lift ask
  let modelUUID = modelApiUUIDPerson (personUUID request)
  now <- fmap utcTimeToPOSIXSeconds (liftIO getCurrentTime)
  notificationUUID <- liftIO generateRandomUUID
  ExceptT $ liftIO $ flip runSqlPersistMPool pool $ runExceptT $ do
    (Entity key _) <- exceptTMaybeT accountNotFound
      $ selectFirst [ PersonUuid ==. modelUUID ] []
    let row = Notification
          { notificationPersonId = key
          , notificationUuid = notificationUUID
          , notificationKind = kind request
          , notificationTitle = title request
          , notificationBody = body request
          , notificationLink = link request
          , notificationReference = reference request
          , notificationReadAt = Nothing
          , notificationCreatedAt = now
          }
    lift $ insert_ row
    -- the stored row goes back, not only its identifier: the caller
    -- announces it over its websocket, and what a client is shown should
    -- be what this wrote rather than the same parts assembled again
    return $! CreateNotificationResult (notificationInfoFromRow row)
