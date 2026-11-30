{-- | V2 mark-read handler: marks one notification of the authenticated
 - account read.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V2.NotificationAPI.MarkRead
  ( markReadHandler
  , markRead
  ) where

import           Control.Monad (unless)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger (logError)
import           Control.Monad.Trans.Except (throwE)
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Database.Persist (Entity(..))

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.UUID (UUID)
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )
import           Data.OpEnergy.Account.API.V2.UnreadCountResult
                 ( UnreadCountResult(..)
                 )

import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken
                 )
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, profile, runLogging, withDBTransaction
                 )
import           OpEnergy.Account.Server.V1.Notification
                 ( markReadTx
                 , notificationExistsTx
                 , unreadCountTx
                 )
import           OpEnergy.Error
                 ( CallstackError, accountNotFound, dbQueryError
                 , eitherThrowJSON, notificationNotFound
                 , runExceptPrefixT
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | V2 notifications/:uuid/read endpoint
markReadHandler
  :: API.AccountToken
  -> UUID NotificationInfo
  -> AppM UnreadCountResult
markReadHandler token notificationUUID =
    let name = "V2.markReadHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ markRead token notificationUUID

-- | business logic for the V2 notifications/:uuid/read endpoint.
--
-- The mark and the count that follows it are one transaction, so the
-- number answered is the one this call produced rather than one another
-- notification has already moved.
--
-- Marking a notification, which is already read, is not an error: a client
-- pressing a row twice, or two tabs of it pressing once each, means the
-- same thing both times and should be told the same thing. A uuid, which
-- is not this account's to mark, is a not-found, and a uuid of another
-- account's notification answers the same way as one of nobody's -- told
-- apart, the endpoint would say whether a notification exists elsewhere
markRead
  :: API.AccountToken
  -> UUID NotificationInfo
  -> AppM (Either CallstackError UnreadCountResult)
markRead token notificationUUID =
    let name = "V2.markRead"
    in profile name $ runExceptPrefixT name $ do
  (Entity key _) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  now <- fmap utcTimeToPOSIXSeconds (liftIO getCurrentTime)
  (marked, exists, unread) <- exceptTMaybeT dbQueryError
    $ withDBTransaction "" $ do
      markedV <- markReadTx key notificationUUID now
      -- only worth asking when nothing was marked: then it is either a
      -- notification, which was read before this call, or none of this
      -- account's
      existsV <- if markedV
        then return True
        else notificationExistsTx key notificationUUID
      unreadV <- unreadCountTx key
      return (markedV, existsV, unreadV)
  unless (marked || exists) $ throwE notificationNotFound
  return $! UnreadCountResult unread
