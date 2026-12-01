{-- | V2 mark-all-read handler: marks every notification of the
 - authenticated account read.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V2.NotificationAPI.MarkAllRead
  ( markAllReadHandler
  , markAllRead
  ) where

import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Logger (logError)
import           Data.Time.Clock (getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Database.Persist (Entity(..))

import qualified Data.OpEnergy.Account.API.V1.Account as API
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
                 ( markAllReadTx
                 , unreadCountTx
                 )
import           OpEnergy.Error
                 ( CallstackError, accountNotFound, dbQueryError
                 , eitherThrowJSON, runExceptPrefixT
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | V2 notifications/read-all endpoint
markAllReadHandler
  :: API.AccountToken
  -> AppM UnreadCountResult
markAllReadHandler token =
    let name = "V2.markAllReadHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ markAllRead token

-- | business logic for the V2 notifications/read-all endpoint.
--
-- The count is read in the same transaction as the update, so it is 0
-- unless a notification arrived while this ran -- which is correct, as
-- that one has not been read
markAllRead
  :: API.AccountToken
  -> AppM (Either CallstackError UnreadCountResult)
markAllRead token =
    let name = "V2.markAllRead"
    in profile name $ runExceptPrefixT name $ do
  (Entity key _) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  now <- fmap utcTimeToPOSIXSeconds (liftIO getCurrentTime)
  unread <- exceptTMaybeT dbQueryError
    $ withDBTransaction "" $ do
      markAllReadTx key now
      unreadCountTx key
  return $! UnreadCountResult unread
