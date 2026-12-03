{-- | V2 unread count handler: how many notifications the authenticated
 - account has not read.
 -
 - Its own endpoint, because this is the one a frontend asks for on a timer
 - while its websocket is not connected, and answering it should not read
 - a page of rows to count them.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V2.NotificationAPI.GetUnreadCount
  ( getUnreadCountHandler
  , getUnreadCount
  ) where

import           Control.Monad.Logger (logError)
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
import           OpEnergy.Account.Server.V1.Notification (unreadCountTx)
import           OpEnergy.Error
                 ( CallstackError, accountNotFound, dbQueryError
                 , eitherThrowJSON, runExceptPrefixT
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | V2 notifications/unread-count endpoint
getUnreadCountHandler
  :: API.AccountToken
  -> AppM UnreadCountResult
getUnreadCountHandler token =
    let name = "V2.getUnreadCountHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ getUnreadCount token

-- | business logic for the V2 notifications/unread-count endpoint
getUnreadCount
  :: API.AccountToken
  -> AppM (Either CallstackError UnreadCountResult)
getUnreadCount token =
    let name = "V2.getUnreadCount"
    in profile name $ runExceptPrefixT name $ do
  (Entity key _) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  unread <- exceptTMaybeT dbQueryError
    $ withDBTransaction "" $ unreadCountTx key
  return $! UnreadCountResult unread
