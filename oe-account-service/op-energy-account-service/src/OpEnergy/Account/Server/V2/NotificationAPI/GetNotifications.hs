{-- | V2 notifications handler: what the authenticated account has been
 - told, newest first.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V2.NotificationAPI.GetNotifications
  ( getNotificationsHandler
  , getNotifications
  , defaultLimit
  , maxLimit
  ) where

import           Control.Monad.Logger (logError)
import qualified Data.List as List
import           Data.Maybe (fromMaybe)
import           Data.Word (Word32)
import           Database.Persist (Entity(..))

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.UUID (UUID)
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )
import           Data.OpEnergy.Account.API.V2.NotificationsResult
                 ( NotificationsResult(..)
                 )

import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken
                 )
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, profile, runLogging, withDBTransaction
                 )
import           OpEnergy.Account.Server.V1.Notification
                 ( notificationInfoFrom
                 , notificationsPageTx
                 , unreadCountTx
                 )
import           OpEnergy.Error
                 ( CallstackError, accountNotFound, dbQueryError
                 , eitherThrowJSON, runExceptPrefixT
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | how many notifications a page holds when the caller does not say, and
-- the most it may ask for. Held here rather than in the config, as the
-- bell shows a short list and nothing deploys a different one
defaultLimit, maxLimit :: Int
defaultLimit = 20
maxLimit = 100

-- | V2 notifications endpoint
getNotificationsHandler
  :: API.AccountToken
  -> Maybe (UUID NotificationInfo)
  -> Maybe Word32
  -> AppM NotificationsResult
getNotificationsHandler token mbefore mlimit =
    let name = "V2.getNotificationsHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ getNotifications token mbefore mlimit

-- | business logic for the V2 notifications endpoint. The page and the
-- unread count are read in one transaction, so the list a client renders
-- and the number on its bell describe the same moment: read apart, a
-- notification arriving between the two is counted but not shown.
--
-- No isolation level is set for it. The wallet history asks for repeatable
-- read because its count numbers the pages its reader walks, and a count,
-- which disagrees with the page, loses or repeats a row. Here the count is
-- only the unread figure beside a cursor-paged list, so the worst a fresh
-- snapshot costs is a bell one ahead of the list it sits above, which the
-- next read corrects
getNotifications
  :: API.AccountToken
  -> Maybe (UUID NotificationInfo)
  -> Maybe Word32
  -> AppM (Either CallstackError NotificationsResult)
getNotifications token mbefore mlimit =
    let name = "V2.getNotifications"
    in profile name $ runExceptPrefixT name $ do
  (Entity key _) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  let limitV = max 1 $ min maxLimit
        $ fromMaybe defaultLimit (fmap fromIntegral mlimit)
  (rows, hasMoreV, unread) <- exceptTMaybeT dbQueryError
    $ withDBTransaction "" $ do
      (rowsV, hasMoreV) <- notificationsPageTx key mbefore limitV
      unreadV <- unreadCountTx key
      return (rowsV, hasMoreV, unreadV)
  return $! NotificationsResult
    { results = List.map notificationInfoFrom rows
    , limit = fromIntegral limitV
    , hasMore = hasMoreV
    , unreadCount = unread
    }
