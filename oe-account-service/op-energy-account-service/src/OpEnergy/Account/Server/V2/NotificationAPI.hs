{-- | Handler wiring for the Notification API subset.
 -}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE DuplicateRecordFields      #-}
module OpEnergy.Account.Server.V2.NotificationAPI
  ( handlers
  )where

import           Data.Word (Word32)
import           Servant

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.UUID (UUID)
import           Data.OpEnergy.Account.API.V2.NotificationAPI
                 ( NotificationAPI
                 )
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )
import           Data.OpEnergy.Account.API.V2.NotificationsResult
                 ( NotificationsResult
                 )
import           Data.OpEnergy.Account.API.V2.UnreadCountResult
                 ( UnreadCountResult
                 )
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, AppT
                 )

import qualified OpEnergy.Account.Server.V2.NotificationAPI.ClearAll
                 as ClearAll
import qualified OpEnergy.Account.Server.V2.NotificationAPI.GetNotifications
                 as GetNotifications
import qualified OpEnergy.Account.Server.V2.NotificationAPI.GetUnreadCount
                 as GetUnreadCount
import qualified OpEnergy.Account.Server.V2.NotificationAPI.MarkAllRead
                 as MarkAllRead
import qualified OpEnergy.Account.Server.V2.NotificationAPI.MarkRead
                 as MarkRead

-- | see Data.OpEnergy.Account.API.V2.NotificationAPI for the API
-- definition, including why the named routes come before the captured one
handlers :: ServerT NotificationAPI (AppT Handler)
handlers
  = ( GetNotifications.getNotificationsHandler
      :: API.AccountToken
      -> Maybe (UUID NotificationInfo)
      -> Maybe Word32
      -> AppM NotificationsResult
    )

  :<|> ( ClearAll.clearAllHandler
         :: API.AccountToken
         -> AppM UnreadCountResult
       )

  :<|> ( GetUnreadCount.getUnreadCountHandler
         :: API.AccountToken
         -> AppM UnreadCountResult
       )

  :<|> ( MarkAllRead.markAllReadHandler
         :: API.AccountToken
         -> AppM UnreadCountResult
       )

  :<|> ( MarkRead.markReadHandler
         :: API.AccountToken
         -> UUID NotificationInfo
         -> AppM UnreadCountResult
       )
