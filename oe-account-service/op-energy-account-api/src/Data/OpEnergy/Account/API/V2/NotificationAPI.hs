{-- | Notification endpoints of the account service: what an account has
 - been told, how much of it is unread, and marking it read.
 -
 - The notifications of every service are kept here, by the service, which
 - owns accounts, so a client reads one feed and one unread count rather
 - than joining several. The offer service writes the ones about offers and
 - contracts through the internal endpoint beside these.
 -}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE DuplicateRecordFields      #-}
module Data.OpEnergy.Account.API.V2.NotificationAPI
  ( NotificationAPI
  , NotificationAuth
  , GetNotificationsAPI
  , GetUnreadCountAPI
  , MarkReadAPI
  , MarkAllReadAPI
  , ClearAllAPI
  ) where

import           Data.Word (Word32)
import           Servant.API

import           Data.OpEnergy.Account.API.V1.Account (AccountToken)
import           Data.OpEnergy.Account.API.V1.UUID (UUID)
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )
import           Data.OpEnergy.Account.API.V2.NotificationsResult
                 ( NotificationsResult
                 )
import           Data.OpEnergy.Account.API.V2.UnreadCountResult
                 ( UnreadCountResult
                 )

-- | the account token header every notification endpoint requires
type NotificationAuth
  = Header'
     '[ Required
      , Strict
      , Description "Account token gotten from /login or /register"
      ]
     "Authorization"
     AccountToken

-- | one page of this account's notifications, newest first
type GetNotificationsAPI
  = NotificationAuth
    :> QueryParam'
       '[ Optional
        , Strict
        , Description "return the notifications older than this one. \
                      \Omitted, the newest are returned"
        ]
       "before"
       (UUID NotificationInfo)
    :> QueryParam'
       '[ Optional
        , Strict
        , Description "largest number of notifications to return"
        ]
       "limit"
       Word32
    :> Description "Returns the notifications of the authenticated \
                   \account, newest first, with its unread count."
    :> Get '[JSON] NotificationsResult

-- | removes every notification of the account
type ClearAllAPI
  = NotificationAuth
    :> Description "Removes every notification of the authenticated \
                   \account, and returns the unread count left, which is \
                   \0. They are deleted rather than hidden: what each one \
                   \reported can still be read from what it reported on."
    :> Delete '[JSON] UnreadCountResult

-- | the unread count on its own, which is what a client polls
type GetUnreadCountAPI
  = NotificationAuth
    :> Description "Returns how many notifications of the authenticated \
                   \account have not been read."
    :> Get '[JSON] UnreadCountResult

-- | marks one notification read
type MarkReadAPI
  = NotificationAuth
    :> Capture' '[Description "notification to mark read"]
         "uuid" (UUID NotificationInfo)
    :> "read"
    :> Description "Marks the given notification of the authenticated \
                   \account read, and returns the unread count left. \
                   \Marking one, which is already read, changes nothing \
                   \and is not an error."
    :> Put '[JSON] UnreadCountResult

-- | marks every unread notification of the account read
type MarkAllReadAPI
  = NotificationAuth
    :> Description "Marks every notification of the authenticated account \
                   \read, and returns the unread count left, which is 0."
    :> Put '[JSON] UnreadCountResult

-- | everything served under /api/v2/account/notifications.
--
-- The two named routes come before the one, which captures an identifier:
-- servant tries them in the order they are written, so a capture placed
-- first would take \"unread-count\" for an identifier and answer that no
-- such notification exists
type NotificationAPI
  = GetNotificationsAPI
  :<|> ClearAllAPI
  :<|> "unread-count" :> GetUnreadCountAPI
  :<|> "read-all" :> MarkAllReadAPI
  :<|> MarkReadAPI
