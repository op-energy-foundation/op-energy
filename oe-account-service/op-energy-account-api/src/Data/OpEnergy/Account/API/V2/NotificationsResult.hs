{-- | One page of an account's notifications, newest first.
 -
 - Paged by a cursor rather than by a page number: an account is notified
 - while it is reading, so every new notification shifts what a page number
 - names, and the second page read by number would repeat a row the first
 - page already showed. The cursor names a row, so the page after it is the
 - same page however many arrive in between. This is what the trade chat's
 - feed does, for the same reason.
 -
 - No total is reported with it. A total is what page numbers need, and
 - counting every notification of an account on each page read is work for
 - something nothing uses. The unread count is reported, because the bell
 - shows it.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.NotificationsResult
  ( NotificationsResult(..)
  , defaultNotificationsResult
  ) where

import           Data.Aeson
import           Data.Swagger
import           Control.Lens
import           Data.Typeable              (Typeable)
import           Data.Word                  (Word32, Word64)
import           GHC.Generics

import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo(..)
                 , defaultNotificationInfo
                 )

-- | one page of notifications, newest first
data NotificationsResult = NotificationsResult
  { results :: [ NotificationInfo ]
  , limit :: Word32
    -- ^ the largest number of rows this page could have held
  , hasMore :: Bool
    -- ^ whether there are older notifications after this page, so a client
    -- knows to offer another read without making one to find out
  , unreadCount :: Word64
    -- ^ unread notifications of this account, so the page and the bell
    -- agree without a second call
  }
  deriving (Show, Generic, Typeable)

defaultNotificationsResult :: NotificationsResult
defaultNotificationsResult = NotificationsResult
  { results = [ defaultNotificationInfo ]
  , limit = 20
  , hasMore = False
  , unreadCount = 1
  }

instance ToJSON NotificationsResult
instance FromJSON NotificationsResult
instance ToSchema NotificationsResult where
  declareNamedSchema proxy = genericDeclareNamedSchema defaultSchemaOptions proxy
    & mapped.schema.description ?~ "NotificationsResult schema"
    & mapped.schema.example ?~ toJSON defaultNotificationsResult
