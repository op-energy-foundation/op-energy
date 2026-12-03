{-- | Handler wiring for the internal Notification API subset.
 -}
{-# LANGUAGE GADTs                      #-}
module OpEnergy.Account.Server.V2.InternalNotificationAPI
  ( handlers
  ) where

import           Data.Text (Text)
import           Servant

import           Data.OpEnergy.Account.API.V2.CreateNotificationRequest
                 ( CreateNotificationRequest
                 )
import           Data.OpEnergy.Account.API.V2.CreateNotificationResult
                 ( CreateNotificationResult
                 )
import           Data.OpEnergy.Account.API.V2.InternalNotificationAPI
                 ( InternalNotificationAPI
                 )
import           OpEnergy.Account.Server.V1.Class (AppM, AppT)

import qualified OpEnergy.Account.Server.V2.InternalNotificationAPI.CreateNotification
                 as CreateNotification

handlers :: ServerT InternalNotificationAPI (AppT Handler)
handlers
  = ( CreateNotification.createNotificationHandler
      :: Text
      -> CreateNotificationRequest
      -> AppM CreateNotificationResult
    )
