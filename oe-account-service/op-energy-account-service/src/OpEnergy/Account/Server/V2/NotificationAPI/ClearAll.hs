{-- | V2 clear-all handler: removes every notification of the
 - authenticated account.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Account.Server.V2.NotificationAPI.ClearAll
  ( clearAllHandler
  , clearAll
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
import           OpEnergy.Account.Server.V1.Notification
                 ( clearAllTx
                 , unreadCountTx
                 )
import           OpEnergy.Error
                 ( CallstackError, accountNotFound, dbQueryError
                 , eitherThrowJSON, runExceptPrefixT
                 )
import           OpEnergy.ExceptMaybe (exceptTMaybeT)

-- | V2 notifications delete endpoint
clearAllHandler
  :: API.AccountToken
  -> AppM UnreadCountResult
clearAllHandler token =
    let name = "V2.clearAllHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ clearAll token

-- | business logic for the V2 notifications delete endpoint.
--
-- The delete and the count are one transaction, so the number answered
-- describes what is left rather than what was there a moment before: it
-- is 0 unless a notification arrived while this ran, which is correct, as
-- that one was never cleared.
--
-- Only this account's rows, as the account is part of the predicate
clearAll
  :: API.AccountToken
  -> AppM (Either CallstackError UnreadCountResult)
clearAll token =
    let name = "V2.clearAll"
    in profile name $ runExceptPrefixT name $ do
  (Entity key _) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  unread <- exceptTMaybeT dbQueryError
    $ withDBTransaction "" $ do
      clearAllTx key
      unreadCountTx key
  return $! UnreadCountResult unread
