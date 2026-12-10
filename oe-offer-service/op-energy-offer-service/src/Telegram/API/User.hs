{-- | An account, as telegram describes one.
 -
 - One type to a module, so its fields are spelled as telegram spells them
 - and need no prefix, which is also what lets the instance be derived. A
 - reader imports this qualified. "id" shadows Prelude's, which is hidden
 - here rather than worked around with a prefix.
 -}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
module Telegram.API.User
  ( User(..)
  )where

import           Prelude hiding (id)

import           Data.Aeson (FromJSON)
import           Data.Text (Text)
import           GHC.Generics (Generic)

import           Data.OpEnergy.Offer.API.V1.TelegramUserID (TelegramUserID)

-- | @first_name@ is required and everything else is not: most accounts have
-- no username at all, which is why a username is never what a sender is
-- shown as or matched by.
--
-- The id arrives as the number telegram sent: 'TelegramUserID' deliberately
-- does not verify what it is given in JSON -- see that module -- so no id
-- telegram issued can fail a poll. A caller's own id is verified where it
-- arrives, in 'FromHttpApiData'.
data User = User
  { id :: TelegramUserID
  , first_name :: Text
  , last_name :: Maybe Text
  , username :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON User
