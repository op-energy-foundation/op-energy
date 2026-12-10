{-- | An account's standing in a chat, as getChatMember answers it.
 -
 - One type to a module, so its fields are spelled as telegram spells them
 - and need no prefix, which is also what lets the instance be derived. A
 - reader imports this qualified.
 -}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
module Telegram.API.ChatMember
  ( ChatMember(..)
  )where

import           Data.Aeson (FromJSON)
import           Data.Text (Text)
import           GHC.Generics (Generic)

-- | Used to find out whether the bot is still an administrator of the group
-- it is supposed to be mirroring.
data ChatMember = ChatMember
  { status :: Text
  , can_delete_messages :: Maybe Bool
  , can_restrict_members :: Maybe Bool
  }
  deriving (Show, Eq, Generic)

instance FromJSON ChatMember
