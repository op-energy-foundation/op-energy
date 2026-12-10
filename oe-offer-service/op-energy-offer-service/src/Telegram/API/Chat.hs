{-- | A group, a channel or a one to one conversation with the bot.
 -
 - One type to a module, so its fields are spelled as telegram spells them
 - and need no prefix. A reader imports this qualified.
 -
 - One name can not be taken as it is: telegram's "type" is a reserved word,
 - so that field is 'chatType' and a label modifier maps it back. "id"
 - shadows Prelude's, which is hidden here rather than prefixed.
 -}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
module Telegram.API.Chat
  ( Chat(..)
  )where

import           Prelude hiding (id)

import           Data.Aeson
                 ( FromJSON(..), defaultOptions, fieldLabelModifier
                 , genericParseJSON
                 )
import           Data.Text (Text)
import           GHC.Generics (Generic)

import           Data.OpEnergy.Offer.API.V1.TelegramChatID (TelegramChatID)

-- | @type@ is what tells them apart, and the mirror cares: a message in the
-- group is chat to be shown, a message in a private conversation is
-- somebody talking to the bot.
data Chat = Chat
  { id :: TelegramChatID
  , chatType :: Text
    -- ^ telegram's @type@, which can not be a field name here
  , title :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON Chat where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = chatFieldLabel }

-- | telegram's name for each field: the one, which can not be a field name
-- here, and the rest as they are
chatFieldLabel :: String -> String
chatFieldLabel "chatType" = "type"
chatFieldLabel label = label
