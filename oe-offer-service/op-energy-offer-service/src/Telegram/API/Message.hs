{-- | One message.
 -
 - One type to a module, so its fields are spelled as telegram spells them
 - and need no prefix. A reader imports this qualified.
 -
 - This is the one type here whose instance can not be derived: it drops
 - @from@ for a message, which an anonymous administrator sent -- see
 - 'Message'.
 -}
{-# LANGUAGE OverloadedStrings #-}
module Telegram.API.Message
  ( Message(..)
  , senderDisplayNameOf
  , isGroupMessage
  , isPrivateMessage
  )where

import           Data.Aeson (FromJSON(..), withObject, (.:), (.:?))
import           Data.Int (Int64)
import           Data.Maybe (fromMaybe, isJust)
import           Data.Text (Text)
import qualified Data.Text as Text

import qualified Telegram.API.Chat as Chat
import           Telegram.API.Chat (Chat)
import qualified Telegram.API.User as User
import           Telegram.API.User (User)

-- | A message sent by an anonymous administrator carries @sender_chat@,
-- the group itself. telegram fills @from@ for one too, with a stand-in
-- account of its own, which 'FromJSON' drops -- so @from@ here is set only
-- where a person sent the message.
data Message = Message
  { message_id :: Int64
  , chat :: Chat
  , from :: Maybe User
  , sender_chat :: Maybe Chat
  , date :: Int64
  , edit_date :: Maybe Int64
  , text :: Maybe Text
  }
  deriving (Show, Eq)

instance FromJSON Message where
  parseJSON = withObject "Message" $ \v -> do
    messageIdV <- v .: "message_id"
    chatV <- v .: "chat"
    mfrom <- v .:? "from"
    msenderChat <- v .:? "sender_chat"
    dateV <- v .: "date"
    meditDate <- v .:? "edit_date"
    mtext <- v .:? "text"
    return $! Message
      { message_id = messageIdV
      , chat = chatV
      -- a message with a sender_chat was not sent by a person: it is an
      -- anonymous administrator, or the group itself. telegram still fills
      -- "from" in that case, with a stand-in account of its own called
      -- "Group Anonymous Bot", for clients, which predate sender_chat.
      -- Kept, it would be shown as the sender's name and offered as the
      -- account to ban -- a shared stand-in, which belongs to nobody, so
      -- banning it would catch every anonymous administrator at once and
      -- the person, who actually spoke, not at all
      , from = if isJust msenderChat then Nothing else mfrom
      , sender_chat = msenderChat
      , date = dateV
      , edit_date = meditDate
      , text = mtext
      }

-- | the name a message is shown under.
--
-- @first_name@ is the only name telegram always has, so it is what a sender
-- is shown as, with the last name where there is one. A message with no
-- sender was sent by an anonymous administrator or by the group itself: it
-- carries the group instead, so the group's title is what it is shown
-- under. telegram does fill @from@ for those messages, with a stand-in
-- account of its own, but 'FromJSON' drops it there -- see 'Message' --
-- so what arrives here has a sender only where a person sent it.
--
-- Example:
--
-- > senderDisplayNameOf message -- "Some Name"
senderDisplayNameOf :: Message -> Text
senderDisplayNameOf message = case from message of
  Just sender -> Text.unwords
    $! filter (not . Text.null)
    $! [ User.first_name sender, fromMaybe "" (User.last_name sender) ]
  Nothing -> fromMaybe "anonymous"
    (sender_chat message >>= Chat.title)

-- | whether this message was said in a group, which is the only kind the
-- mirror shows. A channel is not one: in a channel only administrators may
-- post, so a channel is not somewhere traders talk to each other.
isGroupMessage :: Message -> Bool
isGroupMessage message =
  Chat.chatType (chat message) `elem` [ "group", "supergroup" ]

-- | whether this message was said to the bot one to one, which is how an
-- account is connected.
isPrivateMessage :: Message -> Bool
isPrivateMessage message = Chat.chatType (chat message) == "private"
