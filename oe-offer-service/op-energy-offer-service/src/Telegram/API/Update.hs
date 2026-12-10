{-- | One update from getUpdates.
 -
 - One type to a module, so its fields are spelled as telegram spells them
 - and need no prefix, which is also what lets the instance be derived. A
 - reader imports this qualified.
 -}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
module Telegram.API.Update
  ( Update(..)
  )where

import           Data.Aeson (FromJSON)
import           GHC.Generics (Generic)

import           Data.OpEnergy.Offer.API.V1.TelegramUpdateID (TelegramUpdateID)
import           Telegram.API.Message (Message)

-- | @message@ and @edited_message@ are both absent from updates this
-- service does not follow, which are ignored rather than refused: the
-- offset still has to move past them.
data Update = Update
  { update_id :: TelegramUpdateID
  , message :: Maybe Message
  , edited_message :: Maybe Message
  }
  deriving (Show, Eq, Generic)

instance FromJSON Update
