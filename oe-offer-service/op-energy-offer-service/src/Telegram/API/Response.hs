{-- | What every telegram API call answers with: either the result or the
 - reason telegram gave for refusing.
 -
 - One type to a module, so its fields are spelled as telegram spells them
 - and need no prefix, which is also what lets the instance be derived. A
 - reader imports this qualified.
 -}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
module Telegram.API.Response
  ( Response(..)
  )where

import           Data.Aeson (FromJSON)
import           Data.Text (Text)
import           GHC.Generics (Generic)

-- | telegram answers 200 with @ok: false@ for a refusal, so this says
-- whether a call succeeded and the status code does not. A refusal carries
-- telegram's own description of it, which is safe to repeat: it describes
-- the refusal, not the request.
data Response a = Response
  { ok :: Bool
  , result :: Maybe a
  , error_code :: Maybe Int
  , description :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON a => FromJSON (Response a)
