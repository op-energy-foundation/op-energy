{-- | Shared formatting for the text of a notification.
 -
 - A notification's body is stored as the sentence a client shows, so the
 - numbers in it are already part of the text by the time anybody reads
 - them. Both services write notifications and both have to write a number
 - the same way, which is what this is for: in the account api package
 - because it is the one both of them depend on.
 -}
{-# LANGUAGE OverloadedStrings #-}
module Data.OpEnergy.Account.API.V2.NotificationText
  ( groupedNumber
  ) where

import           Data.Text (Text)
import qualified Data.Text as Text

-- | a number as the prototype writes one: grouped in threes with commas,
-- which is what its toLocaleString() produces for the locale it runs in.
--
-- Example:
--
-- > groupedNumber 99000 == "99,000"
groupedNumber :: Integral a => a -> Text
groupedNumber n =
  let digits = Text.pack (show (toInteger n))
      (sign, bare) = case Text.uncons digits of
        Just ('-', rest) -> ("-", rest)
        _ -> ("", digits)
      -- grouped from the right, so the leading group is the short one
      chunks = reverse
        $ map Text.reverse
        $ Text.chunksOf 3 (Text.reverse bare)
  in sign <> Text.intercalate "," chunks
