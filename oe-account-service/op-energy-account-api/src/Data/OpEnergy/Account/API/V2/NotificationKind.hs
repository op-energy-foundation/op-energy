{-- | Closed set of things an account is told about.
 -
 - Taken from the prototype, which is the spec for what a client renders:
 - its notification page picks an icon, a colour and a label per kind, so
 - these names are part of the API and not only of the column.
 -
 - The prototype distinguishes the two sides of a contract rather than the
 - two outcomes: the account, which posted the offer, is told about an
 - @offer_@, and the account, which took it, about a @trade_@. Which of
 - them won is in the title, not in the kind. So one contract settling
 - writes an 'OfferSettled' to the maker and a 'TradeSettled' to the taker,
 - and either of those may carry a win or a loss.
 -
 - A notification is an extra, not a record: every kind here has somewhere
 - else it can be read from -- the wallet's history, the trade list -- so a
 - notification, which was never written, loses the telling and not the
 - fact.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
module Data.OpEnergy.Account.API.V2.NotificationKind
  ( NotificationKind(..)
  , defaultNotificationKind
  , notificationKindToText
  , notificationKindFromText
  ) where

import           Data.Aeson
import           Data.Text                  (Text)
import qualified Data.Text as Text
import           Data.Typeable              (Typeable)
import           GHC.Generics
import           Control.Lens               ((&), (?~))
import           Data.Swagger

-- | the closed set of reasons an account is notified
data NotificationKind
  = System
    -- ^ from the platform rather than from a trade, which is what the
    -- welcome an account is registered with is
  | OfferAccepted
    -- ^ someone took this account's offer, which made a contract
  | OfferExpired
    -- ^ this account's offer reached its last block unmatched, and the
    -- stake of what was never taken was returned
  | OfferCancelled
    -- ^ this account cancelled its own offer, and the stake of what had
    -- not been taken was returned
  | TradeLive
    -- ^ this account took someone's offer, which made a contract. The
    -- maker is told separately, as 'OfferAccepted'
  | OfferConfirming
    -- ^ the target block of a contract, which this account made by
    -- posting the offer, has been mined
  | TradeConfirming
    -- ^ the target block of a contract, which this account took, has been
    -- mined
  | OfferSettled
    -- ^ a contract, which this account made by posting the offer, has
    -- settled. Won or lost: the title says which
  | TradeSettled
    -- ^ a contract, which this account took, has settled. Won or lost:
    -- the title says which
  | WalletFunded
    -- ^ sats arrived in this account's wallet
  deriving (Show, Eq, Ord, Generic, Typeable, Enum, Bounded)

-- | lowercase serialisation, so the stored value stays readable in psql
-- and matches the names the prototype's renderer switches on
notificationKindToText :: NotificationKind -> Text
notificationKindToText System          = "system"
notificationKindToText OfferAccepted   = "offer_accepted"
notificationKindToText OfferExpired    = "offer_expired"
notificationKindToText OfferCancelled  = "offer_cancelled"
notificationKindToText TradeLive       = "trade_live"
notificationKindToText OfferConfirming = "offer_confirming"
notificationKindToText TradeConfirming = "trade_confirming"
notificationKindToText OfferSettled    = "offer_settled"
notificationKindToText TradeSettled    = "trade_settled"
notificationKindToText WalletFunded    = "wallet_funded"

notificationKindFromText :: Text -> Either Text NotificationKind
notificationKindFromText "system"           = Right System
notificationKindFromText "offer_accepted"   = Right OfferAccepted
notificationKindFromText "offer_expired"    = Right OfferExpired
notificationKindFromText "offer_cancelled"  = Right OfferCancelled
notificationKindFromText "trade_live"       = Right TradeLive
notificationKindFromText "offer_confirming" = Right OfferConfirming
notificationKindFromText "trade_confirming" = Right TradeConfirming
notificationKindFromText "offer_settled"    = Right OfferSettled
notificationKindFromText "trade_settled"    = Right TradeSettled
notificationKindFromText "wallet_funded"    = Right WalletFunded
notificationKindFromText other              =
  Left $ "NotificationKind: unknown kind: " <> other

defaultNotificationKind :: NotificationKind
defaultNotificationKind = System

instance ToJSON NotificationKind where
  toJSON = toJSON . notificationKindToText
instance FromJSON NotificationKind where
  parseJSON = withText "NotificationKind"
    $ either (fail . Text.unpack) pure . notificationKindFromText
instance ToSchema NotificationKind where
  declareNamedSchema _ = pure
    $ NamedSchema (Just "NotificationKind") $ mempty
    & type_ ?~ SwaggerString
    & enum_ ?~ map (toJSON . notificationKindToText) [minBound .. maxBound]
    & example ?~ toJSON defaultNotificationKind
