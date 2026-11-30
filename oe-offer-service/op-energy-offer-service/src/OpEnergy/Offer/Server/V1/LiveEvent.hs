{-- | This module defines events, which are sent to websocket connections
 - through the broadcast channel in 'OpEnergy.Offer.Server.V1.Class.State'.
 -}
module OpEnergy.Offer.Server.V1.LiveEvent
  ( LiveEvent(..)
  , changedBalance
  , broadcast
  , broadcastWithBalances
  , notificationFor
  ) where

import           Data.Word (Word64)

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo
                 )
import           Data.OpEnergy.Offer.API.V1.LiveMessage (LiveMessage)

-- | one change, which should be announced to websocket connections
data LiveEvent = LiveEvent
  { liveEventMessage :: Maybe LiveMessage
    -- ^ sent to every connection, where there is something every
    -- connection should hear. 'Nothing' for a change, which concerns one
    -- account only: a notification is addressed to its account and to
    -- nobody else, and a broadcast carrying nothing would still take a
    -- sequence number and so still look to every client like a message it
    -- might have missed
  , liveEventBalances :: [(AccountAPI.UUID AccountAPI.Person, Word64)]
    -- ^ the balances this change has set: each is sent as
    -- 'LiveMessageMyBalance' to the connections authenticated as its account
  , liveEventNotifications
      :: [(AccountAPI.UUID AccountAPI.Person, NotificationInfo)]
    -- ^ the notifications this change has written: each is sent as
    -- 'LiveMessageMyNotification' to the connections authenticated as its
    -- account, by the same lookup the balances use
  }

-- | 'liveEventBalances' entry for the given account after an attempt to
-- change its balance: the new balance, or none if the attempt failed
changedBalance
  :: AccountAPI.UUID AccountAPI.Person
  -> Either e Sats
  -> [(AccountAPI.UUID AccountAPI.Person, Word64)]
changedBalance person =
  either (const []) (\(Sats balance) -> [(person, balance)])

-- | an event, which every connection should hear and which changes no
-- balance. Most events are this, so they say so rather than repeating two
-- empty lists
--
-- Example:
--
-- > publishLiveEvent $! broadcast (LiveMessageBlockNew height mediantime)
broadcast :: LiveMessage -> LiveEvent
broadcast message = LiveEvent (Just message) [] []

-- | an event, which every connection should hear and which also sets the
-- balance of one or more accounts
--
-- Example:
--
-- > publishLiveEvent $! broadcastWithBalances
-- >   (LiveMessageOfferChanged offerInfo)
-- >   (changedBalance person ecredited)
broadcastWithBalances
  :: LiveMessage
  -> [(AccountAPI.UUID AccountAPI.Person, Word64)]
  -> LiveEvent
broadcastWithBalances message balances = LiveEvent (Just message) balances []

-- | a notification for one account, which nothing is broadcast for
--
-- Example:
--
-- > publishLiveEvent $! notificationFor person notification
notificationFor
  :: AccountAPI.UUID AccountAPI.Person
  -> NotificationInfo
  -> LiveEvent
notificationFor person notification =
  LiveEvent Nothing [] [(person, notification)]
