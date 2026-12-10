{-- | Ties a telegram account to an op energy one, so the trade chat can
 - show both names.
 -
 - Connecting is the account owner's own doing and nothing happens without
 - it: a sender, who never connected, is shown by their telegram name alone,
 - which is what everybody is shown by to begin with.
 -
 - It is done with a one time code rather than by asking somebody to type
 - their username into telegram. The website makes a code for the account,
 - which is signed in, and puts it in a link to the bot; pressing Start
 - sends that code to the bot from the telegram account, which pressed it.
 - So the two are proved to be the same person by the act of pressing, and
 - nobody can claim an account they do not hold by guessing a name.
 -
 - The code is single use and short lived, because anybody who gets hold of
 - one before it is used could connect their own telegram to somebody
 - else's account.
 -}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE EmptyDataDecls             #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE UndecidableInstances       #-}
module OpEnergy.Offer.Server.V1.TelegramLink
  where

import           Control.Monad.IO.Class (MonadIO)
import           Control.Monad.Trans.Reader (ReaderT)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import           Data.Time.Clock (UTCTime)
import           GHC.Generics

import           Data.Maybe (isJust)
import           Database.Persist
import           Database.Persist.Sql (SqlBackend, updateWhereCount)
import           Database.Persist.TH

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import           Data.OpEnergy.Offer.API.V1.TelegramUserID(TelegramUserID)

-- the PersistField instances of the telegram id wrappers, which the
-- model below needs
import           OpEnergy.Offer.Server.V1.TelegramIDs()

share [mkPersist sqlSettings, mkMigrate "migrateTelegramLink"] [persistLowerCase|
-- | one telegram account, which belongs to one op energy account
TelegramLink
  telegramUserId TelegramUserID
  personUUID (AccountAPI.UUID AccountAPI.Person) -- the op energy account, as the cross service UUID rather than a local key: this service has no accounts table of its own
  opEnergyDisplayName AccountAPI.DisplayName -- their op energy name as it was when they connected. Not refreshed: this service is never told about a rename, so an account, which renames itself, keeps the old name in the chat until it disconnects and connects again
  linkedAt UTCTime
  UniqueTelegramLinkTelegram telegramUserId -- one telegram account cannot be claimed by two op energy accounts
  UniqueTelegramLinkPerson personUUID -- and one op energy account cannot claim two telegram accounts
  deriving Eq Show Generic

-- | a code handed out by the website and spent by pressing Start in telegram
TelegramLinkCode
  code Text
  personUUID (AccountAPI.UUID AccountAPI.Person)
  opEnergyDisplayName AccountAPI.DisplayName -- taken when the code was made, so spending it needs no second lookup
  expiresAt UTCTime
  usedAt UTCTime Maybe -- single use: a code, which somebody else got hold of before it was spent, would connect their telegram to this account
  UniqueTelegramLinkCode code
  UniqueTelegramLinkCodePerson personUUID -- one unspent code per account, enforced here rather than by deleting first: two requests, which delete nothing and then insert, both leave a redeemable code, so asking for a replacement would not revoke the one before it
  deriving Eq Show Generic
|]

-- | the op energy names of the given telegram accounts.
--
-- Read once for a whole page of the feed rather than once per message: a
-- page is twenty messages and they are mostly from the same few people.
--
-- Example:
--
-- > names <- opEnergyNamesTx [ TelegramUserID 775566, TelegramUserID 775567 ]
opEnergyNamesTx
  :: MonadIO m
  => [TelegramUserID]
  -> ReaderT SqlBackend m (Map.Map TelegramUserID AccountAPI.DisplayName)
opEnergyNamesTx [] = return Map.empty
opEnergyNamesTx telegramUserIds = do
  links <- selectList [ TelegramLinkTelegramUserId <-. telegramUserIds ] []
  return $! Map.fromList
    [ ( telegramLinkTelegramUserId link, telegramLinkOpEnergyDisplayName link )
    | Entity _ link <- links
    ]

-- | stores a code for an account, replacing any it already had.
--
-- One unspent code per account, so asking twice does not leave the first
-- one lying around able to connect somebody else's telegram.
--
-- What makes that true is the unique on the account, not the order of the
-- statements here. It used to delete the account's row and insert a new
-- one: two requests arriving together both delete nothing -- neither can
-- see the other's uncommitted row -- and then both insert, leaving two
-- codes, either of which still connects a telegram to this account, so
-- asking for a replacement did not revoke the code before it. With the
-- constraint in place that outcome is not reachable: the row is replaced
-- where it stands, and of two requests, which race to create the first
-- one, the loser is refused rather than quietly adding a second code.
--
-- The shared row is also what orders this against a redemption, which
-- claims it by its code ('redeemLinkCodeTx'): either the redemption
-- commits first, and this then issues a fresh code for an account, which
-- is now connected, or this commits first and the redemption finds no row
-- carrying the code it was given.
putLinkCodeTx
  :: MonadIO m
  => Text
  -> AccountAPI.UUID AccountAPI.Person
  -> AccountAPI.DisplayName
  -> UTCTime
  -> ReaderT SqlBackend m ()
putLinkCodeTx code' personUUID' displayName expiresAt' = do
  _ <- upsertBy
    (UniqueTelegramLinkCodePerson personUUID')
    ( TelegramLinkCode
      { telegramLinkCodeCode = code'
      , telegramLinkCodePersonUUID = personUUID'
      , telegramLinkCodeOpEnergyDisplayName = displayName
      , telegramLinkCodeExpiresAt = expiresAt'
      , telegramLinkCodeUsedAt = Nothing
      }
    )
    -- usedAt back to Nothing: the row is the new code, so a spending of
    -- the one it replaces must not count as this one having been spent
    [ TelegramLinkCodeCode =. code'
    , TelegramLinkCodeOpEnergyDisplayName =. displayName
    , TelegramLinkCodeExpiresAt =. expiresAt'
    , TelegramLinkCodeUsedAt =. Nothing
    ]
  return ()

-- | spends a code and connects the two accounts, saying whether it worked.
--
-- Returns False for a code, which does not exist, has been spent, or has
-- expired, and for a telegram account, which is already connected to
-- another op energy account -- the last of these deliberately refuses
-- rather than moving the link, because moving it silently would let
-- somebody take a telegram account away from the account it belongs to.
redeemLinkCodeTx
  :: MonadIO m
  => Text
  -> TelegramUserID
  -> UTCTime
  -> ReaderT SqlBackend m Bool
redeemLinkCodeTx code' telegramUserId' now = do
  mcode <- getBy (UniqueTelegramLinkCode code')
  case mcode of
    Nothing -> return False
    Just (Entity codeKey codeRow)
      | telegramLinkCodeUsedAt codeRow /= Nothing -> return False
      | telegramLinkCodeExpiresAt codeRow < now -> return False
      | otherwise -> do
          mexisting <- getBy (UniqueTelegramLinkTelegram telegramUserId')
          case mexisting of
            Just _ -> return False
            Nothing -> do
              -- the code is spent by the update, which claims it, rather
              -- than by one, which follows a read of it: telegram
              -- redelivers an update nothing acknowledged, so the same
              -- Start can arrive twice, and two reads of a row, which is
              -- still unused, would each connect a telegram account to it.
              -- The claim answers how many rows it changed, and only the
              -- one, which changed it, goes on
              -- the code itself is in the predicate and not only the row
              -- it was read from. The row is the account's and is
              -- rewritten in place when a replacement is asked for
              -- ('putLinkCodeTx'), so a redemption, which read the code
              -- before that, would otherwise claim the row now holding
              -- the new code and connect a telegram account on a code,
              -- which had been replaced -- spending the replacement in
              -- the process
              claimed <- updateWhereCount
                [ TelegramLinkCodeId ==. codeKey
                , TelegramLinkCodeCode ==. code'
                , TelegramLinkCodeUsedAt ==. Nothing
                ]
                [ TelegramLinkCodeUsedAt =. Just now ]
              if claimed /= 1 then return False else do
                mlink <- insertUnique $! TelegramLink
                  { telegramLinkTelegramUserId = telegramUserId'
                  , telegramLinkPersonUUID = telegramLinkCodePersonUUID codeRow
                  , telegramLinkOpEnergyDisplayName =
                      telegramLinkCodeOpEnergyDisplayName codeRow
                  , telegramLinkLinkedAt = now
                  }
                -- Nothing here means this op energy account already has a
                -- telegram connected, which the unique on personUUID refuses
                return $! isJust mlink

-- | disconnects an op energy account from whatever telegram account it had.
--
-- Connecting was the owner's choice, so undoing it has to be as well.
unlinkPersonTx
  :: MonadIO m
  => AccountAPI.UUID AccountAPI.Person
  -> ReaderT SqlBackend m ()
unlinkPersonTx personUUID' = do
  -- the code before the link, which is the order, that makes this hold
  -- against a redemption running beside it. A redemption claims the code
  -- row and then inserts the link, so removing the code first means
  -- either it has already claimed the row -- and its link is removed by
  -- the delete below -- or it will find no code to claim. The other way
  -- round, the link delete finds nothing, the redemption then inserts one,
  -- and the account is still connected after a successful unlink
  deleteWhere [ TelegramLinkCodePersonUUID ==. personUUID' ]
  deleteWhere [ TelegramLinkPersonUUID ==. personUUID' ]
