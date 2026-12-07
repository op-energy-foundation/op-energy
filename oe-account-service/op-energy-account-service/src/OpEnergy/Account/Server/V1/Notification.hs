{-- | This module defines the Notification entity: one row for every thing
 - an account is told about, newest first.
 -
 - A notification is an extra and not a record. Everything it reports can
 - also be read from what it reports on -- the wallet history for a refund,
 - the trade list for a settlement -- so a notification, which was never
 - written, costs the telling and not the fact. Nothing here may therefore
 - fail a caller, which has already done the thing it describes.
 -
 - The rows of every service live here, in the service, which owns
 - accounts, so a client reads one feed and one unread count. The offer
 - service writes its rows through the internal endpoint rather than into
 - this table, as the two services keep separate databases.
 -}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE EmptyDataDecls             #-}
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
module OpEnergy.Account.Server.V1.Notification
  ( Notification(..)
  , NotificationId
  , migrateNotification
  , insertSecretLinkSignInTx
  , notificationsPageTx
  , unreadCountTx
  , markReadTx
  , markAllReadTx
  , clearAllTx
  , notificationExistsTx
  , notificationInfoFrom
  , notificationInfoFromRow
  ) where

import           Control.Monad (void)
import           Control.Monad.IO.Class (MonadIO)
import           Control.Monad.Trans.Reader (ReaderT)
import           Data.Int (Int64)
import           Data.Text (Text)
import           Data.Time.Clock.POSIX (POSIXTime)
import           Data.Word (Word64)
import           GHC.Generics

import           Database.Persist
import           Database.Persist.Sql
                 ( PersistFieldSql(..), SqlBackend
                 , updateWhereCount
                 )
import           Database.Persist.TH

import           Data.OpEnergy.Account.API.V1.UUID (UUID)
import           Data.OpEnergy.Account.API.V2.NotificationInfo
                 ( NotificationInfo(..)
                 )
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 , notificationKindToText
                 , notificationKindFromText
                 )

import           OpEnergy.Account.Server.V1.Person

share [mkPersist sqlSettings, mkMigrate "migrateNotification"] [persistLowerCase|
Notification
  personId PersonId -- local relation, as the row is always written where the key is known
  uuid (UUID NotificationInfo) -- what a client names this row by. The key is a sequence shared by every account, so the gap between two of an account's own rows would tell it how many every other account had been sent in between
  kind NotificationKind
  title Text
  body Text
  link Text Maybe -- where in the frontend this is about, when there is somewhere to go
  reference Text Maybe -- the record it is about, eg "offer:42" or "contract:17", in the shape a ledger entry's reference uses
  readAt POSIXTime Maybe -- when it was read, and Nothing while it has not been. A time rather than a flag, as it costs the same and records when
  createdAt POSIXTime
  UniqueNotificationUUID uuid
  deriving Eq Show Generic
|]

-- Persist instance of the API enum, as V1.LedgerEntry has for LedgerReason
instance PersistField NotificationKind where
  toPersistValue = toPersistValue . notificationKindToText
  fromPersistValue v = fromPersistValue v >>= notificationKindFromText
instance PersistFieldSql NotificationKind where
  sqlType _ = SqlString

-- | tells an account that its secret link was used to sign in.
--
-- A secret link is a permanent credential, so somebody, who has come by
-- one, signs in with it exactly as its owner would. Rotating the secret
-- is the only way to stop a link, which has leaked, and an account cannot
-- decide to rotate what it does not know has been used.
--
-- Written here rather than once per route because both routes, which
-- accept a secret, have to write it: the V1 'login' and the V2 one. A
-- notification, which only one of them writes, leaves the other route a
-- way to sign in unannounced, which is the whole of what this is for.
--
-- The uuid and the time are passed in, as both come from IO, and this
-- runs inside the caller's transaction -- the one, which admits the
-- login -- so a login is never admitted without being announced.
--
-- insertUnique rather than insert_, because the row carries
-- 'UniqueNotificationUUID' and the uuid is drawn by 'generateRandomUUID',
-- whose generator is seeded from the clock: two of them can coincide. An
-- insert_, which hit that, would raise out of the transaction and fail
-- the login -- and this module does not get to fail a caller, which has
-- already done the thing it describes. A collision therefore loses the
-- notification and not the sign-in.
insertSecretLinkSignInTx
  :: MonadIO m
  => PersonId
  -> UUID NotificationInfo
  -> POSIXTime
  -> ReaderT SqlBackend m ()
insertSecretLinkSignInTx personKey uuidV now = void $ insertUnique $ Notification
  { notificationPersonId = personKey
  , notificationUuid = uuidV
  , notificationKind = System
  , notificationTitle = "Your secret link was used to sign in"
  , notificationBody =
      "Somebody signed in to this account with its secret link.\
      \ If that was not you, open your profile and generate a new link:\
      \ the one, which was used, stops working as soon as you do."
  , notificationLink = Just "/profile"
  , notificationReference = Nothing
  , notificationReadAt = Nothing
  , notificationCreatedAt = now
  }

-- | one page of an account's notifications, newest first, and whether
-- there are older ones after it.
--
-- Paged by a cursor and not by an offset: an account is notified while it
-- is reading, and each arrival shifts what an offset names, so the second
-- page read by offset would repeat a row the first page had shown. The
-- cursor names a row, so the page after it holds the same notifications
-- however many arrive in between.
--
-- A cursor, which names no row of this account, answers an empty page.
-- It is not told apart from one, which names a row of another account:
-- answering those two differently would say whether a notification exists
-- elsewhere.
--
-- Reads one row more than was asked for, and reports the extra rather than
-- returning it, so whether there is another page is known without counting
-- the rest of the table.
--
-- Example:
--
-- > notificationsPageTx key Nothing 20
notificationsPageTx
  :: MonadIO m
  => PersonId
  -> Maybe (UUID NotificationInfo)
  -> Int
  -> ReaderT SqlBackend m ([Entity Notification], Bool)
notificationsPageTx key mbefore limit = case mbefore of
  Nothing -> page []
  Just before -> do
    mrow <- selectFirst
      [ NotificationPersonId ==. key
      , NotificationUuid ==. before
      ]
      []
    case mrow of
      Nothing -> return ([], False)
      Just (Entity cursorKey _) -> page [ NotificationId <. cursorKey ]
  where
    page olderThan = do
      rows <- selectList
        ( [ NotificationPersonId ==. key ] ++ olderThan )
        [ Desc NotificationId
        , LimitTo (limit + 1)
        ]
      return (take limit rows, length rows > limit)

-- | how many notifications of the given account have not been read
unreadCountTx
  :: MonadIO m
  => PersonId
  -> ReaderT SqlBackend m Word64
unreadCountTx key = do
  total <- count
    [ NotificationPersonId ==. key
    , NotificationReadAt ==. Nothing
    ]
  return $! fromIntegral total

-- | marks one notification of the given account read, and says whether it
-- was this call, which did it.
--
-- The account is part of the predicate rather than checked beforehand, so
-- one account cannot mark another's notification read by naming it. False
-- means the row was already read, belongs to another account or does not
-- exist -- 'notificationExistsTx' tells the first of those from the rest,
-- which is only worth asking once this has said no
markReadTx
  :: MonadIO m
  => PersonId
  -> UUID NotificationInfo
  -> POSIXTime
  -> ReaderT SqlBackend m Bool
markReadTx key notificationUUID now = do
  changed <- updateWhereCount
    [ NotificationPersonId ==. key
    , NotificationUuid ==. notificationUUID
    , NotificationReadAt ==. Nothing
    ]
    [ NotificationReadAt =. Just now ]
  return $! changed == (1 :: Int64)

-- | whether the given account has a notification of this uuid at all,
-- read or not. Asked only after 'markReadTx' has changed nothing, to tell
-- a notification, which was already read, from one, which is not this
-- account's to mark
notificationExistsTx
  :: MonadIO m
  => PersonId
  -> UUID NotificationInfo
  -> ReaderT SqlBackend m Bool
notificationExistsTx key notificationUUID = do
  total <- count
    [ NotificationPersonId ==. key
    , NotificationUuid ==. notificationUUID
    ]
  return $! total > (0 :: Int)

-- | marks every unread notification of the given account read. Reading
-- one, which arrives after this, is still unread, which is what a client
-- pressing the button means
markAllReadTx
  :: MonadIO m
  => PersonId
  -> POSIXTime
  -> ReaderT SqlBackend m ()
markAllReadTx key now =
  updateWhere
    [ NotificationPersonId ==. key
    , NotificationReadAt ==. Nothing
    ]
    [ NotificationReadAt =. Just now ]

-- | removes every notification of the given account.
--
-- A real delete and not a hidden flag: the account asked for them to be
-- gone, and a row kept out of sight is a row, which still has to be read
-- past on every page and still holds what it said. What each one reported
-- can be read from what it reported on, so nothing is lost with them
clearAllTx
  :: MonadIO m
  => PersonId
  -> ReaderT SqlBackend m ()
clearAllTx key = deleteWhere [ NotificationPersonId ==. key ]

-- | Model -> API glue: a client is given the row's uuid and never its key
notificationInfoFrom :: Entity Notification -> NotificationInfo
notificationInfoFrom = notificationInfoFromRow . entityVal

-- | the same, for a row, which was just written and whose key nothing
-- needs: the uuid a client names it by is on the row itself
notificationInfoFromRow :: Notification -> NotificationInfo
notificationInfoFromRow row = NotificationInfo
  { uuid = notificationUuid row
  , kind = notificationKind row
  , title = notificationTitle row
  , body = notificationBody row
  , link = notificationLink row
  , reference = notificationReference row
  , readAt = notificationReadAt row
  , createdAt = notificationCreatedAt row
  }
