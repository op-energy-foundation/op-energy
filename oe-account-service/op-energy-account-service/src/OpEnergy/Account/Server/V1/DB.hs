{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances  #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls  #-}


module OpEnergy.Account.Server.V1.DB where

import           Data.Pool
import qualified Data.Text.Show as T
import qualified Data.Text.Encoding as TE
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.IO.Unlift(MonadUnliftIO)
import           Control.Monad.Logger    (MonadLoggerIO, NoLoggingT )
import           Control.Monad.Trans.Reader (ReaderT)
import           Control.Monad ( forM_)
import           Control.Monad.Trans.Resource(ResourceT)
import qualified Data.List as List

import           Database.Persist.Postgresql

import           Data.OpEnergy.API.V1.Positive(fromPositive)
import           Data.OpEnergy.API.V1.Natural(verifyNatural, fromNatural)

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.DB.Migrations
import           OpEnergy.BlockTimeStrike.Server.V1.BlockTimeStrike
import           OpEnergy.BlockTimeStrike.Server.V1.BlockTimeStrikeGuess
import           OpEnergy.Account.Server.V1.LedgerEntry
                 ( migrateLedgerEntry
                 )
import           OpEnergy.Account.Server.V1.WalletInvoiceReservation
import           OpEnergy.Account.Server.V1.ModerationLog
                 ( migrateModerationLog
                 )
import           OpEnergy.Account.Server.V1.Notification
                 ( migrateNotification
                 )
import           OpEnergy.Account.Server.V1.WalletPayment
                 ( migrateWalletPayment
                 )
import qualified OpEnergy.Account.Server.V1.DB.Migrations.DropOversizedWalletPaymentInvoices.Migration
                 as DropOversizedWalletPaymentInvoices
import qualified OpEnergy.Account.Server.V1.DB.Migrations.BackfillLedgerOpeningBalance.Migration
                 as BackfillLedgerOpeningBalance
import qualified OpEnergy.Account.Server.V1.DB.Migrations.MarkOpeningBalanceFree.Migration
                 as MarkOpeningBalanceFree
import qualified OpEnergy.Account.Server.V1.DB.Migrations.BackfillTokenGeneration.Migration
                 as BackfillTokenGeneration
import           OpEnergy.Account.Server.V1.Person
import           OpEnergy.BlockTimeStrike.Server.V1.DB.Migrations.SplitBlockTimeStrikeObservedFromBlockTimeStrike
                   ( transformBlockTimeStrikeGuessGuessFromTextToBool
                   , splitBlockTimeStrikeObservedFromBlockTimeStrike
                   , createBlockTimeStrikeObservedTable
                   )
import qualified OpEnergy.BlockTimeStrike.Server.V1.DB.Migrations.CalculateBlockTimeStrikeGuessesCount.Migration
                   as CalculateBlockTimeStrikeCalculateGuessesCount
import qualified OpEnergy.BlockTimeStrike.Server.V1.DB.Migrations.CalculateBlockTimeStrikeGuessesCountSlowFast.Migration
                   as CalculateBlockTimeStrikeGuessesCountSlowFast



-- | connect to DB. Returns connection pool
getConnection
  :: ( MonadLoggerIO m
     , MonadUnliftIO m
     , MonadIO m
     )
  => Config
  -> m (Pool SqlBackend)
getConnection config = do
  pool <- createPostgresqlPool
    connStr
    (fromPositive $ configDBConnectionPoolSize config)
  liftIO $ flip runSqlPersistMPool pool $ do
    -- print migrations to stdout just for information to get of schema difference
    printMigration migrateAccount
    printMigration migrateLedgerEntry
    printMigration migrateNotification
    printMigration migrateModerationLog
    printMigration migrateWalletPayment
    printMigration migrateWalletInvoiceReservation
    printMigration migrateBlockTimeStrike
    printMigration migrateBlockTimeStrikeGuess
    printMigration migrateBlockTimeStrikeDB

    -- the ledger tables are created before the custom migrations, as the
    -- backfill of opening balances reads them
    runMigration migrateLedgerEntry
    runMigration migrateWalletPayment
    runMigration migrateWalletInvoiceReservation

    -- creates the table an account's notifications are kept in, for both
    -- new and existing DBs
    runMigration migrateNotification

    -- the log of what a moderator has done. The module has been in the
    -- tree unbuilt; the ban is the action it was written for, so it is
    -- built and migrated here, where something finally writes to it
    runMigration migrateModerationLog

    -- an account's wallet history reads its entries by person_id, newest
    -- first, and persistent creates no index for a foreign key. Without
    -- this every page of the history, and the count beside it, scans the
    -- whole ledger -- every account's rows, not the caller's -- and the
    -- ledger grows by one row per balance change of every account. For both
    -- new and existing DBs
    rawExecute
      ( "CREATE INDEX IF NOT EXISTS ledger_entry_person_id_id_idx"
     <> " ON ledger_entry (person_id, id DESC)"
      )
      []

    -- the notification feed reads an account's rows newest first, and
    -- persistent creates no index for a foreign key. Without this every
    -- page scans every account's notifications, and the table grows by a
    -- row per thing that happens to anyone. Descending by id, which is
    -- the order the feed pages in and the order its cursor steps through.
    -- For both new and existing DBs
    rawExecute
      ( "CREATE INDEX IF NOT EXISTS notification_person_id_id_idx"
     <> " ON notification (person_id, id DESC)"
      )
      []

    -- the bell asks only how many of an account's notifications are
    -- unread, and asks it on a timer. Partial, so it holds the unread
    -- rows -- normally a handful -- rather than every notification ever
    -- sent, and a count of one account's unread rows reads only those.
    -- read_at IS NULL is a literal and not a parameter, so this index can
    -- be shown to cover that query, which the wallet_payment index above
    -- notes is not true of a predicate named by a parameter.
    -- For both new and existing DBs
    rawExecute
      ( "CREATE INDEX IF NOT EXISTS notification_person_id_unread_idx"
     <> " ON notification (person_id)"
     <> " WHERE read_at IS NULL"
      )
      []

    -- the scheduler asks each tick which incoming payments are settled and
    -- not yet credited, oldest first by when each was last tried. Partial,
    -- so it holds only the rows still waiting -- normally none -- rather
    -- than every payment ever made, and matches that query exactly.
    --
    -- Direction and status stay columns of the index rather than moving
    -- into its predicate: the query names them as parameters, and a
    -- parameter can not be shown to imply a predicate of literals, so an
    -- index narrowed that way would be passed over.
    --
    -- The index, which sorts by updated_at, is created under its own name
    -- rather than replacing the one sorted by id in place. CREATE INDEX IF
    -- NOT EXISTS leaves an index, which already exists, with the
    -- definition it was created with, so the old one has to go; dropping
    -- it by its own name means both statements are a catalog lookup on
    -- every startup after the first, rather than a DROP, which takes an
    -- ACCESS EXCLUSIVE lock on wallet_payment and holds it through the
    -- rebuild. A rolling restart would otherwise block the reads and
    -- writes of the payments on each instance, which came up. Created
    -- before the old one is dropped, so the query is never left without an
    -- index to use. For both new and existing DBs
    rawExecute
      ( "CREATE INDEX IF NOT EXISTS wallet_payment_waiting_credit_updated_idx"
     <> " ON wallet_payment (direction, status, updated_at)"
     <> " WHERE credited_at IS NULL"
      )
      []
    rawExecute "DROP INDEX IF EXISTS wallet_payment_waiting_credit_idx" []

    -- the slot, which is held for an invoice being made, is counted per
    -- account, and that count runs while the account's own row is locked:
    -- without an index it reads the reservations of every account, so the
    -- invoices of one account wait on the invoices of all of them, and so
    -- does anything else, which wants that row. Ordered by the time a
    -- reservation was made, as the stale ones are dropped by it. For both
    -- new and existing DBs
    rawExecute
      ( "CREATE INDEX IF NOT EXISTS wallet_invoice_reservation_person_idx"
     <> " ON wallet_invoice_reservation (person_id, created_at)"
      )
      []

    -- the reconcile pass asks each tick for the payments, which are still
    -- waiting, oldest first. The index above it is partial on
    -- credited_at IS NULL, which this does not ask for, so it can not be
    -- used here and the payments, which have finished, are read and
    -- sorted along with the few, which have not. For both new and
    -- existing DBs
    rawExecute
      ( "CREATE INDEX IF NOT EXISTS wallet_payment_status_updated_idx"
     <> " ON wallet_payment (status, updated_at)"
      )
      []

    -- at this point we start to run our custom migrations, that can't be handled by persisten itself
    migrateAccountDBSchema config
    migrateBlockTimeStrikeDBSchema config

    -- print migrations once again to see the difference after custom migrations had been
    -- completed to stdout just for information to get of schema difference
    printMigration migrateAccount
    printMigration migrateBlockTimeStrike
    printMigration migrateBlockTimeStrikeGuess
    printMigration migrateBlockTimeStrikeDB

    -- actually run target migrations by persistent
    runMigration migrateAccount -- perform necessary migrations. currently only BlockHeader table's migrations
    runMigration migrateBlockTimeStrike
    runMigration migrateBlockTimeStrikeGuess
    runMigration migrateBlockTimeStrikeDB

  return pool
  where
    connStr = TE.encodeUtf8
      $! "host=" <> configDBHost config
      <> " port=" <> (T.tshow $ configDBPort config)
      <> " user=" <> configDBUser config
      <> " dbname=" <> configDBName config
      <> " password=" <> configDBPassword config

-- | this list contains our custom migrations that can't be generated by persistent, like initial calculating of aggregated fields' values
-- NOTE: this list have to be append only. It is your responsibility to not to delete or change the list after merge. ONLY APPENDS ARE ALLOWED
-- after running each migration DB version is being increased automatically and transaction being commited. Each migration is running in a separate transcation.
-- NOTE: it is expected, that migrations will be idempotent
-- NOTE: if there should be a schema downgrade, it is expected, that "wrong" schema migration
-- will become 'return ()' and the next migration will perform check of migration requirement
-- and downgrade in case
accountDBMigrations :: [( Config -> ReaderT
                                  SqlBackend
                                  (Control.Monad.Logger.NoLoggingT
                                   (ResourceT IO)
                                  )
                                  ()
                                )
                               ]
accountDBMigrations =
  [ (\_-> return ()) -- dummy, for compatibility reasons
  , BackfillLedgerOpeningBalance.migration
  , DropOversizedWalletPaymentInvoices.migration
  , MarkOpeningBalanceFree.migration
  , BackfillTokenGeneration.migration
  ]

-- | custom migration procedure
-- for now, it is expected, that each migration have no clue about db version and thus none
-- of individual migration can affect on the order of the migrations, so there is no way
-- to just to increase version not by 1
migrateAccountDBSchema
  :: Config
  -> ReaderT
       SqlBackend
       (NoLoggingT
        (ResourceT IO)
       )
       ()
migrateAccountDBSchema config = do
  runMigration migrateAccountDB -- ensure, that there should exist version-tacing table
  transactionSave -- commit everything, that happend before we start

  let
      dbVersionAfterMigrations = List.length accountDBMigrations
  (currentDBVersion, currentDBVersionId) <- do -- try to get latest applied
                                               -- migrations' version
    mrecord <- selectFirst [] []
    case mrecord of
      Just (Entity currentDBVersionId record)-> return (accountDBVersion record, currentDBVersionId)
      Nothing -> do -- fallback to default version of 0
        (mPersonTableExistButVersionUnknown::[Single Bool]) <- rawSql
          "SELECT EXISTS (SELECT FROM information_schema.tables where table_name = ? and table_schema='public');"
          [ PersistText $! unEntityNameDB (tableDBName (undefined :: Person))]
        let
            currentDBVersion = case mPersonTableExistButVersionUnknown of
              ((Single True):_)  -> needToApplyCustomMigrations
                where
                  needToApplyCustomMigrations = 0
              ((Single False):_)  -> latestSchemaWillBeCreatedByORM
                where
                latestSchemaWillBeCreatedByORM = verifyNatural dbVersionAfterMigrations
              _ -> error ("migrateAccountDBSchema: got unexpected response from DB: " ++ show mPersonTableExistButVersionUnknown)
        currentDBVersionId <- insert $ AccountDB
          { accountDBVersion = currentDBVersion
          }
        return (currentDBVersion, currentDBVersionId)
  let
      unAppliedMigrations = List.drop (fromNatural currentDBVersion) accountDBMigrations
  if dbVersionAfterMigrations < fromNatural currentDBVersion
    then do
      let msg = "migrateAccountDBSchema: unsupported DB schema " ++ show currentDBVersion ++ ", supported DB version up to: " ++ show dbVersionAfterMigrations
      error msg
    else do
      forM_ unAppliedMigrations $ \migration -> do
        migration config -- call the actual migration procedure
        update currentDBVersionId
          [ AccountDBVersion +=. verifyNatural 1
          ]
        transactionSave -- keep each migration as one transaction to keep db at the latest successful migration

-- | this list contains our custom migrations that can't be generated by persistent, like initial calculating of aggregated fields' values
-- NOTE: this list have to be append only. It is your responsibility to not to delete or change the list after merge. ONLY APPENDS ARE ALLOWED
-- after running each migration DB version is being increased automatically and transaction being commited. Each migration is running in a separate transcation.
-- NOTE: it is expected, that migrations will be idempotent
-- NOTE: if there should be a schema downgrade, it is expected, that "wrong" schema migration
-- will become 'return ()' and the next migration will perform check of migration requirement
-- and downgrade in case
blockTimeStrikeDBMigrations :: [( Config -> ReaderT
                                  SqlBackend
                                  (Control.Monad.Logger.NoLoggingT
                                   (ResourceT IO)
                                  )
                                  ()
                                )
                               ]
blockTimeStrikeDBMigrations =
  -- the very start of the list is a persistent schema migration as it will be applied on a
  -- clean db
  [ (\_-> return ()) -- dummy, for compatibility reasons
  , (\_-> return ()) -- dummy, for compatibility reasons
  , (\_-> return ()) -- dummy, for compatibility reasons
    -- here persistent migrations are done and we have an initial schema had been deployed
    -- the rest is expected to be a migrations, that should handle incompatible migrations over some DB schema versions that are already running

    -- initial calculations of the block strike guesses count
  , CalculateBlockTimeStrikeCalculateGuessesCount.migration
    -- create BlockTimeStrikeObserved from BlockTimeStrike
  , createBlockTimeStrikeObservedTable
  , splitBlockTimeStrikeObservedFromBlockTimeStrike
    -- block_time_strike_guess.guess field need to be migrated from text into int
  , transformBlockTimeStrikeGuessGuessFromTextToBool
    -- introduce slowCount and fastCount fields
  , CalculateBlockTimeStrikeGuessesCountSlowFast.migration
  ]

-- | custom migration procedure
-- for now, it is expected, that each migration have no clue about db version and thus none
-- of individual migration can affect on the order of the migrations, so there is no way
-- to just to increase version not by 1
migrateBlockTimeStrikeDBSchema
  :: Config
  -> ReaderT
       SqlBackend
       (NoLoggingT
        (ResourceT IO)
       )
       ()
migrateBlockTimeStrikeDBSchema config = do
  runMigration migrateBlockTimeStrikeDB -- ensure, that there should exist version-tacing table
  transactionSave -- commit everything, that happend before we start

  let
      dbVersionAfterMigrations = List.length blockTimeStrikeDBMigrations
  (currentDBVersion, currentDBVersionId) <- do -- try to get latest applied
                                               -- migrations' version
    mrecord <- selectFirst [] []
    case mrecord of
      Just (Entity currentDBVersionId record)-> return (blockTimeStrikeDBVersion record, currentDBVersionId)
      Nothing -> do -- fallback to default version of 0
        (mBlockTimeStrikeTableExistButVersionUnknown::[Single Bool]) <- rawSql
          "SELECT EXISTS (SELECT FROM information_schema.tables where table_name = ? and table_schema='public');"
          [ PersistText $! unEntityNameDB (tableDBName (undefined :: BlockTimeStrike))]
        let
            currentDBVersion = case mBlockTimeStrikeTableExistButVersionUnknown of
              ((Single True):_)  -> needToApplyCustomMigrations
                where
                  needToApplyCustomMigrations = 0
              ((Single False):_)  -> latestSchemaWillBeCreatedByORM
                where
                latestSchemaWillBeCreatedByORM = verifyNatural dbVersionAfterMigrations
              _ -> error ("migrateBlockTimeStrikeDBSchema: got unexpected response from DB: " ++ show mBlockTimeStrikeTableExistButVersionUnknown)
        currentDBVersionId <- insert $ BlockTimeStrikeDB
          { blockTimeStrikeDBVersion = currentDBVersion
          , blockTimeStrikeDBLatestConfirmedHeight = Nothing
          }
        return (currentDBVersion, currentDBVersionId)
  let
      unAppliedMigrations = List.drop (fromNatural currentDBVersion) blockTimeStrikeDBMigrations
  if dbVersionAfterMigrations < fromNatural currentDBVersion
    then do
      let msg = "migrateBlockTimeStrikeDBSchema: unsupported DB schema " ++ show currentDBVersion ++ ", supported DB version up to: " ++ show dbVersionAfterMigrations
      error msg
    else do
      forM_ unAppliedMigrations $ \migration -> do
        migration config -- call the actual migration procedure
        update currentDBVersionId
          [ BlockTimeStrikeDBVersion +=. 1
          ]
        transactionSave -- keep each migration as one transaction to keep db at the latest successful migration
