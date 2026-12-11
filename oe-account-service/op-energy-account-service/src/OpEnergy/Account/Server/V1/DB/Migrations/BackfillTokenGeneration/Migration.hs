{-- | This migration gives every existing account a token generation equal
 - to its logins count.
 -
 - Account tokens used to carry the logins count, and the lookup matched on
 - it; they now carry the generation and the lookup matches on that. Copying
 - one into the other is what makes the change invisible: every token, which
 - is valid the moment before this runs, is still valid the moment after,
 - because the number it carries is the number it is now matched against.
 -
 - Without it the generation would start at 0 for everyone and every account
 - with at least one login would be signed out. For these accounts that is
 - not a nuisance: many carry no email and no password, so the only way back
 - in is a secret link their browser is holding, and signing them all out at
 - once would strand whoever no longer has one.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE ScopedTypeVariables        #-}
module OpEnergy.Account.Server.V1.DB.Migrations.BackfillTokenGeneration.Migration
  ( migration
  ) where

import           Control.Monad.Logger (NoLoggingT)
import           Control.Monad.Trans.Reader (ReaderT)
import           Control.Monad.Trans.Resource (ResourceT)

import           Database.Persist.Sql
                 ( SqlBackend, Single(..), rawExecute, rawSql)

import           OpEnergy.Account.Server.V1.Config (Config)

-- | adds token_generation, then copies logins_count into it for every
-- account.
--
-- The column is added here rather than left to persistent, because the
-- custom migrations run before 'runMigration migrateAccount' -- see the
-- order in 'OpEnergy.Account.Server.V1.DB' -- so the column this reads and
-- writes does not exist yet at this point. The list cannot be reordered
-- instead: 'migrateAccountDBSchema' decides a DB is new by
-- finding no 'person' table, so migrating 'person' first would make every
-- database look old and run every custom migration against an empty one.
--
-- Spelled exactly as persistent spells it, so that the later
-- 'runMigration migrateAccount' finds the column already correct and emits
-- nothing.
--
-- Whether this has run is asked of the column's existence and not of any
-- account's generation, which is the only question with a true answer. A
-- generation still holding 0 does not mean the row was never backfilled: an
-- account, which has neither been banned nor set a password, holds 0 for
-- its whole life while its logins count climbs with every sign-in. Keyed on
-- the value, a second run would copy that count over the 0 and revoke every
-- token of every such account -- the accounts carrying no password, whose
-- browser cookie is the only way back in. The version gate should stop a
-- second run from ever starting; this is here because the cost of it being
-- wrong is an account nobody can restore.
migration
  :: Config
  -> ReaderT SqlBackend (NoLoggingT (ResourceT IO)) ()
migration _config = do
  (mcolumnExists :: [Single Bool]) <- rawSql
    ( "SELECT EXISTS (SELECT FROM information_schema.columns"
   <> " WHERE table_name = 'person' AND column_name = 'token_generation'"
   -- scoped to the schema this service's tables live in, as
   -- 'migrateAccountDBSchema' scopes its own probe for the person table:
   -- a column of that name in any other schema the connection can see
   -- would otherwise answer this question, and the backfill would be
   -- skipped on the table that needed it
   <> " AND table_schema = 'public')"
    )
    []
  case mcolumnExists of
    ((Single True):_) -> return ()
    _ -> do
      rawExecute
        ( "ALTER TABLE person ADD COLUMN IF NOT EXISTS"
       <> " token_generation INT8 NOT NULL DEFAULT 0"
        )
        []
      -- unconditional, as every row is a row this has never seen: the
      -- column did not exist a statement ago
      rawExecute "UPDATE person SET token_generation = logins_count" []
