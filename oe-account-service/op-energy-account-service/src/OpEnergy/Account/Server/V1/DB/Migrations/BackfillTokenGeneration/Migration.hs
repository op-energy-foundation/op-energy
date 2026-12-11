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
 -
 - Idempotent in the sense that matters: it is run once, by version, and
 - running it again on a DB, which has had no login since, writes the same
 - values back.
 -}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V1.DB.Migrations.BackfillTokenGeneration.Migration
  ( migration
  ) where

import           Control.Monad.Logger (NoLoggingT)
import           Control.Monad.Trans.Reader (ReaderT)
import           Control.Monad.Trans.Resource (ResourceT)

import           Database.Persist.Sql (SqlBackend, rawExecute)

import           OpEnergy.Account.Server.V1.Config (Config)

-- | adds token_generation, then copies logins_count into it for every
-- account.
--
-- The column is added here rather than left to persistent, because the
-- custom migrations run before 'runMigration migrateAccount' -- see the
-- order in 'OpEnergy.Account.Server.V1.DB' -- so the column this reads and
-- writes does not exist yet at this point. 'BackfillLedgerOpeningBalance'
-- has the same need and is served by its tables being migrated early; a
-- column of 'person' cannot be, as that is the migration this runs before.
-- Spelled exactly as persistent spells it, so that the later
-- 'runMigration migrateAccount' finds it already there and does nothing.
--
-- One statement each rather than a pass over the accounts, for the reason
-- 'BackfillLedgerOpeningBalance' gives: this runs while the pool is being
-- built, so the service answers nothing until it returns.
--
-- The copy is restricted to rows, which still hold the default, so that it
-- is the accounts, which have never been through this, that are written: an
-- account, which has logged in since the generation became its own number,
-- has a generation lower than its logins count on purpose, and must not
-- have the two put back in step.
migration
  :: Config
  -> ReaderT SqlBackend (NoLoggingT (ResourceT IO)) ()
migration _config = do
  rawExecute
    ( "ALTER TABLE person ADD COLUMN IF NOT EXISTS"
   <> " token_generation INT8 NOT NULL DEFAULT 0"
    )
    []
  rawExecute
    ( "UPDATE person SET token_generation = logins_count"
   <> " WHERE token_generation = 0 AND logins_count <> 0"
    )
    []
