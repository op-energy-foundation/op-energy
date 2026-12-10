{-- | This module defines the PlatformStats Persistent entity: a single-row
 - table which tracks the platform fees collected from settled contracts.
 - Fees are burned (not credited to any account), so this table is the only
 - place where they are visible.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE EmptyDataDecls             #-}
module OpEnergy.Offer.Server.V1.PlatformStats
  where

import           Data.Time.Clock(UTCTime)
import           Control.Monad(forM_)
import           Control.Monad.IO.Class(MonadIO)
import           Control.Monad.Trans.Reader(ReaderT)

import           Database.Persist
import           Database.Persist.TH
import           Database.Persist.Sql(SqlBackend)

import           Data.OpEnergy.Account.API.V1.Sats(Sats)
-- the PersistField instances of Sats, which the model below needs
import           OpEnergy.Offer.Server.V1.Sats()

share [mkPersist sqlSettings, mkMigrate "migratePlatformStats"] [persistLowerCase|

-- | this table contains only one record with the platform-wide totals
PlatformStats
  totalFeesCollectedSats Sats
  lastUpdated UTCTime
  deriving Eq Show

|]

-- | adds the given fee to the platform's total of collected fees, creating
-- the single record if it does not exist yet. Should be called within the
-- same transaction as the settlement of the contract which produced the fee.
-- The select-then-insert is safe only because the settlement sweep, running
-- in the single scheduler thread, is the only writer of this table.
addCollectedFeeTx
  :: MonadIO m
  => Sats
  -> UTCTime
  -> ReaderT SqlBackend m ()
addCollectedFeeTx feeSats now = do
  mstats <- selectFirst [] []
  case mstats of
    Nothing -> insert_ $! PlatformStats
      { platformStatsTotalFeesCollectedSats = feeSats
      , platformStatsLastUpdated = now
      }
    Just (Entity statsId _) -> update statsId
      [ PlatformStatsTotalFeesCollectedSats +=. feeSats
      , PlatformStatsLastUpdated =. now
      ]

-- | takes the given fee back out of the platform's total, for a settlement
-- which is taken back. Should be called within the same transaction as the
-- contract, whose fee it is, is brought back to its live state. Does not
-- take the total below zero, although the fee of a settlement has always
-- been added by 'addCollectedFeeTx' before.
removeCollectedFeeTx
  :: MonadIO m
  => Sats
  -> UTCTime
  -> ReaderT SqlBackend m ()
removeCollectedFeeTx feeSats now = do
  mstats <- selectFirst [] []
  forM_ mstats $ \(Entity _ stats) ->
    -- the subtraction itself is left to the database, so a total, which
    -- another writer has changed since the read, is not overwritten with
    -- one computed from the old value. The read is still what bounds the
    -- subtraction, so the total does not go below zero
    let collectedSats = platformStatsTotalFeesCollectedSats stats
    in updateWhere []
      [ PlatformStatsTotalFeesCollectedSats -=. min feeSats collectedSats
      , PlatformStatsLastUpdated =. now
      ]
