{-- | This module holds how 'withDBTransactionEitherIO' runs a transaction:
 - the pool it runs on, the exception handler, which turns a failed query
 - into an error value, and the histogram, which times it. It is where the
 - three are written down once, for every caller of the wrappers here and
 - of the ones in "OpEnergy.Account.Server.V1.Class", which are built on
 - them.
 -
 - It is separate from "OpEnergy.Account.Server.V1.Class", which holds
 - 'OpEnergy.Account.Server.V1.Class.State', because the wallet backends
 - run transactions too and are built before a 'State' exists: a 'State'
 - holds the backend, so a backend can not hold a 'State'. What running a
 - transaction actually needs is the four values of 'DBContext', and
 - everything, which has a 'State', has those.
 -
 - Not every transaction in this service is run here yet:
 - "OpEnergy.Account.Server.V1.AccountService" and
 - "OpEnergy.Account.Server.V1.DB" still reach for the pool themselves.
 -}
{-# LANGUAGE TemplateHaskell #-}
module OpEnergy.Account.Server.V1.DBTransaction
  ( DBContext(..)
  , newDBContext
  , withDBTransactionEitherIO
  , withDBTransactionExceptTIO
  , withDBTransactionIO
  )where

import           Data.Pool (Pool)
import           Data.Text (Text)
import qualified Data.Text as Text

import           Control.Monad (join)
import           Control.Monad.Logger (LogLevel, NoLoggingT, logError)
import           Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import           Control.Monad.Trans.Reader (ReaderT)
import           Control.Monad.Trans.Resource (ResourceT)
import           Control.Exception.Safe (SomeException)
import qualified Control.Exception.Safe as E
import           Database.Persist.Postgresql (SqlBackend, runSqlPersistMPool)

import           OpEnergy.Account.Server.V1.Config (Config(..))
import           OpEnergy.Account.Server.V1.Logging (LogFunc, runLoggingWith)
import           OpEnergy.Account.Server.V1.Metrics
                 ( MetricsState(..), profileM
                 )
import           OpEnergy.Error (CallstackError, dbQueryError)

-- | what running a transaction needs, and nothing else
data DBContext = DBContext
  { dbContextPool :: Pool SqlBackend
  -- ^ the pool, which the transaction runs on
  , dbContextMetrics :: MetricsState
  -- ^ holds the histograms that time the transactions
  , dbContextLogFunc :: LogFunc
  -- ^ where a failed query is logged
  , dbContextLogLevelMin :: LogLevel
  -- ^ the level, below which nothing is logged
  }

-- | the 'DBContext' of a service, which is being started, from the parts
-- it has in hand.
--
-- Written here rather than at its two callers so the field list is in one
-- place: 'OpEnergy.Account.Server.V1.Class.defaultState' builds one from
-- its own arguments, before there is a 'OpEnergy.Account.Server.V1.Class.State',
-- and 'OpEnergy.Account.Server.V1.Class.dbContext' builds one from a
-- 'State' afterwards.
newDBContext
  :: Config
  -> MetricsState
  -> LogFunc
  -> Pool SqlBackend
  -> DBContext
newDBContext config metrics logFunc pool = DBContext
  { dbContextPool = pool
  , dbContextMetrics = metrics
  , dbContextLogFunc = logFunc
  , dbContextLogLevelMin = configLogLevelMin config
  }

-- | runs the given transaction, reporting a failed query as
-- 'dbQueryError' and logging it.
--
-- 'withDBTransactionIO' is this with the error dropped, and
-- 'withDBTransactionExceptTIO' is this for a block, which answers an error
-- of its own.
withDBTransactionEitherIO
  :: DBContext
  -> Text
  -> (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> IO (Either CallstackError r)
withDBTransactionEitherIO ctx header next = profileM newHeader metricsV $ do
  -- E is Control.Exception.Safe, so an asynchronous exception -- the
  -- cancellation used to shut a scheduler down -- passes through rather
  -- than being reported here as a failed query
  E.handle (\(err::SomeException) -> do
               runLoggingWith (dbContextLogFunc ctx) (dbContextLogLevelMin ctx)
                 $ $(logError) (newHeader <> ": " <> Text.pack (show err))
               return $! Left dbQueryError
           ) $ flip runSqlPersistMPool pool (Right <$> next)
  where
    newHeader = header <> ".DBT"
    metricsV = dynamicHistograms (dbContextMetrics ctx)
    pool = dbContextPool ctx

-- | 'withDBTransactionEitherIO' for a transaction, which answers an
-- @Either CallstackError@ of its own, so that its error and a failed query
-- reach the caller the same way.
--
-- Note that a 'Control.Monad.Trans.Except.throwE' inside the block is a
-- value and not an exception, so the transaction still commits: put the
-- checks, which can fail, before anything is written, or undo the
-- transaction yourself.
--
-- 'OpEnergy.Account.Server.V1.Class.withDBTransactionExceptT' is this for
-- a caller, which has a 'OpEnergy.Account.Server.V1.Class.State'.
withDBTransactionExceptTIO
  :: DBContext
  -> Text
  -> ExceptT CallstackError
       (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> ExceptT CallstackError IO r
withDBTransactionExceptTIO ctx header next =
  ExceptT $ fmap join $ withDBTransactionEitherIO ctx header $ runExceptT next

-- | 'withDBTransactionEitherIO' for a caller, which has no use for the
-- error: a failed query is 'Nothing'
withDBTransactionIO
  :: DBContext
  -> Text
  -> (ReaderT SqlBackend (NoLoggingT (ResourceT IO))) r
  -> IO (Maybe r)
withDBTransactionIO ctx header next =
  fmap (either (const Nothing) Just)
    $ withDBTransactionEitherIO ctx header next
