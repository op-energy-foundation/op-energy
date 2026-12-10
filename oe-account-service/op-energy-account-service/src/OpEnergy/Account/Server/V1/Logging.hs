{-- | This module holds how this service logs: the callback it was started
 - with, and running an action against it at or above the configured level.
 -
 - It is separate from "OpEnergy.Account.Server.V1.Class", which holds
 - 'OpEnergy.Account.Server.V1.Class.State', so that code below a 'State' --
 - the wallet backends, and the transaction wrapper they use -- can log
 - without one.
 -}
module OpEnergy.Account.Server.V1.Logging
  ( LogFunc
  , runLoggingWith
  )where

import           Control.Monad.IO.Class (MonadIO)
import           Control.Monad.Logger
                 ( Loc, LogLevel, LogSource, LogStr, LoggingT, filterLogger
                 , runLoggingT
                 )

-- | the callback a running service logs through, as monad-logger wants it
type LogFunc = Loc -> LogSource -> LogLevel -> LogStr -> IO ()

-- | logs with the given callback, dropping what is below the given level.
--
-- 'OpEnergy.Account.Server.V1.Class.runLoggingIO' and
-- 'OpEnergy.Account.Server.V1.Class.runLogging' are this with both taken
-- from a 'OpEnergy.Account.Server.V1.Class.State'.
runLoggingWith :: MonadIO m => LogFunc -> LogLevel -> LoggingT m a -> m ()
runLoggingWith logFunc logLevelMin loggingAction = do
  let filterUnwantedLevels _source level = level >= logLevelMin
  _ <- runLoggingT (filterLogger filterUnwantedLevels loggingAction) logFunc
  return ()
