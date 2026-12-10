{-- | Shared validation for internal service-to-service calls: rejects the
 - call if the caller didn't present the configured shared secret. Uses
 - hash-then-compare to avoid timing side-channels.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE FlexibleContexts           #-}
module OpEnergy.Account.Server.V2.AccountService.CheckInternalSecret
  ( checkInternalServiceSecret
  ) where

import           Control.Monad (when)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT, throwE)
import           Data.Text(Text)
import qualified Data.Text.Encoding as TE

import qualified Crypto.Hash.SHA256 as SHA256

import           OpEnergy.Account.Server.V1.Class (AppT, State(..))

import           OpEnergy.Error (CallstackError, invalidServiceSecret)

-- | validates the X-Internal-Service-Secret header against the configured
-- secret. Uses hash-then-compare to avoid timing side-channels on the raw
-- secret value.
--
-- The expected hash is 'internalServiceSecretHash', taken once when the
-- state is built: the configured secret does not change while the service
-- runs, so hashing it again on every internal call only repeats the same
-- work.
checkInternalServiceSecret
  :: Monad m
  => Text
  -> ExceptT CallstackError (AppT m) ()
checkInternalServiceSecret secret = do
  State{ internalServiceSecretHash = expectedHash } <- lift ask
  let actualHash = SHA256.hash (TE.encodeUtf8 secret)
  when (expectedHash /= actualHash) $ throwE invalidServiceSecret
