{-- | Shared validation for internal service-to-service calls: rejects the
 - call if the caller didn't present the configured shared secret. Uses
 - hash-then-compare to avoid timing side-channels.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE FlexibleContexts           #-}
module OpEnergy.Account.Server.V2.AccountService.CheckInternalSecret
  ( checkInternalServiceSecret
  , Verified
  , InternalSecret(..)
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

-- | the secret a service presents to another service's internal
-- endpoints, as it arrived in the X-Internal-Service-Secret header
newtype InternalSecret = InternalSecret { unInternalSecret :: Text }

-- | a value, which has been checked.
--
-- The constructor is not exported, so a @Verified InternalSecret@ can only
-- come from 'checkInternalServiceSecret'. Taking one as an argument is how
-- a handler's body states in its own signature that the secret has been
-- checked; the body is private to its module, so this documents and
-- localises the precondition rather than guarding against an outside
-- caller.
newtype Verified a = Verified a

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
  => InternalSecret
  -> ExceptT CallstackError (AppT m) (Verified InternalSecret)
checkInternalServiceSecret secret = do
  State{ internalServiceSecretHash = expectedHash } <- lift ask
  let actualHash = SHA256.hash (TE.encodeUtf8 (unInternalSecret secret))
  when (expectedHash /= actualHash) $ throwE invalidServiceSecret
  return $! Verified secret
