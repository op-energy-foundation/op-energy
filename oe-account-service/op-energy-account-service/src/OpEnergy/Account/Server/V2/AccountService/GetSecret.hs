{-- | V2 secret read-back handler: returns the caller's account secret
 - so the frontend can display the secret link back to its owner.
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.AccountService.GetSecret
  ( getSecretHandler
  , getSecret
  ) where

import           Control.Monad (join)
import           Control.Monad.Trans.Except (ExceptT(..))
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)

import           Database.Persist
                 ( Entity(..), selectFirst, (==.)
                 )

import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V2.AccountSecretResult
                 ( AccountSecretResult(..)
                 )

import           OpEnergy.Account.Server.V1.Config
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), runLogging, profile
                 , withDBTransactionEither
                 )
import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken)
import           OpEnergy.Account.Server.V1.Person

import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound, secretNotRecoverable
                 , secretLoginDisabled
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)


-- | V2 secret endpoint: reads back the account secret
getSecretHandler
  :: API.AccountToken
  -> AppM AccountSecretResult
getSecretHandler token =
    let name = "V2.getSecretHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ getSecret token

-- | business logic for V2 secret read-back
getSecret
  :: API.AccountToken
  -> AppM (Either CallstackError AccountSecretResult)
getSecret token =
    let name = "V2.getSecret"
    in profile name $ runExceptPrefixT name $ do
  State{ config = Config { configAccountTokenEncryptionPrivateKey =
                             configAccountTokenEncryptionPrivateKey
                         }
       } <- lift ask
  (Entity personKey authenticated) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  -- refused rather than returned: a disabled secret opens nothing, and
  -- handing one back would put a dead credential on screen and invite its
  -- owner to keep treating it as the way in.
  --
  -- Both conditions are asked of the row, in the query that reads the
  -- secret out, rather than of the snapshot the lookup returned: a disable
  -- or a revocation committing between the two would otherwise be followed
  -- by this handing the secret back anyway, which is the one thing the
  -- endpoint is there not to do. The generation is the token's own, matched
  -- by the lookup a moment ago, which a ban or a password change can have
  -- raised since
  person <- ExceptT $ fmap join $ withDBTransactionEither "getSecretTx" $ do
    mrow <- selectFirst
      [ PersonId ==. personKey
      , PersonSecretLoginDisabledAt ==. Nothing
      , PersonTokenGeneration ==. personTokenGeneration authenticated
      ] []
    case mrow of
      Just (Entity _ row) -> return $! Right row
      -- which of the two it was: the row is read again without the
      -- conditions, because "your session is gone" and "this secret is not
      -- a way in" are not the same answer
      Nothing -> do
        mplain <- selectFirst [ PersonId ==. personKey ] []
        return $! Left $! case mplain of
          Just (Entity _ row)
            | personTokenGeneration row
                /= personTokenGeneration authenticated -> accountNotFound
          _ -> secretLoginDisabled
  encryptedSecret <- exceptTMaybeT secretNotRecoverable
    $! return (personEncryptedSecret person)
  secret <- exceptTMaybeT accountNotFound
    $! return $! decryptSecret configAccountTokenEncryptionPrivateKey encryptedSecret
  return $! AccountSecretResult secret
