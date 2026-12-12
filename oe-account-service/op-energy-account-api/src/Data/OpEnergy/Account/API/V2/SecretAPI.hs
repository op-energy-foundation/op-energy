{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE DuplicateRecordFields      #-}
module Data.OpEnergy.Account.API.V2.SecretAPI
  ( SecretAPI
  ) where

import           Servant.API

import           Data.OpEnergy.Account.API.V1.Account
                 ( AccountToken
                 )
import           Data.OpEnergy.Account.API.V2.AccountSecretResult
                 ( AccountSecretResult
                 )

-- | Secret API subset: read back, rotate, and turn the account secret
-- on and off as a way in.
type SecretAPI
  = Header'
       '[ Required
        , Strict
        , Description "Account token gotten from /login or /register"
        ]
       "Authorization"
       AccountToken
    :> Description "Returns the account secret for the authenticated account. \
                   \Fails if the secret was not stored recoverably."
    :> Get '[JSON] AccountSecretResult

  :<|> "regenerate"
    :> Header'
       '[ Required
        , Strict
        , Description "Account token gotten from /login or /register"
        ]
       "Authorization"
       AccountToken
    :> Description "Generates a new account secret, replacing the previous one. \
                   \The previous secret stops working immediately. \
                   \The account token is unchanged. Fails if secret login is \
                   \disabled: use /secret/enable, which rotates and admits the \
                   \secret in one step."
    :> Post '[JSON] AccountSecretResult

  :<|> "disable"
    :> Header'
       '[ Required
        , Strict
        , Description "Account token gotten from /login or /register"
        ]
       "Authorization"
       AccountToken
    :> Description "Stops the account secret being accepted as a way in, \
                   \leaving the password as the only one. Fails if the \
                   \account has no password set, as it would then have no \
                   \way in at all. The account token is unchanged, so the \
                   \caller stays logged in."
    :> Post '[JSON] NoContent

  :<|> "enable"
    :> Header'
       '[ Required
        , Strict
        , Description "Account token gotten from /login or /register"
        ]
       "Authorization"
       AccountToken
    :> Description "Allows the account secret as a way in again and returns \
                   \a freshly generated one. The secret, which was disabled, \
                   \is replaced rather than restored, as it may itself be the \
                   \reason secret login was turned off. Fails if secret login \
                   \is not disabled: use /secret/regenerate to rotate a secret \
                   \that still works."
    :> Post '[JSON] AccountSecretResult
