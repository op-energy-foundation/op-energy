{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE DuplicateRecordFields      #-}
module Data.OpEnergy.Account.API.V2.PasswordAPI
  ( PasswordAPI
  ) where

import           Servant.API

import           Data.OpEnergy.Account.API.V1.Account
                 ( AccountToken
                 )
import           Data.OpEnergy.Account.API.V2.SetPasswordRequest
                 ( SetPasswordRequest
                 )
import           Data.OpEnergy.Account.API.V2.PasswordLoginRequest
                 ( PasswordLoginRequest
                 )
import           Data.OpEnergy.Account.API.V2.LoginResult
                 ( LoginResult
                 )
import           Data.OpEnergy.Account.API.V2.SetPasswordResult
                 ( SetPasswordResult
                 )

-- | Password API subset: set password and login by password.
type PasswordAPI
  = "password"
    :> Header'
       '[ Required
        , Strict
        , Description "Account token gotten from /login or /register"
        ]
       "Authorization"
       AccountToken
    :> ReqBody '[JSON] SetPasswordRequest
    :> Description "Sets or replaces the password of the account \
                   \identified by the given account token. Every account \
                   \token this account holds is revoked, so its other \
                   \devices are signed out; the replacement for the token \
                   \used to ask is returned."
    :> Post '[JSON] SetPasswordResult

  :<|> "login"
    :> "password"
    :> ReqBody '[JSON] PasswordLoginRequest
    :> Description "Performs login with a display name and password."
    :> Post '[JSON] LoginResult
