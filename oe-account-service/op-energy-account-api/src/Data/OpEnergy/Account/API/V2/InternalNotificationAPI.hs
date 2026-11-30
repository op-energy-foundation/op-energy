{-- | The endpoint another service notifies an account through.
 -
 - Declared here, in the API package, so the service serving it and the
 - service calling it are built from one definition and cannot drift apart
 - -- the same arrangement the internal balance endpoints use.
 -}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TypeOperators              #-}
module Data.OpEnergy.Account.API.V2.InternalNotificationAPI
  ( InternalNotificationAPI
  , CreateNotificationAPI
  ) where

import           Data.Text                  (Text)
import           Servant.API

import           Data.OpEnergy.Account.API.V2.CreateNotificationRequest
                 ( CreateNotificationRequest
                 )
import           Data.OpEnergy.Account.API.V2.CreateNotificationResult
                 ( CreateNotificationResult
                 )

-- | create endpoint spec — the single source of truth
type CreateNotificationAPI
  = Header'
       '[ Required
        , Strict
        , Description "shared secret identifying an internal, \
                      \service-to-service caller"
        ]
       "X-Internal-Service-Secret"
       Text
    :> ReqBody '[JSON] CreateNotificationRequest
    :> Description "Notifies the given account. Internal-only."
    :> Post '[JSON] CreateNotificationResult

-- | internal, shared-secret-gated endpoint for notifying an account.
-- Never exposed to browser clients -- nginx must block
-- /api/v2/account/internal/*
type InternalNotificationAPI
  = CreateNotificationAPI
