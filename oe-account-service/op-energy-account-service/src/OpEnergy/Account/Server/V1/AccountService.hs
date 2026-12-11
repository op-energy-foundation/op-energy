{-- | This module implements Account service in terms of OpEnergy.Account.API.V1.AccountV1API API, which you may
 - be insteresting to check for API description.
 -
 - Implementation details are defined in op-energy/README.md
 -
 - TODO: we may consider:
 - 1. using some random value of say [ 0; 10000] as default value for tokenGeneration instead of 0;
 - 2. increasing tokenGeneration not by 1, but by random value [1;10000].
 - This way we can increase an entropy in case of worries of lacking of randomness in token. This will reduce the time
 - to overflow the tokenGeneration accumulator, but it is expected to happen at some point anyway...
 -}
{-# LANGUAGE TemplateHaskell          #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V1.AccountService
  ( register
  , login
  , postDisplayName
  , loadDBState
  , mgetPersonByAccountToken -- supposed that another services will use this function to authenticate user
  , encryptAccountToken
  , mgetPersonByHashedSecret
  , mgetPersonByDisplayName
  ) where

import           Data.Maybe (isJust)
import           Servant (err400, err403)
import           Control.Monad.Trans.Reader (ask)
import           Control.Monad.IO.Class (liftIO, MonadIO)
import           Control.Monad.Logger(logError)
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Lazy as LBS
import           Data.Time.Clock(getCurrentTime)
import           Data.Time.Clock.POSIX(utcTimeToPOSIXSeconds)
import           Data.Word(Word64)

import qualified Data.Aeson as Aeson
import qualified Web.ClientSession as ClientSession
import           Database.Persist.Postgresql
import           Prometheus(MonadMonitor)
import qualified Prometheus as P


import           Data.OpEnergy.Account.API.V1
import           Data.OpEnergy.Account.API.V1.Hash
import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V1.UUID

import           Data.OpEnergy.Account.API.V2.PersonRole
                 ( PersonRole(..)
                 )
import           OpEnergy.Account.Server.V1.Config
import           Data.OpEnergy.Account.API.V2.LedgerReason
                 ( LedgerReason(..)
                 )
import           OpEnergy.Account.Server.V1.LedgerEntry
                 ( LedgerDirection(..), LedgerEntry(..)
                 )
import           OpEnergy.Account.Server.V1.Notification
                 ( Notification(..)
                 , insertSecretLinkSignInTx
                 )
import           Data.OpEnergy.Account.API.V2.NotificationKind
                 ( NotificationKind(..)
                 )
import           OpEnergy.Account.Server.V1.Class (AppT, AppM, State(..), runLogging)
import           OpEnergy.Account.Server.V1.Metrics(MetricsState(..))
import           OpEnergy.Account.Server.V1.Person
import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))
import           Data.OpEnergy.API.V1.Error
import           OpEnergy.Account.Server.V1.BIP39Words
                 ( generateAvailableBIP39Username
                 )


-- | see OpEnergy.Account.API.V1.AccountV1API for reference of 'register' API call
-- Current implementation is 2 * O(ln n)
-- When @mRequestedName@ is @Just name@, uses that display name
-- directly (caller is responsible for uniqueness checks).
-- When @Nothing@, generates a BIP39-style name
-- (e.g. @brave_tiger_482@), retrying on collision.
register :: Maybe API.DisplayName -> AppM RegisterResult
register mRequestedName = do
  State{ config = Config { configSalt = configSalt
                         , configAccountTokenEncryptionPrivateKey = configAccountTokenEncryptionPrivateKey
                         , configStartingBalanceSats = configStartingBalanceSats
                         }
       , accountDBPool = pool
       , metrics = MetricsState { accountRegister = accountRegister
                                , accountInsert = accountInsert
                                }
       } <- ask
  P.observeDuration accountRegister $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    uuid <- liftIO generateRandomUUID
    notificationUUID <- liftIO generateRandomUUID
    secret <- liftIO $! API.generateAccountSecret configSalt
    -- stored in addition to the hash below, so that the secret link can be
    -- shown back to its owner later. See EncryptedAccountSecret
    encryptedSecret <- liftIO
      $! encryptSecret configAccountTokenEncryptionPrivateKey secret
    let hashedSecret = hashSBS configSalt API.unAccountSecret secret
    chosenName <- case mRequestedName of
      Just requestedName -> return requestedName
      Nothing -> generateAvailableBIP39Username mgetPersonByDisplayName 5
    let person = Person
          { personCreationTime = now
          , personUuid = modelApiUUIDPerson uuid
          , personLastSeenTime = now
          , personLastUpdated = now
          , personEmail = Nothing
          , personDisplayName = chosenName
          -- every account starts as a plain user: a role is granted by hand
          , personRole = User
          , personBannedAt = Nothing
          , personHashedSecret = hashedSecret
          , personHashedPassword = Nothing
          , personEncryptedSecret = Just encryptedSecret
          -- a new account has no password, so the secret it is handed is
          -- its only way back in: turning that off is offered later, once
          -- a password exists to take its place
          , personSecretLoginDisabledAt = Nothing
          , personLoginsCount = 0
          -- the first token this account is handed carries 0; a ban or a
          -- password raises it and every token out there stops being
          -- accepted
          , personTokenGeneration = 0
          , personBalance = Sats configStartingBalanceSats
          }
    -- insert record into DB, with the balance it starts with as the first
    -- entry of its ledger, so the ledger of every account sums to its balance
    _ <- liftIO $! P.observeDuration accountInsert $ flip runSqlPersistMPool pool $ do
      key <- insert person
      insert_ $ LedgerEntry
        { ledgerEntryPersonId = key
        , ledgerEntryDirection = Credit
        , ledgerEntryAmountSats = Sats configStartingBalanceSats
        , ledgerEntryReason = OpeningBalance
        , ledgerEntryBalanceAfter = Sats configStartingBalanceSats
        , ledgerEntryReference = Nothing
        , ledgerEntryCreatedAt = now
        }
      -- the account's first notification, written in the transaction,
      -- which creates it, so an account either exists with its welcome or
      -- does not exist. The offer service's notifications cannot be
      -- written this way, as they are a call to this service rather than
      -- a statement in the caller's transaction
      insert_ $ Notification
        { notificationPersonId = key
        , notificationUuid = notificationUUID
        , notificationKind = System
        , notificationTitle = "Welcome to Op Energy"
        -- the prototype's wording, including its {{secure_account}}
        -- token: its renderer replaces that with a link to the profile,
        -- so the copy is written once here rather than split between a
        -- string and a sentence the frontend owns
        , notificationBody =
            "Start trading, or {{secure_account}} with a username and\
            \ password."
        , notificationLink = Nothing
        , notificationReference = Nothing
        , notificationReadAt = Nothing
        , notificationCreatedAt = now
        }
      return key
    -- if we are here then uuid and secret are unique
    -- a new account's first token is issued under generation 0, which is
    -- what 'personTokenGeneration' above starts it at
    accountToken <- encryptAccountToken (modelApiUUIDPerson uuid) 0
    return $! RegisterResult
      { accountSecret = secret
      , accountToken = accountToken
      , personUUID = uuid
      , displayName = chosenName
      }

-- | see OpEnergy.Account.API.V1.AccountV1API for reference of 'login' API call
-- 3 * O(ln n)
login :: API.AccountSecret -> AppM API.AccountToken
login secret = do
  State{ config = Config { configSalt = configSalt
                         }
       , accountDBPool = pool
       , metrics = MetricsState { accountLogin = accountLogin
                                , accountUpdateLoginsCount = accountUpdateLoginsCount
                                }
       } <- ask
  P.observeDuration accountLogin $ do
    let hashedSecret = hashSBS configSalt API.unAccountSecret secret
    mperson <- mgetPersonByHashedSecret hashedSecret
    case mperson of
      Nothing -> do
        let err = "ERROR: login: failed to find user account with given secret"
        runLogging $ $(logError) err
        throwJSON err400 err
      -- refused here rather than by the lookup, so that V2's login can
      -- answer its own error for the same account. The token this would
      -- hand back is refused by 'mgetPersonByAccountToken' whatever
      -- happens here, so this is not what enforces the ban -- but a
      -- login, which succeeds and returns a token nothing accepts, reads
      -- as the ban having been lifted
      Just (Entity _ person) | isJust (personBannedAt person) -> do
        let err = "ERROR: login: this account is banned"
        runLogging $ $(logError) err
        throwJSON err403 err
      -- this endpoint is still routed, so without the same refusal V2's
      -- would be a door with a second, unlocked one beside it: the owner
      -- turns secret login off and one POST here still lets the secret in
      Just (Entity _ person) | isJust (personSecretLoginDisabledAt person) -> do
        let err = "ERROR: login: secret link login is disabled for this account"
        runLogging $ $(logError) err
        throwJSON err403 err
      Just (Entity personKey person) -> do
        -- the logins count is raised as a statistic only: what a token
        -- carries is the generation, which this does not touch, so signing
        -- in here leaves every other device signed in.
        --
        -- Still conditional on the account being unbanned, and that condition is
        -- what makes the generation read below trustworthy: the statement takes
        -- the row's lock, so no ban can commit between it and the read. A ban
        -- raises the generation to revoke the tokens an account holds
        -- ('V2.AdminAPI.BanUser') and the checks above happen a moment before
        -- this. Either the ban is already committed, the condition matches no row
        -- and nothing is issued, or it commits afterwards and its raise leaves
        -- the token this issues dead. Without the condition the read would simply
        -- pick up the generation the ban had just committed, and the token would
        -- carry a live number
        notificationUUID <- liftIO generateRandomUUID
        nowUTC <- liftIO getCurrentTime
        let now = utcTimeToPOSIXSeconds nowUTC
        -- as 'V2.login': everything the lookup established rides in this
        -- statement's predicate, because all of it was read a moment
        -- before and any of it can have changed since -- the ban, the
        -- disable, and the secret itself, which a rotation replaces
        -- precisely so that the old one stops opening the account. On no
        -- match the row says which it was
        egeneration <- liftIO $! P.observeDuration accountUpdateLoginsCount
          $ flip runSqlPersistMPool pool $ do
            raised <- updateWhereCount
              [ PersonId ==. personKey
              , PersonBannedAt ==. Nothing
              , PersonSecretLoginDisabledAt ==. Nothing
              , PersonHashedSecret ==. hashedSecret
              ]
              [ PersonLoginsCount +=. 1 ]
            if raised /= 1
              then do
                mrow <- get personKey
                return $! Left $! case mrow of
                  Just row | isJust (personSecretLoginDisabledAt row) ->
                    ( err403
                    , "ERROR: login: secret link login is disabled for this account"
                    )
                  -- a rotated secret is not this account's any more, so it
                  -- gets the answer a wrong secret has always had
                  Just row | personHashedSecret row /= hashedSecret ->
                    ( err400
                    , "ERROR: login: failed to find user account with given secret"
                    )
                  _ -> (err403, "ERROR: login: this account is banned")
              else do
                -- this route accepts a secret as readily as the V2 one, so
                -- it announces a login as readily: a notification, which
                -- only one of them writes, leaves the other a way to sign
                -- in unannounced
                insertSecretLinkSignInTx personKey notificationUUID now
                mrow <- get personKey
                return $! maybe
                  ( Left
                    ( err400
                    , "ERROR: login: failed to find user account with given secret"
                    )
                  )
                  (Right . personTokenGeneration)
                  mrow
        generation <- case egeneration of
          Right found -> return found
          Left (status, err) -> do
            runLogging $ $(logError) err
            throwJSON status err
        encryptAccountToken (personUuid person) generation

-- | 2 * O(ln n): lookup + update. This function returns Nothing if there is no Person exist in DB with given hashed secret. Otherwise, it will update LastSeenTime to the current UTC time and returns (Entity Person)
mgetPersonByHashedSecret
  :: MonadIO m
  => Hashed API.AccountSecret
  -> AppT m (Maybe (Entity Person))
mgetPersonByHashedSecret hashedSecret = do
  State{ accountDBPool = pool
       , metrics = MetricsState { accountDBLookup = accountDBLookup
                                , accountMgetPersonByHashedSecret = accountMgetPersonByHashedSecret
                                }
       } <- ask
  liftIO $! P.observeDuration accountMgetPersonByHashedSecret $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    liftIO $! P.observeDuration accountDBLookup $ flip runSqlPersistMPool pool $ do
      -- the ban is not filtered here, although both callers refuse a
      -- banned account: 'V2.AccountService.Login' answers its own 403 for
      -- one, which needs the row to see that it is banned, and filtering
      -- it away here would leave that answer unreachable and the login
      -- indistinguishable from a wrong secret
      mperson <- selectFirst [ PersonHashedSecret ==. hashedSecret ] []
      case mperson of
        Nothing -> return Nothing
        Just (Entity key person) -> do
          update key ([ PersonLastSeenTime =. now ])
          return (Just (Entity key person { personLastSeenTime = now}))

-- | 2 * O(ln n): lookup + update. This function returns Nothing if there is no Person exist in DB with given display name. Otherwise, it will update LastSeenTime to the current UTC time and returns (Entity Person)
mgetPersonByDisplayName :: MonadIO m => API.DisplayName-> AppT m (Maybe (Entity Person))
mgetPersonByDisplayName displayName = do
  State{ accountDBPool = pool
       , metrics = MetricsState { accountDBLookup = accountDBLookup
                                }
       } <- ask
  liftIO $! P.observeDuration accountDBLookup $ do
    nowUTC <- liftIO getCurrentTime
    let now = utcTimeToPOSIXSeconds nowUTC
    P.observeDuration accountDBLookup $ flip runSqlPersistMPool pool $ do
      mperson <- selectFirst [ PersonDisplayName ==. displayName ] []
      case mperson of
        Nothing -> return Nothing
        Just (Entity key person) -> do
          update key [ PersonLastSeenTime =. now ]
          return (Just (Entity key person { personLastSeenTime = now}))

-- | 2 * O(ln n): lookup + update. This function returns Nothing if there is no Person exist in DB with given AccountToken, or if that Person is banned. Otherwise, it will update LastSeenTime to the current UTC time and returns (Entity Person)
-- this function is expected to be used by other services in order to authenticate user
-- | encrypts an account token for the given account and token generation.
--
-- The counterpart of 'mgetPersonByAccountToken', which decrypts the same
-- pair: a token is an account's UUID and the generation it was issued
-- under, and it is accepted only while the row still holds that
-- generation. Here rather than in each caller so that the payload has one
-- definition, and because V1 must not import V2 while 'register' and
-- 'login' are V1 callers of it.
--
-- Example: @encryptAccountToken (personUuid person) generation@
encryptAccountToken
  :: (MonadIO m, MonadMonitor m)
  => UUID Person
  -> Word64
  -> AppT m API.AccountToken
encryptAccountToken uuid generation = do
  State{ config = Config { configAccountTokenEncryptionPrivateKey =
                             configAccountTokenEncryptionPrivateKey
                         }
       , metrics = MetricsState { accountTokenEncrypt = accountTokenEncrypt
                                }
       } <- ask
  token <- liftIO $! P.observeDuration accountTokenEncrypt
    $! ClientSession.encryptIO configAccountTokenEncryptionPrivateKey
    $! LBS.toStrict $! Aeson.encode (uuid, generation)
  return $! API.verifyAccountToken $! Text.decodeUtf8 token

mgetPersonByAccountToken :: (MonadIO m, MonadMonitor m) => API.AccountToken-> AppT m (Maybe (Entity Person))
mgetPersonByAccountToken token = do
  State{ config = Config { configAccountTokenEncryptionPrivateKey = configAccountTokenEncryptionPrivateKey
                         }
       , accountDBPool = pool
       , metrics = MetricsState { accountMgetPersonByAccountToken = accountMgetPersonByAccountToken
                                , accountTokenDecrypt = accountTokenDecrypt
                                , accountDBLookup = accountDBLookup
                                }
       } <- ask
  P.observeDuration accountMgetPersonByAccountToken $! do
    mtuple <- P.observeDuration accountTokenDecrypt $! do
      case ClientSession.decrypt configAccountTokenEncryptionPrivateKey
             $! Text.encodeUtf8 (API.unAccountToken token)
        of
        Nothing-> return Nothing
        Just decrypted -> do
          let mtuple :: (Maybe (UUID Person, Word64)) = Aeson.decode $! LBS.fromStrict $! decrypted
          return mtuple
    case mtuple of
      Nothing-> return Nothing
      Just (uuid, generation) -> do
        nowUTC <- liftIO getCurrentTime
        let now = utcTimeToPOSIXSeconds nowUTC
        P.observeDuration accountDBLookup $ liftIO $! flip runSqlPersistMPool pool $ do
          -- a banned account is not found at all, so every endpoint, which
          -- authenticates by token -- in this service, and in the offer
          -- service, which asks this one -- refuses it from here on
          mperson <- selectFirst
            [ PersonUuid ==. uuid
            , PersonTokenGeneration ==. generation
            , PersonBannedAt ==. Nothing
            ] []
          case mperson of
            Nothing -> return Nothing
            Just (Entity key person) -> do
              update key [ PersonLastSeenTime =. now ]
              return (Just (Entity key person { personLastSeenTime = now}))

-- | see OpEnergy.Account.API.V1.AccountV1API for reference of 'displayname' API call
postDisplayName :: PostUserDisplayNameRequest -> AppM ()
postDisplayName (PostUserDisplayNameRequest token newName) = do
  State{ accountDBPool = pool
       , metrics = MetricsState { accountPostDisplayName = accountPostDisplayName
                                }
       } <- ask
  P.observeDuration accountPostDisplayName $ do
    mperson <- mgetPersonByAccountToken token
    case mperson of
      Nothing-> do
        let err = "ERROR: postDisplayName: invalid token"
        runLogging $ $(logError) err
        throwJSON err400 err
      Just ( Entity key _ ) -> do
        -- now we need to ensure, that new name do not overlaps with already existing
        mexists <- mgetPersonByDisplayName newName
        case mexists of
          Nothing -> do
            liftIO $ flip runSqlPersistMPool pool $ do
              nowUTC <- liftIO getCurrentTime
              let now = utcTimeToPOSIXSeconds nowUTC
              update key [ PersonDisplayName =. newName
                         , PersonLastUpdated =. now
                         ]
          Just _ -> do
            let err = "ERROR: postDisplayName: user with given display name already exists"
            runLogging $ $(logError) err
            throwJSON err400 err

-- | this function is being called on boot and supposed to be used to load some state from DB
loadDBState :: AppT IO ()
loadDBState = do
  -- TODO: maybe some cache fill and etc
  return ()
