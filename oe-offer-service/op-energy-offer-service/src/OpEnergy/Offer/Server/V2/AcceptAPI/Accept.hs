{-- | POST /api/v1/offer/:id/accept
 -}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE RecordWildCards            #-}
module OpEnergy.Offer.Server.V2.AcceptAPI.Accept
  ( accept
  , acceptHandler
  ) where

import           Control.Monad(unless, when)
import           Control.Monad.Trans.Reader(ask)
import           Control.Monad.Trans(lift)
import           Control.Monad.Trans.Except(ExceptT(..), throwE)
import           Control.Monad.IO.Class(MonadIO, liftIO)
import           Control.Monad.Logger(logError)
import           Data.Text(Text)
import qualified Data.Text as T

import           Database.Persist.Postgresql

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V2.WhoAmIResult as AccountV2
import           Data.OpEnergy.API.V1.Natural(verifyNatural, fromNatural)
import           Data.OpEnergy.Account.API.V2.NotificationKind
                   ( NotificationKind(..)
                   )
import           Data.OpEnergy.Account.API.V2.NotificationText
                 ( groupedNumber
                 )
import           Data.OpEnergy.Offer.API.V1.OfferID(OfferID(..))
import           Data.OpEnergy.Offer.API.V1.OfferStatus(OfferStatus(..))
import           Data.OpEnergy.Offer.API.V1.ContractStatus(ContractStatus(..))
import           Data.OpEnergy.Offer.API.V1.ContractInfo(ContractInfo)
import           Data.OpEnergy.Offer.API.V1.LiveMessage(LiveMessage(..))
import qualified Control.Concurrent.STM.TVar as TVar

import           OpEnergy.Offer.Server.V1.Time(getCurrentTimeDB)
import           Data.Time.Clock(addUTCTime)
import           OpEnergy.Offer.Server.V1.Class
                   ( AppM, AppT, State(..), profile, runLogging
                   , withDBTransaction
                   )
import           OpEnergy.Offer.Server.V1.Config(Config(..))
import qualified OpEnergy.Offer.Server.V1.AccountClient as AccountClient
import           Data.OpEnergy.Account.API.V1.Sats(Sats(..))
import           Data.OpEnergy.Account.API.V2.BalanceAdjustResult
                 ( BalanceAdjustResult(..)
                 )
import           Data.OpEnergy.Account.API.V2.FundsKind(FundsKind(..))
import           OpEnergy.Offer.Server.V1.Offer
import           Data.OpEnergy.Account.API.V2.LedgerReason (LedgerReason(..))
import           OpEnergy.Offer.Server.V1.OfferService(isOfferAcceptableAt)
import           OpEnergy.Offer.Server.V1.LiveEvent
                   ( broadcastWithBalances
                   , broadcast
                   )
import           OpEnergy.Offer.Server.V1.WebSocketService
                   ( publishLiveEvent
                   , withLiveEventOrderE
                   )
import qualified OpEnergy.Offer.Server.V1.NotificationClient
                   as NotificationClient

import           OpEnergy.Error
                   ( eitherThrowJSON, runExceptPrefixT
                   , exceptTMaybeT, describeError
                   , CallstackError, invalidRequest
                   , offerNotFound, offerNotOpen, offerFilled
                   , offerExpired, offerChanged, cannotAcceptOwnOffer
                   , tooManyFreeSatsContractsWithSameAccount
                   , chainTipUnknown
                   )

-- | Servant-facing handler
acceptHandler :: OfferID -> AccountAPI.AccountToken -> AppM ContractInfo
acceptHandler (OfferID idText) token =
  let name = "V2.AcceptAPI.Accept.acceptHandler"
  in profile name $ eitherThrowJSON (runLogging . $(logError)) $ accept idText token

-- | business logic for accept — creates one Contract, increments
-- matchedCount, and transitions the offer to Filled when full.
accept :: Text -> AccountAPI.AccountToken -> AppM (Either CallstackError ContractInfo)
accept idText token =
  let name = "V2.AcceptAPI.Accept.accept"
  in profile name $ runExceptPrefixT name $ do
  key <- exceptTMaybeT (invalidRequest "invalid offer id")
    $ return (offerKeyFromIDText idText)

  (AccountV2.WhoAmIResult takerUUIDV takerDisplayNameV _balance
    takerFreeBalance _role) <-
    ExceptT $ AccountClient.verifyAccountToken token

  State{ currentUnconfirmedTip = currentUnconfirmedTipV } <- lift ask
  mofferVal <- ExceptT $ withDBTransaction "getOffer" $ get key
  offerVal <- exceptTMaybeT offerNotFound $! return mofferVal

  when (offerStatus offerVal /= Open) $ throwE offerNotOpen
  when (fromNatural (offerMatchedCount offerVal) >= fromNatural (offerTotalContracts offerVal)) $ throwE offerFilled
  when (offerPersonUUID offerVal == takerUUIDV) $ throwE cannotAcceptOwnOffer
  -- Two accounts, which were both given free sats, turn them into money by
  -- taking opposite sides of their own contracts: whichever of them wins,
  -- the profit on top of the stake is real sats and the pair keeps the
  -- rest. It is the same two accounts meeting again and again, so a pair,
  -- which has already shared the contracts it is allowed within the window,
  -- is refused while either side would be staking free sats. A contract,
  -- where neither side stakes them, is never refused by this, although it
  -- does count towards the window: what is bounded is how often these two
  -- accounts have met, not which pocket each meeting was paid from
  State{ config = Config{ configFreeSatsPairMatchLimit = pairLimit
                        , configFreeSatsPairMatchWindowSecs = pairWindowSecs
                        } } <- lift ask
  let takerStakesFreeSats =
        takerFreeBalance >= Sats (offerTakerStakeSats offerVal)
  when ( pairLimit > 0
      && (offerFundsKind offerVal == FreeSats || takerStakesFreeSats)) $ do
    nowUTC <- getCurrentTimeDB
    let since = addUTCTime (negate (fromIntegral pairWindowSecs)) nowUTC
    shared <- ExceptT $ withDBTransaction "countContractsSharedWithTaker"
      $ count
      (   [ ContractMakerUUID ==. offerPersonUUID offerVal
          , ContractTakerUUID ==. takerUUIDV
          , ContractMatchedAt >=. since
          ]
      ||. [ ContractMakerUUID ==. takerUUIDV
          , ContractTakerUUID ==. offerPersonUUID offerVal
          , ContractMatchedAt >=. since
          ]
      )
    when (fromIntegral shared >= pairLimit)
      $ throwE tooManyFreeSatsContractsWithSameAccount
  -- The expiry sweep closes an offer, which can't be accepted anymore, but
  -- it runs once per scheduler tick, so it may not have run since the tip
  -- moved. Without a known tip, this can't be checked.
  tip <- exceptTMaybeT chainTipUnknown $ liftIO $ TVar.readTVarIO currentUnconfirmedTipV
  unless (isOfferAcceptableAt tip offerVal) $ throwE offerExpired

  -- balances and offers change from here on: in withLiveEventOrder, so the
  -- change's events are published in the order of the changes
  acceptedEntity <- withLiveEventOrderE $ do
    -- free sats are spent first, and the answer says which pocket paid, so
    -- a refund below returns the stake to the one it came out of
    BalanceAdjustResult (Sats takerBalance) takerFundsKindV <- ExceptT
      $ AccountClient.deductBalance takerUUIDV
        (Sats (offerTakerStakeSats offerVal)) Stake (Just (offerReference key))

    now <- getCurrentTimeDB
    let contractRow = Contract
          { contractOfferId = key
          , contractTargetBlock = offerTargetBlock offerVal
          , contractMtpCutoffEpoch = offerMtpCutoffEpoch offerVal
          , contractMakerSide = offerSide offerVal
          , contractMakerUUID = offerPersonUUID offerVal
          , contractMakerDisplayName = offerCreatorDisplayName offerVal
          , contractMakerStakeSats = offerMakerStakeSats offerVal
          , contractMakerFundsKind = offerFundsKind offerVal
          , contractTakerUUID = takerUUIDV
          , contractTakerDisplayName = takerDisplayNameV
          , contractTakerStakeSats = offerTakerStakeSats offerVal
          , contractTakerFundsKind = takerFundsKindV
          , contractBlockRate = offerBlockRate offerVal
          , contractStatus = Live
          , contractActualMtpEpoch = Nothing
          , contractWinnerSide = Nothing
          , contractCreatedAtBlock = tip
          , contractMatchedAt = now
          , contractSettledAt = Nothing
          , contractConfirmingNotifiedAt = Nothing
          }

    -- Atomic: conditional increment then insert contract.
    -- The CAS update prevents two concurrent accepts from overselling.
    let staleCount = offerMatchedCount offerVal
        newCount   = verifyNatural (fromNatural staleCount + 1)
        isFilled   = fromNatural newCount >= fromNatural (offerTotalContracts offerVal)
        -- the offer as the transaction below leaves it
        acceptedVal = offerVal
          { offerMatchedCount = newCount
          , offerStatus = if isFilled then Filled else Open
          }
    emContractKey <- lift $ withDBTransaction "acceptOfferTx" $ do
      bumped <- updateWhereCount
        [ OfferId ==. key
        , OfferMatchedCount ==. staleCount
        , OfferStatus ==. Open
        ]
        [ OfferMatchedCount =. newCount ]
      if bumped /= 1
        then return Nothing
        else do
          cKey <- insert contractRow
          when isFilled $
            update key [ OfferStatus =. Filled ]
          return (Just cKey)

    -- takes the taker's stake back, for an accept, which did not happen.
    -- A refund, which fails itself, is logged for reconciliation: the
    -- accept is answered with the error of its own failure either way
    let refundTaker :: Text -> ExceptT CallstackError (AppT IO) ()
        refundTaker reason = do
          ecredited <- lift $ AccountClient.creditBalance takerUUIDV
            (Sats (offerTakerStakeSats offerVal))
            (Sats (offerTakerStakeSats offerVal)) takerFundsKindV Refund
            (Just (offerReference key))
          case ecredited of
            Right _ -> return ()
            Left err -> lift $ runLogging $ $(logError)
              ( "accept: " <> reason <> " for offer "
              <> T.pack (show (fromSqlKey key))
              <> " but refund of "
              <> T.pack (show (offerTakerStakeSats offerVal))
              <> " sats failed, needs manual reconciliation: "
              <> describeError err
              )

    -- A Left from withDBTransaction does not say, that the transaction
    -- rolled back: the handler there covers the whole runSqlPersistMPool,
    -- the COMMIT included, so a connection, which drops after the commit,
    -- is reported the same way as a query, which failed. The contract row
    -- the transaction inserts says which of the two happened, so it is
    -- looked for before the stake is given back. A lookup, which fails
    -- itself, leaves the outcome unknown: the stake is then kept rather
    -- than refunded against a contract, which may be live, and logged for
    -- reconciliation
    let committedContractKey
          :: CallstackError
          -> ExceptT CallstackError (AppT IO) (Maybe (Key Contract))
        committedContractKey txErr = do
          ekeys <- lift $ withDBTransaction "getAcceptedContract"
            $ selectKeysList
              [ ContractOfferId ==. key
              , ContractTakerUUID ==. takerUUIDV
              , ContractMatchedAt ==. now
              ]
              [ LimitTo 1 ]
          case ekeys of
            Right (contractKey:_) -> return $! Just contractKey
            Right [] -> return Nothing
            Left lookupErr -> do
              lift $ runLogging $ $(logError)
                ( "accept: the transaction for offer "
                <> T.pack (show (fromSqlKey key))
                <> " failed with: " <> describeError txErr
                <> ", and whether it committed could not be read: "
                <> describeError lookupErr
                <> ", so the taker's stake of "
                <> T.pack (show (offerTakerStakeSats offerVal))
                <> " sats is kept and needs manual reconciliation"
                )
              throwE txErr

    -- the stake is deducted by now, so every answer below refunds it first.
    -- A transaction, which verifiably did not commit, has changed nothing,
    -- so it is refunded like a conditional update, which did not apply
    emContractKey' <- case emContractKey of
      Left txErr -> do
        mcommitted <- committedContractKey txErr
        case mcommitted of
          -- the accept did happen, so it is answered as one: the stake
          -- stays with the contract it bought
          Just contractKey -> return $! Just contractKey
          Nothing -> do
            refundTaker "the transaction failed"
            throwE txErr
      Right mContractKey -> return mContractKey

    case emContractKey' of
      Nothing -> do
        refundTaker "the conditional update did not apply"
        -- another accept, a cancel or the expiry sweep changed the offer
        -- first: report which
        mlatest <- ExceptT $ withDBTransaction "getOffer" $ get key
        throwE $ case offerStatus <$> mlatest of
          Just Open -> offerChanged -- another accept took a slot: try again
          Just Filled -> offerFilled
          Just Expired -> offerExpired
          Just Cancelled -> offerNotOpen
          Nothing -> offerNotFound
      Just contractKey -> do
        let contractEntity = Entity contractKey contractRow
        -- sent to every connection, so without yourRole
        lift $ publishLiveEvent $! broadcastWithBalances
          (LiveMessageContractCreated
            (contractInfoFromEntity Nothing (Just tip) contractEntity)
          )
          -- the maker's balance does not change on accept
          [(takerUUIDV, takerBalance)]
        lift $ publishLiveEvent $! broadcast
          (LiveMessageOfferChanged (offerInfoFromEntity (Entity key acceptedVal)))
        return contractEntity

  -- both sides are told after the accept has landed and its events are
  -- published, and outside the order lock: a notification is a call to
  -- the account service, and holding the lock across two of them would
  -- stop every other change of this service for as long as they take
  lift $ notifyAccepted key acceptedEntity
  lift $ notifyTradeLive key acceptedEntity
  return $! contractInfoFromEntity (Just "taker") (Just tip) acceptedEntity

-- | tells the account, which took an offer, that its trade is live.
--
-- Both sides are told, as the prototype tells both: the taker reads that
-- a trade of theirs went live, the maker that an offer of theirs was
-- taken. Ticket #40 says to tell only the creator, but the prototype is
-- the spec for what a client shows, and a taker, whose feed jumps from
-- nothing to "Trade confirming", has no record of having entered the
-- trade at all
notifyTradeLive
  :: MonadIO m
  => Key Offer
  -> Entity Contract
  -> AppT m ()
notifyTradeLive offerKey (Entity contractKey contractVal) =
  NotificationClient.notifyAboutContract
    (contractTakerUUID contractVal)
    offerKey
    contractKey
    TradeLive
    "Trade live"
    ( T.concat
      [ "Accepted offer ", offerLabel offerKey
      , " — contract live, target block "
      , groupedNumber (fromNatural (contractTargetBlock contractVal))
      , "."
      ]
    )


-- | tells an offer's creator that someone took it.
--
-- The maker's half of the pair; the taker is told by 'notifyTradeLive'.
--
-- The prototype's wording, which names the offer rather than the account,
-- which took it -- a maker chose the offer, not the counterparty, and the
-- trade list says who it ended up against
notifyAccepted
  :: MonadIO m
  => Key Offer
  -> Entity Contract
  -> AppT m ()
notifyAccepted offerKey (Entity contractKey contractVal) =
  NotificationClient.notifyAboutContract
    (contractMakerUUID contractVal)
    offerKey
    contractKey
    OfferAccepted
    "Your offer was accepted"
    ( T.concat
      [ "Offer ", offerLabel offerKey
      , " matched — contract live, target block "
      , groupedNumber
          (fromNatural (contractTargetBlock contractVal))
      , "."
      ]
    )

