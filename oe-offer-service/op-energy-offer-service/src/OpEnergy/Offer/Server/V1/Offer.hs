{-- | This module defines the Offer and Contract Persistent entities.
 -
 - PersistField/PersistFieldSql instances for OfferStatus, OfferSide and
 - ContractStatus are placed here (service layer) per the API-vs-Model
 - separation convention, not in the API modules.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE EmptyDataDecls             #-}
{-# LANGUAGE RecordWildCards            #-}
module OpEnergy.Offer.Server.V1.Offer
  where

import           Data.Int(Int64)
import           Data.Text(Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import           Data.Word(Word64)
import           Data.Time.Clock(UTCTime)

import           Database.Persist
import           Database.Persist.TH
import           Database.Persist.Sql

import           Data.OpEnergy.API.V1.Natural(Natural, fromNatural)
import           Data.OpEnergy.API.V1.Block(BlockHeight)
import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import qualified Data.OpEnergy.Account.API.V1.UUID as AccountAPI
import           Data.OpEnergy.Account.API.V2.FundsKind
                 ( FundsKind(..)
                 , fundsKindToText
                 , fundsKindFromText
                 )
import           Data.OpEnergy.Offer.API.V1.OfferStatus
                 ( OfferStatus(..)
                 )
import           Data.OpEnergy.Offer.API.V1.OfferSide
                 ( OfferSide(..)
                 )
import           Data.OpEnergy.Offer.API.V1.ContractStatus
                 ( ContractStatus(..)
                 )
import qualified Data.OpEnergy.Offer.API.V1.OfferID as API
import qualified Data.OpEnergy.Offer.API.V1.OfferInfo as API
import qualified Data.OpEnergy.Offer.API.V1.ContractInfo as CAPI
import qualified Data.OpEnergy.Offer.API.V1.Constants as C
import           Data.Text.Show(tshow)

-- PersistField instances for OfferStatus -- placed here (service layer)
-- per the API-vs-Model separation convention, not in the API module.
instance PersistField OfferStatus where
  toPersistValue Open      = toPersistValue ("open" :: Text)
  toPersistValue Filled    = toPersistValue ("filled" :: Text)
  toPersistValue Expired   = toPersistValue ("expired" :: Text)
  toPersistValue Cancelled = toPersistValue ("cancelled" :: Text)
  fromPersistValue (PersistText "open")      = Right Open
  fromPersistValue (PersistText "filled")    = Right Filled
  fromPersistValue (PersistText "expired")   = Right Expired
  fromPersistValue (PersistText "cancelled") = Right Cancelled
  fromPersistValue _ = Left "fromPersistValue OfferStatus: unknown status"
instance PersistFieldSql OfferStatus where
  sqlType _ = SqlString

-- | PersistField for OfferSide — stored as uppercase text
instance PersistField OfferSide where
  toPersistValue Before = toPersistValue ("BEFORE" :: Text)
  toPersistValue After  = toPersistValue ("AFTER" :: Text)
  fromPersistValue (PersistText "BEFORE") = Right Before
  fromPersistValue (PersistText "AFTER")  = Right After
  fromPersistValue _ = Left "fromPersistValue OfferSide: unknown side"
instance PersistFieldSql OfferSide where
  sqlType _ = SqlString

-- | PersistField for ContractStatus — stored as lowercase text
instance PersistField ContractStatus where
  toPersistValue Live    = toPersistValue ("live" :: Text)
  toPersistValue Settled = toPersistValue ("settled" :: Text)
  fromPersistValue (PersistText "live")    = Right Live
  fromPersistValue (PersistText "settled") = Right Settled
  fromPersistValue _ = Left "fromPersistValue ContractStatus: unknown status"
instance PersistFieldSql ContractStatus where
  sqlType _ = SqlString

-- FundsKind is an API type, so its Persist instances live here, in the
-- service layer, as ContractStatus's and OfferStatus's do
instance PersistField FundsKind where
  toPersistValue = toPersistValue . fundsKindToText
  fromPersistValue v = fromPersistValue v >>= fundsKindFromText
instance PersistFieldSql FundsKind where
  sqlType _ = SqlString

-- | Note on @Contract.confirmingNotifiedAt@: "confirming" is not a status
-- of its own -- it is worked out at read time from the chain tip against
-- the target block, see 'liveConfirmations' -- so there is no change of
-- state to notify from, and the sweep, which looks for it, needs
-- somewhere to record that it already has. Without it every tick would
-- find the same contracts and tell both accounts again.

share [mkPersist sqlSettings, mkMigrate "migrateOffer"] [persistLowerCase|

-- | one row per offer group
Offer
  personUUID (AccountAPI.UUID AccountAPI.Person)
  creatorDisplayName AccountAPI.DisplayName
  targetBlock (Natural Int)
  mtpCutoffEpoch Word64
  side OfferSide
  validTillBlock (Natural Int)
  makerStakeSats Word64
  takerStakeSats Word64
  fundsKind FundsKind default='real' -- which pocket paid the maker's stake. A free offer is refunded in free sats and pays its maker's stake back in free sats, so the gift can not turn into money through an offer
  blockRate Double
  totalContracts (Natural Int)
  matchedCount (Natural Int)
  createdAtBlock (Natural Int)
  status OfferStatus
  expiresAt UTCTime Maybe
  refundedAt UTCTime Maybe
  created UTCTime
  deriving Eq Show

-- | one row per taker acceptance of an offer slot
Contract
  offerId OfferId
  targetBlock (Natural Int)
  mtpCutoffEpoch Word64
  makerSide OfferSide
  makerUUID (AccountAPI.UUID AccountAPI.Person)
  makerDisplayName AccountAPI.DisplayName
  makerStakeSats Word64
  makerFundsKind FundsKind default='real' -- which pocket paid the maker's side
  takerUUID (AccountAPI.UUID AccountAPI.Person)
  takerDisplayName AccountAPI.DisplayName
  takerStakeSats Word64
  takerFundsKind FundsKind default='real' -- which pocket paid the taker's side
  blockRate Double
  status ContractStatus
  actualMtpEpoch Word64 Maybe
  winnerSide OfferSide Maybe
  createdAtBlock (Natural Int)
  matchedAt UTCTime
  settledAt UTCTime Maybe
  confirmingNotifiedAt UTCTime Maybe
  deriving Eq Show
|]

-- | Model -> API glue for Offer
offerInfoFrom :: Text -> Offer -> API.OfferInfo
offerInfoFrom idText Offer{..} = API.OfferInfo
  { API.offerId = API.OfferID idText
  , API.creatorDisplayName = offerCreatorDisplayName
  , API.targetBlock = offerTargetBlock
  , API.mtpCutoffEpoch = offerMtpCutoffEpoch
  , API.side = offerSide
  , API.validTillBlock = offerValidTillBlock
  , API.makerStakeSats = offerMakerStakeSats
  , API.takerStakeSats = offerTakerStakeSats
  , API.blockRate = offerBlockRate
  , API.totalContracts = fromIntegral (fromNatural offerTotalContracts)
  , API.matchedCount = fromIntegral (fromNatural offerMatchedCount)
  , API.createdAtBlock = offerCreatedAtBlock
  , API.status = offerStatus
  , API.expiresAt = offerExpiresAt
  , API.refundedAt = offerRefundedAt
  , API.created = offerCreated
  }

-- | same as 'offerInfoFrom', for an 'Entity Offer'
offerInfoFromEntity :: Entity Offer -> API.OfferInfo
offerInfoFromEntity (Entity key offerVal) = offerInfoFrom (tshow (fromSqlKey key)) offerVal

-- | confirmations of a live contract at the given chain tip: the blocks
-- mined after its target block.
--
-- Counted here once, because two things read it and they have to agree --
-- the contract, which the API returns, and the notification, which says a
-- trade has started confirming. A user told "(1/6)" and then shown "0" on
-- the trade itself would be reading about two different things.
--
-- The target block itself does not count, so the number reaches
-- 'C.settlementConfirmations' exactly when the settlement sweep takes the
-- contract -- which is what the sweep waits for.
--
-- Never more than 'C.settlementConfirmations': a live contract at a
-- higher tip is one the settlement sweep has not reached yet, not one
-- with more confirmations than a settled contract reports.
--
-- Example:
--
-- > liveConfirmations tip targetBlock
liveConfirmations :: BlockHeight -> Natural Int -> Word64
liveConfirmations tip targetBlock =
  min C.settlementConfirmations
    (fromIntegral (max 0 (fromNatural tip - fromNatural targetBlock)))

-- | how an offer is referred to in an account's ledger, eg @"offer:42"@
offerReference :: OfferId -> Text
offerReference key = "offer:" <> tshow (fromSqlKey key)

-- | how a contract is referred to in an account's ledger, eg @"contract:17"@
contractReference :: ContractId -> Text
contractReference key = "contract:" <> tshow (fromSqlKey key)

-- | how an offer is named in the text of a notification, eg @"OFR-42"@,
-- and a contract @"CTR-17"@.
--
-- The prototype's shape. Its own identifiers are of that form, so its
-- wording reads "Offer OFR-42 matched" and "CTR-17 (maker) won", and the
-- text here has to read the same. The number in it is this service's own
-- key, which is what the rest of the API calls an offer by
offerLabel :: OfferId -> Text
offerLabel key = "OFR-" <> tshow (fromSqlKey key)

contractLabel :: ContractId -> Text
contractLabel key = "CTR-" <> tshow (fromSqlKey key)

-- | where the frontend shows an offer and the contracts of it, eg
-- @"/offer/42"@.
--
-- By the offer's id and not a contract's, as that is the page, which
-- exists: a contract is shown on the page of the offer it came from,
-- which is how the trade lists link to it.
--
-- A notification carries this so that the record it names is one click
-- away rather than a number the reader has to go and find. The prototype
-- links every notification to the landing page instead -- it has no
-- detail page to link to -- so this is the one place the wording of a
-- notification does not follow it
offerLink :: OfferId -> Text
offerLink key = "/offer/" <> tshow (fromSqlKey key)

-- | Model -> API glue for Contract.
-- @mYourRole@ is @Just "maker"@ or @Just "taker"@ when the
-- requesting user is a party; @Nothing@ for unauthenticated views.
-- @mTip@ is the current chain tip for computing confirmations.
contractInfoFromEntity
  :: Maybe Text
  -> Maybe BlockHeight
  -> Entity Contract
  -> CAPI.ContractInfo
contractInfoFromEntity mYourRole mTip (Entity key Contract{..}) =
  let idText = tshow (fromSqlKey key)
      offerIdText = tshow (fromSqlKey contractOfferId)
      confs = case (contractStatus, mTip) of
        (Live, Just tip) -> liveConfirmations tip contractTargetBlock
        (Settled, _) -> C.settlementConfirmations
        _ -> 0
  in CAPI.ContractInfo
    { CAPI.contractId = CAPI.ContractID idText
    , CAPI.offerId = API.OfferID offerIdText
    , CAPI.targetBlock = contractTargetBlock
    , CAPI.mtpCutoffEpoch = contractMtpCutoffEpoch
    , CAPI.makerSide = contractMakerSide
    , CAPI.makerDisplayName = contractMakerDisplayName
    , CAPI.makerStakeSats = contractMakerStakeSats
    , CAPI.takerDisplayName = contractTakerDisplayName
    , CAPI.takerStakeSats = contractTakerStakeSats
    , CAPI.blockRate = contractBlockRate
    , CAPI.status = contractStatus
    , CAPI.confirmations = confs
    , CAPI.actualMtpEpoch = contractActualMtpEpoch
    , CAPI.winnerSide = contractWinnerSide
    , CAPI.yourRole = mYourRole
    , CAPI.createdAtBlock = contractCreatedAtBlock
    , CAPI.matchedAt = contractMatchedAt
    , CAPI.settledAt = contractSettledAt
    }

-- | DB key of the offer with the given id from a request's URL: 'Nothing'
-- unless the id is an unsigned decimal number, which fits an 'OfferId'
offerKeyFromIDText :: Text -> Maybe OfferId
offerKeyFromIDText idText = case TR.decimal idText of
  Right (n, rest)
    | T.null rest && n <= toInteger (maxBound :: Int64) ->
      Just (toSqlKey (fromInteger n))
  _ -> Nothing
