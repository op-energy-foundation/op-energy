{-- | V2 wallet history handler: every change of the authenticated
 - account's balance, newest first.
 -
 - The rows come from the ledger, which is written whenever a balance moves,
 - so the history explains the balance rather than guessing at it.
 -}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE OverloadedStrings          #-}
module OpEnergy.Account.Server.V2.WalletAPI.GetTransactions
  ( getWalletTransactionsHandler
  , getWalletTransactions
  , pageOffset
  ) where

import           Control.Monad.Logger(logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Reader (ask)
import           Data.Int (Int64)
import qualified Data.List as List
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Word (Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Crypto.Hash.SHA256 as SHA256
import           Database.Persist
import           Database.Persist.Sql (fromSqlKey, rawExecute)

import           Data.OpEnergy.API.V1.Natural (Natural)
import qualified Data.OpEnergy.Account.API.V1.Account as API
import           Data.OpEnergy.Account.API.V2.PagingResult
                 ( PagingResult(..)
                 )
import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.LedgerReference
                 ( LedgerReference(..)
                 )
-- qualified only, as the field names of WalletTransaction are the bare
-- JSON names: see that module
import qualified Data.OpEnergy.Account.API.V2.WalletTransaction
                 as WalletTransaction
import           Data.OpEnergy.Account.API.V2.WalletTransactionId
                 ( WalletTransactionId(..)
                 )


import           OpEnergy.Account.Server.V1.AccountService
                 ( mgetPersonByAccountToken
                 )
import           OpEnergy.Account.Server.V1.Class
                 ( AppM, State(..), profile, runLogging, withDBTransaction
                 )
import           OpEnergy.Account.Server.V1.Config
                 ( Config(..)
                 )
import           OpEnergy.Account.Server.V1.LedgerEntry
import           OpEnergy.Error
                 ( eitherThrowJSON, runExceptPrefixT
                 , CallstackError, accountNotFound, dbQueryError
                 )
import           OpEnergy.ExceptMaybe(exceptTMaybeT)

-- | V2 wallet/transactions endpoint
getWalletTransactionsHandler
  :: API.AccountToken
  -> Maybe (Natural Int)
  -> AppM (PagingResult WalletTransaction.WalletTransaction)
getWalletTransactionsHandler token mpage =
    let name = "V2.getWalletTransactionsHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ getWalletTransactions token mpage

-- | business logic for the V2 wallet/transactions endpoint. The total is
-- counted and the page is read in one transaction at repeatable read, so
-- the two see the same history and a client can number the pages. Read
-- committed, which is what a transaction is otherwise given, takes a fresh
-- snapshot per statement, so a movement committed between the two would be
-- counted but not shown, or shown but not counted
getWalletTransactions
  :: API.AccountToken
  -> Maybe (Natural Int)
  -> AppM (Either CallstackError
             (PagingResult WalletTransaction.WalletTransaction))
getWalletTransactions token mpage =
    let name = "V2.getWalletTransactions"
    in profile name $ runExceptPrefixT name $ do
  (Entity key _) <- exceptTMaybeT accountNotFound
    $ mgetPersonByAccountToken token
  State{ config = config } <- lift ask
  let requestedPage = fromIntegral (fromMaybe 0 mpage) :: Int
      recordsPerReply = fromIntegral (configWalletRecordsPerPage config) :: Int
  -- the total is what lets a client show numbered pages rather than only a
  -- "next" step
  (total, entries) <- exceptTMaybeT dbQueryError $ withDBTransaction "" $ do
    rawExecute "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ" []
    totalV <- count [ LedgerEntryPersonId ==. key ]
    entriesV <- case pageOffset requestedPage recordsPerReply of
      -- a page, whose offset does not fit, is past every row there is
      Nothing -> return []
      Just offset -> selectList
        [ LedgerEntryPersonId ==. key ]
        [ Desc LedgerEntryId
        , LimitTo recordsPerReply
        , OffsetBy offset
        ]
    return (totalV, entriesV)
  return $! PagingResult
    { results = List.map (renderWalletTransaction (configSalt config)) entries
      -- a page, which does not fit the Word32 this reports it in, answers
      -- no rows, and taking it across as it is would wrap it round to a
      -- page, which does hold rows -- 4294967296 reported as 0. Held at
      -- the largest page, which fits, so what is reported stays a page
      -- past the end
    , page = fromIntegral
        (min requestedPage (fromIntegral (maxBound :: Word32)))
    , pageSize = fromIntegral recordsPerReply
    , totalCount = fromIntegral total
    }

-- | the OFFSET a page of the history is read with, or 'Nothing' when the
-- page is so far in that its offset can not be represented.
--
-- The offset is the page number times the size of a page, and the page
-- number is the caller's. Worked out in Int that product wraps, and a
-- wrapped offset answers a page, which should hold nothing, with real
-- movements, or reads at a negative offset. Worked out as Integer and
-- checked afterwards, so the product being checked is not the one, which
-- would have wrapped.
--
-- Example:
--
-- > pageOffset 2 10 == Just 20
pageOffset :: Int -> Int -> Maybe Int
pageOffset page recordsPerPage
  | offset <= toInteger (maxBound :: Int) = Just (fromInteger offset)
  | otherwise = Nothing
  where
    offset = toInteger page * toInteger recordsPerPage

-- | an identifier for a ledger entry, which says nothing about the ledger.
--
-- The row's own key was reported, and ledger_entry's sequence is shared by
-- every account: from the gap between two of its own rows an account could
-- read how many rows every other account had written in between, which is a
-- platform-wide activity and volume oracle. Salted, so the small integers
-- behind it can not simply be hashed back.
--
-- Built here rather than read from anywhere, so it is constructed: the
-- check 'WalletTransactionId' carries is for an identifier, which arrives
-- from outside, and the length it asks for is the one this hash is cut to
opaqueId :: Text -> Key LedgerEntry -> WalletTransactionId
opaqueId salt key = WalletTransactionId
  $ TE.decodeUtf8 $ B16.encode $ BS.take 16 $ SHA256.hash
  $ TE.encodeUtf8 (salt <> ":ledgerEntry:" <> Text.pack (show (fromSqlKey key)))

-- | Model -> API glue: the ledger stores a positive amount and the direction
-- it moved, while a client shows one signed number
renderWalletTransaction
  :: Text
  -> Entity LedgerEntry
  -> WalletTransaction.WalletTransaction
renderWalletTransaction salt (Entity key entry) =
  WalletTransaction.WalletTransaction
  { WalletTransaction.id = opaqueId salt key
  , WalletTransaction.amountSats = signed (ledgerEntryAmountSats entry)
  , WalletTransaction.reason = ledgerEntryReason entry
  , WalletTransaction.balanceAfter = ledgerEntryBalanceAfter entry
  , WalletTransaction.reference =
      fmap LedgerReference (ledgerEntryReference entry)
  , WalletTransaction.createdAt = ledgerEntryCreatedAt entry
  }
  where
    signed :: Sats -> Int64
    signed (Sats amount) = case ledgerEntryDirection entry of
      Credit -> fromIntegral amount
      Debit -> negate (fromIntegral amount)
