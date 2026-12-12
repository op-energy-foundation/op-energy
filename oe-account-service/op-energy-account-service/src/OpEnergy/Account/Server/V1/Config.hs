{-# LANGUAGE OverloadedStrings #-}
module OpEnergy.Account.Server.V1.Config where

import           Data.Int (Int64)
import qualified Data.List as List
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Word (Word32, Word64)
import qualified Data.Text.Encoding as Text
import           Data.Maybe
import qualified Data.ByteString.Char8 as BS
import qualified System.Environment as E
import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.WalletMode
                 ( WalletMode(..)
                 )
import           Data.OpEnergy.API.V1.Positive
import           Control.Monad.Catch
import           Control.Monad.Logger(LogLevel(..))

import           Data.Aeson(FromJSON, withText, withObject, (.:), (.:?), (.!=))
import           Data.Aeson.Types (Parser)
import qualified Data.Aeson as A
import           Web.ClientSession (Key)
import qualified Web.ClientSession as ClientSession
import qualified Data.ByteString.Base64 as Base64
import           Servant.Client (BaseUrl(..), showBaseUrl, parseBaseUrl, Scheme(..))

instance MonadThrow Parser where
  throwM = fail . show

instance FromJSON LogLevel where
  parseJSON = withText "LogLevel" $ \v->
    pure $ case v of
      "Debug" -> LevelDebug
      "Info" -> LevelInfo
      "Warn" -> LevelWarn
      "Error" -> LevelError
      other -> LevelOther other

-- | Describes configurable options
data Config = Config
  { configDBPort :: Int
  , configDBHost:: Text
  , configDBUser :: Text
  , configDBName :: Text
  , configDBPassword :: Text
  , configDBConnectionPoolSize :: Positive Int
    -- ^ DB connection pool size
  , configSalt :: Text
    -- ^ this value is being used as a salt for secrets/token generation
  , configHTTPAPIPort :: Int
    -- ^ this port should be used to receive HTTP requests
  , configSchedulerPollRateSecs :: Positive Int
    -- ^ scheduler interval
  , configWebsocketKeepAliveSecs :: Positive Int
    -- ^ how many seconds to wait until ping packet will be sent
  , configLogLevelMin :: LogLevel
    -- ^ minimum log level to display
  , configPrometheusPort :: Positive Int
    -- ^ port which should be used by prometheus metrics
  , configAccountTokenEncryptionPrivateKey :: Key
    -- ^ secret key used to encrypt/decrypt AccountToken
  , configBlockTimeStrikeMinimumBlockAheadCurrentTip :: Positive Int
    -- ^ this value defines the minimum amount of blocks that block time strike should be ahead of current tip to be accepted to be created
  , configBlockTimeStrikeBlockSpanWebsocketAPIURL :: BaseUrl
    -- ^ defines URL of blockspan API service
  , configBlockTimeStrikeGuessMinimumBlockAheadCurrentTip :: Positive Int
    -- ^ this value defines the minimum ahead of  strike guess to require. It should be at least 6, as confirmed current tip is 6 blocks behind unconfirmed tip
  , configBlockspanURL :: BaseUrl
    -- ^ defines URL to blockspan api instance. Used to get block header info at block discovery
  , configBlockTimeStrikeShouldExistsAheadCurrentTip :: Positive Int
    -- ^ defines how many blocks ahead of current tip there should exist a  strike. Effectively, this means, that there should exist  strikes for a range [ currentTip + configBlockTimeStrikeGuessMinimumBlockAheadCurrentTip; currentTip + configBlockTimeStrikeGuessMinimumBlockAheadCurrentTip + configBlockTimeStrikeShouldExistsAheadCurrentTip ]
  , configRecordsPerReply :: Positive Int
    -- ^ defines how much records should be returned in one page
  , configAverageBlockDiscoverSecs :: Positive Int
    -- ^ defines how much seconds takes to discover in average
  , configBlockSpanDefaultSize :: Positive Int
    -- ^ default block span size to use when user does not provide one
  , configInternalServiceSharedSecret :: Text
    -- ^ shared secret checked against the X-Internal-Service-Secret header
    -- on internal balance endpoints. Must match the value configured into
    -- any caller (e.g. oe-offer-service).
  , configStartingBalanceSats :: Word64
    -- ^ sandbox wallet balance assigned to newly registered accounts. It is
    -- credited as free sats: they can be staked but never sent out, and they
    -- are the grant 'configWithdrawalFreeSatsPlaythrough' is measured
    -- against, so an account has to stake that multiple of them before any
    -- of what they won may leave
  , configWalletBackend :: WalletMode
    -- ^ which wallet the service talks to: "mock" keeps invoices and
    -- payments in this service's own database, "lnbits" talks to an LNBits
    -- instance in front of a lightning node
  , configWalletMinInvoiceSats :: Sats
    -- ^ smallest amount an invoice may be created for
  , configWalletMaxInvoiceSats :: Sats
    -- ^ largest amount an invoice may be created for
  , configWalletMaxWithdrawalSats :: Sats
  , configWithdrawalProfitCapSats :: Sats
  -- ^ the most an account may ever send beyond what it paid in, once it
  -- has staked free sats. Free sats turn into money through the profit on
  -- top of a stake, so this is what a farmed account is worth at most
  , configWithdrawalFreeSatsPlaythrough :: Word64
  -- ^ how many times over the free sats an account was given have to be
  -- staked before it may send more than it paid in
  , configWithdrawalMinDistinctOpponents :: Word64
  -- ^ how many different accounts it has to have won against by then: a
  -- farm keeps meeting itself
  , configWithdrawalWinningsHoldSecs :: Word64
  -- ^ how long after its last win such a payment waits
  , configFreeSatsCheckIntervalSecs :: Word64
  -- ^ how often every account's free sats are added up against its
  -- ledger, so a balance, which the two pockets do not explain, is
  -- noticed rather than waited for
    -- ^ largest amount one payment may send out of an account
  , configWalletInvoiceExpirySecs :: Word64
    -- ^ how long an invoice is advertised as payable. It is recorded and
    -- reported to the client; refusing an expired invoice is the lightning
    -- node's job, so the mock wallet, which has none, does not
  , configWalletRecordsPerPage :: Word32
    -- ^ how many movements one page of the wallet history holds
  , configLNBitsURL :: BaseUrl
    -- ^ the LNBits instance the "lnbits" wallet backend talks to. Only
    -- read when WALLET_BACKEND is "lnbits"
  , configLNBitsInvoiceKey :: Text
    -- ^ LNBits invoice/read key: creates invoices and reads what has been
    -- paid. A secret, which is as good as the wallet's incoming history
  , configLNBitsAdminKey :: Text
    -- ^ LNBits admin key: spends the wallet. A secret, which is as good as
    -- its balance
  , configWalletMaxPendingInvoices :: Word32
    -- ^ how many invoices of one account may be waiting to be paid at
    -- once. Each one is asked about by the scheduler until it is paid or
    -- expires, so without a bound one account decides how often this
    -- service calls the wallet
  , configWalletFeeReservePercent :: Word64
    -- ^ how much of a payment's amount is taken from the balance on top of
    -- it, to cover a fee, which is only known once the payment has been
    -- made. What the fee does not use is given back. A wallet, which
    -- charges no fee, still reserves and gives all of it back
  , configWalletMaxPayAttemptsPerWindow :: Word32
    -- ^ how many payments one account may attempt in
    -- WALLET_PAY_ATTEMPT_WINDOW_SECS. Every attempt asks the wallet to read
    -- an invoice before any balance is touched, so without a bound one
    -- account decides how often this service calls the wallet
  , configWalletPayAttemptWindowSecs :: Word64
    -- ^ how long the window, which counts an account's payment attempts,
    -- lasts
  , configWalletMaxPayAttemptAccounts :: Int
    -- ^ how many accounts the count of payment attempts holds at once. It
    -- is held in memory, so it is bounded: an account, which does not fit,
    -- is refused rather than letting the count grow without end
  , configWalletReconcileIntervalSecs :: Word64
    -- ^ how long to leave a payment alone between asking the wallet about
    -- it. Every ask is a call, so without this the scheduler asks about
    -- every waiting payment on every tick
  , configWalletUnknownPaymentGraceSecs :: Word64
    -- ^ how long an outgoing payment, which the wallet does not have, is
    -- left before its sats are given back. A wallet, which was unreachable
    -- when the payment was sent, never had it, so it would otherwise be
    -- held for good
  , configWalletInvoiceReservationTtlSecs :: Word64
    -- ^ how long a slot, which is held for a call to the wallet, counts
    -- against the invoices an account may have at once. It stands for a
    -- call, which is in flight, so it only has to outlast that call
  , configWalletMaxDepositsPerTick :: Int
    -- ^ how many waiting deposits one tick credits, so the work a tick
    -- does is bounded whatever has accumulated
  }
  deriving Show
instance FromJSON Config where
  parseJSON = withObject "Config" $ \v-> Config
    <$> ( v .:? "DB_PORT" .!= (configDBPort defaultConfig))
    <*> ( v .:? "DB_HOST" .!= (configDBHost defaultConfig))
    <*> ( v .:? "DB_USER" .!= (configDBUser defaultConfig))
    <*> ( v .:? "DB_NAME" .!= (configDBName defaultConfig))
    <*> ( v .:? "DB_PASSWORD" .!= (configDBPassword defaultConfig))
    <*> ( v .:? "DB_CONNECTION_POOL_SIZE" .!= (configDBConnectionPoolSize defaultConfig))
    <*> ( v .:? "SECRET_SALT" .!= (configSalt defaultConfig))
    <*> ( v .:? "API_HTTP_PORT" .!= (configHTTPAPIPort defaultConfig))
    <*> ( v .:? "SCHEDULER_POLL_RATE_SECS" .!= (configSchedulerPollRateSecs defaultConfig))
    <*> ( v .:? "WEBSOCKET_KEEP_ALIVE_SECS" .!= (configWebsocketKeepAliveSecs defaultConfig))
    <*> ( v .:? "LOG_LEVEL_MIN" .!= (configLogLevelMin defaultConfig))
    <*> ( v .:? "PROMETHEUS_PORT" .!= (configPrometheusPort defaultConfig))
    <*> ( v .:? "ACCOUNT_TOKEN_ENCRYPTION_PRIVATE_KEY" .!= (configAccountTokenEncryptionPrivateKey defaultConfig))
    <*> ( v .:? "BLOCKTIME_STRIKE_MINIMUM_BLOCKS_AHEAD_CURRENT_TIP" .!= (configBlockTimeStrikeMinimumBlockAheadCurrentTip defaultConfig))
    <*> ((v .:? "BLOCKTIME_STRIKE_BLOCKSPAN_WEBSOCKET_API_URL" .!= (showBaseUrl $ configBlockTimeStrikeBlockSpanWebsocketAPIURL defaultConfig)) >>= parseBaseUrl)
    <*> ( v .:? "BLOCKTIME_STRIKE_GUESS_MINIMUM_BLOCKS_AHEAD_CURRENT_TIP" .!= (configBlockTimeStrikeGuessMinimumBlockAheadCurrentTip defaultConfig))
    <*> ((v .:? "BLOCKSPAN_API_URL" .!= (showBaseUrl $ configBlockspanURL defaultConfig)) >>= parseBaseUrl)
    <*> ( v .:? "BLOCKTIME_STRIKE_SHOULD_EXISTS_AHEAD_CURRENT_TIP" .!= (configBlockTimeStrikeShouldExistsAheadCurrentTip defaultConfig))
    <*> ( v .:? "BLOCKTIME_RECORDS_PER_REPLY" .!= (configRecordsPerReply defaultConfig))
    <*> ( v .:? "AVERAGE_BLOCK_DISCOVER_SECS" .!= (configAverageBlockDiscoverSecs defaultConfig))
    <*> ( v .:? "BLOCKSPAN_DEFAULT_SIZE" .!= (configBlockSpanDefaultSize defaultConfig))
    <*> ( v .:? "INTERNAL_SERVICE_SHARED_SECRET" .!= (configInternalServiceSharedSecret defaultConfig))
    <*> ( v .:? "STARTING_BALANCE_SATS" .!= (configStartingBalanceSats defaultConfig))
    -- required rather than defaulted: the mock backend lets any account
    -- settle its own invoice, so a service, which is given no backend and
    -- quietly takes the mock, hands out balance for nothing. A deployment
    -- says which wallet it runs, or does not start
    <*> ( v .: "WALLET_BACKEND")
    <*> ( v .:? "WALLET_MIN_INVOICE_SATS" .!= (configWalletMinInvoiceSats defaultConfig))
    <*> ( v .:? "WALLET_MAX_INVOICE_SATS" .!= (configWalletMaxInvoiceSats defaultConfig))
    <*> ( v .:? "WALLET_MAX_WITHDRAWAL_SATS" .!= (configWalletMaxWithdrawalSats defaultConfig))
    <*> ( v .:? "WITHDRAWAL_PROFIT_CAP_SATS"
          .!= (configWithdrawalProfitCapSats defaultConfig))
    <*> ( v .:? "WITHDRAWAL_FREE_SATS_PLAYTHROUGH"
          .!= (configWithdrawalFreeSatsPlaythrough defaultConfig))
    <*> ( v .:? "WITHDRAWAL_MIN_DISTINCT_OPPONENTS"
          .!= (configWithdrawalMinDistinctOpponents defaultConfig))
    <*> ( v .:? "WITHDRAWAL_WINNINGS_HOLD_SECS"
          .!= (configWithdrawalWinningsHoldSecs defaultConfig))
    <*> ( v .:? "FREE_SATS_CHECK_INTERVAL_SECS"
          .!= (configFreeSatsCheckIntervalSecs defaultConfig))
    <*> ( v .:? "WALLET_INVOICE_EXPIRY_SECS" .!= (configWalletInvoiceExpirySecs defaultConfig))
    <*> ( v .:? "WALLET_RECORDS_PER_PAGE" .!= (configWalletRecordsPerPage defaultConfig))
    <*> ((v .:? "LNBITS_API_URL" .!= (showBaseUrl $ configLNBitsURL defaultConfig)) >>= parseBaseUrl)
    <*> ( v .:? "LNBITS_INVOICE_KEY" .!= (configLNBitsInvoiceKey defaultConfig))
    <*> ( v .:? "LNBITS_ADMIN_KEY" .!= (configLNBitsAdminKey defaultConfig))
    <*> ( v .:? "WALLET_MAX_PENDING_INVOICES" .!= (configWalletMaxPendingInvoices defaultConfig))
    <*> ( v .:? "WALLET_FEE_RESERVE_PERCENT" .!= (configWalletFeeReservePercent defaultConfig))
    <*> ( v .:? "WALLET_MAX_PAY_ATTEMPTS_PER_WINDOW" .!= (configWalletMaxPayAttemptsPerWindow defaultConfig))
    <*> ( v .:? "WALLET_PAY_ATTEMPT_WINDOW_SECS" .!= (configWalletPayAttemptWindowSecs defaultConfig))
    <*> ( v .:? "WALLET_MAX_PAY_ATTEMPT_ACCOUNTS" .!= (configWalletMaxPayAttemptAccounts defaultConfig))
    <*> ( v .:? "WALLET_RECONCILE_INTERVAL_SECS" .!= (configWalletReconcileIntervalSecs defaultConfig))
    <*> ( v .:? "WALLET_UNKNOWN_PAYMENT_GRACE_SECS" .!= (configWalletUnknownPaymentGraceSecs defaultConfig))
    <*> ( v .:? "WALLET_INVOICE_RESERVATION_TTL_SECS" .!= (configWalletInvoiceReservationTtlSecs defaultConfig))
    <*> ( v .:? "WALLET_MAX_DEPOSITS_PER_TICK" .!= (configWalletMaxDepositsPerTick defaultConfig))

-- need to get Key from json, which represented as base64-encoded string
instance FromJSON Key where
  parseJSON = withText "Key" $ \v-> case Base64.decode $! Text.encodeUtf8 v of
    Right some -> case ClientSession.initKey some of
      Right key -> return key
      Left err -> error ("ERROR: FromJSON Key/ClientSession.initKey: " ++ err ++ ". Please generate it with \"dd if=/dev/urandom bs=1 count=96 2>/dev/null | base64 -w 0\" command")
    Left err -> error ("ERROR: FromJSON Key: " ++ err)

defaultConfig:: Config
defaultConfig = Config
  { configDBPort = 5432
  , configDBHost = "localhost"
  , configDBUser = "openergy"
  , configDBName = "openergyacc"
  , configDBPassword = ""
  , configDBConnectionPoolSize = 32
  , configSalt = ""
  , configHTTPAPIPort = 8899
  , configSchedulerPollRateSecs = verifyPositive 1
  , configWebsocketKeepAliveSecs = 10
  , configLogLevelMin = LevelWarn
  , configPrometheusPort = 7899
  , configAccountTokenEncryptionPrivateKey = error "defaultConfig: you are missing ACCOUNT_TOKEN_ENCRYPTION_PRIVATE_KEY from config. Please generate it with \"dd if=/dev/urandom bs=1 count=96 2>/dev/null | base64 -w 0\" command"
  , configBlockTimeStrikeMinimumBlockAheadCurrentTip = 12 -- 6 blocks gives us the unconfirmed tip and 6 more gives minimum barrier ahead
  , configBlockTimeStrikeBlockSpanWebsocketAPIURL = BaseUrl Http "127.0.0.1" 8999 "/api/v1/ws"
  , configBlockTimeStrikeGuessMinimumBlockAheadCurrentTip = 6
  , configBlockspanURL = BaseUrl Http "127.0.0.1" 8999 ""
  , configBlockTimeStrikeShouldExistsAheadCurrentTip = 12
  , configRecordsPerReply = 100
  , configAverageBlockDiscoverSecs = 600
  , configBlockSpanDefaultSize = verifyPositive 24
  , configInternalServiceSharedSecret = error "defaultConfig: you are missing INTERNAL_SERVICE_SHARED_SECRET from config. Generate with \"dd if=/dev/urandom bs=1 count=32 2>/dev/null | base64 -w 0\" command"
  -- a hundredth of what it was, which is what the offer service's pot
  -- becomes in the change this belongs with: three pots at 1,000 sats,
  -- where 300,000 was three pots at 100,000. The playthrough of 3 below
  -- turns it into 9,000 sats of staking before anything won with it may be
  -- sent out, and that figure is written into each account's ledger as it
  -- registers -- an account granted the old 300,000 is held to 900,000
  -- forever, which is why this moves before the pot rather than after it
  , configStartingBalanceSats = 3000
  , configWalletBackend = WalletModeMock
  , configWalletMinInvoiceSats = Sats 1
  , configWalletMaxInvoiceSats = Sats 10000000
  , configWalletMaxWithdrawalSats = Sats 10000000
  , configWithdrawalProfitCapSats = Sats 1500000
  , configWithdrawalFreeSatsPlaythrough = 3
  , configWithdrawalMinDistinctOpponents = 5
  , configWithdrawalWinningsHoldSecs = 86400 -- a day
  , configFreeSatsCheckIntervalSecs = 86400 -- a day
  , configWalletInvoiceExpirySecs = 3600
  , configWalletRecordsPerPage = 10
  , configLNBitsURL = BaseUrl Http "127.0.0.1" 5000 ""
  , configLNBitsInvoiceKey = ""
  , configLNBitsAdminKey = ""
  , configWalletMaxPendingInvoices = 10
  -- the demo LNBits instance charges 5% per payment, which is far above
  -- what routing over a node costs, so this covers both
  , configWalletFeeReservePercent = 5
  -- a person pays one invoice at a time, so ten attempts a minute is far
  -- above what using the wallet looks like and far below what makes a
  -- wallet refuse this service
  , configWalletMaxPayAttemptsPerWindow = 10
  , configWalletPayAttemptWindowSecs = 60
  , configWalletMaxPayAttemptAccounts = 10000
  -- a payment of a node takes seconds, not milliseconds, so asking twice
  -- a minute finishes one about as quickly as asking every tick while
  -- making a thirtieth of the calls
  , configWalletReconcileIntervalSecs = 30
  -- a day is not longer than every htlc may live. What makes it safe to
  -- give the sats back is what triggers it: the wallet has no record of
  -- the payment at all, which a payment it is still trying always has.
  -- The day is there so a wallet, which is briefly confused about one, is
  -- not taken at its word
  , configWalletUnknownPaymentGraceSecs = 86400
  -- a call to a wallet is answered in seconds, so a minute outlasts one
  -- and a slot, which is held by nothing, stops counting a minute later
  , configWalletInvoiceReservationTtlSecs = 60
  -- a hundred is more than a tick is expected to find, and few enough
  -- that crediting them does not hold the pool for the whole of a tick
  , configWalletMaxDepositsPerTick = 100
  }

-- | the largest amount, which survives a round trip through the DB:
-- PersistField Sats stores a Word64 as an Int64, so a configured bound
-- above this is stored as a negative amount and compares the wrong way
maxStorableSats :: Sats
maxStorableSats = Sats (fromIntegral (maxBound :: Int64))

-- | how long one call to the wallet is given before it is answered as a
-- call, which failed.
--
-- It bounds a reservation as well as a request: a slot, which is held
-- while an invoice is being made, only keeps the count of invoices an
-- account holds at once where the call it covers cannot outlast it.
-- WALLET_INVOICE_RESERVATION_TTL_SECS is refused below it for that
-- reason
walletCallDeadlineSecs :: Word64
walletCallDeadlineSecs = 5

-- | the most rows one page of the wallet history may hold. A page is read
-- with an OFFSET of the requested page times this, so bounding it is also
-- what keeps that product inside an Int
maxWalletRecordsPerPage :: Word32
maxWalletRecordsPerPage = 1000

-- | checks the wallet options against each other, so a config, which can
-- not work, stops the service at startup instead of at the first request it
-- breaks. Every problem is reported at once, rather than one per restart.
--
-- The defaults alone are not a usable config: a salt has to be chosen for
-- the deployment rather than defaulted to, so an example gives one.
--
-- Example:
--
-- > everifyWalletConfig defaultConfig { configSalt = "a secret" } == Right ()
everifyWalletConfig :: Config -> Either Text ()
everifyWalletConfig config
  | List.null problems = Right ()
  | otherwise = Left (T.intercalate "; " problems)
  where
    problems = catMaybes
      [ require (configWalletRecordsPerPage config > 0)
          "WALLET_RECORDS_PER_PAGE must be above 0: a page of no rows is \
          \queried without a limit, which answers with the whole history"
      , require (configWalletRecordsPerPage config <= maxWalletRecordsPerPage)
          ( "WALLET_RECORDS_PER_PAGE must not be above "
         <> T.pack (show maxWalletRecordsPerPage)
         <> ": a page of more rows than that answers with as much of the \
            \history as a single reply can carry, which is what bounding \
            \it at all is for"
          )
      , require (configWalletMinInvoiceSats config > Sats 0)
          "WALLET_MIN_INVOICE_SATS must be above 0: an amount of nothing \
          \moves no balance, while it still records a payment and a ledger \
          \entry"
      , require
          (configWalletMinInvoiceSats config
            <= configWalletMaxInvoiceSats config)
          "WALLET_MIN_INVOICE_SATS must not be above WALLET_MAX_INVOICE_SATS: \
          \no amount would be accepted, while the wallet still reports the \
          \range as the one it takes"
      , require (configWalletMaxInvoiceSats config <= maxStorableSats)
          "WALLET_MAX_INVOICE_SATS must not be above the largest amount the \
          \DB stores"
      , require (configWalletMaxWithdrawalSats config > Sats 0)
          "WALLET_MAX_WITHDRAWAL_SATS must be above 0: no payment would be \
          \accepted"
      , require (configWalletMaxWithdrawalSats config <= maxStorableSats)
          "WALLET_MAX_WITHDRAWAL_SATS must not be above the largest amount \
          \the DB stores"
      , require (configWalletMaxPendingInvoices config > 0)
          "WALLET_MAX_PENDING_INVOICES must be above 0: no account could \
          \ask to be paid at all"
      , require (configWalletFeeReservePercent config <= 100)
          "WALLET_FEE_RESERVE_PERCENT must not be above 100: a payment \
          \would reserve more than it sends, so an account could not \
          \spend even half of its balance"
      , require (configWalletMaxPayAttemptsPerWindow config > 0)
          "WALLET_MAX_PAY_ATTEMPTS_PER_WINDOW must be above 0: no account \
          \could pay an invoice at all"
      , require (configWalletMaxPayAttemptAccounts config > 0)
          "WALLET_MAX_PAY_ATTEMPT_ACCOUNTS must be above 0: no account \
          \could pay an invoice at all"
      , require (configWalletReconcileIntervalSecs config > 0)
          "WALLET_RECONCILE_INTERVAL_SECS must be above 0: the scheduler \
          \would ask the wallet about every waiting payment on every tick"
      , require (configWalletUnknownPaymentGraceSecs config > 0)
          "WALLET_UNKNOWN_PAYMENT_GRACE_SECS must be above 0: a payment \
          \would be given up on as soon as the wallet was asked about it, \
          \while it may still be in flight"
      , require (configWalletPayAttemptWindowSecs config > 0)
          "WALLET_PAY_ATTEMPT_WINDOW_SECS must be above 0: a window, which \
          \is over as soon as it starts, counts nothing and bounds nothing"
      , require withdrawalWithReserveIsStorable
          "WALLET_MAX_WITHDRAWAL_SATS and WALLET_FEE_RESERVE_PERCENT must \
          \not come to more than the largest amount the DB stores: the \
          \reserve is taken on top of the amount, so the two together are \
          \what the largest payment debits"
      , require (configWalletInvoiceExpirySecs config > 0)
          "WALLET_INVOICE_EXPIRY_SECS must be above 0: an invoice would be \
          \advertised as expired as soon as it is created"
      , require (configWalletInvoiceReservationTtlSecs config
                   > walletCallDeadlineSecs + 1)
          ( "WALLET_INVOICE_RESERVATION_TTL_SECS must be above "
         <> T.pack (show (walletCallDeadlineSecs + 1))
         <> ": a slot, which stops counting while the invoice is still \
            \being made, lets another request take it and the account \
            \hold more invoices at once than WALLET_MAX_PENDING_INVOICES \
            \allows. The call, which the slot covers, is given \
            \walletCallDeadlineSecs and is answered as a failure after \
            \it, so a ttl above that outlasts the call it is held for. \
            \The second on top is the truncation: the moment a slot was \
            \taken is stored in whole seconds, so a slot taken at 100.99 \
            \counts from 100 and loses almost a second of its ttl"
          )
      , require (configWalletInvoiceReservationTtlSecs config
                   <= fromIntegral (maxBound :: Word32))
          "WALLET_INVOICE_RESERVATION_TTL_SECS must fit a Word32: the time \
          \a reservation is counted from is stored as one, so a ttl above \
          \it wraps the moment the stale slots are measured against back \
          \to the present, and every slot, which is held, is dropped as \
          \though it had expired"
      , require (configWalletMaxDepositsPerTick config > 0)
          "WALLET_MAX_DEPOSITS_PER_TICK must be above 0: persistent reads \
          \a limit of 0 as no limit at all, so one tick would take the \
          \whole backlog of waiting deposits rather than a bounded part \
          \of it"
      , require (configSalt config /= "")
          "SECRET_SALT must be set: the identifier of a ledger entry is its \
          \row id hashed with this salt, and the ids of a shared sequence \
          \hashed with nothing can be worked back from it, which says how \
          \many movements every other account made in between"
      -- the four limits on what an account, which has staked free sats, may
      -- send beyond its deposits. Each of them is the whole of one check,
      -- so a value, which switches it off, is refused here rather than
      -- leaving a check, which the code still runs and nothing can fail
      , require (configWithdrawalProfitCapSats config > Sats 0)
          "WITHDRAWAL_PROFIT_CAP_SATS must be above 0: nothing won on top \
          \of a stake could ever be sent out"
      , require (configWithdrawalProfitCapSats config <= maxStorableSats)
          "WITHDRAWAL_PROFIT_CAP_SATS must not be above the largest amount \
          \the DB stores"
      , require (configWithdrawalFreeSatsPlaythrough config > 0)
          "WITHDRAWAL_FREE_SATS_PLAYTHROUGH must be above 0: the gift \
          \could be won with and sent out without being staked at all"
      , require (configWithdrawalMinDistinctOpponents config > 0)
          "WITHDRAWAL_MIN_DISTINCT_OPPONENTS must be above 0: winnings, \
          \which were all won against one account, would be sendable"
      , require (configWithdrawalWinningsHoldSecs config > 0)
          "WITHDRAWAL_WINNINGS_HOLD_SECS must be above 0: a win could be \
          \sent out in the moment it was won"
      , require (configFreeSatsCheckIntervalSecs config > 0)
          "FREE_SATS_CHECK_INTERVAL_SECS must be above 0: every scheduler \
          \tick would read every account's ledger"
      ]
      ++ if configWalletBackend config == WalletModeLNBits
           then lnbitsProblems
           else []
    -- only the configured backend's options are checked: the keys of a
    -- backend, which is not in use, are not needed and are commonly unset
    -- STARTING_BALANCE_SATS is deliberately not required to be 0 here. The
    -- credit an account is registered with is paid out of the wallet as
    -- real sats, and an account is free to create, so on a wallet, whose
    -- sats are worth something, this hands out money for nothing. On the
    -- signet wallet these services run against the sats cost nothing and
    -- the credit is what lets a tester trade without being paid in first,
    -- so the deployment decides. A mainnet deployment sets it to 0.
    lnbitsProblems = catMaybes
      [ require (configLNBitsInvoiceKey config /= "")
          "LNBITS_INVOICE_KEY must be set when WALLET_BACKEND is lnbits: \
          \without it no invoice can be created and nothing can be read \
          \back, so every wallet request fails"
      , require (configLNBitsAdminKey config /= "")
          "LNBITS_ADMIN_KEY must be set when WALLET_BACKEND is lnbits: \
          \without it no payment can be made"
      , require
          (configLNBitsInvoiceKey config /= configLNBitsAdminKey config)
          "LNBITS_INVOICE_KEY must not be the same as LNBITS_ADMIN_KEY: the \
          \reading paths would then hold a key, which spends the wallet, \
          \and the separation LNBits offers would be given up"
      , require (urlCarriesKeysSafely (configLNBitsURL config))
          "LNBITS_API_URL must be https, unless it names a loopback host: \
          \the API keys travel in every request, so a plain-text hop \
          \hands the wallet to anyone on the path"
      ]
    -- a payment debits the amount together with the reserve, so it is
    -- their sum, rather than the amount alone, which has to survive the
    -- DB. Worked out as Integer: Sats counts upwards only and stores as
    -- an Int64, so the sum being checked is exactly what would wrap if it
    -- were worked out in the type it is checking
    withdrawalWithReserveIsStorable =
      let amount = toInteger (unSats (configWalletMaxWithdrawalSats config))
          percent = toInteger (configWalletFeeReservePercent config)
      in amount + ((amount * percent + 99) `div` 100)
           <= toInteger (unSats maxStorableSats)
    -- an API key is sent as a header on every call, so the hop has to be
    -- encrypted. A loopback address never leaves the machine, which is how
    -- an instance on the same host is reached
    urlCarriesKeysSafely url = case baseUrlScheme url of
      Https -> True
      Http -> List.elem (baseUrlHost url)
        [ "127.0.0.1", "::1", "localhost" ]
    require holds message = if holds then Nothing else Just message

getConfigFromEnvironment :: IO Config
getConfigFromEnvironment = do
  configFilePath <- E.lookupEnv "OPENERGY_ACCOUNT_SERVICE_CONFIG_FILE" >>= pure . fromMaybe "./op-energy-account-service-config.json"
  configStr <- BS.readFile configFilePath
  case A.eitherDecodeStrict configStr of
    Left some -> error $ configFilePath ++ " is not a valid config: " ++ some
    Right config -> case everifyWalletConfig config of
      Left problem ->
        error $ configFilePath ++ " is not a usable config: "
          ++ T.unpack problem
      Right () -> return config
