{-- | What the wallet's arithmetic and its rate limit are supposed to do.
 -
 - These are the pure parts of the money path: what is reserved for a fee,
 - how an amount the wallet answers in millisatoshi becomes satoshi, and how
 - many payments an account may attempt. Each of them has a boundary, which
 - is easy to get wrong in a way no type catches -- a reserve, which rounds
 - to nothing, an amount, which rounds down, a window, which lets one
 - attempt too many through -- so each boundary is written down here.
 -}
{-# LANGUAGE OverloadedStrings          #-}
module Main (main) where

import           Control.Monad (when)
import           Control.Monad.Trans.Except
                 ( ExceptT, runExceptT
                 )
import           Data.Functor.Identity (Identity, runIdentity)
import           Data.Int (Int64)
import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import           Data.Word (Word64)
import           Database.Persist.Sql (toSqlKey)
import           Test.Hspec

import           Data.OpEnergy.Account.API.V1.Sats (Sats(..))
import           Data.OpEnergy.Account.API.V2.Bolt11Invoice
                 ( defaultBolt11Invoice
                 )
import           Data.OpEnergy.Account.API.V2.PaymentHash
                 ( defaultPaymentHash
                 , unPaymentHash
                 )
-- the type and its constructor only: the field selectors of a page are
-- named page and pageSize, and pageOffsetSpec below binds a page of its
-- own, which they would shadow
import           Data.OpEnergy.Account.API.V2.PagingResult
                 ( PagingResult(PagingResult)
                 )
import           Data.OpEnergy.Account.API.V2.WalletMode (WalletMode(..))
import           Data.OpEnergy.Account.API.V2.WalletTransaction
                 ( WalletTransaction, defaultWalletTransaction
                 )
import           OpEnergy.Account.Server.V1.Config
                 ( Config(..), defaultConfig, everifyWalletConfig
                 )
import           OpEnergy.Account.Server.V1.Person (PersonId)
import           OpEnergy.Error
                 ( CallstackError, catchBreakT, breakT, failT
                 , dbQueryError, insufficientBalance, describeError
                 )
import           OpEnergy.Account.Server.V1.Wallet.LNBits (msatsToSats)
import           OpEnergy.Account.Server.V1.Wallet.Mock
                 ( invoiceIsPayable, payableInvoiceHash
                 )
import           OpEnergy.Account.Server.V1.WalletInvoiceReservation
                 ( hasInvoiceSlot
                 )
import           OpEnergy.Account.Server.V1.WalletPayment
import           OpEnergy.Account.Server.V1.WalletRateLimit
                 ( newWalletAttempts, takeWalletAttempt
                 )
import           OpEnergy.Account.Server.V1.WalletReconcile
                 ( UnknownOutgoing(..), decideUnknownOutgoing
                 , invoiceIsWrittenOff, paymentHashText
                 )
import           OpEnergy.Account.Server.V2.WalletAPI.GetTransactions
                 ( pageOffset
                 )
import           OpEnergy.Account.Server.V2.WalletAPI.PayInvoice (feeReserve)

main :: IO ()
main = hspec $ do
  describe "feeReserve" feeReserveSpec
  describe "msatsToSats" msatsToSatsSpec
  describe "takeWalletAttempt" takeWalletAttemptSpec
  describe "pageOffset" pageOffsetSpec
  describe "invoiceIsPayable" invoiceIsPayableSpec
  describe "payableInvoiceHash" payableInvoiceHashSpec
  describe "walletPaymentStatus" walletPaymentStatusSpec
  describe "paymentHashText" paymentHashTextSpec
  describe "decideUnknownOutgoing" decideUnknownOutgoingSpec
  describe "invoiceIsWrittenOff" invoiceIsWrittenOffSpec
  describe "everifyWalletConfig" everifyWalletConfigSpec
  describe "hasInvoiceSlot" hasInvoiceSlotSpec
  describe "catchBreakT" catchBreakTSpec
  describe "PagingResult" pagingResultSpec

-- | the reserve is a share of the amount, rounded up, so a payment, which
-- has an amount at all, always reserves something for a fee
feeReserveSpec :: Spec
feeReserveSpec = do
  let percent = 5 :: Word64
      reserve = feeReserve percent . Sats

  it "reserves nothing for an amount of nothing" $
    reserve 0 `shouldBe` Sats 0

  it "reserves a whole satoshi for an amount, whose share is a fraction" $
    -- 5% of 1 is 0.05, which must not round to nothing: a payment would
    -- then travel with no fee covered at all
    reserve 1 `shouldBe` Sats 1

  it "rounds a share, which is exact, to itself" $
    reserve 20 `shouldBe` Sats 1

  it "rounds a share, which is just above a satoshi, up" $
    reserve 21 `shouldBe` Sats 2

  it "reserves the share of a round amount" $
    reserve 1000 `shouldBe` Sats 50

  it "reserves nothing when the share is nothing" $
    feeReserve 0 (Sats 1000) `shouldBe` Sats 0

  it "reserves the amount itself at a hundred percent" $
    feeReserve 100 (Sats 1000) `shouldBe` Sats 1000

  it "does not wrap for an amount, whose product overflows Word64" $ do
    -- the product of the amount and the percent passes 2^64 well below
    -- the largest amount the DB stores, so it is worked out as Integer.
    -- Worked out in Word64 this answers something small instead
    let huge = 4_000_000_000_000_000_000
    feeReserve 5 (Sats huge) `shouldBe` Sats (huge `div` 20)

-- | LNBits answers in millisatoshi and reports what left the wallet as a
-- negative amount. A fraction of a satoshi rounds up, so nothing is ever
-- reported as less than it is
msatsToSatsSpec :: Spec
msatsToSatsSpec = do
  it "answers nothing for nothing" $
    msatsToSats 0 `shouldBe` Sats 0

  it "rounds a single millisatoshi up to a satoshi" $
    msatsToSats 1 `shouldBe` Sats 1

  it "rounds just under a satoshi up" $
    msatsToSats 999 `shouldBe` Sats 1

  it "answers a whole satoshi as itself" $
    msatsToSats 1000 `shouldBe` Sats 1

  it "rounds just over a satoshi up" $
    msatsToSats 1001 `shouldBe` Sats 2

  it "reads an amount, which left the wallet, as what it was" $
    -- negative is the wallet's way of saying the sats went out, not an
    -- amount below nothing
    msatsToSats (-2500) `shouldBe` Sats 3

  it "does not wrap at the largest amount it can be given" $
    -- adding the 999, which rounds up, overflows Int64 here, so this is
    -- only right if the arithmetic is done in something wider
    msatsToSats (maxBound :: Int64)
      `shouldBe` Sats (fromIntegral ((toInteger (maxBound :: Int64) + 999)
                                     `div` 1000))

  it "does not wrap at the smallest amount it can be given" $
    -- abs of the smallest Int64 is itself, which is still negative
    msatsToSats (minBound :: Int64)
      `shouldBe` Sats (fromIntegral ((abs (toInteger (minBound :: Int64)) + 999)
                                     `div` 1000))

-- | an account may make so many attempts in a window, and the window is
-- dropped rather than slid, so the allowance comes back whole
takeWalletAttemptSpec :: Spec
takeWalletAttemptSpec = do
  let alice = toSqlKey 1 :: PersonId
      bob = toSqlKey 2 :: PersonId
      limit = 3
      accounts = 2
      window = 60

  it "allows the attempts of the window and refuses the one after them" $ do
    attempts <- newWalletAttempts
    let take' = takeWalletAttempt attempts limit accounts window 100
    answers <- mapM (const (take' alice)) [1 :: Int .. 4]
    answers `shouldBe` [True, True, True, False]

  it "counts each account on its own" $ do
    attempts <- newWalletAttempts
    let take' = takeWalletAttempt attempts limit accounts window 100
    _ <- mapM (const (take' alice)) [1 :: Int .. 3]
    take' bob `shouldReturn` True

  it "gives the allowance back once the window is over" $ do
    attempts <- newWalletAttempts
    _ <- mapM (const (takeWalletAttempt attempts limit accounts window 100
                        alice))
              [1 :: Int .. 3]
    -- still inside it
    takeWalletAttempt attempts limit accounts window 159 alice
      `shouldReturn` False
    -- and past it
    takeWalletAttempt attempts limit accounts window 161 alice
      `shouldReturn` True

  it "refuses an account, which does not fit, rather than growing without end" $ do
    attempts <- newWalletAttempts
    let take' who = takeWalletAttempt attempts limit 1 window 100 who
    take' alice `shouldReturn` True
    -- the one account, which fits, is counted; another is refused rather
    -- than making room for itself
    take' bob `shouldReturn` False
    -- and the one, which is counted, still has its allowance
    take' alice `shouldReturn` True

-- | the offset of a page is the page number times the size of a page, and
-- the page number is the caller's, so the product is checked rather than
-- trusted
pageOffsetSpec :: Spec
pageOffsetSpec = do
  it "starts the first page at nothing" $
    pageOffset 0 10 `shouldBe` Just 0

  it "offsets a later page by the pages before it" $
    pageOffset 2 10 `shouldBe` Just 20

  it "offsets the largest page, which still fits" $
    let page = (maxBound :: Int) `div` 10
    in pageOffset page 10 `shouldBe` Just (page * 10)

  it "refuses a page, whose offset does not fit" $
    -- this page number times the default page size passes 2^64 and wraps
    -- to 4, which answers a page, which should hold nothing, with the four
    -- newest movements of the account
    pageOffset 1844674407370955162 10 `shouldBe` Nothing

  it "refuses the largest page number there is" $
    pageOffset (maxBound :: Int) 10 `shouldBe` Nothing

-- | a waiting incoming invoice of 1000 sats, which expires at 200: the row
-- the wallet specs start from, each changing the one field it is about
waitingInvoice :: WalletPayment
waitingInvoice = WalletPayment
  { walletPaymentPersonId = toSqlKey 1
  , walletPaymentDirection = Incoming
  , walletPaymentStatus = Pending
  , walletPaymentAmountSats = Sats 1000
  , walletPaymentFeeSats = Sats 0
  , walletPaymentPaymentHash = Just defaultPaymentHash
  , walletPaymentInvoice = Just defaultBolt11Invoice
  , walletPaymentNote = Nothing
  , walletPaymentExpiresAt = Just 200
  , walletPaymentCreditedAt = Nothing
  , walletPaymentMadeAtWallet = Just "mock"
  , walletPaymentUnknownSince = Nothing
  , walletPaymentCheckingId = Nothing
  , walletPaymentCreatedAt = 100
  , walletPaymentUpdatedAt = 100
  }

-- | an invoice is payable while it is waiting and its expiry has not gone
-- by. The expiry was recorded and never read, so an invoice stayed payable
-- for good
invoiceIsPayableSpec :: Spec
invoiceIsPayableSpec = do
  let invoice = waitingInvoice

  it "is payable while it waits and its expiry is ahead" $
    invoiceIsPayable 150 invoice `shouldBe` True

  it "is payable at the moment it expires" $
    invoiceIsPayable 200 invoice `shouldBe` True

  it "is not payable once its expiry has gone by" $
    invoiceIsPayable 201 invoice `shouldBe` False

  it "is payable while it waits and was given no expiry" $
    invoiceIsPayable 100000 invoice { walletPaymentExpiresAt = Nothing }
      `shouldBe` True

  it "is not payable once it has been paid" $
    invoiceIsPayable 150 invoice { walletPaymentStatus = Settled }
      `shouldBe` False

  it "is not payable once it has been written off" $
    invoiceIsPayable 150 invoice { walletPaymentStatus = Expired }
      `shouldBe` False

  -- the row of an invoice, which is being created, is written before the
  -- wallet is asked and carries neither hash nor invoice yet. Nothing can
  -- be paid against it, and a backend, which treated it as waiting, would
  -- settle an invoice the wallet has never made
  it "is not payable while it is still being created" $
    invoiceIsPayable 150 invoice
      { walletPaymentStatus = CreationPending
      , walletPaymentPaymentHash = Nothing
      , walletPaymentInvoice = Nothing
      , walletPaymentExpiresAt = Nothing
      }
      `shouldBe` False

-- | the hash of an invoice, which can be paid now. It answers the hash and
-- whether the invoice is payable as one question, so the branch, which
-- pays, has the hash it reports without unwrapping it again
payableInvoiceHashSpec :: Spec
payableInvoiceHashSpec = do
  let invoice = waitingInvoice

  it "answers the hash of an invoice, which is waiting" $
    payableInvoiceHash 150 invoice `shouldBe` Just defaultPaymentHash

  it "answers nothing for an invoice, whose expiry has gone by" $
    payableInvoiceHash 201 invoice `shouldBe` Nothing

  it "answers nothing for an invoice, which has been paid" $
    payableInvoiceHash 150 invoice { walletPaymentStatus = Settled }
      `shouldBe` Nothing

  it "answers nothing for an invoice, which is still being created" $
    payableInvoiceHash 150 invoice
      { walletPaymentStatus = CreationPending
      , walletPaymentPaymentHash = Nothing
      , walletPaymentExpiresAt = Nothing
      }
      `shouldBe` Nothing

-- | a status is written to the database as text and read back from it, so
-- a status, which does not survive the round trip, is a row no build can
-- read afterwards
walletPaymentStatusSpec :: Spec
walletPaymentStatusSpec = do
  it "reads back every status it writes" $
    mapM_
      (\status->
         walletPaymentStatusFromText (walletPaymentStatusToText status)
           `shouldBe` Right status)
      ([ minBound .. maxBound ] :: [WalletPaymentStatus])

  it "writes the status of an invoice, which is being created" $
    walletPaymentStatusToText CreationPending `shouldBe` "creation_pending"

  it "refuses a status it does not know" $
    walletPaymentStatusFromText "whatever me"
      `shouldBe` Left "WalletPaymentStatus: unknown status: whatever me"

-- | the hash of a payment as a log line names it: a payment, which is
-- being asked about, always carries one, and the stand-in is what keeps
-- the line readable rather than a hash, which can be missing
paymentHashTextSpec :: Spec
paymentHashTextSpec = do
  let payment = waitingInvoice

  it "names the hash of a payment, which carries one" $
    paymentHashText payment `shouldBe` unPaymentHash defaultPaymentHash

  it "stands in for the hash of a payment, which carries none" $
    paymentHashText payment { walletPaymentPaymentHash = Nothing }
      `shouldBe` "a payment without a payment hash"

-- | the sats of an outgoing payment, which the wallet does not have, are
-- given back once it can no longer be in flight -- counted from the first
-- answer, which did not have it, not from when the payment was made
decideUnknownOutgoingSpec :: Spec
decideUnknownOutgoingSpec = do
  let grace = 60
      thisWallet = "lnbits:aaaa"
      -- the payment was made at the wallet, which is being asked
      decide now munknownSince = decideUnknownOutgoing grace now
        (Just thisWallet) thisWallet munknownSince

  it "records when the wallet first did not have it" $
    decide 1000 Nothing `shouldBe` NoteUnknown

  it "waits while it has not been unknown for long" $
    decide 1030 (Just 1000) `shouldBe` WaitLonger

  it "waits at the moment the grace period is up" $
    decide 1060 (Just 1000) `shouldBe` WaitLonger

  it "gives the sats back once it has been unknown for longer" $
    decide 1061 (Just 1000) `shouldBe` GiveBack

  it "records the first unknown answer about an old payment rather than \
     \giving its sats back at once" $
    -- the payment was made long before the grace period and the wallet
    -- reported it as pending all that while. Counted from when it was
    -- made, this first answer, which does not have it, would give its
    -- sats back, while it may still settle
    decide 100000 Nothing `shouldBe` NoteUnknown

  it "leaves a payment of another wallet for a person, however long it \
     \has been unknown" $
    -- the sats left the wallet it was made at. The wallet being asked
    -- never knew the payment and never will, so no wait makes its answer
    -- evidence the payment did not happen
    decideUnknownOutgoing grace 100000 (Just "lnbits:bbbb") thisWallet
      (Just 1000) `shouldBe` LeaveForAPerson

  it "leaves a payment of another wallet for a person on the first \
     \unknown answer too" $
    decideUnknownOutgoing grace 1000 (Just "lnbits:bbbb") thisWallet
      Nothing `shouldBe` LeaveForAPerson

  it "leaves a payment, whose wallet was never recorded, for a person" $
    -- it may be a payment this wallet lost, or one of a wallet used
    -- before it; nothing recorded says which
    decideUnknownOutgoing grace 100000 Nothing thisWallet (Just 1000)
      `shouldBe` LeaveForAPerson

  it "treats the mock wallet as the other wallet it is" $
    -- a deployment, which ran the mock and was then pointed at a node,
    -- asks lnbits about payments, which were only ever in the mock
    decideUnknownOutgoing grace 100000 (Just "mock") thisWallet
      (Just 1000) `shouldBe` LeaveForAPerson

-- | an invoice nobody paid is written off a grace period after its expiry,
-- so a payment, which arrived just before it, is still seen
invoiceIsWrittenOffSpec :: Spec
invoiceIsWrittenOffSpec = do
  let grace = 60
      writtenOff = invoiceIsWrittenOff grace

  it "does not write off an invoice, which was given no expiry" $
    writtenOff 100000 Nothing `shouldBe` False

  it "does not write off an invoice, which has not expired" $
    writtenOff 150 (Just 200) `shouldBe` False

  it "does not write off an invoice, which has only just expired" $
    -- it is asked about for a while longer: a payment, which arrived just
    -- before the expiry, is reported after it, and an invoice, which is
    -- written off, is never asked about again and never credited
    writtenOff 201 (Just 200) `shouldBe` False

  it "does not write off an invoice at the moment its grace is up" $
    writtenOff 260 (Just 200) `shouldBe` False

  it "writes off an invoice, which stayed unpaid past its grace" $
    writtenOff 261 (Just 200) `shouldBe` True

-- | the wallet options are checked against each other at startup, so a
-- config, which can not work -- or which would hand out real sats for
-- nothing -- stops the service rather than the first request it breaks
everifyWalletConfigSpec :: Spec
everifyWalletConfigSpec = do
  let salted = defaultConfig { configSalt = "a secret" }
      lnbits = salted
        { configWalletBackend = WalletModeLNBits
        , configLNBitsInvoiceKey = "invoice key"
        , configLNBitsAdminKey = "admin key"
        , configStartingBalanceSats = 0
        }
      complainsAbout about config = case everifyWalletConfig config of
        Left problems -> about `T.isInfixOf` problems
        Right () -> False

  it "accepts the defaults once a salt is chosen" $
    everifyWalletConfig salted `shouldBe` Right ()

  it "refuses a config without a salt" $
    -- the identifier of a ledger entry is its row id hashed with the salt,
    -- and ids of a shared sequence hashed with nothing can be worked back
    defaultConfig `shouldSatisfy` complainsAbout "SECRET_SALT"

  it "accepts a real wallet, which grants nothing at signup" $
    everifyWalletConfig lnbits `shouldBe` Right ()

  it "leaves a signup grant on a real wallet to the deployment" $
    -- every account is credited with the grant without any sats being paid
    -- in for it, so on a wallet, whose sats are worth something, it could
    -- be withdrawn as real ones and the account registered again for more.
    -- On the signet wallet these services run against the sats cost
    -- nothing and the grant is what lets a tester trade without being paid
    -- in first, so it is accepted here and a mainnet deployment sets
    -- STARTING_BALANCE_SATS to 0
    everifyWalletConfig (lnbits { configStartingBalanceSats = 300000 })
      `shouldBe` Right ()

  it "allows a signup grant on the wallet, which moves no real sats" $
    everifyWalletConfig salted { configStartingBalanceSats = 300000 }
      `shouldBe` Right ()

-- | the slots held for the invoices, which are being made right now, count
-- against the limit alongside the ones already waiting, so a burst of
-- requests can not each take the last slot
hasInvoiceSlotSpec :: Spec
hasInvoiceSlotSpec = do
  let limit = 10
      room = hasInvoiceSlot limit

  it "has room while fewer than the limit are waiting" $
    room 9 0 `shouldBe` True

  it "has no room at the limit" $
    room 10 0 `shouldBe` False

  it "has no room past the limit" $
    room 11 0 `shouldBe` False

  it "counts a slot, which is held for a call in flight" $
    -- nine waiting and one being made is already the limit: without
    -- counting the one in flight this answers True and the burst, which
    -- is mid-call, takes an eleventh slot
    room 9 1 `shouldBe` False

  it "counts the slots held by a whole burst" $
    room 0 10 `shouldBe` False

  it "has room while the slots held leave one" $
    room 4 5 `shouldBe` True

  it "has no room at all when the limit is nothing" $
    hasInvoiceSlot 0 0 0 `shouldBe` False

-- | what the error channel of a transaction block is supposed to do.
--
-- 'catchBreakT' runs a block whose error is @Either e r@: 'breakT' carries
-- an answer and 'failT' carries a failure. The whole point is that the two
-- never change places -- a failure must not arrive as an answer, and an
-- answer must not arrive as a failure -- because the handlers, which use
-- this, read "nothing found" and "the query failed" off exactly that
-- distinction. Each direction is written down here, in 'Identity', so the
-- mapping is checked without a database.
catchBreakTSpec :: Spec
catchBreakTSpec = do
  it "gives a plain result back as a success" $
    run (catchBreakT (return (7 :: Int))) `shouldBe` Right 7

  it "gives a break back as a success" $
    run (catchBreakT (breakT (7 :: Int))) `shouldBe` Right 7

  it "gives a failure back as that error" $
    run (catchBreakT (failT dbQueryError :: Block Int))
      `shouldBe` Left (describeError dbQueryError)

  it "never turns a failure into a success" $
    run (catchBreakT (failT insufficientBalance :: Block Int))
      `shouldBe` Left (describeError insufficientBalance)

  it "stops the block at a break, leaving what follows undone" $
    run (catchBreakT $ do
          _ <- breakT (1 :: Int)
          return 2) `shouldBe` Right 1

  it "stops the block at a failure, leaving what follows undone" $
    run (catchBreakT $ do
          _ <- failT dbQueryError
          return (2 :: Int))
      `shouldBe` Left (describeError dbQueryError)

  it "passes a break of the happy value through unchanged" $
    run (catchBreakT $ do
          when True $ breakT (99 :: Int)
          return 0) `shouldBe` Right 99

-- | What one page looks like on the wire.
--
-- 'PagingResult' replaced a result type, which the wallet history endpoint
-- had of its own, so what it serialises to has to stay what that one
-- serialised to: the same four keys, spelled the same way, carrying the
-- same values. A client reads them by name, so a key, which is renamed or
-- lost here, is a page it cannot show.
pagingResultSpec :: Spec
pagingResultSpec = do
  it "carries exactly the four keys a page is read by" $
    keysOf onePage `shouldBe` Just [ "page", "pageSize", "results", "totalCount" ]

  it "answers which page this is under \"page\"" $
    valueOf "page" onePage `shouldBe` Just (Aeson.Number 3)

  it "answers how big a page is under \"pageSize\"" $
    valueOf "pageSize" onePage `shouldBe` Just (Aeson.Number 100)

  it "answers how many records there are under \"totalCount\"" $
    valueOf "totalCount" onePage `shouldBe` Just (Aeson.Number 250)

  it "answers the records themselves under \"results\", in order" $
    fmap isArrayOfOne (valueOf "results" onePage) `shouldBe` Just True

  it "reads back what it wrote" $
    fmap keysOf (roundTrip onePage) `shouldBe` Just (keysOf onePage)
  where
    onePage :: PagingResult WalletTransaction
    onePage = PagingResult [ defaultWalletTransaction ] 3 100 250

    -- the page as the object a client receives, so the keys are the keys
    -- it reads rather than the names of the fields here
    asObject :: Aeson.ToJSON a => a -> Maybe (Map.Map T.Text Aeson.Value)
    asObject a = case Aeson.fromJSON (Aeson.toJSON a) of
      Aeson.Success object -> Just object
      Aeson.Error _ -> Nothing

    keysOf :: Aeson.ToJSON a => a -> Maybe [ T.Text ]
    keysOf = fmap Map.keys . asObject

    valueOf :: Aeson.ToJSON a => T.Text -> a -> Maybe Aeson.Value
    valueOf key = (>>= Map.lookup key) . asObject

    isArrayOfOne :: Aeson.Value -> Bool
    isArrayOfOne (Aeson.Array records) = length records == 1
    isArrayOfOne _ = False

    -- parsed back into a page of the same type, and rendered again: a
    -- client, which sends a page back, is understood
    roundTrip :: PagingResult WalletTransaction -> Maybe Aeson.Value
    roundTrip aPage = case Aeson.fromJSON (Aeson.toJSON aPage) of
      Aeson.Success parsed -> Just (Aeson.toJSON (asPage parsed))
      Aeson.Error _ -> Nothing

    -- names the type the page is read back as, without a type annotation
    -- in the pattern, which this test suite has no extension for
    asPage :: PagingResult WalletTransaction -> PagingResult WalletTransaction
    asPage = id

-- | a block of the shape 'catchBreakT' takes, in 'Identity'
type Block r = ExceptT (Either CallstackError r) Identity r

-- | runs one of those blocks the way a handler would, with the failure as
-- the text it describes itself by: 'CallstackError' has no 'Show', and what
-- matters here is which error came back rather than its representation
run :: ExceptT CallstackError Identity r -> Either T.Text r
run = either (Left . describeError) Right . runIdentity . runExceptT
