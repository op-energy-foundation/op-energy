{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
module OpEnergy.Error
  ( eitherThrowJSON
  , runExceptPrefixT
  , eitherException
  , CallstackError
  , describeError

  , unspecified
  , latestUnconfirmedBlockHeightMissing
  , latestConfirmedBlockMissing
  , dbQueryError

  , blockspanAPIError
  , walletAPIError
  , walletUnreachable
  , walletPaymentNotMade

  , authenticationFailure
  , accountNotFound
  , accountBanned
  , notAModerator
  , cannotBanSelf
  , passwordNotSet
  , invalidCredentials
  , displayNameAlreadyTaken
  , strikeNotFound
  , strikeMediantimeShouldBeInFuture
  , blockHeightShouldBeInFuture
  , calculatedGuessesCountNotFound
  , secretNotRecoverable
  , secretLoginDisabled
  , secretLoginNotDisabled
  , insufficientBalance
  , freeSatsNotWithdrawable
  , stakeFundsKindRequired
  , withdrawalOverProfitCap
  , withdrawalPlaythroughNotMet
  , withdrawalNeedsMoreOpponents
  , withdrawalWinningsOnHold
  , invalidServiceSecret

  , walletInvoiceNotFound
  , walletInvoiceAlreadyPaid
  , walletSelfPaymentNotAllowed
  , walletSimulationNotSupported
  , walletAmountRequired
  , walletAmountBelowMinimum
  , walletAmountAboveMaximum
  , walletTooManyPendingInvoices
  , walletTooManyPayAttempts
  , walletFeeAboveReserve
  , walletInvoicePaidByAnother
  , ledgerReasonMismatch
  , ledgerAmountOutOfRange
  , notificationNotFound
  ) where

import           Data.Text(Text)
import qualified Data.Text as Text

import           Control.Monad.Error.Class(MonadError)
import           Control.Monad.Trans.Except(ExceptT, runExceptT)
import           Control.Exception.Safe (SomeException)
import qualified Control.Exception.Safe as E

import           Servant
                 ( ServerError(..), err400, err401, err403, err500
                 )
import           Data.Text.Show( tshow)
import           Data.OpEnergy.API.V1.Error(throwJSON)

data BadRequestError
  = AuthenticationFailure
  | AccountNotFound
  | AccountBanned
  | NotAModerator
  | CannotBanSelf
  | PasswordNotSet
  | InvalidCredentials
  | DisplayNameAlreadyTaken
  | StrikeNotFound
  | StrikeMediantimeShouldBeInFuture
  | BlockHeightShouldBeInFuture
  | CalculatedGuessesCountNotFound
  | SecretNotRecoverable
  | SecretLoginDisabled
  | SecretLoginNotDisabled
  | InsufficientBalance
  | FreeSatsNotWithdrawable
  | StakeFundsKindRequired
  | WithdrawalOverProfitCap
  | WithdrawalPlaythroughNotMet
  | WithdrawalNeedsMoreOpponents
  | WithdrawalWinningsOnHold
  | InvalidServiceSecret
  | WalletInvoiceNotFound
  | WalletInvoiceAlreadyPaid
  | WalletSelfPaymentNotAllowed
  | WalletSimulationNotSupported
  | WalletAmountRequired
  | WalletAmountBelowMinimum
  | WalletAmountAboveMaximum
  | WalletTooManyPendingInvoices
  | WalletTooManyPayAttempts
  | WalletFeeAboveReserve
  | WalletInvoicePaidByAnother
  | LedgerReasonMismatch
  | LedgerAmountOutOfRange
  | NotificationNotFound
instance Show BadRequestError where
  show CalculatedGuessesCountNotFound = "calculated guesses count not found"
  show SecretNotRecoverable = "account was registered before recoverable secrets; use regenerate"
  show SecretLoginDisabled = "secret link login is disabled for this account; use the password"
  show SecretLoginNotDisabled = "secret link login is not disabled for this account"
  show BlockHeightShouldBeInFuture = "strike's block height should be in the future"
  show StrikeMediantimeShouldBeInFuture = "strikeMediantime should be in the future"
  show StrikeNotFound = "strike not found"
  show AuthenticationFailure = "authentication failure"
  show AccountNotFound = "account not found with given token"
  show AccountBanned = "this account has been banned"
  show NotAModerator = "this account is not a moderator"
  show CannotBanSelf = "an account cannot ban itself"
  show PasswordNotSet = "account has no password set"
  show InvalidCredentials = "invalid credentials"
  show DisplayNameAlreadyTaken = "display name already taken"
  show InsufficientBalance = "insufficient balance"
  show WithdrawalOverProfitCap =
    "this account has sent out as much beyond what it paid in as an\
    \ account, which stakes free sats, may ever send"
  show WithdrawalPlaythroughNotMet =
    "free sats have to be staked a few times over before what they win\
    \ can be sent out"
  show WithdrawalNeedsMoreOpponents =
    "winnings can be sent out once they were won against enough\
    \ different accounts"
  show WithdrawalWinningsOnHold =
    "winnings wait a while before they can be sent out"
  show StakeFundsKindRequired =
    "a payout or a refund has to say which pocket the stake it returns\
    \ was paid from"
  show FreeSatsNotWithdrawable =
    "free sats can be staked but not withdrawn: only sats, which were\
    \ paid in or won on top of a stake, can be sent"
  show InvalidServiceSecret = "invalid service secret"
  show WalletInvoiceNotFound = "invoice not found"
  show WalletInvoiceAlreadyPaid = "invoice has already been paid"
  show WalletSelfPaymentNotAllowed = "an account can not pay its own invoice"
  show WalletSimulationNotSupported = "this wallet can not mark an invoice paid"
  show WalletAmountRequired = "amount is required for an invoice of another wallet"
  show WalletAmountBelowMinimum = "amount is below the smallest allowed"
  show WalletAmountAboveMaximum = "amount is above the largest allowed"
  show WalletTooManyPendingInvoices =
    "too many invoices of this account are waiting to be paid"
  show WalletTooManyPayAttempts =
    "too many payments have been attempted by this account, try again later"
  show WalletFeeAboveReserve =
    "the wallet would hold back more for routing than was reserved for this payment"
  show WalletInvoicePaidByAnother =
    "another account is already paying this invoice"
  show LedgerReasonMismatch = "reason does not describe this direction"
  show LedgerAmountOutOfRange =
    "amount is larger than a balance can hold"
  show NotificationNotFound = "notification not found"

data InternalError
  = Unspecified Text
  | LatestUnconfirmedBlockHeightMissing
  | LatestConfirmedBlockMissing
  | DBQueryError
  | WalletUnreachable
  | WalletPaymentNotMade
instance Show InternalError where
  show WalletUnreachable = "the wallet could not be reached"
  show WalletPaymentNotMade = "the wallet could not pay the invoice"
  show DBQueryError = "DB query failed"
  show LatestConfirmedBlockMissing = "latest confirmed block hasn't been received yet"
  show LatestUnconfirmedBlockHeightMissing = "latest unconfirmed block hasn't been received yet"
  show (Unspecified description) = "Internal error: " ++ Text.unpack description

data Error
  = BadRequest BadRequestError
  | Internal InternalError
  | BlockspanAPI Text
  | WalletAPI Text
    -- ^ the wallet service answered with something, which is not an answer.
    -- Its reason is built from the status alone and never from the request,
    -- which carries this service's API key

data CallstackError = CallstackError Text Error

unspecified :: Text -> CallstackError
unspecified = CallstackError "" . Internal . Unspecified
latestUnconfirmedBlockHeightMissing :: CallstackError
latestUnconfirmedBlockHeightMissing = CallstackError "" $! Internal LatestUnconfirmedBlockHeightMissing
latestConfirmedBlockMissing :: CallstackError
latestConfirmedBlockMissing = CallstackError "" $! Internal LatestConfirmedBlockMissing
dbQueryError :: CallstackError
dbQueryError = CallstackError "" $! Internal DBQueryError

blockspanAPIError :: Text-> CallstackError
blockspanAPIError = CallstackError "" . BlockspanAPI

-- | the wallet service did not answer with what it promises, for a reason,
-- which is not one of the cases below -- an answer, which can not be read,
-- names what was wrong with it, and a failed call names its status. The
-- reason is shown to the client, so it is a short description of what
-- happened and never the request, which carries the API key
walletAPIError :: Text-> CallstackError
walletAPIError = CallstackError "" . WalletAPI

-- | the wallet did not answer at all, so whether it acted on the request
-- is not known
walletUnreachable :: CallstackError
walletUnreachable = CallstackError "" $! Internal WalletUnreachable

-- | the wallet says it did not pay the invoice it was given
walletPaymentNotMade :: CallstackError
walletPaymentNotMade = CallstackError "" $! Internal WalletPaymentNotMade

authenticationFailure :: CallstackError
authenticationFailure = CallstackError "" $! BadRequest AuthenticationFailure
accountNotFound :: CallstackError
accountNotFound = CallstackError "" $! BadRequest AccountNotFound
accountBanned :: CallstackError
accountBanned = CallstackError "" $! BadRequest AccountBanned
notAModerator :: CallstackError
notAModerator = CallstackError "" $! BadRequest NotAModerator
cannotBanSelf :: CallstackError
cannotBanSelf = CallstackError "" $! BadRequest CannotBanSelf
passwordNotSet :: CallstackError
passwordNotSet = CallstackError "" $! BadRequest PasswordNotSet
invalidCredentials :: CallstackError
invalidCredentials = CallstackError "" $! BadRequest InvalidCredentials
displayNameAlreadyTaken :: CallstackError
displayNameAlreadyTaken = CallstackError "" $! BadRequest DisplayNameAlreadyTaken
strikeNotFound :: CallstackError
strikeNotFound = CallstackError "" $! BadRequest StrikeNotFound
strikeMediantimeShouldBeInFuture :: CallstackError
strikeMediantimeShouldBeInFuture = CallstackError "" $! BadRequest StrikeMediantimeShouldBeInFuture
blockHeightShouldBeInFuture :: CallstackError
blockHeightShouldBeInFuture = CallstackError "" $! BadRequest BlockHeightShouldBeInFuture
calculatedGuessesCountNotFound :: CallstackError
calculatedGuessesCountNotFound = CallstackError "" $! BadRequest CalculatedGuessesCountNotFound
secretNotRecoverable :: CallstackError
secretNotRecoverable = CallstackError "" $! BadRequest SecretNotRecoverable
secretLoginDisabled :: CallstackError
secretLoginDisabled = CallstackError "" $! BadRequest SecretLoginDisabled
secretLoginNotDisabled :: CallstackError
secretLoginNotDisabled = CallstackError "" $! BadRequest SecretLoginNotDisabled
insufficientBalance :: CallstackError
insufficientBalance = CallstackError "" $! BadRequest InsufficientBalance

freeSatsNotWithdrawable :: CallstackError
freeSatsNotWithdrawable =
  CallstackError "" $! BadRequest FreeSatsNotWithdrawable

stakeFundsKindRequired :: CallstackError
stakeFundsKindRequired =
  CallstackError "" $! BadRequest StakeFundsKindRequired

withdrawalOverProfitCap :: CallstackError
withdrawalOverProfitCap =
  CallstackError "" $! BadRequest WithdrawalOverProfitCap

withdrawalPlaythroughNotMet :: CallstackError
withdrawalPlaythroughNotMet =
  CallstackError "" $! BadRequest WithdrawalPlaythroughNotMet

withdrawalNeedsMoreOpponents :: CallstackError
withdrawalNeedsMoreOpponents =
  CallstackError "" $! BadRequest WithdrawalNeedsMoreOpponents

withdrawalWinningsOnHold :: CallstackError
withdrawalWinningsOnHold =
  CallstackError "" $! BadRequest WithdrawalWinningsOnHold
invalidServiceSecret :: CallstackError
invalidServiceSecret = CallstackError "" $! BadRequest InvalidServiceSecret
walletInvoiceNotFound :: CallstackError
walletInvoiceNotFound = CallstackError "" $! BadRequest WalletInvoiceNotFound
walletInvoiceAlreadyPaid :: CallstackError
walletInvoiceAlreadyPaid = CallstackError "" $! BadRequest WalletInvoiceAlreadyPaid
walletSelfPaymentNotAllowed :: CallstackError
walletSelfPaymentNotAllowed = CallstackError "" $! BadRequest WalletSelfPaymentNotAllowed
walletSimulationNotSupported :: CallstackError
walletSimulationNotSupported = CallstackError "" $! BadRequest WalletSimulationNotSupported
walletAmountRequired :: CallstackError
walletAmountRequired = CallstackError "" $! BadRequest WalletAmountRequired
walletAmountBelowMinimum :: CallstackError
walletAmountBelowMinimum = CallstackError "" $! BadRequest WalletAmountBelowMinimum
walletAmountAboveMaximum :: CallstackError
walletAmountAboveMaximum = CallstackError "" $! BadRequest WalletAmountAboveMaximum
walletTooManyPendingInvoices :: CallstackError
walletTooManyPendingInvoices =
  CallstackError "" $! BadRequest WalletTooManyPendingInvoices
walletTooManyPayAttempts :: CallstackError
walletTooManyPayAttempts =
  CallstackError "" $! BadRequest WalletTooManyPayAttempts

walletFeeAboveReserve :: CallstackError
walletFeeAboveReserve =
  CallstackError "" $! BadRequest WalletFeeAboveReserve

walletInvoicePaidByAnother :: CallstackError
walletInvoicePaidByAnother =
  CallstackError "" $! BadRequest WalletInvoicePaidByAnother
ledgerReasonMismatch :: CallstackError
ledgerReasonMismatch = CallstackError "" $! BadRequest LedgerReasonMismatch

ledgerAmountOutOfRange :: CallstackError
ledgerAmountOutOfRange =
  CallstackError "" $! BadRequest LedgerAmountOutOfRange

notificationNotFound :: CallstackError
notificationNotFound = CallstackError "" $! BadRequest NotificationNotFound

-- | renders an error for a log line, as its callstack and its reason
describeError :: CallstackError -> Text
describeError (CallstackError callstack err) =
  callstack <> ": " <> snd (errorToServerError err)

-- | 429, which servant does not name
-- | 409, which servant does not name
conflict :: ServerError
conflict = ServerError
  { errHTTPCode = 409
  , errReasonPhrase = "Conflict"
  , errBody = ""
  , errHeaders = []
  }

tooManyRequests :: ServerError
tooManyRequests = ServerError
  { errHTTPCode = 429
  , errReasonPhrase = "Too Many Requests"
  , errBody = ""
  , errHeaders = []
  }

-- | converts Error into printable version
errorToServerError :: Error -> (ServerError, Text)
errorToServerError (BadRequest InvalidServiceSecret) = (err401, tshow InvalidServiceSecret)
-- a ban is a refusal to serve this account at all, not a fault in the
-- request, so it is answered as forbidden rather than as a bad request
errorToServerError (BadRequest AccountBanned) = (err403, tshow AccountBanned)
-- the request is well formed and the token is good: what is refused is
-- this account doing it, so it is forbidden rather than a bad request
errorToServerError (BadRequest NotAModerator) = (err403, tshow NotAModerator)
-- the secret is this account's own and the request is well formed: what is
-- refused is that credential being a way in at all, which is the account's
-- state rather than a fault in the request, and V1's login answers the same
-- refusal as forbidden
errorToServerError (BadRequest SecretLoginDisabled) =
  (err403, tshow SecretLoginDisabled)
-- the token is good and the body is well formed: the secret is already a
-- way in, so what is asked for is the state the row already holds. Neither
-- a bad request nor a refusal of the caller, which is what 403 says
errorToServerError (BadRequest SecretLoginNotDisabled) =
  (conflict, tshow SecretLoginNotDisabled)
-- a refusal for asking too often is answered as such, so a client can
-- tell it apart from a request, which is wrong, and wait rather than
-- change what it sends
errorToServerError (BadRequest WalletTooManyPayAttempts) =
  (tooManyRequests, tshow WalletTooManyPayAttempts)
errorToServerError (BadRequest specificError) = (err400, tshow specificError)
errorToServerError (Internal specificError) = (err500, tshow specificError)
errorToServerError (BlockspanAPI specificError) = (err500, tshow specificError)
-- the reason is already a sentence, so it is reported as it is: tshow
-- would wrap it in quotes, which only adds noise to what a client reads
errorToServerError (WalletAPI reason) = (err500, reason)


-- | The goal of this function is to turn failure results from @payload@ into JSON  `ServerError`s.
-- For this, @payload@ should return value of type @Either l r@: In the case that @payload@
-- returns @Left reason@, this function will call @handler reason@ and will
-- throw a JSON exception with 'throwJSON' function
-- In the case of 'Right result' it will just return the result.
eitherThrowJSON
  :: ( Monad m
     , MonadError ServerError m
     )
  => (Text -> m ())
  -> m (Either CallstackError r)
  -> m r
eitherThrowJSON handler payload = do
  eret <- payload
  case eret of
    Right ret -> return ret
    Left (CallstackError callstack err) -> do
      let
          !(serverError, reason) = errorToServerError err
          !msg = callstack <> ": ERROR: " <> reason
      handler msg
      throwJSON serverError msg

-- | The goal of this function is to add prefix to the error reason
-- example
-- ```haskell
-- runExceptPrefixT "MyFunction" $ throwE "error" -- will return @Left "MyFunction: error"@
-- ```
runExceptPrefixT
  :: Monad m
  => Text
  -> ExceptT CallstackError m r
  -> m (Either CallstackError r)
runExceptPrefixT prefix payload = do
  eret <- runExceptT payload
  return $! either
    (\(CallstackError callstack err)-> Left
      (CallstackError (prefix <> "." <> callstack) err)
    )
    Right
    eret

-- | this functions's goal is to handle possible exception into @Either@ type
-- in order to wrap side-effectful routine into ExceptT transformer
-- Example:
-- @ eitherException $ readFile "/file/not/found" @
eitherException
  :: IO r
  -> IO (Either Text r)
eitherException next = do
  !ret <- E.handle
    (\(e::SomeException)->
      return (Left (Text.pack (show e)))
    )
    (do
      !ret <- next
      return (Right ret)
    )
  return ret

