module Plether.AA.Policy
  ( RateLimiter
  , newRateLimiter
  , checkRateLimit
  , SmartCall (..)
  , ProxyFailure (..)
  , OwnedTradingAccountFailure (..)
  , dummySignature
  , sepoliaExecutionGasCap
  , executionGasWithHeadroom
  , validateActionSequenceWithProtection
  , orderSubmissionDeadlineForCalls
  , capSponsorshipDeadlineForCalls
  , validateSubmissionHeadroomForCalls
  , readBoundedRequestBody
  , validateClientIp
  , constantTimeTextEq
  , respondFailure
  , invalidRequest
  , invalidParams
  , policyDenied
  , executionGasCapExceeded
  , unavailable
  , rateLimited
  ) where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , newTVarIO
  , readTVar
  , writeTVar
  )
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), object, (.=))
import Data.ByteArray (constEq)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock
  ( NominalDiffTime
  , UTCTime
  , diffUTCTime
  )
import Network.HTTP.Types.Status (Status, status200, status400)
import qualified Network.Wai as Wai
import Plether.Config (Config (..))
import Plether.Logging (field, logError, logWarn)
import qualified Plether.Perps.Manifest as Manifest
import Web.Scotty (ActionM, json, setHeader, status)

dummySignature :: Text
dummySignature =
  "0xfffffffffffffffffffffffffffffff000000000000000000000000000000000\
  \7aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1c"

sepoliaExecutionGasCap :: Integer
sepoliaExecutionGasCap = 6_000_000

executionGasWithHeadroom :: Integer -> Either Text Integer
executionGasWithHeadroom estimated = do
  unless (estimated > 0) $
    Left "Invalid execution gas estimate"
  let padded = max ((estimated * 3 + 1) `div` 2) (estimated + 100_000)
  unless (padded <= sepoliaExecutionGasCap) $
    Left "Execution gas including headroom exceeds the reviewed sponsorship bounds"
  pure padded

data RateWindow = RateWindow
  { rwStartedAt :: UTCTime
  , rwCount :: Int
  }

newtype RateLimiter = RateLimiter
  { rlRateWindows :: TVar (Map.Map Text RateWindow)
  }

data SmartCall = SmartCall
  { smartCallTarget :: Text
  , smartCallValue :: Integer
  , smartCallData :: ByteString
  }
  deriving stock (Eq, Show)

data ProxyFailure = ProxyFailure
  { pfStatus :: Status
  , pfCode :: Int
  , pfMessage :: Text
  , pfReason :: Text
  , pfRetryable :: Bool
  , pfContractError :: Maybe Text
  , pfRevertSelector :: Maybe Text
  }
  deriving stock (Eq, Show)

data OwnedTradingAccountFailure
  = OwnerWalletIsContract
  | OwnedTradingAccountProofUnavailable
  deriving stock (Show, Eq)

newRateLimiter :: IO RateLimiter
newRateLimiter = RateLimiter <$> newTVarIO Map.empty

checkRateLimit
  :: RateLimiter
  -> UTCTime
  -> Text
  -> Int
  -> IO Bool
checkRateLimit limiter now key limit =
  atomically $ do
    windows <- readTVar $ rlRateWindows limiter
    let activeWindows =
          Map.filter
            (\window -> diffUTCTime now (rwStartedAt window) < rateWindowSeconds)
            windows
        current =
          case Map.lookup key activeWindows of
            Just window -> window
            _ -> RateWindow now 0
    if rwCount current >= limit
      then pure False
      else do
        let updated = current {rwCount = rwCount current + 1}
        writeTVar (rlRateWindows limiter) $ Map.insert key updated activeWindows
        pure True

rateWindowSeconds :: NominalDiffTime
rateWindowSeconds = 60

orderSubmissionDeadlineForCalls :: [SmartCall] -> Either ProxyFailure (Maybe Integer)
orderSubmissionDeadlineForCalls calls = do
  deadlines <- traverse orderDeadline calls
  pure $ case [deadline | Just deadline <- deadlines] of
    [] -> Nothing
    values -> Just $ minimum values
 where
  orderDeadline call
    | BS.take 4 bytes == selectorCommitOrder = Just . bytesToInteger . (!! 6) <$> fixedWords selectorCommitOrder 19 bytes
    | BS.take 4 bytes == selectorProtectedOpen = Just . bytesToInteger . (!! 6) <$> fixedWords selectorProtectedOpen 25 bytes
    | BS.take 4 bytes == selectorCancelProtectionAndClose = Just . bytesToInteger . (!! 7) <$> fixedWords selectorCancelProtectionAndClose 20 bytes
    | BS.take 4 bytes == selectorReceiveWithAuthorization = Just . bytesToInteger . (!! 4) <$> fixedWords selectorReceiveWithAuthorization 9 bytes
    | otherwise = pure Nothing
   where
    bytes = smartCallData call

capSponsorshipDeadlineForCalls :: Integer -> [SmartCall] -> Either ProxyFailure Integer
capSponsorshipDeadlineForCalls sponsorshipExpiry calls = do
  deadline <- orderSubmissionDeadlineForCalls calls
  pure $ maybe sponsorshipExpiry (min sponsorshipExpiry) deadline

validateSubmissionHeadroomForCalls :: Integer -> Integer -> [SmartCall] -> Either ProxyFailure ()
validateSubmissionHeadroomForCalls now sponsorshipExpiry calls = do
  effective <- capSponsorshipDeadlineForCalls sponsorshipExpiry calls
  unless (effective - now >= 30) $
    Left $
      ProxyFailure
        status400
        (-32001)
        "Approval finished too late; this request was not forwarded. Check recovery for any earlier submission."
        "DEADLINE_TOO_CLOSE"
        False
        Nothing
        Nothing

validateActionSequenceWithProtection
  :: Bool
  -> Config
  -> Text
  -> Text
  -> [SmartCall]
  -> Either ProxyFailure ()
validateActionSequenceWithProtection protectionCommitsEnabled cfg sender owner calls = do
  unless
    ( all
        isJust
        [ approvedConfigAddress $ cfgPerpsSettlementToken cfg
        , approvedConfigAddress $ cfgPerpsMarginClearinghouse cfg
        , approvedConfigAddress $ cfgPerpsOrderRouter cfg
        , approvedConfigAddress $ cfgPerpsCfdEngine cfg
        ]
    )
    $ Left $
      unavailable "SPONSOR_UNAVAILABLE" "Managed sponsorship contract configuration is invalid"
  unless (all ((== 0) . smartCallValue) calls) $
    Left $ policyDenied "Sponsored calls must send zero native value"
  case calls of
    [authorization, approval, deposit]
      | smartCallTarget authorization == settlementToken
          && smartCallTarget approval == settlementToken
          && smartCallTarget deposit == clearinghouse ->
          validateAuthorizedDeposit authorization approval deposit
    [first, second]
      | smartCallTarget first == settlementToken
          && smartCallTarget second == clearinghouse ->
          validateDeposit first second
      | smartCallTarget first == clearinghouse
          && smartCallTarget second == settlementToken ->
          validateWithdrawal first second
      | otherwise ->
          Left $ policyDenied "The two-call sequence is not an approved Plether action"
    [single] -> validateSingle single
    _ -> Left $ policyDenied "The call sequence is not an approved Plether action"
 where
  settlementToken = normalizedConfigAddress $ cfgPerpsSettlementToken cfg
  clearinghouse = normalizedConfigAddress $ cfgPerpsMarginClearinghouse cfg
  router = normalizedConfigAddress $ cfgPerpsOrderRouter cfg
  engine = normalizedConfigAddress $ cfgPerpsCfdEngine cfg
  protectionBook = T.toLower Manifest.positionProtectionBookAddress

  validateAuthorizedDeposit authorization approval deposit = do
    unless
      ( smartCallTarget authorization == settlementToken
          && smartCallTarget approval == settlementToken
          && smartCallTarget deposit == clearinghouse
      )
      $ Left $ policyDenied "Authorized deposit targets are not approved"
    words' <- fixedWords selectorReceiveWithAuthorization 9 (smartCallData authorization)
    case words' of
      [fromWord, toWord, valueWord, validAfterWord, validBeforeWord, _nonceWord, vWord, rWord, sWord] -> do
        fromAddr <- decodeAddressWord fromWord
        toAddr <- decodeAddressWord toWord
        let authorizedAmount = bytesToInteger valueWord
            validAfter = bytesToInteger validAfterWord
            validBefore = bytesToInteger validBeforeWord
            v = bytesToInteger vWord
            s = bytesToInteger sWord
        unless (BS.all (== 0) (BS.take 31 vWord) && (v == 27 || v == 28)) $
          Left $ policyDenied "Authorized deposit signature recovery id is invalid"
        unless (not (BS.all (== 0) rWord) && s > 0 && s <= secp256k1HalfOrder) $
          Left $ policyDenied "Authorized deposit signature is invalid"
        unless (fromAddr == owner && toAddr == sender) $
          Left $ policyDenied "Authorized deposit must transfer from the verified owner to the Trading Account"
        unless (authorizedAmount > 0 && validAfter < validBefore) $
          Left $ policyDenied "Authorized deposit amount or validity window is invalid"
        (spender, approvedAmount) <-
          decodeAddressUintCall selectorApprove (smartCallData approval)
        depositedAmount <-
          decodeUintCall selectorDepositMargin (smartCallData deposit)
        unless
          ( spender == clearinghouse
              && approvedAmount == authorizedAmount
              && depositedAmount == authorizedAmount
          )
          $ Left $ policyDenied "Authorized deposit, approval, and margin amounts must match"
      _ -> Left $ policyDenied "Authorized deposit calldata shape is invalid"

  validateDeposit approval deposit = do
    unless
      (smartCallTarget approval == settlementToken && smartCallTarget deposit == clearinghouse)
      $ Left $ policyDenied "Deposit targets are not approved"
    (spender, approvedAmount) <-
      decodeAddressUintCall selectorApprove (smartCallData approval)
    depositedAmount <-
      decodeUintCall selectorDepositMargin (smartCallData deposit)
    unless
      (spender == clearinghouse && approvedAmount > 0 && approvedAmount == depositedAmount)
      $ Left $ policyDenied "Deposit approval and margin amount must match"

  validateWithdrawal withdrawal transfer = do
    unless
      (smartCallTarget withdrawal == clearinghouse && smartCallTarget transfer == settlementToken)
      $ Left $ policyDenied "Withdrawal targets are not approved"
    withdrawnAmount <-
      decodeUintCall selectorWithdrawMargin (smartCallData withdrawal)
    (recipient, transferredAmount) <-
      decodeAddressUintCall selectorTransfer (smartCallData transfer)
    unless
      ( recipient == owner
          && withdrawnAmount > 0
          && withdrawnAmount == transferredAmount
      )
      $ Left $ policyDenied "Withdrawal must transfer the same amount to the verified owner"

  validateSingle single
    | smartCallTarget single == protectionBook =
        validateProtectionCall $ smartCallData single
    | smartCallTarget single == router =
        validateOrder $ smartCallData single
    | smartCallTarget single == engine =
        validateEngineCall $ smartCallData single
    | otherwise =
        Left $ policyDenied "Single-call action target is not approved"

  validateOrder dataBytes = do
    words' <- fixedWords selectorCommitOrder 19 dataBytes
    case words' of
      [ clientOrderIdWord
        , sideWord
        , sizeDeltaWord
        , marginDeltaWord
        , targetPriceWord
        , closeWordBytes
        , submitByWord
        , executionWindowSecondsWord
        , allowedExecutionModesWord
        , expectedConfigHashWord
        , _maxExecutionBountyWord
        , _maxExecutionNotionalWord
        , _maxGrossAccountDebitWord
        , _maxActionChargeWord
        , _maxExplicitFeesWord
        , _maxPostPositionSizeWord
        , _minPostSettlementBalanceWord
        , _minPostPositionEquityWord
        , maxPostLeverageWord
        ] -> do
        let side = bytesToInteger sideWord
            sizeDelta = bytesToInteger sizeDeltaWord
            marginDelta = bytesToInteger marginDeltaWord
            targetPrice = bytesToInteger targetPriceWord
            closeWord = bytesToInteger closeWordBytes
            submitBy = bytesToInteger submitByWord
            executionWindowSeconds = bytesToInteger executionWindowSecondsWord
            allowedExecutionModes = bytesToInteger allowedExecutionModesWord
            maxPostLeverageBps = bytesToInteger maxPostLeverageWord
        unless
          ( not (BS.all (== 0) clientOrderIdWord)
              && BS.take 8 clientOrderIdWord /= reservedClientOrderPrefix
              && (side == 0 || side == 1)
              && sizeDelta > 0
              && targetPrice > 0
              && (closeWord == 0 || closeWord == 1)
              && submitBy > 0
              && executionWindowSeconds > 0
              && executionWindowSeconds <= 3600
              && submitBy <= maxUint64
              && allowedExecutionModes `elem` [1, 2, 4]
              && not (BS.all (== 0) expectedConfigHashWord)
              && maxPostLeverageBps > 0
              && maxPostLeverageBps <= maxUint32
          )
          $ Left $ policyDenied "Order arguments are invalid"
        when (closeWord == 1 && marginDelta /= 0) $
          Left $ policyDenied "Close orders must have zero margin delta"
      _ -> Left $ policyDenied "Order calldata shape is invalid"

  validateProtectionCall dataBytes
    | BS.take 4 dataBytes == decodeSelector "6f45144a" = do
        protectionId <- decodeUintCall (decodeSelector "6f45144a") dataBytes
        unless (protectionId > 0 && protectionId <= maxUint64) $
          Left $ policyDenied "Protection ID is invalid"
    | BS.take 4 dataBytes == selectorCancelProtectionAndClose = do
        words' <- fixedWords selectorCancelProtectionAndClose 20 dataBytes
        case words' of
          (idWord : orderWords) -> do
            let protectionId = bytesToInteger idWord
            unless (protectionId > 0 && protectionId <= maxUint64) $
              Left $ policyDenied "Protection ID is invalid"
            validateOrder $ selectorCommitOrder <> BS.concat orderWords
            unless (bytesToInteger (orderWords !! 5) == 1) $
              Left $ policyDenied "Protection cancellation and close must close a position"
            unless (bytesToInteger (orderWords !! 16) == 0) $
              Left $ policyDenied "Protection cancellation and close requires a zero settlement balance floor"
          _ -> Left $ policyDenied "Protection calldata shape is invalid"
    | otherwise = do
        unless protectionCommitsEnabled $
          Left $ policyDenied "New protection sponsorship is disabled"
        case BS.take 4 dataBytes of
          sel | sel == decodeSelector "bc2651ff" -> do
            words' <- fixedWords sel 6 dataBytes
            validateTriggers words'
          sel | sel == decodeSelector "168e3f33" -> do
            words' <- fixedWords sel 7 dataBytes
            case words' of
              [idWord, tp, sl, maxNotional, maxDebit, maxActionCharge, maxFees] -> do
                unless (bytesToInteger idWord > 0 && bytesToInteger idWord <= maxUint64) $
                  Left $ policyDenied "Protection ID is invalid"
                validateTriggers [tp, sl, maxNotional, maxDebit, maxActionCharge, maxFees]
              _ -> Left $ policyDenied "Protection calldata shape is invalid"
          sel | sel == selectorProtectedOpen -> do
            words' <- fixedWords sel 25 dataBytes
            validateOrder $ selectorCommitOrder <> BS.concat (take 19 words')
            unless (bytesToInteger (words' !! 5) == 0) $
              Left $ policyDenied "Protected orders must open a position"
            validateTriggers $ drop 19 words'
          _ -> Left $ policyDenied "Protection selector is not approved"

  validateTriggers [tp, sl, _, _, _, _] =
    unless (bytesToInteger tp > 0 || bytesToInteger sl > 0) $
      Left $ policyDenied "At least one protection trigger is required"
  validateTriggers _ = Left $ policyDenied "Protection calldata shape is invalid"

  validateEngineCall dataBytes
    | BS.take 4 dataBytes == selectorAddMargin = do
        (account, amount) <- decodeAddressUintCall selectorAddMargin dataBytes
        unless (account == sender && amount > 0) $
          Left $ policyDenied "addMargin account must equal the Trading Account"
    | BS.take 4 dataBytes == selectorSettleTraderClaim = do
        account <- decodeAddressCall selectorSettleTraderClaim dataBytes
        unless (account == sender) $
          Left $ policyDenied "claim account must equal the Trading Account"
    | otherwise =
        Left $ policyDenied "CFD engine selector is not approved"

readBoundedRequestBody
  :: Int
  -> Wai.Request
  -> IO (Either () LBS.ByteString)
readBoundedRequestBody maxBytes request' = go 0 []
 where
  go total chunks = do
    chunk <- Wai.getRequestBodyChunk request'
    if BS.null chunk
      then pure $ Right $ LBS.fromChunks $ reverse chunks
      else do
        let nextTotal = total + BS.length chunk
        if nextTotal > maxBytes
          then pure $ Left ()
          else go nextTotal (chunk : chunks)

validateClientIp :: Text -> Maybe Text
validateClientIp raw =
  let value = T.strip raw
      validChar char =
        (char >= '0' && char <= '9')
          || (char >= 'a' && char <= 'f')
          || (char >= 'A' && char <= 'F')
          || char == '.'
          || char == ':'
   in if T.null value
        || T.length value > 45
        || T.any (not . validChar) value
        then Nothing
        else Just $ T.toLower value

constantTimeTextEq :: Text -> Text -> Bool
constantTimeTextEq expected supplied =
  constEq (TE.encodeUtf8 expected) (TE.encodeUtf8 supplied)

respondFailure :: Value -> ProxyFailure -> ActionM ()
respondFailure requestId failure = do
  let reason = pfReason failure
      expected =
        reason
          `elem` [ "POLICY_DENIED"
                 , "EXECUTION_GAS_CAP_EXCEEDED"
                 , "ACCOUNT_NOT_TRUSTED"
                 , "ACCOUNT_DEPLOYMENT_PENDING"
                 , "RATE_LIMITED"
                 , "PAYMASTER_PAUSED"
                 , "SPONSOR_BUDGET_EXCEEDED"
                 , "INVALID_REQUEST"
                 , "PROXY_AUTH_FAILED"
                 , "PREPARATION_DISABLED"
                 , "PREPARATION_EXPIRED"
                 , "PREPARATION_BUSY"
                 ]
      stage
        | "BUDGET" `T.isInfixOf` reason || reason == "POLICY_DENIED" = "authorization"
        | "SIMULATION" `T.isInfixOf` reason || reason == "EXECUTION_GAS_CAP_EXCEEDED" = "estimation"
        | "SIGN" `T.isInfixOf` reason = "signing"
        | "DATABASE" `T.isInfixOf` reason || "LEASE" `T.isInfixOf` reason = "persistence"
        | otherwise = "gateway" :: Text
      logger = if expected then logWarn else logError
  let diagLogFields =
        [field "contract_error" err | Just err <- [pfContractError failure]]
          <> [field "revert_selector" sel | Just sel <- [pfRevertSelector failure]]
          <> if isJust (pfContractError failure) || isJust (pfRevertSelector failure)
            then [field "revert_source" ("simulation" :: Text), field "onchain_included" False]
            else []
      diagJsonFields =
        ["contractError" .= err | Just err <- [pfContractError failure]]
          <> ["revertSelector" .= sel | Just sel <- [pfRevertSelector failure]]
  liftIO $
    logger
      "aa_request_failed"
      "AA request did not complete"
      ( [ field "reason_code" reason
        , field "stage" stage
        , field "outcome" (if expected then "rejected" else "failure" :: Text)
        ]
          <> diagLogFields
      )
  setHeader "Content-Type" "application/json"
  setHeader "Cache-Control" "no-store"
  status $ pfStatus failure
  json $
    object
      [ "jsonrpc" .= ("2.0" :: Text)
      , "id" .= requestId
      , "error"
          .= object
            [ "code" .= pfCode failure
            , "message" .= pfMessage failure
            , "data"
                .= object
                  ( [ "reason" .= pfReason failure
                    , "retryable" .= pfRetryable failure
                    ]
                      <> diagJsonFields
                  )
            ]
      ]

invalidRequest :: Text -> ProxyFailure
invalidRequest message =
  ProxyFailure status400 (-32600) message "INVALID_REQUEST" False Nothing Nothing

invalidParams :: Text -> ProxyFailure
invalidParams message =
  ProxyFailure status200 (-32602) message "POLICY_DENIED" False Nothing Nothing

policyDenied :: Text -> ProxyFailure
policyDenied message =
  ProxyFailure status200 (-32501) message "POLICY_DENIED" False Nothing Nothing

executionGasCapExceeded :: Text -> ProxyFailure
executionGasCapExceeded message =
  ProxyFailure status200 (-32501) message "EXECUTION_GAS_CAP_EXCEEDED" False Nothing Nothing

unavailable :: Text -> Text -> ProxyFailure
unavailable reason message =
  ProxyFailure status200 (-32002) message reason True Nothing Nothing

rateLimited :: ProxyFailure
rateLimited =
  ProxyFailure status200 (-32005) "Rate limit exceeded" "RATE_LIMITED" True Nothing Nothing

normalizeAddress :: Text -> Maybe Text
normalizeAddress raw =
  let value = T.toLower $ T.strip raw
      hexPart = T.drop 2 value
   in if T.isPrefixOf "0x" value
        && T.length hexPart == 40
        && T.all isHexChar hexPart
        then Just value
        else Nothing

normalizedConfigAddress :: Text -> Text
normalizedConfigAddress = maybe zeroAddress id . normalizeAddress

approvedConfigAddress :: Text -> Maybe Text
approvedConfigAddress raw = do
  addr <- normalizeAddress raw
  if addr == zeroAddress then Nothing else Just addr

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"

isHexChar :: Char -> Bool
isHexChar char =
  (char >= '0' && char <= '9')
    || (char >= 'a' && char <= 'f')
    || (char >= 'A' && char <= 'F')

wordAt :: ByteString -> Int -> Either ProxyFailure ByteString
wordAt bytes offset
  | offset < 0 || offset + 32 > BS.length bytes =
      Left $ policyDenied "ABI word is truncated"
  | otherwise = Right $ BS.take 32 $ BS.drop offset bytes

decodeAddressWord :: ByteString -> Either ProxyFailure Text
decodeAddressWord word
  | BS.length word /= 32 || BS.any (/= 0) (BS.take 12 word) =
      Left $ policyDenied "ABI address word is not canonical"
  | otherwise =
      Right $ "0x" <> TE.decodeUtf8 (B16.encode $ BS.drop 12 word)

fixedWords
  :: ByteString
  -> Int
  -> ByteString
  -> Either ProxyFailure [ByteString]
fixedWords expectedSelector count calldata = do
  unless (BS.length calldata == 4 + count * 32 && BS.take 4 calldata == expectedSelector) $
    Left $ policyDenied "Nested calldata selector or length is not approved"
  traverse
    (\index -> wordAt (BS.drop 4 calldata) $ index * 32)
    [0 .. count - 1]

decodeUintCall :: ByteString -> ByteString -> Either ProxyFailure Integer
decodeUintCall expectedSelector calldata = do
  words' <- fixedWords expectedSelector 1 calldata
  case words' of
    [amountWord] -> pure $ bytesToInteger amountWord
    _ -> Left $ policyDenied "Nested calldata shape is invalid"

decodeAddressCall :: ByteString -> ByteString -> Either ProxyFailure Text
decodeAddressCall expectedSelector calldata = do
  words' <- fixedWords expectedSelector 1 calldata
  case words' of
    [addressWord] -> decodeAddressWord addressWord
    _ -> Left $ policyDenied "Nested calldata shape is invalid"

decodeAddressUintCall
  :: ByteString
  -> ByteString
  -> Either ProxyFailure (Text, Integer)
decodeAddressUintCall expectedSelector calldata = do
  words' <- fixedWords expectedSelector 2 calldata
  case words' of
    [addressWord, amountWord] -> do
      addr <- decodeAddressWord addressWord
      pure (addr, bytesToInteger amountWord)
    _ -> Left $ policyDenied "Nested calldata shape is invalid"

bytesToInteger :: ByteString -> Integer
bytesToInteger = BS.foldl' (\total byte -> total * 256 + fromIntegral byte) 0

selectorApprove :: ByteString
selectorApprove = decodeSelector "095ea7b3"

selectorReceiveWithAuthorization :: ByteString
selectorReceiveWithAuthorization = decodeSelector "ef55bec6"

selectorTransfer :: ByteString
selectorTransfer = decodeSelector "a9059cbb"

selectorDepositMargin :: ByteString
selectorDepositMargin = decodeSelector "19bd1776"

selectorWithdrawMargin :: ByteString
selectorWithdrawMargin = decodeSelector "0cea7534"

selectorCommitOrder :: ByteString
selectorCommitOrder = decodeSelector "e4275866"

selectorProtectedOpen :: ByteString
selectorProtectedOpen = decodeSelector "56f750f0"

selectorCancelProtectionAndClose :: ByteString
selectorCancelProtectionAndClose = decodeSelector "e92fd7a6"

selectorAddMargin :: ByteString
selectorAddMargin = decodeSelector "cf70cb69"

selectorSettleTraderClaim :: ByteString
selectorSettleTraderClaim = decodeSelector "258b1605"

reservedClientOrderPrefix :: ByteString
reservedClientOrderPrefix = decodeSelector "504c455448455221"

maxUint64 :: Integer
maxUint64 = 18446744073709551615

maxUint32 :: Integer
maxUint32 = 4294967295

secp256k1HalfOrder :: Integer
secp256k1HalfOrder = 0x7fffffffffffffffffffffffffffffff5d576e7357a4501ddfe92f46681b20a0

decodeSelector :: ByteString -> ByteString
decodeSelector value =
  case B16.decode value of
    Right bytes -> bytes
    Left _ -> BS.empty
