{-# LANGUAGE OverloadedStrings #-}

-- | Closed, ABI-derived decoder for Perps, ERC-20, and Solidity contract revert
-- payloads. Never echoes arbitrary upstream strings or calldata.
module Plether.AA.ContractErrors
  ( DecodedContractError (..)
  , decodeContractRevertBytes
  , decodeContractRevertHex
  , extractRevertHexFromAltoMessage
  , extractRevertSelectorHex
  , explainContractErrorName
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.Char (isAlphaNum, isLower, isUpper, toLower)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Plether.AA.ContractErrorsGenerated (generatedProtocolErrors)
import Plether.Ethereum.Abi (decodeUint256, selector)

data DecodedContractError = DecodedContractError
  { dceErrorName :: Text
  , dceSelector :: Text
  , dceReasonCode :: Text
  , dceMessage :: Text
  }
  deriving stock (Eq, Show)

data ErrorSpec = ErrorSpec
  { esName :: Text
  , esReasonCode :: Text
  , esMessage :: Text
  }

-- | Extract a canonical 0x-prefixed hex revert payload from an Alto JSON-RPC
-- error message such as "UserOperation reverted during simulation with reason: 0x...".
extractRevertHexFromAltoMessage :: Text -> Maybe Text
extractRevertHexFromAltoMessage msg =
  let prefix = "UserOperation reverted during simulation with reason: "
   in case T.stripPrefix prefix msg of
        Just rest ->
          let token = T.takeWhile isHexChar $ T.strip rest
           in if isValidRevertHex token then Just (T.toLower token) else Nothing
        Nothing -> Nothing
 where
  isHexChar c =
    c == 'x'
      || c == 'X'
      || (c >= '0' && c <= '9')
      || (c >= 'a' && c <= 'f')
      || (c >= 'A' && c <= 'F')

-- | Extract the normalized 4-byte selector (10 chars: "0x" + 8 lowercase hex)
-- from a validated hex revert payload.
extractRevertSelectorHex :: Text -> Maybe Text
extractRevertSelectorHex raw =
  let normalized = T.toLower (T.strip raw)
   in if isValidRevertHex normalized
        then Just (T.take 10 normalized)
        else Nothing

decodeContractRevertHex :: Text -> Maybe DecodedContractError
decodeContractRevertHex raw = do
  let normalized = T.toLower (T.strip raw)
  if not (isValidRevertHex normalized)
    then Nothing
    else case B16.decode (TE.encodeUtf8 (T.drop 2 normalized)) of
      Right bytes -> decodeContractRevertBytes bytes
      Left _ -> Nothing

decodeContractRevertBytes :: ByteString -> Maybe DecodedContractError
decodeContractRevertBytes bytes
  | BS.length bytes < 4 = Nothing
  | otherwise =
      let selBytes = BS.take 4 bytes
          selHex = "0x" <> TE.decodeUtf8 (B16.encode selBytes)
          payload = BS.drop 4 bytes
       in case Map.lookup selBytes specialDecoders of
            Just decoder -> decoder selHex payload
            Nothing -> case Map.lookup selBytes staticRegistry of
              Just spec ->
                Just
                  DecodedContractError
                    { dceErrorName = esName spec
                    , dceSelector = selHex
                    , dceReasonCode = esReasonCode spec
                    , dceMessage = esMessage spec
                    }
              Nothing -> Nothing

explainContractErrorName :: Text -> Maybe Text
explainContractErrorName name = Map.lookup name messageByName

isValidRevertHex :: Text -> Bool
isValidRevertHex txt =
  T.isPrefixOf "0x" txt
    && T.length txt >= 10
    && T.length txt <= 4098
    && even (T.length txt)
    && T.all isHexDigit (T.drop 2 txt)
 where
  isHexDigit c =
    (c >= '0' && c <= '9')
      || (c >= 'a' && c <= 'f')
      || (c >= 'A' && c <= 'F')

-- | Parameterized error decoders that inspect ABI-encoded words safely.
specialDecoders :: Map.Map ByteString (Text -> ByteString -> Maybe DecodedContractError)
specialDecoders =
  Map.fromList
    [ (selector "OrderRouter__PredictableOpenInvalid(uint8)", decodePredictableOpenInvalid)
    , (selector "OrderRouter__CommitValidation(uint8)", decodeCommitValidation)
    , (selector "CfdOrderPolicyEvaluator__ConstraintViolation(uint8,uint256,uint256)", decodeConstraintViolation)
    , (selector "CfdEngine__TypedOrderFailure(uint8,uint8,bool)", decodeTypedOrderFailure)
    , (selector "Panic(uint256)", decodePanic)
    ]

decodePredictableOpenInvalid :: Text -> ByteString -> Maybe DecodedContractError
decodePredictableOpenInvalid selHex payload
  | BS.length payload /= 32 =
      Just $ DecodedContractError "OrderRouter__PredictableOpenInvalid" selHex "SIMULATION_FAILED"
        "This open order is invalid right now. Refresh account state and review the action."
  | otherwise =
      let code = decodeUint256 payload
          (reasonCode, msg) = case code of
            1 -> ("MUST_CLOSE_OPPOSING", "Close your existing position before opening one in the opposite direction. Refresh account state and review the action.")
            2 -> ("SIMULATION_FAILED", "The market is degraded, so new risk cannot be opened right now.")
            3 -> ("SIMULATION_FAILED", "The resulting position would be below the minimum size.")
            4 -> ("SIMULATION_FAILED", "Market skew is too high for this side right now.")
            5 -> ("SIMULATION_FAILED", "Fees and price impact would drain the margin for this order.")
            6 -> ("SIMULATION_FAILED", "Initial margin is too low for this order. Lower leverage or reduce size.")
            7 -> ("SIMULATION_FAILED", "The LP pool does not have enough solvency buffer for this order.")
            8 -> ("SIMULATION_FAILED", "Order size must use 100 plDXY increments. Adjust the exposure and try again.")
            9 -> ("SIMULATION_FAILED", "The order margin cannot fund the required liquidation reserve. Lower leverage or reduce size.")
            10 -> ("SIMULATION_FAILED", "The order cannot fully fund the required VPI rebate reserve. Reduce size or try again later.")
            _ -> ("SIMULATION_FAILED", "This open order is invalid right now. Refresh account state and review the action.")
       in Just $ DecodedContractError "OrderRouter__PredictableOpenInvalid" selHex reasonCode msg

decodeCommitValidation :: Text -> ByteString -> Maybe DecodedContractError
decodeCommitValidation selHex payload =
  let msg = case if BS.length payload >= 32 then Just (decodeUint256 (BS.take 32 payload)) else Nothing of
        Just 11 -> "Order size is below the minimum executable size."
        _ -> "Order commit failed validation. Refresh account state and review the order."
   in Just $ DecodedContractError "OrderRouter__CommitValidation" selHex "SIMULATION_FAILED" msg

decodeConstraintViolation :: Text -> ByteString -> Maybe DecodedContractError
decodeConstraintViolation selHex payload =
  let label = case if BS.length payload >= 32 then Just (decodeUint256 (BS.take 32 payload)) else Nothing of
        Just 1 -> "execution bounty"
        Just 2 -> "execution notional"
        Just 3 -> "gross account debit"
        Just 4 -> "action charge"
        Just 5 -> "explicit fees"
        Just 6 -> "post-position size"
        Just 7 -> "USDG balance after settlement"
        Just 8 -> "post-position equity"
        Just 9 -> "post-position leverage"
        _ -> "financial protection"
   in Just $
        DecodedContractError
          "CfdOrderPolicyEvaluator__ConstraintViolation"
          selHex
          "SIMULATION_FAILED"
          ("Execution would violate the reviewed " <> label <> " bound. Review a fresh order.")

decodeTypedOrderFailure :: Text -> ByteString -> Maybe DecodedContractError
decodeTypedOrderFailure selHex payload
  | BS.length payload < 96 =
      Just $ DecodedContractError "CfdEngine__TypedOrderFailure" selHex "SIMULATION_FAILED"
        "The engine rejected this order. Refresh account state and review the action."
  | otherwise =
      let code = decodeUint256 (BS.take 32 (BS.drop 32 payload))
          isClose = decodeUint256 (BS.take 32 (BS.drop 64 payload)) /= 0
          msg =
            if isClose
              then case code of
                1 -> "Reduce size is larger than the current position."
                2 -> "The remaining position would be too small. Reduce less or close the full position."
                3 -> "Order size must use 100 plDXY increments. Adjust the exposure and try again."
                4 -> "This partial close would leave the position underwater. Reduce less or close the full position."
                5 -> "The position's required VPI rebate reserve is underfunded. Refresh and try again."
                _ -> "The engine rejected this close order. Refresh account state and review again."
              else case code of
                1 -> "You have an opposing position. Close it fully before opening this side."
                2 -> "The market is degraded, so new risk cannot be opened right now."
                3 -> "The resulting position would be below the minimum size."
                4 -> "Market skew is too high for this side right now."
                5 -> "Fees and price impact would drain the margin for this order."
                6 -> "Initial margin is too low for this order. Lower leverage or reduce size."
                7 -> "The LP pool does not have enough solvency buffer for this order."
                8 -> "Order size must use 100 plDXY increments. Adjust the exposure and try again."
                9 -> "The order margin cannot fund the required liquidation reserve. Lower leverage or reduce size."
                10 -> "The order cannot fully fund the required VPI rebate reserve. Reduce size or try again later."
                _ -> "The engine rejected this open order. Refresh account state and review again."
       in Just $ DecodedContractError "CfdEngine__TypedOrderFailure" selHex "SIMULATION_FAILED" msg

decodePanic :: Text -> ByteString -> Maybe DecodedContractError
decodePanic selHex payload =
  let code = if BS.length payload >= 32 then decodeUint256 (BS.take 32 payload) else 0
      (name, msg) =
        if code == 17
          then ("arithmetic_panic", "The protocol hit an internal arithmetic error. Refresh account activity before retrying.")
          else ("solidity_panic", "The protocol hit an internal error. Refresh account activity before retrying.")
   in Just $ DecodedContractError name selHex "SIMULATION_FAILED" msg

staticEntries :: [(Text, ErrorSpec)]
staticEntries =
  [ ("MarginClearinghouse__InsufficientFreeEquity()", ErrorSpec "MarginClearinghouse__InsufficientFreeEquity" "INSUFFICIENT_FREE_EQUITY" "Not enough available trading collateral. Reduce the order size or add collateral.")
  , ("OrderRouter__InsufficientFreeEquity()", ErrorSpec "OrderRouter__InsufficientFreeEquity" "INSUFFICIENT_FREE_EQUITY" "Not enough free margin. Remember that committed orders also reserve keeper bounty.")
  , ("OrderRouter__InvalidSubmitBy()", ErrorSpec "OrderRouter__InvalidSubmitBy" "INVALID_ORDER_DEADLINE" "The order deadline is invalid. Refresh the order and review it again.")
  , ("OrderRouter__InvalidExecutionWindow()", ErrorSpec "OrderRouter__InvalidExecutionWindow" "INVALID_ORDER_DEADLINE" "The reviewed order deadline expired or is outside the current maximum order age. Review a fresh order.")
  , ("CfdOrderPolicyEvaluator__SlippageToleranceTooTight(uint256,uint256)", ErrorSpec "CfdOrderPolicyEvaluator__SlippageToleranceTooTight" "SIMULATION_FAILED" "Max slippage is too tight against the protocol's on-chain mark price, which can differ from the live oracle quote. Increase max slippage above the current setting or refresh the review and try again.")
  , ("CfdOrderPolicyEvaluator__CommittedPolicyChanged(uint64)", ErrorSpec "CfdOrderPolicyEvaluator__CommittedPolicyChanged" "SIMULATION_FAILED" "Order policy settings changed after review. Refresh and review a fresh order.")
  , ("CfdOrderPolicyEvaluator__ExecutionModeDisallowed(uint8,uint8)", ErrorSpec "CfdOrderPolicyEvaluator__ExecutionModeDisallowed" "SIMULATION_FAILED" "The market regime changed after review. Review a fresh order for the current regime.")
  , ("CfdOrderPolicyEvaluator__InsufficientBountyBacking(uint256,uint256)", ErrorSpec "CfdOrderPolicyEvaluator__InsufficientBountyBacking" "SIMULATION_FAILED" "The protocol returned inconsistent execution-bounty accounting. Refresh the review; contact support if this persists.")
  , ("CfdOrderPolicyEvaluator__InvalidPlannerResult()", ErrorSpec "CfdOrderPolicyEvaluator__InvalidPlannerResult" "SIMULATION_FAILED" "The order could not be evaluated at the current market state. Refresh and review a fresh order.")
  , ("CfdOrderPolicyEvaluator__ReservationMismatch(uint64)", ErrorSpec "CfdOrderPolicyEvaluator__ReservationMismatch" "SIMULATION_FAILED" "Margin reservation did not match the order requirements. Refresh account state and review again.")
  , ("EnforcedPause()", ErrorSpec "EnforcedPause" "SIMULATION_FAILED" "The router is paused. Try again after the protocol is unpaused.")
  , ("MarginClearinghouse__ZeroAmount()", ErrorSpec "MarginClearinghouse__ZeroAmount" "SIMULATION_FAILED" "Amount must be greater than zero.")
  , ("MarginClearinghouse__InsufficientBalance()", ErrorSpec "MarginClearinghouse__InsufficientBalance" "SIMULATION_FAILED" "Your margin account balance is too low for this withdrawal.")
  , ("MarginClearinghouse__InsufficientAssetsForSettlement()", ErrorSpec "MarginClearinghouse__InsufficientAssetsForSettlement" "SIMULATION_FAILED" "The margin account does not have enough USDG.")
  , ("OrderRouter__ZeroSize()", ErrorSpec "OrderRouter__ZeroSize" "SIMULATION_FAILED" "Order size must be greater than zero.")
  , ("OrderRouter__InvalidSizeQuantum()", ErrorSpec "OrderRouter__InvalidSizeQuantum" "SIMULATION_FAILED" "Order size must use 100 plDXY increments. Adjust the exposure and try again.")
  , ("CfdMath__InvalidSizeQuantum()", ErrorSpec "CfdMath__InvalidSizeQuantum" "SIMULATION_FAILED" "Order size must use 100 plDXY increments. Adjust the exposure and try again.")
  , ("OrderRouter__ImpossibleExecutionRequest()", ErrorSpec "OrderRouter__ImpossibleExecutionRequest" "SIMULATION_FAILED" "The order request cannot satisfy its execution bounds at any valid price. Refresh and review a fresh order.")
  , ("OrderRouter__CloseWithPositiveMargin()", ErrorSpec "OrderRouter__CloseWithPositiveMargin" "SIMULATION_FAILED" "Close/reduce orders cannot add margin.")
  , ("OrderRouter__NoQueuedPosition()", ErrorSpec "OrderRouter__NoQueuedPosition" "SIMULATION_FAILED" "There is no queued or live position to reduce.")
  , ("OrderRouter__SideMismatch()", ErrorSpec "OrderRouter__SideMismatch" "SIMULATION_FAILED" "Reduce-only side does not match your current position.")
  , ("OrderRouter__SizeExceedsQueued()", ErrorSpec "OrderRouter__SizeExceedsQueued" "SIMULATION_FAILED" "Reduce size is larger than the current queued position.")
  , ("OrderRouter__TooManyPendingOrders()", ErrorSpec "OrderRouter__TooManyPendingOrders" "SIMULATION_FAILED" "You already have too many pending orders. Wait for one to execute or expire.")
  , ("OrderRouter__ZeroClientOrderId()", ErrorSpec "OrderRouter__ZeroClientOrderId" "SIMULATION_FAILED" "The order client ID is zero. Review the order again to generate a secure ID.")
  , ("OrderLifecycleBook__ZeroClientOrderId()", ErrorSpec "OrderLifecycleBook__ZeroClientOrderId" "SIMULATION_FAILED" "The order client ID is zero. Review the order again to generate a secure ID.")
  , ("OrderLifecycleBook__ClientIdDomainMismatch(bytes32,bool)", ErrorSpec "OrderLifecycleBook__ClientIdDomainMismatch" "SIMULATION_FAILED" "The order client ID uses a reserved prefix. Review the order again.")
  , ("OrderLifecycleBook__ClientIdConflict(address,bytes32,bytes32,bytes32)", ErrorSpec "OrderLifecycleBook__ClientIdConflict" "SIMULATION_FAILED" "Order integrity error: this client order ID is already bound to different trade fields.")
  , ("OrderLifecycleBook__ExecutionBountyAboveBound(uint256,uint256)", ErrorSpec "OrderLifecycleBook__ExecutionBountyAboveBound" "SIMULATION_FAILED" "The current execution bounty exceeds the reviewed order bounds. Review a fresh order.")
  , ("OrderLifecycleBook__CommitmentBoundExceeded(uint8,uint256,uint256)", ErrorSpec "OrderLifecycleBook__CommitmentBoundExceeded" "SIMULATION_FAILED" "Execution exceeded the reviewed order bounds. Refresh and review a fresh order.")
  , ("OrderLifecycleBook__OrderNotPending(uint64)", ErrorSpec "OrderLifecycleBook__OrderNotPending" "SIMULATION_FAILED" "This order is no longer pending. Refresh account state.")
  , ("OrderLifecycleBook__InvalidCommitmentEffects()", ErrorSpec "OrderLifecycleBook__InvalidCommitmentEffects" "SIMULATION_FAILED" "The order could not satisfy its reviewed execution bounds. Refresh and review again.")
  , ("OrderRouter__ZeroTargetPrice()", ErrorSpec "OrderRouter__ZeroTargetPrice" "SIMULATION_FAILED" "A bounded order requires a nonzero target price.")
  , ("OrderRouter__InvalidExecutionModeMask()", ErrorSpec "OrderRouter__InvalidExecutionModeMask" "SIMULATION_FAILED" "The reviewed execution regime is invalid. Review the order again.")
  , ("OrderRouter__ExecutionConfigMismatch(bytes32,bytes32)", ErrorSpec "OrderRouter__ExecutionConfigMismatch" "SIMULATION_FAILED" "Protocol configuration changed after review. Review a fresh order with the current configuration.")
  , ("OrderRouter__ZeroPostLeverageBound()", ErrorSpec "OrderRouter__ZeroPostLeverageBound" "SIMULATION_FAILED" "The reviewed order is missing its required leverage ceiling.")
  , ("OrderRouter__ExecutionBountyAboveGrossDebit(uint256,uint256)", ErrorSpec "OrderRouter__ExecutionBountyAboveGrossDebit" "SIMULATION_FAILED" "The current execution bounty exceeds the reviewed order bounds. Review a fresh order.")
  , ("OrderRouter__ProtectionActive()", ErrorSpec "OrderRouter__ProtectionActive" "SIMULATION_FAILED" "Active position protection blocks discretionary orders. Cancel or finalize the protection first.")
  , ("OrderRouter__ProtectionAlreadyActive()", ErrorSpec "OrderRouter__ProtectionAlreadyActive" "SIMULATION_FAILED" "Your position already has TP/SL. Refresh your position to edit its current triggers.")
  , ("OrderRouter__PendingOrdersExist()", ErrorSpec "OrderRouter__PendingOrdersExist" "SIMULATION_FAILED" "Wait for your pending orders to finish before adding TP/SL.")
  , ("OrderRouter__PositionChanged()", ErrorSpec "OrderRouter__PositionChanged" "SIMULATION_FAILED" "Your position changed. Refresh and review your TP/SL again.")
  , ("OrderRouter__ConditionalTriggerFrozen()", ErrorSpec "OrderRouter__ConditionalTriggerFrozen" "SIMULATION_FAILED" "TP/SL changes are unavailable while the market oracle is frozen. Wait for the market to reopen.")
  , ("OrderRouter__InvalidProtectionPrices()", ErrorSpec "OrderRouter__InvalidProtectionPrices" "SIMULATION_FAILED" "The trigger price is no longer valid against the current market. Review fresh TP/SL prices.")
  , ("OrderRouter__ProtectionTriggerAlreadyMet()", ErrorSpec "OrderRouter__ProtectionTriggerAlreadyMet" "SIMULATION_FAILED" "The trigger price is no longer valid against the current market. Review fresh TP/SL prices.")
  , ("OrderRouter__ProtectionNotFound()", ErrorSpec "OrderRouter__ProtectionNotFound" "SIMULATION_FAILED" "Protection state changed. Refresh the Protections tab before another action.")
  , ("OrderRouter__ProtectionNotArmed()", ErrorSpec "OrderRouter__ProtectionNotArmed" "SIMULATION_FAILED" "Protection state changed. Refresh the Protections tab before another action.")
  , ("OrderRouter__ProtectionMarkTooStale()", ErrorSpec "OrderRouter__ProtectionMarkTooStale" "SIMULATION_FAILED" "The cached market price is too old to create or edit TP/SL. Wait for a fresh update.")
  , ("OrderRouter__DegradedMode()", ErrorSpec "OrderRouter__DegradedMode" "SIMULATION_FAILED" "The market is degraded. New positions cannot be opened right now.")
  , ("OrderRouter__CloseOnlyWindow()", ErrorSpec "OrderRouter__CloseOnlyWindow" "SIMULATION_FAILED" "The market is close-only right now. You can reduce or close positions, but not open new risk.")
  , ("OrderRouter__NotInSeedLifecycle()", ErrorSpec "OrderRouter__NotInSeedLifecycle" "SIMULATION_FAILED" "The LP pool is still in seed lifecycle. Trading is not open yet.")
  , ("OrderRouter__VaultRiskBlocked()", ErrorSpec "OrderRouter__VaultRiskBlocked" "SIMULATION_FAILED" "The LP vault is blocking additional risk right now.")
  , ("OrderRouter__MarkPriceOutOfOrder()", ErrorSpec "OrderRouter__MarkPriceOutOfOrder" "SIMULATION_FAILED" "The oracle update is older than the stored mark. Refresh and retry.")
  , ("OrderRouter__MarkPriceUnavailable()", ErrorSpec "OrderRouter__MarkPriceUnavailable" "SIMULATION_FAILED" "The market price is temporarily unavailable. Wait a moment and try again.")
  , ("OrderRouter__NoOpenPosition()", ErrorSpec "OrderRouter__NoOpenPosition" "SIMULATION_FAILED" "There is no open position for this account.")
  , ("OrderRouter__NoOrdersToExecute()", ErrorSpec "OrderRouter__NoOrdersToExecute" "SIMULATION_FAILED" "This order is no longer pending. Refresh account state.")
  , ("OrderRouter__OrderNotPending()", ErrorSpec "OrderRouter__OrderNotPending" "SIMULATION_FAILED" "This order is no longer pending. Refresh account state.")
  , ("OrderRouter__OrderNotExpired()", ErrorSpec "OrderRouter__OrderNotExpired" "SIMULATION_FAILED" "This order has not expired yet and cannot be cleaned up.")
  , ("OrderRouter__NotCloseOrder()", ErrorSpec "OrderRouter__NotCloseOrder" "SIMULATION_FAILED" "This action requires a reduce or close order.")
  , ("OrderRouter__ProtectedCloseBountyNonzero(uint256)", ErrorSpec "OrderRouter__ProtectedCloseBountyNonzero" "SIMULATION_FAILED" "Protected close orders cannot include a separate execution bounty. Refresh and review again.")
  , ("OrderRouter__SettlementFloorFunding(uint64,uint256,uint256,uint256)", ErrorSpec "OrderRouter__SettlementFloorFunding" "SIMULATION_FAILED" "Deposits are temporarily paused during protocol settlement.")
  , ("OrderRouter__SettlementFloorWithdrawal(uint64,uint256,uint256,uint256)", ErrorSpec "OrderRouter__SettlementFloorWithdrawal" "SIMULATION_FAILED" "Withdrawals are temporarily paused during protocol settlement.")
  , ("OrderRouter__SettlementFloorOrderPending(uint64)", ErrorSpec "OrderRouter__SettlementFloorOrderPending" "SIMULATION_FAILED" "Wait for pending orders to finish during protocol settlement before continuing.")
  , ("OrderRouter__SettlementFloorUnsupported()", ErrorSpec "OrderRouter__SettlementFloorUnsupported" "SIMULATION_FAILED" "This action is unavailable during protocol settlement.")
  , ("OrderRouter__Unauthorized()", ErrorSpec "OrderRouter__Unauthorized" "SIMULATION_FAILED" "This wallet is not authorized for that router action.")
  , ("CfdEngine__PendingOrdersExist()", ErrorSpec "CfdEngine__PendingOrdersExist" "SIMULATION_FAILED" "Wait for pending orders to finish before settling your claim.")
  , ("CfdEngine__NotAccountOwner()", ErrorSpec "CfdEngine__NotAccountOwner" "SIMULATION_FAILED" "This wallet can only add margin to its own position.")
  , ("CfdEngine__DegradedMode()", ErrorSpec "CfdEngine__DegradedMode" "SIMULATION_FAILED" "The market is degraded, so new risk cannot be opened right now.")
  , ("CfdEngine__PositionTooSmall()", ErrorSpec "CfdEngine__PositionTooSmall" "SIMULATION_FAILED" "The resulting position would be below the minimum size.")
  , ("CfdEngine__InsufficientPoolLiquidity()", ErrorSpec "CfdEngine__InsufficientPoolLiquidity" "SIMULATION_FAILED" "The LP pool does not have enough solvency buffer for this order.")
  , ("CfdEngine__CloseSizeExceedsPosition()", ErrorSpec "CfdEngine__CloseSizeExceedsPosition" "SIMULATION_FAILED" "Reduce size is larger than the current position.")
  , ("CfdEngine__NoOpenPosition()", ErrorSpec "CfdEngine__NoOpenPosition" "SIMULATION_FAILED" "There is no open position for this account.")
  , ("CfdEngine__NoTraderClaim()", ErrorSpec "CfdEngine__NoTraderClaim" "SIMULATION_FAILED" "There is no settled claim available for this Trading Account.")
  , ("CfdEngine__WithdrawBlockedByOpenPosition()", ErrorSpec "CfdEngine__WithdrawBlockedByOpenPosition" "SIMULATION_FAILED" "Withdrawal is blocked while this account has an open position.")
  , ("CfdEngine__MarkPriceStale()", ErrorSpec "CfdEngine__MarkPriceStale" "SIMULATION_FAILED" "The engine mark price is stale. Refresh the oracle mark before committing.")
  , ("CfdEngine__MarkPriceOutOfOrder()", ErrorSpec "CfdEngine__MarkPriceOutOfOrder" "SIMULATION_FAILED" "The engine rejected an out-of-order mark price. Refresh and retry.")
  , ("CfdEngine__PartialCloseUnhealthy()", ErrorSpec "CfdEngine__PartialCloseUnhealthy" "SIMULATION_FAILED" "This partial close fails the position health check. Refresh the position and review again.")
  , ("CfdEngine__PartialCloseCarryUnfunded(uint256)", ErrorSpec "CfdEngine__PartialCloseCarryUnfunded" "SIMULATION_FAILED" "This partial close cannot cover accrued position carry. Reduce less, close the full position, or add margin.")
  , ("CfdEngine__PostOpSolvencyBreach()", ErrorSpec "CfdEngine__PostOpSolvencyBreach" "SIMULATION_FAILED" "This action would exceed liquidity pool solvency limits. Reduce size or try again later.")
  , ("CfdEngine__AccountingMutationInProgress()", ErrorSpec "CfdEngine__AccountingMutationInProgress" "SIMULATION_FAILED" "Protocol settlement is in progress. Wait a moment and try again.")
  , ("CfdEngine__InvalidCloseSizeQuantum()", ErrorSpec "CfdEngine__InvalidCloseSizeQuantum" "SIMULATION_FAILED" "Order size must use 100 plDXY increments. Adjust the exposure and try again.")
  , ("CfdEngine__ZeroAmount()", ErrorSpec "CfdEngine__ZeroAmount" "SIMULATION_FAILED" "Order size must be greater than zero.")
  , ("HousePool__DegradedMode()", ErrorSpec "HousePool__DegradedMode" "SIMULATION_FAILED" "The liquidity pool is in degraded mode. New positions cannot be opened right now.")
  , ("HousePool__OracleFrozen()", ErrorSpec "HousePool__OracleFrozen" "SIMULATION_FAILED" "The market oracle is currently frozen. Wait for the market to reopen.")
  , ("HousePool__MarkPriceStale()", ErrorSpec "HousePool__MarkPriceStale" "SIMULATION_FAILED" "The liquidity pool mark price is stale. Wait a moment and try again.")
  , ("HousePool__UnassignedAssetsUnderbacked()", ErrorSpec "HousePool__UnassignedAssetsUnderbacked" "SIMULATION_FAILED" "The pool cannot cover unassigned LP assets right now. Try again after the next settlement.")
  , ("HousePool__SeniorImpaired()", ErrorSpec "HousePool__SeniorImpaired" "SIMULATION_FAILED" "Senior vault impairment currently blocks this action.")
  , ("HousePool__TradingActivationNotReady()", ErrorSpec "HousePool__TradingActivationNotReady" "SIMULATION_FAILED" "Trading is not active yet.")
  , ("PletherOracle__BasketConfidenceTooWide(uint8,uint256,uint256,uint256)", ErrorSpec "PletherOracle__BasketConfidenceTooWide" "SIMULATION_FAILED" "Market price confidence is currently too wide for safe execution. Wait a moment and try again.")
  , ("PletherOracle__StalePrice(uint8,bytes32,uint256,uint256,uint256)", ErrorSpec "PletherOracle__StalePrice" "SIMULATION_FAILED" "Oracle price data expired before the transaction landed. Retry and confirm promptly.")
  , ("PletherOracle__PriceOutOfOrder(uint64,uint64)", ErrorSpec "PletherOracle__PriceOutOfOrder" "SIMULATION_FAILED" "The oracle update is older than the stored mark. Refresh and retry.")
  , ("PletherOracle__NoAcceptedBasket()", ErrorSpec "PletherOracle__NoAcceptedBasket" "SIMULATION_FAILED" "No fresh market price is available yet. Wait a moment and retry.")
  , ("PletherOracle__StoredFeedBehind(bytes32,uint256,uint256)", ErrorSpec "PletherOracle__StoredFeedBehind" "SIMULATION_FAILED" "The onchain price feed is catching up. Wait a moment and retry.")
  , ("PositionProtectionBook__BountyMismatch()", ErrorSpec "PositionProtectionBook__BountyMismatch" "SIMULATION_FAILED" "The TP/SL keeper reward changed. Refresh and review your TP/SL again.")
  , ("PositionProtectionBook__OracleMarkAhead()", ErrorSpec "PositionProtectionBook__OracleMarkAhead" "SIMULATION_FAILED" "The market price updated ahead of the protection check. Refresh and retry.")
  , ("ERC20InsufficientBalance(address,uint256,uint256)", ErrorSpec "ERC20InsufficientBalance" "SIMULATION_FAILED" "Not enough USDG balance to complete this transaction.")
  , ("ERC20InsufficientAllowance(address,uint256,uint256)", ErrorSpec "ERC20InsufficientAllowance" "SIMULATION_FAILED" "USDG spending allowance is too low. Approve and try again.")
  , ("SafeERC20FailedOperation(address)", ErrorSpec "SafeERC20FailedOperation" "SIMULATION_FAILED" "The USDG token transfer failed. Check your balance and allowance.")
  , ("ReentrancyGuardReentrantCall()", ErrorSpec "ReentrancyGuardReentrantCall" "SIMULATION_FAILED" "Another contract operation is already in progress. Try again.")
  ]

humanizeErrorName :: Text -> Text
humanizeErrorName name =
  let rawReason = case T.breakOn "__" name of
        (_, rest) | not (T.null rest) -> T.drop 2 rest
        _ -> name
      spaced = splitCamelWords rawReason
   in if T.null spaced
        then "The protocol contract rejected this transaction."
        else "The protocol contract rejected this transaction (" <> spaced <> ")."
 where
  splitCamelWords :: Text -> Text
  splitCamelWords =
    T.toLower
      . T.unwords
      . T.words
      . T.pack
      . go Nothing
      . T.unpack
  go _ [] = []
  go prev (c : cs)
    | c == '_' = ' ' : go Nothing cs
    | not (isAlphaNum c) = ' ' : go Nothing cs
    | otherwise =
        let nextIsLower = case cs of
              (n : _) -> isLower n
              [] -> False
            needSpace = case prev of
              Just p -> (isLower p && isUpper c) || (isUpper p && isUpper c && nextIsLower)
              Nothing -> False
            prefix = if needSpace then [' ', toLower c] else [toLower c]
         in prefix <> go (Just c) cs

generatedEntries :: [(ByteString, ErrorSpec)]
generatedEntries =
  [ ( selector sig
    , ErrorSpec
        { esName = errName
        , esReasonCode = "SIMULATION_FAILED"
        , esMessage = fromMaybe (humanizeErrorName errName) mDoc
        }
    )
  | (sig, errName, mDoc) <- generatedProtocolErrors
  ]

staticRegistry :: Map.Map ByteString ErrorSpec
staticRegistry =
  Map.union
    (Map.fromList [(selector sig, spec) | (sig, spec) <- staticEntries])
    (Map.fromList generatedEntries)

messageByName :: Map.Map Text Text
messageByName =
  Map.union
    ( Map.fromList $
        [(esName spec, esMessage spec) | (_, spec) <- staticEntries]
          <> [ ("OrderRouter__PredictableOpenInvalid", "This open order is invalid right now. Refresh account state and review the action.")
             , ("OrderRouter__CommitValidation", "Order commit failed validation. Refresh account state and review the order.")
             , ("CfdOrderPolicyEvaluator__ConstraintViolation", "Execution would violate a reviewed order protection bound. Review a fresh order.")
             , ("CfdEngine__TypedOrderFailure", "The engine rejected this order. Refresh account state and review the action.")
             , ("arithmetic_panic", "The protocol hit an internal arithmetic error. Refresh account activity before retrying.")
             , ("solidity_panic", "The protocol hit an internal error. Refresh account activity before retrying.")
             ]
    )
    (Map.fromList [(errName, fromMaybe (humanizeErrorName errName) mDoc) | (_, errName, mDoc) <- generatedProtocolErrors])
