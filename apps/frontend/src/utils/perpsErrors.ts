import { TRANSACTION_FAILURE_MESSAGES, classifyTransportOrRpcError, transactionErrorRecords, errorField, isTransactionFeeCapRejected, readableTransactionMessage } from './transactionFailure'
import { PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import { decodeErrorResult, parseAbi, type Hex } from 'viem'
import { PERPS_MAX_OPEN_QUOTER_ABI } from '../contracts/generated/perpsMaxOpenQuoter'
import {
  PERPS_MARGIN_CLEARINGHOUSE_ABI,
  PERPS_ORDER_ROUTER_ABI,
  PERPS_ORDER_LIFECYCLE_BOOK_ABI,
  PERPS_ORDER_POLICY_EVALUATOR_ABI,
  PERPS_CFD_ENGINE_ABI,
  PERPS_CFD_ENGINE_ACCOUNT_LENS_ABI,
  PERPS_CFD_ENGINE_LENS_ABI,
  PERPS_CFD_CLOSE_PREVIEW_ABI,
  PERPS_HOUSE_POOL_ABI,
  PERPS_PLETHER_ORACLE_ABI,
  PERPS_POSITION_PROTECTION_BOOK_ABI,
  TRANCHE_VAULT_READ_ABI,
} from '../contracts/abis'

type PerpsAction = 'approve' | 'fund' | 'deposit' | 'withdraw' | 'addPositionMargin' | 'settleClaim' | 'review' | 'commit' | 'execute' | 'protection'

export const COMMIT_UNDECODED_FALLBACK_MESSAGE = 'Commit reverted before creating an order, but the RPC did not return a contract error. Refresh account state and check pending orders, free margin, market state, and slippage.'

const STANDARD_CONTRACT_ERROR_ABI = parseAbi([
  'error ERC20InsufficientBalance(address sender, uint256 balance, uint256 needed)',
  'error ERC20InsufficientAllowance(address spender, uint256 allowance, uint256 needed)',
  'error SafeERC20FailedOperation(address token)',
  'error FailedOp(uint256 opIndex, string reason)',
  'error FailedOpWithRevert(uint256 opIndex, string reason, bytes inner)',
])

// Decode exactly the current compiled selectors, including errors bubbled by
// the Oracle, HousePool, protection Book, supplemental close preview, ERC-20,
// and EntryPoint v0.9.
const ALL_PERPS_ERROR_ABI = [
  ...PERPS_MARGIN_CLEARINGHOUSE_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_ROUTER_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_LIFECYCLE_BOOK_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_POLICY_EVALUATOR_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_ENGINE_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_ENGINE_ACCOUNT_LENS_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_ENGINE_LENS_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_CLOSE_PREVIEW_ABI.filter(item => item.type === 'error'),
  ...PERPS_HOUSE_POOL_ABI.filter(item => item.type === 'error'),
  ...TRANCHE_VAULT_READ_ABI.filter(item => item.type === 'error'),
  ...PERPS_PLETHER_ORACLE_ABI.filter(item => item.type === 'error'),
  ...PERPS_POSITION_PROTECTION_BOOK_ABI.filter(item => item.type === 'error'),
  ...PERPS_MAX_OPEN_QUOTER_ABI.filter(item => item.type === 'error'),
  ...STANDARD_CONTRACT_ERROR_ABI,
]

const INVALID_SIZE_QUANTUM_MESSAGE = 'Order size must use 100 PLXY increments. Adjust the exposure and try again.'

const OPEN_REVERT_MESSAGES: Partial<Record<number, string>> = {
  0: 'The order is valid.',
  1: 'You have an opposing position. Close it fully before opening this side.',
  2: 'The market is degraded, so new risk cannot be opened right now.',
  3: 'The resulting position would be below the minimum size.',
  4: 'Market skew is too high for this side right now.',
  5: 'Fees and price impact would drain the margin for this order.',
  6: 'Initial margin is too low for this order. Lower leverage or reduce size.',
  7: 'The LP pool does not have enough solvency buffer for this order.',
  8: INVALID_SIZE_QUANTUM_MESSAGE,
  9: 'The order margin cannot fund the required liquidation reserve. Lower leverage or reduce size.',
  10: 'The order cannot fully fund the required VPI rebate reserve. Reduce size or try again later.',
  11: 'Order size or value exceeds protocol numeric limits. Reduce order size and try again.',
}

const COMMIT_VALIDATION_MESSAGES: Partial<Record<number, string>> = {
  11: 'Order size is below the minimum executable size.',
  12: 'The protocol treasury account cannot commit trading orders.',
}

const CLOSE_REVERT_MESSAGES: Partial<Record<number, string>> = {
  0: 'The close order is valid.',
  1: 'Reduce size is larger than the current position.',
  2: 'The remaining position would be too small. Reduce less or close the full position.',
  3: INVALID_SIZE_QUANTUM_MESSAGE,
  4: 'This partial close would leave the position underwater. Reduce less or close the full position.',
  5: 'The position\'s required VPI rebate reserve is underfunded. Refresh and try again; contact support if this persists.',
}

const CLOSE_INVALID_REASON_MESSAGES: Partial<Record<number, string>> = {
  0: 'The close order is valid.',
  1: 'No current position to reduce or close.',
  2: 'Reduce size is invalid for the current position.',
  3: 'This partial close would leave the position underwater. Reduce less or close the full position.',
  4: 'The remaining position would be too small. Reduce less or close the full position.',
  5: INVALID_SIZE_QUANTUM_MESSAGE,
  6: 'The position\'s required VPI rebate reserve is underfunded. Refresh and try again; contact support if this persists.',
}

export const PERPS_ORDER_FAILURE_MESSAGES: Partial<Record<number, string>> = {
  0: 'The order expired before it could be revealed. Create a fresh order.',
  1: 'The market switched to close-only before execution.',
  2: 'Execution exceeded your slippage setting. Increase slippage or retry with a fresh order.',
  3: 'The engine hit an internal panic while settling this order.',
  4: 'The account was liquidated before this order executed.',
  5: 'The engine rejected the order during reveal.',
}

const V2_CONSTRAINT_LABELS: Partial<Record<number, string>> = {
  1: 'execution bounty',
  2: 'execution notional',
  3: 'gross account debit',
  4: 'action charge',
  5: 'explicit fees',
  6: 'post-position size',
  7: 'USDG balance after settlement',
  8: 'post-position equity',
  9: 'post-position leverage',
}

function errorProperty(record: object, key: string): unknown {
  try {
    return (record as Record<string, unknown>)[key]
  } catch {
    return undefined
  }
}

/** Follow error envelopes only, never request arguments or arbitrary hex metadata. */
function* errorRecords(error: unknown, causesFirst = true): Generator<object> {
  const seen = new Set<object>()
  function* visit(value: unknown, depth: number): Generator<object> {
    if (!value || typeof value !== 'object' || depth >= 8 || seen.has(value) || seen.size >= 64) return
    seen.add(value)
    if (!causesFirst) yield value
    for (const key of ['cause', 'error', 'originalError', 'data', 'raw']) {
      yield* visit(errorProperty(value, key), depth + 1)
    }
    if (causesFirst) yield value
  }
  yield* visit(error, 0)
}

function getNestedString(error: unknown, keys: string[]): string | undefined {
  for (const record of errorRecords(error, false)) {
    for (const key of keys) {
      const value = errorProperty(record, key)
      if (typeof value === 'string' && value) return value
    }
  }
}

export interface DecodedPerpsErrorDetails {
  readonly name?: string
  readonly args?: readonly unknown[]
  readonly selector?: Hex
  readonly revertString?: string
  readonly failedOpReason?: string
}

function isRevertHex(value: unknown): value is Hex {
  return typeof value === 'string' && /^0x(?:[a-fA-F0-9]{2}){4,}$/.test(value)
}

function decodeRevertData(value: unknown): DecodedPerpsErrorDetails | undefined {
  if (!isRevertHex(value)) return undefined
  const selector = value.slice(0, 10).toLowerCase() as Hex
  try {
    const decoded = decodeErrorResult({ abi: ALL_PERPS_ERROR_ABI, data: value })
    const errorName: string = decoded.errorName
    const decodedArgs = decoded.args as readonly unknown[] | undefined
    if (errorName === 'FailedOpWithRevert') {
      const reason = argString(decodedArgs, 1)
      const inner = decodedArgs?.[2]
      if (isRevertHex(inner)) {
        const innerDecoded = decodeRevertData(inner)
        if (innerDecoded) return { ...innerDecoded, failedOpReason: reason }
      }
      return { name: errorName, args: decodedArgs, selector, failedOpReason: reason }
    }
    if (errorName === 'FailedOp') {
      return { name: errorName, args: decodedArgs, selector, failedOpReason: argString(decodedArgs, 1) }
    }
    if (errorName === 'Error') {
      return { name: 'Error', args: decodedArgs, selector, revertString: argString(decodedArgs, 0) }
    }
    return { name: errorName, args: decodedArgs, selector }
  } catch {
    // Preserve unrecognized 4-byte selectors when no later record decodes cleanly.
    return undefined
  }
}

export function decodePerpsErrorDetails(error: unknown): DecodedPerpsErrorDetails {
  const direct = decodeRevertData(error)
  if (direct) return direct
  let fallbackSelector: Hex | undefined = isRevertHex(error) ? error.slice(0, 10).toLowerCase() as Hex : undefined
  let fallbackContractError: string | undefined
  let fallbackFailedOpReason: string | undefined
  // Prefer underlying RPC revert bytes over outer wrapper data. A viem decoding
  // error's signature is not revert data; its parent's raw field still is.
  for (const record of errorRecords(error)) {
    for (const key of ['raw', 'revertData', 'data']) {
      const candidate = errorProperty(record, key)
      const decoded = decodeRevertData(candidate)
      if (decoded) return decoded
      if (!fallbackSelector && isRevertHex(candidate)) {
        fallbackSelector = candidate.slice(0, 10).toLowerCase() as Hex
      }
    }
    const sel = errorProperty(record, 'revertSelector')
    if (!fallbackSelector && typeof sel === 'string' && /^0x[a-fA-F0-9]{8}$/.test(sel)) {
      fallbackSelector = sel.toLowerCase() as Hex
    }
    const failedOp = errorProperty(record, 'failedOpReason')
    if (!fallbackFailedOpReason && typeof failedOp === 'string' && failedOp) {
      fallbackFailedOpReason = failedOp
    }
    const contractErr = errorProperty(record, 'contractError')
    if (!fallbackContractError && typeof contractErr === 'string' && KNOWN_PERPS_ERROR_NAMES.has(contractErr)) {
      fallbackContractError = contractErr
    }
    // viem may already have decoded the error. Keep each name paired with its args.
    const name = errorProperty(record, 'errorName')
    if (typeof name !== 'string' || (!KNOWN_PERPS_ERROR_NAMES.has(name) && name !== 'Panic' && name !== 'Error')) continue
    const args = errorProperty(record, 'args')
    const typedArgs = Array.isArray(args) ? args : undefined
    return {
      name,
      args: typedArgs,
      ...(fallbackSelector ? { selector: fallbackSelector } : {}),
      ...(name === 'Error' ? { revertString: argString(typedArgs, 0) } : {}),
      ...(fallbackFailedOpReason ? { failedOpReason: fallbackFailedOpReason } : {}),
    }
  }
  if (fallbackContractError || fallbackSelector || fallbackFailedOpReason) {
    return {
      ...(fallbackContractError ? { name: fallbackContractError } : {}),
      ...(fallbackSelector ? { selector: fallbackSelector } : {}),
      ...(fallbackFailedOpReason ? { failedOpReason: fallbackFailedOpReason } : {}),
    }
  }
  return {}
}

function decodePerpsError(error: unknown): DecodedPerpsErrorDetails {
  return decodePerpsErrorDetails(error)
}

const KNOWN_PERPS_ERROR_NAMES = new Set<string>(
  ALL_PERPS_ERROR_ABI.map(item => item.name)
)

/** Only ABI-defined names may leave the app; never return error arguments or data. */
export function getPerpsContractErrorCode(error: unknown): string | undefined {
  try {
    const { name, args } = decodePerpsErrorDetails(error)
    if (name === 'Panic') return argNumber(args) === 17 ? 'arithmetic_panic' : 'solidity_panic'
    return name && KNOWN_PERPS_ERROR_NAMES.has(name) ? name : undefined
  } catch {
    return undefined
  }
}

/** Only decoded ordering failures are eligible for read-only review recovery. */
export function isPerpsOracleSyncError(error: unknown): boolean {
  const { name } = decodePerpsError(error)
  return name === 'PletherOracle__PriceOutOfOrder' || name === 'OrderRouter__MarkPriceOutOfOrder'
}

function argNumber(args: readonly unknown[] | undefined, index = 0): number | undefined {
  const value = args?.[index]
  if (typeof value === 'number') return value
  if (typeof value === 'bigint') return Number(value)
  if (typeof value === 'string') return Number(value)
  return undefined
}

function argString(args: readonly unknown[] | undefined, index = 0): string | undefined {
  const value = args?.[index]
  if (typeof value === 'string') return value
  if (typeof value === 'bigint' || typeof value === 'number') return String(value)
  return undefined
}

function formatUnixTime(seconds: number | undefined): string | undefined {
  if (seconds === undefined || !Number.isFinite(seconds) || seconds <= 0) return undefined
  return new Date(seconds * 1000).toLocaleString('en-US', {
    month: 'short',
    day: '2-digit',
    hour: '2-digit',
    minute: '2-digit',
    second: '2-digit',
  })
}

function formatStalePriceMessage(args: readonly unknown[] | undefined): string {
  const feedId = argString(args, 1)
  const publishTime = argNumber(args, 2)
  const maxStaleness = argNumber(args, 3)
  const currentTimestamp = argNumber(args, 4)
  const publishLabel = formatUnixTime(publishTime)
  const currentLabel = formatUnixTime(currentTimestamp)
  const ageSeconds = publishTime === undefined || currentTimestamp === undefined
    ? undefined
    : currentTimestamp - publishTime

  if (
    publishTime === undefined ||
    currentTimestamp === undefined ||
    publishLabel === undefined ||
    currentLabel === undefined ||
    ageSeconds === undefined ||
    maxStaleness === undefined
  ) {
    return 'Pyth price data expired before the transaction landed. Retry self-execute and confirm promptly.'
  }
  const publishTimeText = publishTime.toString()
  const currentTimestampText = currentTimestamp.toString()
  const ageSecondsText = ageSeconds.toString()
  const maxStalenessText = maxStaleness.toString()

  const zeroFeedId = feedId === '0x0000000000000000000000000000000000000000000000000000000000000000'
  if (zeroFeedId && ageSeconds <= maxStaleness) {
    return `Historical Pyth update was rejected for this order's reveal window. The oracle could not parse a unique historical tick after commit, even though the data was not expired. Router check time: ${currentLabel} (${currentTimestampText}); oracle max publish bound: ${publishLabel} (${publishTimeText}); decoded bound age: ${ageSecondsText}s; staleness limit: ${maxStalenessText}s. The app will retry with exact historical Hermes data when possible; if this repeats, wait for the order to expire, clean it up, and create a fresh order.`
  }

  if (ageSeconds <= maxStaleness) {
    return `Oracle returned a stale-price error, but the decoded timestamps are inconsistent. Decoded publish time: ${publishLabel} (${publishTimeText}); decoded chain check time: ${currentLabel} (${currentTimestampText}); decoded age: ${ageSecondsText}s; limit: ${maxStalenessText}s. Retry self-execute; if this repeats, send this line to the team.`
  }

  return `Pyth price data expired before the transaction landed. Price publish time: ${publishLabel}; chain check time: ${currentLabel}; age: ${ageSecondsText}s; limit: ${maxStalenessText}s. Retry self-execute and confirm promptly.`
}

function codeSuffix(code: number | undefined): string {
  return code === undefined ? '' : ` (${code.toString()})`
}

function messageForDecodedError(name: string | undefined, args: readonly unknown[] | undefined, action: PerpsAction): string | undefined {
  switch (name) {
    case 'EnforcedPause':
      return 'The router is paused. Try again after the protocol is unpaused.'
    case 'MarginClearinghouse__ZeroAmount':
      return 'Amount must be greater than zero.'
    case 'MarginClearinghouse__InsufficientBalance':
      return 'Your margin account balance is too low for this withdrawal.'
    case 'MarginClearinghouse__InsufficientFreeEquity':
      if (action === 'protection') return `Not enough free ${PERPS_SETTLEMENT_TOKEN_LABEL} to reserve TP/SL keeper rewards. Deposit ${PERPS_SETTLEMENT_TOKEN_LABEL} into your margin account and retry.`
      return 'Not enough free margin. Remember that committed orders also reserve keeper bounty.'
    case 'OrderRouter__InsufficientFreeEquity':
      if (action === 'protection') return 'Not enough free margin to reserve TP/SL rewards while maintaining your position margin requirements. Refresh account risk and review your position.'
      return 'Not enough free margin. Remember that committed orders also reserve keeper bounty.'
    case 'MarginClearinghouse__InsufficientAssetsForSettlement':
      return `The margin account does not have enough ${PERPS_SETTLEMENT_TOKEN_LABEL}.`
    case 'OrderRouter__ZeroSize':
      return 'Order size must be greater than zero.'
    case 'OrderRouter__InvalidSizeQuantum':
      return INVALID_SIZE_QUANTUM_MESSAGE
    case 'OrderRouter__CommitValidation': {
      const code = argNumber(args)
      return COMMIT_VALIDATION_MESSAGES[code ?? -1] ?? `Order commit failed validation${codeSuffix(code)}.`
    }
    case 'OrderRouter__PredictableOpenInvalid': {
      const code = argNumber(args)
      return OPEN_REVERT_MESSAGES[code ?? -1] ?? `This open order is invalid right now${codeSuffix(code)}.`
    }
    case 'OrderRouter__ImpossibleExecutionRequest':
      return 'The order request cannot satisfy its execution bounds at any valid price. Refresh and review a fresh order.'
    case 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight':
      return 'Max slippage is too tight against the protocol\'s on-chain mark price, which can differ from the live oracle quote. Increase max slippage above the current setting or refresh the review and try again.'
    case 'CfdOrderPolicyEvaluator__CommittedPolicyChanged':
      return 'Order policy settings changed after review. Refresh and review a fresh order.'
    case 'CfdOrderPolicyEvaluator__InvalidPlannerResult':
      return 'The order could not be evaluated at the current market state. Refresh and review a fresh order.'
    case 'CfdOrderPolicyEvaluator__ReservationMismatch':
      return 'Margin reservation did not match the order requirements. Refresh account state and review again.'
    case 'CfdEngine__PendingOrdersExist':
      return 'Wait for pending orders to finish before settling your claim.'
    case 'HousePool__UnassignedAssetsUnderbacked':
      return 'The pool cannot cover unassigned LP assets right now. Try again after the next settlement.'
    case 'PletherOracle__InvalidBatchCacheTimes':
      return 'Oracle batch cache timestamps were invalid. Retry execution.'
    case 'TrancheVault__ShareSupplyLimitExceeded':
      return 'This deposit exceeds the vault share supply limit. Try a smaller amount.'
    case 'CfdEngineLens__QuoteSearchLimitExceeded':
      return 'The maximum size quote exceeded its search limit. Retry or enter a quantity manually.'
    case 'PerpsMaxOpenQuoter__InvalidPreview':
      return getPerpsOpenRevertMessage(argNumber(args))
    case 'PerpsMaxOpenQuoter__NoPositiveEquity':
      return 'Maximum size preview has no positive position equity'
    case 'PerpsMaxOpenQuoter__SearchLimitExceeded':
      return 'Maximum size leverage search did not converge'
    case 'PerpsMaxOpenQuoter__InvalidMaxLeverage':
      return 'Selected maximum leverage is invalid'
    case 'CfdEngine__TypedOrderFailure': {
      const code = argNumber(args, 1)
      const isClose = args?.[2] === true
      const message = isClose ? CLOSE_REVERT_MESSAGES[code ?? -1] : OPEN_REVERT_MESSAGES[code ?? -1]
      return message ?? `The engine rejected this ${isClose ? 'close' : 'open'} order${codeSuffix(code)}.`
    }
    case 'CfdEngine__NotAccountOwner':
      return 'This wallet can only add margin to its own position.'
    case 'CfdEngine__DegradedMode':
      return OPEN_REVERT_MESSAGES[2]
    case 'CfdEngine__PositionTooSmall':
      return OPEN_REVERT_MESSAGES[3]
    case 'CfdEngine__InsufficientPoolLiquidity':
      return OPEN_REVERT_MESSAGES[7]
    case 'CfdEngine__CloseSizeExceedsPosition':
      return CLOSE_REVERT_MESSAGES[1]
    case 'CfdEngine__NoOpenPosition':
    case 'OrderRouter__NoOpenPosition':
      return 'There is no open position for this account.'
    case 'CfdEngine__WithdrawBlockedByOpenPosition':
      return 'Withdrawal is blocked while this account has an open position or pending orders.'
    case 'CfdEngine__MarkPriceStale':
      return 'The engine mark price is stale. Refresh the oracle mark before committing.'
    case 'CfdEngine__MarkPriceOutOfOrder':
      return 'The engine rejected an out-of-order mark price. Refresh and retry.'
    case 'CfdOrderPolicyEvaluator__InsufficientBountyBacking':
      return 'The protocol returned inconsistent execution-bounty accounting. Refresh the review; contact support if this persists.'
    case 'CfdEngine__PartialCloseUnhealthy':
      return 'This partial close fails the position health check. Refresh the position and review again.'
    case 'CfdEngine__InvalidCloseSizeQuantum':
      return INVALID_SIZE_QUANTUM_MESSAGE
    case 'CfdEngine__ZeroAmount':
      return 'Order size must be greater than zero.'
    case 'CfdClosePreview__NotCloseOrder':
      return 'The close review received an invalid order. Refresh and review again.'
    case 'OrderRouter__CloseWithPositiveMargin':
      return 'Close/reduce orders cannot add margin.'
    case 'OrderRouter__NoQueuedPosition':
      return 'There is no queued or live position to reduce.'
    case 'OrderRouter__SideMismatch':
      return 'Reduce-only side does not match your current position.'
    case 'OrderRouter__SizeExceedsQueued':
      return 'Reduce size is larger than the current queued position.'
    case 'OrderRouter__TooManyPendingOrders':
      return 'You already have too many pending orders. Wait for one to execute or expire.'
    case 'OrderRouter__ZeroClientOrderId':
    case 'OrderLifecycleBook__ZeroClientOrderId':
      return 'The order client ID is zero. Review the order again to generate a secure ID.'
    case 'OrderLifecycleBook__ClientIdDomainMismatch':
      return 'The order client ID uses the protocol-reserved PLETHER! prefix. Review the order again to generate a public ID.'
    case 'OrderLifecycleBook__ClientIdConflict':
      return 'Order integrity error: this client order ID is already bound to different deadline, bounds, or trade fields.'
    case 'OrderRouter__ZeroTargetPrice':
      return 'A bounded V2 order requires a nonzero target price.'
    case 'OrderRouter__InvalidExecutionWindow':
    case 'OrderRouter__InvalidSubmitBy':
      return 'The reviewed order deadline expired or is outside the current maximum order age. Review a fresh order.'
    case 'OrderRouter__InvalidExecutionModeMask':
      return 'The reviewed execution regime is invalid. Review the order again.'
    case 'OrderRouter__ExecutionConfigMismatch':
      return 'Protocol configuration changed after review. Review a fresh order with the current configuration.'
    case 'OrderRouter__ZeroPostLeverageBound':
      return 'The reviewed order is missing its required leverage ceiling.'
    case 'OrderRouter__ExecutionBountyAboveGrossDebit':
    case 'OrderLifecycleBook__ExecutionBountyAboveBound':
      return 'The current execution bounty exceeds the reviewed order bounds. Review a fresh order.'
    case 'OrderRouter__ProtectionActive':
      return 'Active position protection blocks discretionary orders. Cancel or finalize the protection first.'
    case 'OrderRouter__ProtectionAlreadyActive':
      return 'Your position already has TP/SL. Refresh your position to edit its current triggers.'
    case 'OrderRouter__PendingOrdersExist':
      return 'Wait for your pending orders to finish before adding TP/SL.'
    case 'OrderRouter__PositionChanged':
      return 'Your position changed. Refresh and review your TP/SL again.'
    case 'OrderRouter__ConditionalTriggerFrozen':
      return 'TP/SL changes are unavailable while the market oracle is frozen. Wait for the market to reopen.'
    case 'OrderRouter__InvalidProtectionPrices':
    case 'OrderRouter__ProtectionTriggerAlreadyMet':
      return 'The trigger price is no longer valid against the current market. Review fresh TP/SL prices.'
    case 'OrderRouter__NotCloseOrder':
      return 'Atomic TP/SL cancellation requires a full close order.'
    case 'OrderRouter__ProtectionNotFound':
    case 'OrderRouter__ProtectionNotArmed':
    case 'OrderRouter__ProtectionNotLatched':
      return 'Protection state changed. Refresh the Protections tab before another action.'
    case 'OrderRouter__SettlementFloorUnsupported':
      return 'Close orders require a zero settlement balance floor.'
    case 'OrderRouter__ClosePositionBoundsUnsupported':
      return 'Close orders cannot pin post-position equity or leverage bounds. Refresh and review the close again.'
    case 'OrderRouter__ProtectionMarkTooStale':
      return 'The cached market price is too old to create or edit TP/SL. Wait for a fresh update.'
    case 'CfdOrderPolicyEvaluator__ExecutionModeDisallowed':
      return 'The market regime changed after review. Review a fresh order for the current regime.'
    case 'CfdOrderPolicyEvaluator__ConstraintViolation': {
      const constraint = argNumber(args)
      const label = V2_CONSTRAINT_LABELS[constraint ?? -1] ?? 'financial protection'
      return `Execution would violate the reviewed ${label} bound. Review a fresh order.`
    }
    case 'OrderRouter__DegradedMode':
      return 'The market is degraded. New positions cannot be opened right now.'
    case 'OrderRouter__CloseOnlyWindow':
      return 'The market is close-only right now. You can reduce or close positions, but not open new risk.'
    case 'OrderRouter__NotInSeedLifecycle':
      return 'The LP pool is still in seed lifecycle. Trading is not open yet.'
    case 'OrderRouter__VaultRiskBlocked':
      return 'The LP vault is blocking additional risk right now.'
    case 'PletherOracle__MissingUpdateData':
      return 'Missing Pyth price update data. Retry execution.'
    case 'PletherOracle__InsufficientFee':
      return 'The Pyth update fee changed. Retry execution to quote a fresh fee.'
    case 'PletherOracle__StalePrice':
      return formatStalePriceMessage(args)
    case 'PletherOracle__PublishTimeDivergence':
      return 'Pyth component prices are not aligned closely enough. Retry in a few seconds.'
    case 'PletherOracle__InvalidPrice':
    case 'PletherOracle__ZeroBasketPrice':
      return 'The oracle returned an invalid basket price.'
    case 'OrderRouter__MarkPriceOutOfOrder':
    case 'PletherOracle__PriceOutOfOrder':
      return 'The oracle update is older than the stored mark. Refresh the mark or retry with newer Pyth data.'
    case 'OrderRouter__NoOrdersToExecute':
      return 'This order is no longer pending. It likely expired or was already processed; your reserved margin has been released.'
    case 'OrderRouter__OrderNotQueueHead':
      return 'This order is blocked by an earlier pending order. Execute the earlier order first.'
    case 'OrderRouter__BatchBeforeQueueHead':
      return 'Batch execution target is before the queue head.'
    case 'OrderRouter__BatchOrderNotCommitted':
      return 'This order has not been committed yet.'
    case 'OrderRouter__OrderNotPending':
      return 'This order is no longer pending. Refresh account state.'
    case 'OrderRouter__InsufficientGas':
      return 'Execution needs more gas than the wallet supplied. Retry with a higher gas limit.'
    case 'OrderRouter__MarginQueueCorrupt':
    case 'OrderRouter__AccountQueueCorrupt':
    case 'OrderRouter__GlobalQueueCorrupt':
      return 'The order queue is inconsistent. Refresh and contact the team if this persists.'
    case 'OrderRouter__Unauthorized':
      return 'This wallet is not authorized for that router action.'
    case 'CfdMath__InvalidSizeQuantum':
      return INVALID_SIZE_QUANTUM_MESSAGE
    case 'CfdEngine__PartialCloseCarryUnfunded':
      return 'This partial close cannot cover accrued position carry. Reduce less, close the full position, or add margin.'
    case 'CfdEngine__PostOpSolvencyBreach':
      return 'This action would exceed liquidity pool solvency limits. Reduce size or try again later.'
    case 'CfdEngine__NoTraderClaim':
      return 'There is no settled claim available for this Trading Account.'
    case 'CfdEngine__AccountingMutationInProgress':
      return 'Protocol settlement is in progress. Wait a moment and try again.'
    case 'OrderRouter__MarkPriceUnavailable':
      return 'The market price is temporarily unavailable. Wait a moment and try again.'
    case 'OrderRouter__SettlementFloorFunding':
      return 'Deposits are temporarily paused during protocol settlement.'
    case 'OrderRouter__SettlementFloorWithdrawal':
      return 'Withdrawals are temporarily paused during protocol settlement.'
    case 'OrderRouter__SettlementFloorOrderPending':
      return 'Wait for pending orders to finish during protocol settlement before continuing.'
    case 'OrderRouter__OrderNotExpired':
      return 'This order has not expired yet and cannot be cleaned up.'
    case 'OrderRouter__ProtectedCloseBountyNonzero':
      return 'Protected close orders cannot include a separate execution bounty. Refresh and review again.'
    case 'OrderRouter__TriggerNotMet':
      return 'The TP/SL trigger price has not been reached yet.'
    case 'OrderRouter__SameBlockTrigger':
      return 'Protection cannot trigger in the same block it was created. Try again shortly.'
    case 'OrderLifecycleBook__CommitmentBoundExceeded':
      return 'Execution exceeded the reviewed order bounds. Refresh and review a fresh order.'
    case 'OrderLifecycleBook__OrderNotPending':
      return 'This order is no longer pending. Refresh account state.'
    case 'OrderLifecycleBook__InvalidCommitmentEffects':
      return 'The order could not satisfy its reviewed execution bounds. Refresh and review again.'
    case 'PositionProtectionBook__BountyMismatch':
      return 'The TP/SL keeper reward changed. Refresh and review your TP/SL again.'
    case 'PositionProtectionBook__OracleMarkAhead':
      return 'The market price updated ahead of the protection check. Refresh and retry.'
    case 'PletherOracle__BasketConfidenceTooWide':
      return 'Market price confidence is currently too wide for safe execution. Wait a moment and try again.'
    case 'PletherOracle__NoAcceptedBasket':
      return 'No fresh market price is available yet. Wait a moment and retry.'
    case 'PletherOracle__StoredFeedBehind':
      return 'The onchain price feed is catching up. Wait a moment and retry.'
    case 'PletherOracle__PoolEpochComponentTooOld':
      return 'Oracle price data is older than the current pool epoch. Wait for a fresh price update and retry.'
    case 'HousePool__DegradedMode':
      return 'The liquidity pool is in degraded mode. New positions cannot be opened right now.'
    case 'HousePool__OracleFrozen':
      return 'The market oracle is currently frozen. Wait for the market to reopen.'
    case 'HousePool__MarkPriceStale':
      return 'The liquidity pool mark price is stale. Wait a moment and try again.'
    case 'HousePool__DepositTooSmall':
      return 'Deposit amount is below the minimum allowed.'
    case 'HousePool__ExceedsSeniorDepositCapacity':
      return 'Senior vault deposit capacity is full right now. Try a smaller amount.'
    case 'HousePool__ExceedsMaxSeniorWithdraw':
      return 'Withdrawal exceeds currently available senior liquidity.'
    case 'HousePool__ExceedsMaxJuniorWithdraw':
      return 'Withdrawal exceeds currently available junior liquidity.'
    case 'HousePool__SeniorImpaired':
      return 'Senior vault impairment currently blocks this action.'
    case 'HousePool__TradingActivationNotReady':
      return 'Trading is not active yet.'
    case 'ERC20InsufficientBalance':
      return `Not enough ${PERPS_SETTLEMENT_TOKEN_LABEL} balance to complete this transaction.`
    case 'ERC20InsufficientAllowance':
      return `${PERPS_SETTLEMENT_TOKEN_LABEL} spending allowance is too low. Approve and try again.`
    case 'SafeERC20FailedOperation':
      return `The ${PERPS_SETTLEMENT_TOKEN_LABEL} token transfer failed. Check your balance and allowance.`
    case 'ReentrancyGuardReentrantCall':
      return 'Another contract operation is already in progress. Try again.'
    default:
      return undefined
  }
}

function messageForFailedOpReason(reason: string | undefined): string | undefined {
  if (!reason) return undefined
  const upper = reason.toUpperCase()
  if (upper.includes('AA21')) return TRANSACTION_FAILURE_MESSAGES.INSUFFICIENT_GAS_ETH
  if (upper.includes('AA22')) return 'This transaction authorization expired before inclusion. Review a fresh quote and try again.'
  if (upper.includes('AA23') || upper.includes('AA24')) return 'Trading Account signature validation failed onchain. Refresh account state and review a fresh action.'
  if (upper.includes('AA25')) return 'The Trading Account nonce changed before inclusion. Check Trading Account activity and review a fresh action.'
  if (upper.includes('AA31') || upper.includes('AA32') || upper.includes('AA33')) return 'Gas sponsorship authorization expired or was rejected onchain. Check Gas settings or review a fresh quote.'
  return undefined
}

function humanizeContractErrorName(name: string): string {
  const short = name.includes('__') ? name.slice(name.indexOf('__') + 2) : name
  const words = short
    .replace(/([a-z0-9])([A-Z])/g, '$1 $2')
    .replace(/_/g, ' ')
    .trim()
    .toLowerCase()
  return words
    ? `The contract rejected this transaction (${words}). Refresh account state and review the action before trying again.`
    : TRANSACTION_FAILURE_MESSAGES.CONTRACT_REVERTED
}

function fallbackMessage(action: PerpsAction): string {
  switch (action) {
    case 'approve':
      return `${PERPS_SETTLEMENT_TOKEN_LABEL} approval failed. Check the wallet message and retry.`
    case 'fund':
      return `Transfer to the Trading Account failed. Check the Owner Wallet ${PERPS_SETTLEMENT_TOKEN_LABEL} balance and ${PERPS_NETWORK_NAME} ETH for gas.`
    case 'deposit':
      return `Deposit failed. Check ${PERPS_SETTLEMENT_TOKEN_LABEL} balance, allowance, and wallet gas.`
    case 'withdraw':
      return 'Withdraw failed. Check free margin and pending orders.'
    case 'addPositionMargin':
      return 'Add position margin failed. Check free margin, open position state, and wallet gas.'
    case 'settleClaim':
      return 'Claim settlement failed. Refresh the Trading Account claim balance and retry.'
    case 'commit':
      return COMMIT_UNDECODED_FALLBACK_MESSAGE
    case 'review':
      return 'Order review is unavailable. No order was submitted. Refresh and try again.'
    case 'execute':
      return 'Self-execute failed. Retry with fresh Pyth data; the previous update may have expired.'
    case 'protection':
      return 'TP/SL could not be updated because the RPC did not return a readable contract error. Refresh your position, pending orders, and free margin, then retry.'
  }
}

function messageForRawError(lowerMessage: string): string | undefined {
  if (lowerMessage.includes('orderrouter__toomanypendingorders') || lowerMessage.includes('orderrouter__too_many_pending_orders')) {
    return 'You already have too many pending orders. Execute or let existing orders expire/clean up before committing a new order.'
  }
  if (lowerMessage.includes('orderrouter__insufficientfreeequity')) {
    return 'Not enough free margin. Remember that committed orders also reserve keeper bounty.'
  }
  if (lowerMessage.includes('orderrouter__closeonlywindow')) {
    return 'The market is close-only right now. You can reduce or close positions, but not open new risk.'
  }
  if (lowerMessage.includes('orderrouter__degradedmode')) {
    return 'The market is degraded. New positions cannot be opened right now.'
  }
  if (lowerMessage.includes('orderrouter__predictableopeninvalid')) {
    return 'The open order is predictably invalid right now. Lower leverage, reduce size, or try the opposite side if skew is saturated.'
  }
  if (lowerMessage.includes('cfdengine__insufficientinitialmargin')) {
    return OPEN_REVERT_MESSAGES[6]
  }
  if (lowerMessage.includes('cfdengine__skewtoohigh')) {
    return OPEN_REVERT_MESSAGES[4]
  }
  if (lowerMessage.includes('cfdengine__poolsolvencyexceeded') || lowerMessage.includes('cfdengine__insufficientpoolliquidity')) {
    return OPEN_REVERT_MESSAGES[7]
  }
  if (lowerMessage.includes('cfdengine__mustcloseopposingposition')) {
    return OPEN_REVERT_MESSAGES[1]
  }
  if (lowerMessage.includes('cfdengine__positiontoosmall')) {
    return OPEN_REVERT_MESSAGES[3]
  }
  return undefined
}

export function getPerpsOrderFailureMessage(reason: number | undefined): string {
  if (reason === undefined) return 'Order failed during reveal.'
  return PERPS_ORDER_FAILURE_MESSAGES[reason] ?? `Order failed during reveal. Reason code: ${reason.toString()}.`
}

export function getPerpsOpenRevertMessage(code: number | undefined): string {
  return OPEN_REVERT_MESSAGES[code ?? -1] ?? `This open order is invalid right now${codeSuffix(code)}.`
}

export function getPerpsCloseInvalidReasonMessage(reason: number | undefined): string {
  return CLOSE_INVALID_REASON_MESSAGES[reason ?? -1] ?? `This reduce/close order is invalid right now${codeSuffix(reason)}.`
}

const GENERIC_REVERT_REASONS = new Set([
  'UNKNOWN',
  'SUBMISSION_OUTCOME_UNKNOWN',
  'SIMULATION_FAILED',
  'CONTRACT_REVERTED',
  'USER_OPERATION_REVERTED',
])

const OPAQUE_VIEM_CONTRACT_FUNCTION_ERROR =
  /^an unknown error occurred while executing the contract function "[^"]+"\.?$/i

const PERPS_NETWORK_ERROR_MESSAGE =
  'The connection failed. Check Trading Account activity to see whether the transaction was received before trying again.'

function messageForNestedRpcCause(error: unknown): string | undefined {
  const transportCode = classifyTransportOrRpcError(error)
  if (transportCode === 'WALLET_DECLINED') return 'Transaction rejected in wallet.'
  if (transportCode === 'WALLET_DISCONNECTED') return TRANSACTION_FAILURE_MESSAGES.WALLET_DISCONNECTED
  if (transportCode === 'RATE_LIMITED') return TRANSACTION_FAILURE_MESSAGES.RATE_LIMITED
  if (transportCode === 'REQUEST_TIMEOUT') return TRANSACTION_FAILURE_MESSAGES.REQUEST_TIMEOUT
  if (transportCode === 'REQUEST_ABORTED') return TRANSACTION_FAILURE_MESSAGES.REQUEST_ABORTED
  if (transportCode === 'NETWORK_ERROR') return PERPS_NETWORK_ERROR_MESSAGE

  let fallback: string | undefined
  for (const record of transactionErrorRecords(error)) {
    for (const field of ['details', 'shortMessage', 'message']) {
      const value = errorField(record, field)
      if (typeof value !== 'string' || !value) continue
      const lower = value.toLowerCase()
      const rawDecoded = messageForRawError(lower)
      if (rawDecoded) return rawDecoded
      if (/rpc rate limit|rate limit exceeded|too many requests/.test(lower)) {
        return TRANSACTION_FAILURE_MESSAGES.RATE_LIMITED
      }
      if (lower.includes('request timed out')) {
        fallback = TRANSACTION_FAILURE_MESSAGES.REQUEST_TIMEOUT
      } else if (lower.includes('rpc unavailable')) {
        fallback ??= PERPS_NETWORK_ERROR_MESSAGE
      }
    }
  }
  return fallback
}

export function getPerpsErrorMessage(error: unknown, action: PerpsAction): string {
  let genericReason: string | undefined
  let isOutOfGasLikely = false
  for (const record of transactionErrorRecords(error)) {
    if (errorField(record, 'isOutOfGasLikely') === true) isOutOfGasLikely = true
    const reason = errorField(record, 'reason') ?? errorField(record, 'diagnosticCode')
    if (typeof reason === 'string' && Object.hasOwn(TRANSACTION_FAILURE_MESSAGES, reason)) {
      if (!GENERIC_REVERT_REASONS.has(reason)) return TRANSACTION_FAILURE_MESSAGES[reason]
      genericReason ??= reason
    }
  }
  if (isTransactionFeeCapRejected(error)) return TRANSACTION_FAILURE_MESSAGES.FEE_CAP_TOO_LOW
  const decoded = decodePerpsErrorDetails(error)
  if (decoded.name === 'Panic') {
    const reason = argNumber(decoded.args) === 17 ? 'an internal arithmetic error' : 'an internal error'
    return action === 'review'
      ? `Order review failed because the protocol hit ${reason}. No order was submitted. Refresh and try again.`
      : `The protocol hit ${reason}. Refresh account activity before retrying.`
  }
  const decodedMessage = messageForDecodedError(decoded.name, decoded.args, action)
  if (decodedMessage) return decodedMessage
  if (decoded.name && decoded.name !== 'Error' && decoded.name !== 'FailedOp' && decoded.name !== 'FailedOpWithRevert') {
    return humanizeContractErrorName(decoded.name)
  }
  const failedOpMessage = messageForFailedOpReason(decoded.failedOpReason)
  if (failedOpMessage) return failedOpMessage
  if (decoded.name === 'Error' && decoded.revertString) {
    const safeRevert = readableTransactionMessage(decoded.revertString)
    if (safeRevert !== TRANSACTION_FAILURE_MESSAGES.UNKNOWN) return safeRevert
  }
  if (isOutOfGasLikely) {
    return 'The transaction ran out of gas onchain before completing. Check Trading Account activity and review a fresh action.'
  }
  if (genericReason && genericReason !== 'UNKNOWN' && genericReason !== 'SUBMISSION_OUTCOME_UNKNOWN') {
    return TRANSACTION_FAILURE_MESSAGES[genericReason]
  }

  const nestedRpcMessage = messageForNestedRpcCause(error)
  if (nestedRpcMessage) return nestedRpcMessage

  const rawMessage = getNestedString(error, ['shortMessage', 'message']) ?? (typeof error === 'string' ? error : '')
  const lower = rawMessage.toLowerCase()
  if (action !== 'execute' && OPAQUE_VIEM_CONTRACT_FUNCTION_ERROR.test(rawMessage)) {
    return fallbackMessage(action)
  }
  if (lower.includes('commit reverted after wallet confirmation')) {
    return readableTransactionMessage(rawMessage)
  }
  const rawDecodedMessage = messageForRawError(lower)
  if (rawDecodedMessage) return rawDecodedMessage

  if (lower.includes('user rejected') || lower.includes('user denied') || lower.includes('rejected the request')) {
    return 'Transaction rejected in wallet.'
  }
  if (lower.includes('insufficient funds')) {
    return `Not enough ETH for gas on ${PERPS_NETWORK_NAME}.`
  }
  if (
    lower.includes('could not fetch pyth update data from the backend') ||
    lower.includes('pyth update request failed') ||
    lower.includes('backend did not return pyth update data') ||
    lower.includes('hermes rate limit reached')
  ) {
    return readableTransactionMessage(rawMessage)
  }
  if (/network (request|error)|failed to fetch|fetch failed/i.test(rawMessage)) {
    return 'The connection failed. Check Trading Account activity to see whether the transaction was received before trying again.'
  }
  if (lower.includes('transaction receipt') && lower.includes('could not be found')) {
    return 'Transaction was submitted, but confirmation timed out. Check the explorer before retrying.'
  }
  if (lower.includes('reverted') && action === 'execute') {
    return 'Self-execute reverted after wallet confirmation. Retry with fresh Pyth data; the previous update may have expired.'
  }
  if (lower.includes('reverted')) {
    return fallbackMessage(action)
  }

  if (/http request failed|rpc request failed|request arguments:|request body:|raw call arguments:|\b0x[\da-f]{40,}|\bviem@/i.test(rawMessage) || rawMessage.length > 600) {
    return 'We could not confirm this transaction. Check Trading Account activity for its status before trying again.'
  }

  return rawMessage && rawMessage !== 'Transaction failed' ? readableTransactionMessage(rawMessage) : fallbackMessage(action)
}

/**
 * Decode an extracted EntryPoint revert payload into a plain-English explanation
 * for display in Trading Account activity or failure cards.
 */
export function getUserOpRevertMessage(
  extracted: {
    readonly revertData?: Hex
    readonly isOutOfGasLikely?: boolean
    readonly failedOpReason?: string
  } | undefined,
  action: PerpsAction = 'commit',
): string | undefined {
  if (!extracted) return undefined
  if (extracted.revertData) {
    const decoded = decodePerpsErrorDetails(extracted.revertData)
    if (decoded.name === 'Panic') {
      const reason = argNumber(decoded.args) === 17 ? 'an internal arithmetic error' : 'an internal error'
      return `The protocol hit ${reason}. Refresh account activity before retrying.`
    }
    const known = messageForDecodedError(decoded.name, decoded.args, action)
    if (known) return known
    if (decoded.name && decoded.name !== 'Error' && decoded.name !== 'FailedOp' && decoded.name !== 'FailedOpWithRevert') {
      return humanizeContractErrorName(decoded.name)
    }
    if (decoded.name === 'Error' && decoded.revertString) {
      const safe = readableTransactionMessage(decoded.revertString)
      if (safe !== TRANSACTION_FAILURE_MESSAGES.UNKNOWN) return safe
    }
  }
  const failedOp = messageForFailedOpReason(extracted.failedOpReason)
  if (failedOp) return failedOp
  if (extracted.isOutOfGasLikely) {
    return 'The operation ran out of gas onchain before completing. Review a fresh action.'
  }
  return undefined
}
