import { describe, expect, it } from 'vitest'
import { BaseError, ContractFunctionRevertedError, HttpRequestError, encodeErrorResult, parseAbi } from 'viem'
import {
  PERPS_MARGIN_CLEARINGHOUSE_ABI,
  PERPS_ORDER_ROUTER_ABI,
  PERPS_ORDER_LIFECYCLE_BOOK_ABI,
  PERPS_ORDER_POLICY_EVALUATOR_ABI,
  PERPS_CFD_ENGINE_ABI,
  PERPS_CFD_ENGINE_LENS_ABI,
  PERPS_CFD_CLOSE_PREVIEW_ABI,
  PERPS_PLETHER_ORACLE_ABI,
  PERPS_POSITION_PROTECTION_BOOK_ABI,
} from '../../contracts/abis'
import { createOracleSyncError, ORACLE_SYNC_REVERT_DATA } from '../../test/fixtures/oracleSyncError'
import {
  getPerpsCloseInvalidReasonMessage,
  getPerpsErrorMessage,
  getPerpsContractErrorCode,
  isPerpsOracleSyncError,
  getPerpsOpenRevertMessage,
  getPerpsOrderFailureMessage,
} from '../perpsErrors'

const PERPS_TEST_ERROR_ABI = [
  ...PERPS_MARGIN_CLEARINGHOUSE_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_ROUTER_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_LIFECYCLE_BOOK_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_POLICY_EVALUATOR_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_ENGINE_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_ENGINE_LENS_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_CLOSE_PREVIEW_ABI.filter(item => item.type === 'error'),
  ...PERPS_PLETHER_ORACLE_ABI.filter(item => item.type === 'error'),
  ...PERPS_POSITION_PROTECTION_BOOK_ABI.filter(item => item.type === 'error'),
]

const ZERO_FEED_ID = '0x0000000000000000000000000000000000000000000000000000000000000000'
const FEED_ID = '0x1111111111111111111111111111111111111111111111111111111111111111'

function encodedErrorMessage(errorName: string, args: readonly unknown[], action: Parameters<typeof getPerpsErrorMessage>[1] = 'commit'): string {
  const data = encodeErrorResult({
    abi: PERPS_TEST_ERROR_ABI,
    errorName,
    args,
  })
  return getPerpsErrorMessage({ cause: { raw: data } }, action)
}

describe('getPerpsErrorMessage', () => {
  it('explains a deadline refusal inside a viem HTTP response without exposing transaction data', () => {
    const cause = new HttpRequestError({
      url: '/api/perps/v1/aa/rpc', status: 400,
      body: { signature: 'private-signature', callData: '0xdeadbeef' },
      details: JSON.stringify({ code: -32001, data: { reason: 'DEADLINE_TOO_CLOSE', retryable: false }, message: 'Approval finished too late' }),
    })
    const error = new Error(new BaseError('An error occurred while executing user operation', { cause }).message, { cause })
    const message = getPerpsErrorMessage(error, 'commit')
    expect(message).toContain('Approval finished too close')
    expect(message).toContain('This request was not sent.')
    expect(message).toContain('If an earlier attempt is still pending, check Trading Account activity first.')
    expect(message).not.toContain('when recovery is complete')
    expect(message).not.toMatch(/private-signature|0xdeadbeef|viem@|HTTP/)
  })

  it('recognizes structured deadline metadata and JSON-RPC error envelopes', () => {
    for (const error of [
      { cause: { data: { reason: 'DEADLINE_TOO_CLOSE' } } },
      { details: JSON.stringify({ error: { data: { reason: 'DEADLINE_TOO_CLOSE' } } }) },
    ]) expect(getPerpsErrorMessage(error, 'commit')).toContain('Approval finished too close')
  })

  it.each(['HTTP request failed.', 'Network request failed', 'Unexpected provider failure'])(
    'hides diagnostic payloads for %s without asserting a submission outcome', (summary) => {
      const error = new Error(`${summary}\nRequest Arguments:\n signature: private-signature\n${'0'.repeat(1000)}`)
      const message = getPerpsErrorMessage(error, 'commit')
      expect(message).toContain('Trading Account activity')
      expect(message).not.toMatch(/private-signature|Request Arguments|did not send|was not sent|No order/)
      expect(message.length).toBeLessThan(250)
    }
  )

  it('does not infer expiry from request data or malformed response details', () => {
    const error = new HttpRequestError({ url: '/api/perps/v1/aa/rpc',
      body: { data: { reason: 'DEADLINE_TOO_CLOSE' } }, details: '{invalid JSON' })
    expect(getPerpsErrorMessage(error, 'commit')).not.toMatch(/did not send|was not sent/)
  })

  it('decodes the reported TP/SL settlement shortfall through a standard Error cause', () => {
    const error = new Error('Execution reverted for an unknown reason.', {
      cause: { code: 3, message: 'execution reverted', data: '0x024ec6ee' },
    })

    expect(getPerpsErrorMessage(error, 'protection')).toBe(
      'Not enough free USDG to reserve TP/SL keeper rewards. Deposit USDG into your margin account and retry.'
    )
  })

  it('distinguishes the router risk check from the TP/SL settlement lock', () => {
    expect(encodedErrorMessage('OrderRouter__InsufficientFreeEquity', [], 'protection')).toBe(
      'Not enough free margin to reserve TP/SL rewards while maintaining your position margin requirements. Refresh account risk and review your position.'
    )
  })

  it.each([
    ['OrderRouter__NoOpenPosition', 'no open position'],
    ['OrderRouter__ProtectionAlreadyActive', 'already has TP/SL'],
    ['OrderRouter__PendingOrdersExist', 'pending orders to finish'],
    ['OrderRouter__PositionChanged', 'position changed'],
    ['OrderRouter__ProtectionMarkTooStale', 'market price is too old'],
    ['OrderRouter__InvalidProtectionPrices', 'trigger price is no longer valid'],
    ['OrderRouter__ConditionalTriggerFrozen', 'market oracle is frozen'],
  ] as const)('describes %s for TP/SL management', (errorName, expected) => {
    const data = encodeErrorResult({ abi: PERPS_POSITION_PROTECTION_BOOK_ABI, errorName })
    expect(getPerpsErrorMessage({ cause: { data } }, 'protection')).toContain(expected)
  })

  it('uses a TP/SL fallback without exposing raw calldata when revert data is unavailable', () => {
    const error = new Error('Execution reverted for an unknown reason. Raw Call Arguments: from: 0x123')
    expect(getPerpsErrorMessage(error, 'protection')).toBe(
      'TP/SL could not be updated because the RPC did not return a readable contract error. Refresh your position, pending orders, and free margin, then retry.'
    )
  })

  it('decodes the arithmetic panic that previously produced the screenshot fallback', () => {
    // Captured from the deployed v1.2.3 evaluator at block 308891788 using
    // scripts/reproduce-close-review.mjs. The RPC DOES return decodable data.
    const error = new ContractFunctionRevertedError({
      abi: [], functionName: 'assessOrder',
      data: '0x4e487b710000000000000000000000000000000000000000000000000000000000000011',
    })
    expect(error.data).toMatchObject({ errorName: 'Panic', args: [17n] })
    expect(getPerpsErrorMessage(error, 'review')).toContain('internal arithmetic error')
  })

  it('explains slippage tolerance rejection without telling users to meet the already-enforced 0.25% minimum', () => {
    const message = encodedErrorMessage('CfdOrderPolicyEvaluator__SlippageToleranceTooTight', [99_500_000n, 99_250_000n], 'commit')
    expect(message).toContain('on-chain mark price')
    expect(message).toContain('live oracle quote')
    expect(message).toContain('Increase max slippage')
    expect(message).not.toContain('at least 0.25%')
  })

  it('keeps bounty invariant failures distinct from ordinary funding failures', () => {
    const data = encodeErrorResult({ abi: parseAbi(['error CfdOrderPolicyEvaluator__InsufficientBountyBacking(uint256 settlementAssets,uint256 bountyAssets)']), errorName: 'CfdOrderPolicyEvaluator__InsufficientBountyBacking', args: [0n, 200_000n] })
    expect(getPerpsErrorMessage({ cause: { data } }, 'review')).toContain('inconsistent execution-bounty accounting')
    expect(getPerpsErrorMessage({ cause: { data } }, 'review')).not.toContain('short by')
  })

  it('does not invent a contract reason when a review has no revert data', () => {
    expect(getPerpsErrorMessage(new Error('execution reverted'), 'review')).toBe('Order review is unavailable. No order was submitted. Refresh and try again.')
  })

  it('preserves instrumented commit receipt diagnostics', () => {
    const message = 'Commit reverted after wallet confirmation, but the receipt did not include decodable revert data. Failed tx: 0x123.'

    expect(getPerpsErrorMessage(new Error(message), 'commit')).toBe(message)
  })

  it('describes historical Pyth parse rejection separately from expired price data', () => {
    const data = encodeErrorResult({
      abi: PERPS_TEST_ERROR_ABI,
      errorName: 'PletherOracle__StalePrice',
      args: [0, ZERO_FEED_ID, 1_781_096_515n, 60n, 1_781_096_515n],
    })

    const message = getPerpsErrorMessage({ cause: { raw: data } }, 'execute')

    expect(message).toContain('Historical Pyth update was rejected')
    expect(message).toContain('not expired')
    expect(message).toContain('unique historical tick after commit')
    expect(message).not.toContain('expired before the transaction landed')
  })

  it('still describes genuinely stale Pyth data as expired', () => {
    const data = encodeErrorResult({
      abi: PERPS_TEST_ERROR_ABI,
      errorName: 'PletherOracle__StalePrice',
      args: [0, FEED_ID, 1_781_096_400n, 60n, 1_781_096_515n],
    })

    const message = getPerpsErrorMessage({ cause: { raw: data } }, 'execute')

    expect(message).toContain('Pyth price data expired before the transaction landed')
    expect(message).toContain('age: 115s')
    expect(message).toContain('limit: 60s')
  })

  it.each([
    ['EnforcedPause', [], 'router is paused'],
    ['MarginClearinghouse__ZeroAmount', [], 'greater than zero'],
    ['MarginClearinghouse__InsufficientBalance', [], 'balance is too low'],
    ['MarginClearinghouse__InsufficientFreeEquity', [], 'Not enough free margin'],
    ['MarginClearinghouse__InsufficientAssetsForSettlement', [], 'does not have enough USDG'],

    ['OrderRouter__ZeroSize', [], 'Order size must be greater than zero'],
    ['OrderRouter__InvalidSizeQuantum', [], '100 plDXY increments'],
    ['OrderRouter__CommitValidation', [11], 'below the minimum executable size'],
    ['OrderRouter__PredictableOpenInvalid', [4], 'Market skew is too high'],
    ['OrderRouter__PredictableOpenInvalid', [8], '100 plDXY increments'],
    ['OrderRouter__CloseWithPositiveMargin', [], 'cannot add margin'],
    ['OrderRouter__NoQueuedPosition', [], 'no queued or live position'],
    ['OrderRouter__SideMismatch', [], 'does not match your current position'],
    ['OrderRouter__SizeExceedsQueued', [], 'larger than the current queued position'],
    ['OrderRouter__TooManyPendingOrders', [], 'too many pending orders'],
    ['OrderRouter__DegradedMode', [], 'market is degraded'],
    ['OrderRouter__CloseOnlyWindow', [], 'market is close-only'],
    ['OrderRouter__NotInSeedLifecycle', [], 'LP pool is still in seed lifecycle'],
    ['OrderRouter__VaultRiskBlocked', [], 'LP vault is blocking'],
    ['OrderRouter__MarkPriceOutOfOrder', [], 'older than the stored mark', 'execute'],
    ['OrderRouter__NoOrdersToExecute', [], 'no longer pending', 'execute'],
    ['OrderRouter__OrderNotQueueHead', [], 'blocked by an earlier pending order', 'execute'],
    ['OrderRouter__BatchBeforeQueueHead', [], 'Batch execution target is before the queue head', 'execute'],
    ['OrderRouter__BatchOrderNotCommitted', [], 'has not been committed yet', 'execute'],
    ['OrderRouter__OrderNotPending', [], 'no longer pending', 'execute'],
    ['OrderRouter__InsufficientGas', [], 'needs more gas', 'execute'],
    ['OrderRouter__MarginQueueCorrupt', [], 'order queue is inconsistent', 'execute'],
    ['OrderRouter__AccountQueueCorrupt', [], 'order queue is inconsistent', 'execute'],
    ['OrderRouter__GlobalQueueCorrupt', [], 'order queue is inconsistent', 'execute'],
    ['OrderRouter__Unauthorized', [], 'not authorized'],

    ['PletherOracle__MissingUpdateData', [], 'Missing Pyth price update data', 'execute'],
    ['PletherOracle__InsufficientFee', [1n, 2n], 'Pyth update fee changed', 'execute'],
    ['PletherOracle__PriceOutOfOrder', [1n, 2n], 'older than the stored mark', 'execute'],
    ['PletherOracle__InvalidPrice', [FEED_ID, 0n], 'invalid basket price', 'execute'],
    ['PletherOracle__PublishTimeDivergence', [0, 1n, 10n, 5n], 'component prices are not aligned', 'execute'],
    ['PletherOracle__ZeroBasketPrice', [], 'invalid basket price', 'execute'],

    ['CfdEngine__TypedOrderFailure', [0, 4, false], 'Market skew is too high', 'execute'],
    ['CfdEngine__DegradedMode', [], 'market is degraded'],
    ['CfdEngine__PositionTooSmall', [], 'below the minimum size'],
    ['CfdEngine__InsufficientPoolLiquidity', [], 'LP pool does not have enough'],
    ['CfdEngine__CloseSizeExceedsPosition', [], 'larger than the current position'],
    ['CfdEngine__NoOpenPosition', [], 'no open position'],
    ['CfdEngine__WithdrawBlockedByOpenPosition', [], 'Withdrawal is blocked'],
    ['CfdEngine__MarkPriceStale', [], 'mark price is stale'],
    ['CfdEngine__MarkPriceOutOfOrder', [], 'out-of-order mark price'],
  ] satisfies Array<[string, readonly unknown[], string, Parameters<typeof getPerpsErrorMessage>[1]?]>)(
    'maps %s to explicit copy',
    (errorName, args, expected, action = 'commit') => {
      expect(encodedErrorMessage(errorName, args, action)).toContain(expected)
    }
  )

  it.each([
    [0, 'close order is valid'],
    [1, 'larger than the current position'],
    [2, 'remaining position would be too small'],
    [3, '100 plDXY increments'],
    [4, 'partial close would leave the position underwater'],
    [5, 'VPI rebate reserve is underfunded'],
  ])('maps deployed close revert code %i', (code, expected) => {
    expect(encodedErrorMessage('CfdEngine__TypedOrderFailure', [0, code, true], 'execute')).toContain(expected)
  })

  it.each([
    [0, 'order is valid'],
    [1, 'opposing position'],
    [2, 'market is degraded'],
    [3, 'below the minimum size'],
    [4, 'Market skew is too high'],
    [5, 'drain the margin'],
    [6, 'Initial margin is too low'],
    [7, 'LP pool does not have enough'],
  ])('maps open revert code %i', (code, expected) => {
    expect(getPerpsOpenRevertMessage(code)).toContain(expected)
  })

  it.each([
    [0, 'expired before it could be revealed'],
    [1, 'close-only'],
    [2, 'slippage'],
    [3, 'internal panic'],
    [4, 'liquidated'],
    [5, 'rejected the order'],
  ])('maps order failure reason %i', (reason, expected) => {
    expect(getPerpsOrderFailureMessage(reason)).toContain(expected)
  })

  it.each([
    [0, 'close order is valid'],
    [1, 'No current position'],
    [2, 'Reduce size is invalid'],
    [3, 'partial close would leave the position underwater'],
    [4, 'remaining position would be too small'],
    [5, '100 plDXY increments'],
    [6, 'VPI rebate reserve is underfunded'],
  ])('maps close invalid reason %i', (reason, expected) => {
    expect(getPerpsCloseInvalidReasonMessage(reason)).toContain(expected)
  })
})

it('decodes maximum quote search exhaustion without reporting zero capacity', () => {
  const data = encodeErrorResult({
    abi: parseAbi(['error CfdEngineLens__QuoteSearchLimitExceeded()']),
    errorName: 'CfdEngineLens__QuoteSearchLimitExceeded',
  })
  expect(getPerpsErrorMessage({ cause: { data } }, 'commit')).toBe(
    'The maximum size quote exceeded its search limit. Retry or enter a quantity manually.'
  )
})

describe('oracle synchronization error classification', () => {
  it.each([true, false])('decodes the historical viem error with legacy ABI=%s', legacyAbi => {
    const error = createOracleSyncError(legacyAbi)
    const reverted = error.cause as ContractFunctionRevertedError
    if (legacyAbi) {
      expect(reverted.cause).toMatchObject({ name: 'AbiErrorSignatureNotFoundError', signature: '0x8e3e110d' })
      expect(reverted.raw).toBe(ORACLE_SYNC_REVERT_DATA)
    } else {
      expect(reverted.data).toMatchObject({ errorName: 'PletherOracle__PriceOutOfOrder', args: [1790007647n, 1790007649n] })
    }
    const wrapped = new Error(getPerpsErrorMessage(error, 'review'), { cause: error })
    expect(getPerpsErrorMessage(wrapped, 'review')).toContain('older than the stored mark')
    expect(getPerpsContractErrorCode(wrapped)).toBe('PletherOracle__PriceOutOfOrder')
    expect(isPerpsOracleSyncError(wrapped)).toBe(true)
  })

  it.each([
    { cause: { data: '0x8e3e110d' }, raw: ORACLE_SYNC_REVERT_DATA },
    { cause: { raw: '0xZZ' }, data: ORACLE_SYNC_REVERT_DATA },
    { cause: { data: '0x12345678' }, raw: ORACLE_SYNC_REVERT_DATA },
    { error: { data: { originalError: { data: ORACLE_SYNC_REVERT_DATA } } } },
  ])('continues past incomplete candidates and follows RPC envelopes: %j', error => {
    expect(getPerpsContractErrorCode(error)).toBe('PletherOracle__PriceOutOfOrder')
    expect(isPerpsOracleSyncError(error)).toBe(true)
  })

  it('pairs decoded names with their own arguments', () => {
    const error = { args: [8], cause: { data: { errorName: 'OrderRouter__PredictableOpenInvalid', args: [6] } } }
    expect(getPerpsErrorMessage(error, 'review')).toContain('Initial margin is too low')
    expect(getPerpsErrorMessage({ args: [8], cause: { errorName: 'OrderRouter__PredictableOpenInvalid' } }, 'review'))
      .not.toContain('100 plDXY increments')
  })

  it('prefers underlying revert data over outer request calldata', () => {
    const error = { data: ORACLE_SYNC_REVERT_DATA, cause: { data: encodeErrorResult({
      abi: PERPS_TEST_ERROR_ABI, errorName: 'OrderRouter__TooManyPendingOrders',
    }) } }
    expect(getPerpsContractErrorCode(error)).toBe('OrderRouter__TooManyPendingOrders')
    expect(isPerpsOracleSyncError(error)).toBe(false)
  })

  it.each([
    { signature: '0x8e3e110d' },
    { signature: '0x8e3e110d', data: '0x8e3e110d' },
    { request: { data: ORACLE_SYNC_REVERT_DATA } },
    { args: [ORACLE_SYNC_REVERT_DATA], address: ORACLE_SYNC_REVERT_DATA, hash: ORACLE_SYNC_REVERT_DATA },
    { transaction: { data: ORACLE_SYNC_REVERT_DATA }, calldata: ORACLE_SYNC_REVERT_DATA },
    { unrelated: { errorName: 'PletherOracle__PriceOutOfOrder' } },
    new Error('Network request failed'),
    new Error('Unknown error'),
  ])('does not infer ordering failures from unrelated metadata: %j', error => {
    expect(isPerpsOracleSyncError(error)).toBe(false)
    expect(getPerpsContractErrorCode(error)).toBeUndefined()
  })

  it('handles cycles and throwing getters without hiding other valid fields', () => {
    const error = Object.defineProperty({ raw: ORACLE_SYNC_REVERT_DATA }, 'cause', { get() { throw new Error('private') } })
    const cycle: { cause?: unknown; error?: unknown } = { error }
    cycle.cause = cycle
    expect(isPerpsOracleSyncError(cycle)).toBe(true)
    expect(getPerpsErrorMessage(error, 'review')).toContain('older than the stored mark')
    const malformed = Object.defineProperty({}, 'cause', { get() { throw new Error('private') } })
    expect(isPerpsOracleSyncError(malformed)).toBe(false)
    expect(getPerpsErrorMessage(malformed, 'review')).toContain('No order was submitted')
  })

  it('bounds traversal to eight levels and 64 objects', () => {
    let error: object = { raw: ORACLE_SYNC_REVERT_DATA }
    for (let i = 0; i < 7; i++) error = { cause: error }
    expect(isPerpsOracleSyncError(error)).toBe(true)
    expect(isPerpsOracleSyncError({ cause: error })).toBe(false)
    let visited = 0
    const tree = (depth: number): object => Object.defineProperties({}, {
      cause: { get() { visited++; return depth ? tree(depth - 1) : undefined } },
      error: { get() { return depth ? tree(depth - 1) : undefined } },
    })
    expect(isPerpsOracleSyncError(tree(7))).toBe(false)
    expect(visited).toBe(64)
  })

  it('uses safe review guidance for generic viem failures without assuming a cause', () => {
    const error = { shortMessage: 'An unknown error occurred while executing the contract function "getLatestPrice".',
      cause: new Error('execution reverted') }
    expect(getPerpsErrorMessage(error, 'review')).toBe('Order review is unavailable. No order was submitted. Refresh and try again.')
    expect(isPerpsOracleSyncError(error)).toBe(false)
    expect(getPerpsErrorMessage(error, 'execute')).toBe(error.shortMessage)
  })

  it('recognizes encoded errors through Error.cause and decoded metadata', () => {
    const data = encodeErrorResult({ abi: PERPS_TEST_ERROR_ABI, errorName: 'PletherOracle__PriceOutOfOrder', args: [1n, 2n] })
    expect(isPerpsOracleSyncError(new Error('Wrapped', { cause: { data } }))).toBe(true)
    expect(isPerpsOracleSyncError({ cause: { errorName: 'OrderRouter__MarkPriceOutOfOrder' } })).toBe(true)
  })
  it('does not classify displayed English, unrelated errors, or malformed data', () => {
    expect(isPerpsOracleSyncError(new Error('The oracle update is older than the stored mark.'))).toBe(false)
    expect(isPerpsOracleSyncError({ errorName: 'PletherOracle__StalePrice' })).toBe(false)
    expect(isPerpsOracleSyncError({ data: '0xabcd' })).toBe(false)
  })

  it('decodes CfdOrderPolicyEvaluator__SlippageToleranceTooTight from BundlerRequestError and KernelRpcError simulation diagnostics', () => {
    const data = encodeErrorResult({
      abi: PERPS_TEST_ERROR_ABI,
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_750_000n],
    })
    const onchainMessage = getPerpsErrorMessage({ revertData: data, terminalStatus: 'execution-reverted' }, 'commit')
    expect(onchainMessage).toContain('Max slippage is too tight')
    expect(onchainMessage).not.toContain('CfdOrderPolicyEvaluator__')

    const simMessage = getPerpsErrorMessage({
      reason: 'SIMULATION_FAILED',
      contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      revertSelector: data.slice(0, 10),
    }, 'commit')
    expect(simMessage).toContain('Max slippage is too tight')
    expect(getPerpsContractErrorCode({
      reason: 'SIMULATION_FAILED',
      contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
    })).toBe('CfdOrderPolicyEvaluator__SlippageToleranceTooTight')
  })

  it('humanizes unmapped ABI errors into plain English without falling back to RPC-missing-error copy', () => {
    const data = encodeErrorResult({
      abi: PERPS_TEST_ERROR_ABI,
      errorName: 'OrderRouter__OraclePolicyMismatch',
      args: [],
    })
    const message = getPerpsErrorMessage({ cause: { raw: data } }, 'commit')
    expect(message).toContain('oracle policy mismatch')
    expect(message).not.toContain('RPC did not return a contract error')
    expect(message).not.toContain('OrderRouter__')
  })

  it('unwraps nested RPC transport causes and maps opaque viem commitOrder errors to safe fallbacks', () => {
    const opaqueCommit = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32000, details: 'intrinsic gas too low' },
    }
    expect(getPerpsErrorMessage(opaqueCommit, 'commit')).toContain('RPC did not return a contract error')
    expect(getPerpsErrorMessage(opaqueCommit, 'protection')).toContain('TP/SL could not be updated')

    const rateLimited = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32005, details: 'RPC rate limit exceeded' },
    }
    expect(getPerpsErrorMessage(rateLimited, 'commit')).toContain('Too many requests are in progress')

    const rpcUnavailable = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32002, details: 'RPC unavailable; reconcile transaction hashes before retrying' },
    }
    expect(getPerpsErrorMessage(rpcUnavailable, 'commit')).toContain('The connection failed')

    const httpRateLimited = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: new HttpRequestError({ url: '/api/perps/v1/rpc', status: 429 }),
    }
    expect(getPerpsErrorMessage(httpRateLimited, 'commit')).toContain('Too many requests are in progress')

    const timedOut = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: Object.assign(new Error('The request took too long'), { name: 'TimeoutError' }),
    }
    expect(getPerpsErrorMessage(timedOut, 'commit')).toContain('request timed out')

    const httpWrappedTimeout = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: new HttpRequestError({
        url: '/api/perps/v1/rpc',
        cause: Object.assign(new Error('The request took too long'), { name: 'TimeoutError' }),
      }),
    }
    expect(getPerpsErrorMessage(httpWrappedTimeout, 'commit')).toContain('request timed out')

    const http400 = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: new HttpRequestError({ url: '/api/perps/v1/rpc', status: 400, details: 'Invalid public RPC request' }),
    }
    expect(getPerpsErrorMessage(http400, 'commit')).toContain('RPC did not return a contract error')
    expect(getPerpsErrorMessage(http400, 'commit')).not.toContain('connection failed')
  })

  it('decodes raw TrancheVault__ShareSupplyLimitExceeded and HousePool__UnassignedAssetsUnderbacked bytes', () => {
    expect(getPerpsErrorMessage({ cause: { raw: '0x54de5ac1' } }, 'deposit'))
      .toBe('This deposit exceeds the vault share supply limit. Try a smaller amount.')
    expect(getPerpsErrorMessage({ cause: { raw: '0x01840768' } }, 'deposit'))
      .toBe('The pool cannot cover unassigned LP assets right now. Try again after the next settlement.')
  })

  it('maps Core v2.1.0 open code 11, commit validation 12, pending-order withdraw, and pool-epoch oracle errors', () => {
    expect(getPerpsOpenRevertMessage(11)).toContain('protocol numeric limits')
    expect(encodedErrorMessage('OrderRouter__CommitValidation', [12])).toContain('protocol treasury account')
    expect(encodedErrorMessage('CfdEngine__WithdrawBlockedByOpenPosition', [], 'withdraw')).toContain('open position or pending orders')
    expect(encodedErrorMessage('PletherOracle__PoolEpochComponentTooOld', [100n, 200n], 'execute')).toContain('older than the current pool epoch')
  })
})
