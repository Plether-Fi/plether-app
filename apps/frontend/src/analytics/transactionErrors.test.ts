import { beforeEach, describe, expect, it, vi } from 'vitest'
import { encodeErrorResult, HttpRequestError } from 'viem'
import { PERPS_ORDER_POLICY_EVALUATOR_ABI } from '../contracts/abis'
import { asSponsorRequestError, BundlerRequestError, sponsorReasonMessage } from '../perps-aa/errors'
import {
  getReportedTransactionFailure,
  getTransactionFailureCode,
  reportTransactionFailure,
  reportedTransactionError,
} from './transactionErrors'
import { captureAnalyticsEvent, captureFrontendLog, sanitizeAnalyticsProperties } from './client'

vi.mock('./client', async importOriginal => ({
  ...await importOriginal<typeof import('./client')>(), captureAnalyticsEvent: vi.fn(), captureFrontendLog: vi.fn(),
}))
const context = { surface: 'perps' as const, action: 'commit', stage: 'submission' }
beforeEach(() => { vi.clearAllMocks() })

describe('transaction failure reporting', () => {
  it('correlates wrapped HTTP deadline refusals with the sponsored attempt without exposing payloads', () => {
    const attemptId = crypto.randomUUID()
    const original = new HttpRequestError({ url: 'https://private.example/secret', status: 400,
      body: { signature: 'secret-signature', account: `0x${'12'.repeat(20)}` },
      details: JSON.stringify({ data: { reason: 'DEADLINE_TOO_CLOSE' } }),
    })
    const first = reportTransactionFailure(original, undefined, { ...context, attemptId })
    const wrapped = reportedTransactionError(new Error('wrapper', { cause: original }), 'Approval took too long.', context)
    expect(wrapped.message).toContain(`Support reference: ${attemptId}`)
    expect(first.errorCode).toBe('DEADLINE_TOO_CLOSE')
    expect(first.message).toContain('Approval finished too close')
    expect(captureAnalyticsEvent).toHaveBeenCalledOnce()
    expect(captureAnalyticsEvent).toHaveBeenCalledWith('transaction failed', expect.objectContaining({
      support_reference: attemptId, attempt_id: attemptId, reason_code: 'DEADLINE_TOO_CLOSE', stage: 'submission',
    }))
    expect(JSON.stringify(vi.mocked(captureAnalyticsEvent).mock.calls)).not.toMatch(/secret|0x12|private\.example/)
    expect(captureFrontendLog).toHaveBeenCalledOnce()
  })

  it.each(['RECONCILER_STALE', 'RECONCILIATION_STALE'])('reports %s from the gateway with clear copy and a stable diagnostic', reason => {
    const attemptId = crypto.randomUUID()
    const original = { cause: { data: { reason, retryable: true, signature: 'private-signature' } } }
    const sponsorError = asSponsorRequestError(original)
    const failure = reportTransactionFailure(original, sponsorReasonMessage(sponsorError), {
      ...context, stage: 'requesting-sponsorship', attemptId,
    })
    expect(failure).toMatchObject({ supportReference: attemptId, errorCode: 'RECONCILIATION_STALE' })
    expect(failure.message).toContain('Gas sponsorship is temporarily unavailable')
    expect(failure.message).not.toContain('could not confirm')
    expect(captureAnalyticsEvent).toHaveBeenCalledWith('transaction failed', expect.objectContaining({
      attempt_id: attemptId, reason_code: 'RECONCILIATION_STALE', stage: 'requesting-sponsorship',
    }))
    expect(JSON.stringify(vi.mocked(captureAnalyticsEvent).mock.calls)).not.toContain('private-signature')
  })
  it('keeps a transaction hash in the UI only and reports new failures with different references', () => {
    const hash = `0x${'ab'.repeat(32)}`
    const error = Object.assign(new Error('provider dump'), { transactionHash: hash })
    const result = reportedTransactionError(error, 'Confirmation failed.', context)
    expect(result.message).toContain(`Transaction: ${hash}`)
    expect(result.message).toMatch(/Support reference: tx-[\da-f-]{36}/)
    const next = reportTransactionFailure(new Error('other failure'), undefined, context)
    expect(result.message).not.toContain(next.supportReference)
    expect(JSON.stringify(vi.mocked(captureAnalyticsEvent).mock.calls)).not.toContain(hash)
  })

  it('does not duplicate a known failure when the recovery store only knows that it failed', () => {
    const attemptId = crypto.randomUUID()
    reportTransactionFailure({ code: 4001 }, undefined, { ...context, attemptId })
    const stored = reportTransactionFailure({ terminalStatus: 'signature-declined' }, undefined, { ...context, attemptId })
    reportTransactionFailure({ reason: 'UNKNOWN' }, undefined, { ...context, attemptId })
    expect(stored.errorCode).toBe('WALLET_DECLINED')
    expect(captureAnalyticsEvent).toHaveBeenCalledOnce()
  })

  it('keeps a single support reference when a reported error crosses another UI boundary', () => {
    const error = reportedTransactionError(new Error('Failed to fetch'), 'Failed to fetch', context)
    const wrapped = reportedTransactionError(error, error.message, context)
    expect(wrapped.message.match(/Support reference:/g)).toHaveLength(1)
    expect(wrapped.message).toBe(error.message)
    expect(captureAnalyticsEvent).toHaveBeenCalledOnce()
  })

  it('records a changed recovery outcome for the same attempt', () => {
    const attemptId = crypto.randomUUID()
    reportTransactionFailure({ reason: 'SUBMISSION_OUTCOME_UNKNOWN' }, undefined, { ...context, attemptId })
    reportTransactionFailure({ terminalStatus: 'execution-reverted' }, undefined, { ...context, attemptId })
    expect(captureAnalyticsEvent).toHaveBeenCalledTimes(2)
  })

  it('survives telemetry failures and hostile or cyclic provider objects', () => {
    vi.mocked(captureAnalyticsEvent).mockImplementationOnce(() => { throw new Error('offline') })
    const error = Object.create(null) as Record<string, unknown>
    error.cause = error
    Object.defineProperty(error, 'reason', { get() { throw new Error('hostile getter') } })
    expect(() => reportTransactionFailure(error, 'HTTP request failed. Request body: secret', context)).not.toThrow()
    expect(reportTransactionFailure(undefined, 'Raw Call Arguments: secret', context).message).not.toContain('secret')
  })

  it('allows random support references through the real analytics filter but rejects arbitrary identifiers', () => {
    const support_reference = `tx-${crypto.randomUUID()}`
    expect(sanitizeAnalyticsProperties({ support_reference, build_commit: 'abc123', signature: 'secret' }))
      .toEqual({ support_reference, build_commit: 'abc123' })
    expect(sanitizeAnalyticsProperties({ support_reference: 'https://private.example/key' })).toEqual({})
  })

  it('exposes structured failure metadata for wrapped wallet declines, contract reverts, and slippage errors', () => {
    const declined = reportedTransactionError({ code: 4001 }, 'Declined', context)
    expect(getTransactionFailureCode(declined)).toBe('WALLET_DECLINED')
    expect(getReportedTransactionFailure(declined)).toMatchObject({ errorCode: 'WALLET_DECLINED' })

    const reverted = reportedTransactionError({ terminalStatus: 'execution-reverted' }, 'The contract rejected this transaction.', context)
    expect(getTransactionFailureCode(reverted)).toBe('CONTRACT_REVERTED')

    const slippageData = encodeErrorResult({
      abi: PERPS_ORDER_POLICY_EVALUATOR_ABI.filter(item => item.type === 'error'),
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_250_000n],
    })
    const slippage = reportedTransactionError({ cause: { raw: slippageData } }, 'Slippage error', context)
    expect(getTransactionFailureCode(slippage)).toBe('CfdOrderPolicyEvaluator__SlippageToleranceTooTight')

    const fundingShortfall = Object.assign(new Error('shortfall'), { name: 'PerpsOrderFundingShortfallError' })
    expect(getTransactionFailureCode(fundingShortfall)).toBe('INSUFFICIENT_FREE_EQUITY')

    const opposingPosition = Object.assign(new Error('opposing'), { name: 'PerpsOrderPositionConflictError' })
    expect(getTransactionFailureCode(opposingPosition)).toBe('MUST_CLOSE_OPPOSING')

    expect(getTransactionFailureCode(new Error('The wallet transaction was declined.'))).toBe('WALLET_DECLINED')
  })

  it('reports decoded onchain contract error and inclusion status to PostHog while keeping tx hash local', () => {
    const txHash = `0x${'09'.repeat(32)}` as const
    const revertData = encodeErrorResult({
      abi: PERPS_ORDER_POLICY_EVALUATOR_ABI,
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_750_000n],
    })
    const revertSelector = revertData.slice(0, 10).toLowerCase() as `0x${string}`
    const bundlerError = new BundlerRequestError({
      message: 'The Trading Account operation reverted onchain.',
      terminalStatus: 'execution-reverted',
      retryable: false,
      onchainIncluded: true,
      transactionHash: txHash,
      revertData,
      revertSelector,
      revertSource: 'user_op',
      contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
    })

    const wrapped = reportedTransactionError(
      bundlerError,
      'Max slippage was too tight against the current onchain mark price.',
      { surface: 'perps', action: 'commit' },
    )
    expect(wrapped.message).toContain('Max slippage was too tight')
    expect(wrapped.message).toContain(`Transaction: ${txHash}`)
    expect(getReportedTransactionFailure(wrapped)).toMatchObject({
      errorCode: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      revertSelector,
      onchainIncluded: true,
      revertSource: 'user_op',
    })
    expect(captureAnalyticsEvent).toHaveBeenCalledWith('transaction failed', expect.objectContaining({
      error_code: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      reason_code: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      contract_error: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      revert_selector: revertSelector,
      onchain_included: true,
      revert_source: 'user_op',
    }))
    expect(JSON.stringify(vi.mocked(captureAnalyticsEvent).mock.calls)).not.toContain(txHash)
  })

  it('classifies nested RPC rate-limit, availability, and simulation gas errors behind opaque viem wrappers', () => {
    const rateLimited = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32005, details: 'RPC rate limit exceeded' },
    }
    expect(getTransactionFailureCode(rateLimited)).toBe('RATE_LIMITED')
    expect(reportTransactionFailure(rateLimited, rateLimited.shortMessage, context)).toMatchObject({
      errorCode: 'RATE_LIMITED',
      message: expect.stringContaining('Too many requests are in progress'),
    })

    const http429 = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: new HttpRequestError({ url: '/api/perps/v1/rpc', status: 429 }),
    }
    expect(getTransactionFailureCode(http429)).toBe('RATE_LIMITED')

    const rpcUnavailable = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32002, details: 'RPC unavailable; reconcile transaction hashes before retrying' },
    }
    expect(getTransactionFailureCode(rpcUnavailable)).toBe('NETWORK_ERROR')

    const intrinsicGas = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32000, details: 'intrinsic gas too low' },
    }
    expect(getTransactionFailureCode(intrinsicGas)).toBe('SIMULATION_FAILED')

    const outOfGas = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: { code: -32000, details: 'out of gas' },
    }
    expect(getTransactionFailureCode(outOfGas)).toBe('OUT_OF_GAS_OR_EMPTY_REVERT')

    const httpWrappedTimeout = {
      shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
      cause: new HttpRequestError({
        url: '/api/perps/v1/rpc',
        cause: Object.assign(new Error('The request took too long'), { name: 'TimeoutError' }),
      }),
    }
    expect(getTransactionFailureCode(httpWrappedTimeout)).toBe('REQUEST_TIMEOUT')

    const outerRevertWrappingRateLimit = {
      message: 'execution reverted',
      cause: { details: 'RPC rate limit exceeded' },
    }
    expect(getTransactionFailureCode(outerRevertWrappingRateLimit)).toBe('RATE_LIMITED')
  })
})
