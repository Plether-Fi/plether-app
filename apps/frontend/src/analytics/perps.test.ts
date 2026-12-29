import { beforeEach, describe, expect, it, vi } from 'vitest'
import { encodeErrorResult } from 'viem'
import { PERPS_ORDER_POLICY_EVALUATOR_ABI } from '../contracts/abis'
import { resetInsightsAttributionForTests } from './attribution'
import { reportedTransactionError } from './transactionErrors'
import {
  perpsErrorCategory,
  perpsErrorProperties,
  trackPerpsMarginLifecycle,
  trackPerpsOrderLifecycle,
  trackPerpsPageViewed,
  trackPerpsSponsoredOperation,
  trackPerpsValidationBlocked,
  trackPerpsValidationState,
} from './perps'

const analyticsMock = vi.hoisted(() => ({
  captureAnalyticsEvent: vi.fn(),
  captureFrontendLog: vi.fn(),
}))

vi.mock('./client', () => ({
  captureAnalyticsEvent: analyticsMock.captureAnalyticsEvent,
  captureFrontendLog: analyticsMock.captureFrontendLog,
}))

describe('perps structured logs', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    resetInsightsAttributionForTests()
    window.history.replaceState({}, '', '/')
  })

  it('records pending account confirmation as an expected rejection, not an infrastructure failure', () => {
    trackPerpsSponsoredOperation('failed', { reason_code: 'ACCOUNT_DEPLOYMENT_PENDING' })
    expect(analyticsMock.captureFrontendLog).toHaveBeenCalledWith(
      'warn', 'Sponsored operation did not complete',
      expect.objectContaining({ reason_code: 'ACCOUNT_DEPLOYMENT_PENDING', outcome: 'rejected' }),
    )
  })

  it('logs order failures with stable messages and structured context', () => {
    trackPerpsOrderLifecycle('commit_failed', {
      error_category: 'user_rejected',
      chain_state: 'correct_chain',
    })

    expect(analyticsMock.captureFrontendLog).toHaveBeenCalledWith(
      'warn',
      'perps order lifecycle failed',
      {
        surface: 'perps',
        error_category: 'user_rejected',
        chain_state: 'correct_chain',
        component: 'perps_trade_ticket',
        operation: 'order_commit',
        outcome: 'failure',
      }
    )
  })

  it('uses error severity for non-user-rejected failures', () => {
    trackPerpsOrderLifecycle('reveal_failed', {
      error_category: 'timeout_or_expired',
    })

    expect(analyticsMock.captureFrontendLog).toHaveBeenCalledWith(
      'error',
      'perps order lifecycle failed',
      expect.objectContaining({
        operation: 'order_reveal',
        error_category: 'timeout_or_expired',
      })
    )
  })

  it('logs margin failures but not successful lifecycle events', () => {
    trackPerpsMarginLifecycle('deposit_succeeded')
    expect(analyticsMock.captureFrontendLog).not.toHaveBeenCalled()

    trackPerpsMarginLifecycle('withdraw_failed', {
      error_category: 'unknown',
    })

    expect(analyticsMock.captureFrontendLog).toHaveBeenCalledWith(
      'error',
      'perps margin lifecycle failed',
      expect.objectContaining({
        operation: 'margin_withdraw',
        outcome: 'failure',
      })
    )
  })

  it('classifies reported contract reverts, wallet declines, and slippage reverts from structured error codes', () => {
    const context = { surface: 'perps' as const, action: 'commit', stage: 'submission' }

    const contractRevert = reportedTransactionError(
      { terminalStatus: 'execution-reverted' },
      'The contract rejected this transaction. Refresh account state and review the action before trying again.',
      context
    )
    const walletDecline = reportedTransactionError(
      { code: 4001 },
      'You declined the request in your wallet. Review the transaction again when you are ready.',
      context
    )
    const slippageData = encodeErrorResult({
      abi: PERPS_ORDER_POLICY_EVALUATOR_ABI.filter(item => item.type === 'error'),
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_250_000n],
    })
    const slippageRevert = reportedTransactionError(
      { cause: { raw: slippageData } },
      'Max slippage is too tight against the protocol\'s on-chain mark price.',
      context
    )

    vi.clearAllMocks()

    expect(perpsErrorCategory(contractRevert)).toBe('contract_revert')
    expect(perpsErrorCategory(walletDecline)).toBe('user_rejected')
    expect(perpsErrorCategory(slippageRevert)).toBe('slippage')

    trackPerpsOrderLifecycle('commit_failed', perpsErrorProperties(contractRevert))
    trackPerpsOrderLifecycle('commit_failed', perpsErrorProperties(walletDecline))
    trackPerpsOrderLifecycle('commit_failed', perpsErrorProperties(slippageRevert))

    expect(analyticsMock.captureFrontendLog).toHaveBeenNthCalledWith(
      1,
      'error',
      'perps order lifecycle failed',
      expect.objectContaining({
        error_category: 'contract_revert',
        error_code: 'CONTRACT_REVERTED',
        support_reference: expect.stringMatching(/^tx-[\da-f-]{36}$/),
      })
    )
    expect(analyticsMock.captureFrontendLog).toHaveBeenNthCalledWith(
      2,
      'warn',
      'perps order lifecycle failed',
      expect.objectContaining({
        error_category: 'user_rejected',
        error_code: 'WALLET_DECLINED',
        support_reference: expect.stringMatching(/^tx-[\da-f-]{36}$/),
      })
    )
    expect(analyticsMock.captureFrontendLog).toHaveBeenNthCalledWith(
      3,
      'error',
      'perps order lifecycle failed',
      expect.objectContaining({
        error_category: 'slippage',
        error_code: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
        support_reference: expect.stringMatching(/^tx-[\da-f-]{36}$/),
      })
    )
  })

  it('does not misclassify plain contract or engine rejection copy as user_rejected', () => {
    expect(perpsErrorCategory(new Error('The contract rejected this transaction.'))).toBe('contract_revert')
    expect(perpsErrorCategory(new Error('The engine rejected this open order.'))).toBe('contract_revert')
    expect(perpsErrorCategory(new Error('You declined the request in your wallet.'))).toBe('user_rejected')
  })

  it('separates validation state events from blocked user action events', () => {
    trackPerpsValidationState('trading_account_operation_pending', { direction: 'long' })
    trackPerpsValidationBlocked('margin_shortfall', { action_kind: 'commit_order' })

    expect(analyticsMock.captureAnalyticsEvent).toHaveBeenNthCalledWith(
      1,
      'perps validation state',
      { surface: 'perps', validation_reason: 'trading_account_operation_pending', direction: 'long' }
    )
    expect(analyticsMock.captureAnalyticsEvent).toHaveBeenNthCalledWith(
      2,
      'perps validation blocked',
      { surface: 'perps', validation_reason: 'margin_shortfall', action_kind: 'commit_order' }
    )
  })

  it('attaches allowlisted Insights Macro attribution to page viewed, commit_started, and executed events', () => {
    window.history.replaceState({}, '', '/?src=insights&macro=nfp&utm_medium=social')
    trackPerpsPageViewed()
    trackPerpsOrderLifecycle('commit_started', { direction: 'long', reduce_only: false })
    trackPerpsOrderLifecycle('executed', { direction: 'long', reduce_only: false })
    trackPerpsOrderLifecycle('commit_succeeded', { direction: 'long', reduce_only: false })

    expect(analyticsMock.captureAnalyticsEvent).toHaveBeenNthCalledWith(1, 'perps page viewed', {
      surface: 'perps',
      arrival_source: 'insights',
      arrival_destination: 'trade',
      macro_surface: 'nfp',
    })
    expect(analyticsMock.captureAnalyticsEvent).toHaveBeenNthCalledWith(2, 'perps order commit_started', {
      surface: 'perps',
      arrival_source: 'insights',
      arrival_destination: 'trade',
      macro_surface: 'nfp',
      direction: 'long',
      reduce_only: false,
    })
    expect(analyticsMock.captureAnalyticsEvent).toHaveBeenNthCalledWith(3, 'perps order executed', {
      surface: 'perps',
      arrival_source: 'insights',
      arrival_destination: 'trade',
      macro_surface: 'nfp',
      direction: 'long',
      reduce_only: false,
    })
    expect(analyticsMock.captureAnalyticsEvent).toHaveBeenNthCalledWith(4, 'perps order commit_succeeded', {
      surface: 'perps',
      direction: 'long',
      reduce_only: false,
    })
  })
})
