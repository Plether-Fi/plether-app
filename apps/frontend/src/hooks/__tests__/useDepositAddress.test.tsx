import { act, renderHook, waitFor } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { Result } from 'better-result'
import type { Address } from 'viem'

const mockState = vi.hoisted(() => ({
  getPublicClient: vi.fn(),
  switchChainAsync: vi.fn(),
  createDepositAddress: vi.fn(),
  getDepositAddressStatus: vi.fn(),
}))

vi.mock('@wagmi/core', () => ({
  getPublicClient: mockState.getPublicClient,
}))

vi.mock('wagmi', () => ({
  useConfig: () => ({ chains: [] }),
  useSwitchChain: () => ({
    switchChainAsync: mockState.switchChainAsync,
    isPending: false,
  }),
}))

vi.mock('../../bridge/client', () => ({
  bridgeClient: {
    name: 'lifi',
    getConfig: vi.fn(),
    getQuote: vi.fn(),
    getStatus: vi.fn(),
    createDepositAddress: mockState.createDepositAddress,
    getDepositAddressStatus: mockState.getDepositAddressStatus,
  },
}))

vi.mock('../../analytics/perps', () => ({
  trackPerpsBridgeEvent: vi.fn(),
}))

import {
  clearActiveDepositAddress,
  resetBridgeJournalMemoryForTests,
} from '../../bridge/journal'
import { BRIDGE_DESTINATION_USDG_ADDRESS, RELAY_SOLANA_CHAIN_ID } from '../../bridge/registry'
import { useDepositAddress } from '../useDepositAddress'

const OWNER: Address = '0x1111111111111111111111111111111111111111'
const SOL_USDC = 'EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v'
const SOL_REFUND = 'GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ'
const SOL_DEPOSIT = '7TWyMToy7DVxiN19GAj35uj2eVu1LpxtG3auTKmoRraY'
const REQ_ID = `0x${'ab'.repeat(32)}`

beforeEach(async () => {
  vi.clearAllMocks()
  resetBridgeJournalMemoryForTests()
  await clearActiveDepositAddress(OWNER)
})

describe('useDepositAddress', () => {
  it('generates a Relay Solana deposit address, polls until settled, and completes gasless margin handoff', async () => {
    const onDepositToMargin = vi.fn(async () => undefined)
    const onBalanceRefresh = vi.fn()

    mockState.createDepositAddress.mockResolvedValueOnce(Result.ok({
      provider: 'relay',
      requestId: REQ_ID,
      depositAddress: SOL_DEPOSIT,
      depositAddressType: 'open',
      originChainId: RELAY_SOLANA_CHAIN_ID,
      originToken: SOL_USDC,
      destinationChainId: 42161,
      destinationToken: BRIDGE_DESTINATION_USDG_ADDRESS,
      recipient: OWNER,
      refundTo: SOL_REFUND,
      referenceAmount: '100000000',
      estimatedUsdgAmount: '99910000',
      minimumUsdgAmount: '99410000',
      estimatedUsdgFormatted: '99.91',
      relayerFeeUsd: '0.07',
      gasFeeUsd: '0.001',
      totalImpactPercent: '-0.07',
      timeEstimateSeconds: 1,
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    }))

    mockState.getDepositAddressStatus.mockResolvedValueOnce(Result.ok({
      provider: 'relay',
      status: 'success',
      requestId: REQ_ID,
      originTxHash: '5eykt4UsFv8P8NJdTREpY1vzqKqZKvdp',
      destinationTxHash: `0x${'cd'.repeat(32)}`,
      receivedUsdgAmount: '149880000',
      revertReason: null,
      updatedAtMs: Date.now(),
    }))

    mockState.getPublicClient.mockReturnValue({
      readContract: vi.fn(async () => 149_880_000n),
    })

    const { result } = renderHook(() => useDepositAddress({
      ownerAddress: OWNER,
      connectedChainId: 42161,
      currentOwnerUsdgBalance: 0n,
      onBalanceRefresh,
      onDepositToMargin,
    }))

    await act(async () => {
      await result.current.generateDepositAddress({
        originChainId: RELAY_SOLANA_CHAIN_ID,
        originToken: SOL_USDC,
        refundTo: SOL_REFUND,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => {
      expect(result.current.stage).toBe('ready_to_deposit')
    })
    expect(result.current.depositableAmount).toBe(149_880_000n)
    expect(result.current.activeRecord?.depositAddress).toBe(SOL_DEPOSIT)

    await act(async () => {
      await result.current.completeMarginDeposit()
    })

    expect(onDepositToMargin).toHaveBeenCalledWith(149_880_000n)
    expect(result.current.stage).toBe('completed')
    expect(result.current.creditedAmount).toBe(149_880_000n)
    expect(onBalanceRefresh).toHaveBeenCalled()
  })

  it('transitions to refunded when Relay returns refund status', async () => {
    mockState.createDepositAddress.mockResolvedValueOnce(Result.ok({
      provider: 'relay',
      requestId: REQ_ID,
      depositAddress: SOL_DEPOSIT,
      depositAddressType: 'open',
      originChainId: RELAY_SOLANA_CHAIN_ID,
      originToken: SOL_USDC,
      destinationChainId: 42161,
      destinationToken: BRIDGE_DESTINATION_USDG_ADDRESS,
      recipient: OWNER,
      refundTo: SOL_REFUND,
      referenceAmount: '100000000',
      estimatedUsdgAmount: '99910000',
      minimumUsdgAmount: '99410000',
      estimatedUsdgFormatted: '99.91',
      relayerFeeUsd: '0.07',
      gasFeeUsd: '0.001',
      totalImpactPercent: '-0.07',
      timeEstimateSeconds: 1,
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    }))
    mockState.getDepositAddressStatus.mockResolvedValueOnce(Result.ok({
      provider: 'relay',
      status: 'refund',
      requestId: REQ_ID,
      revertReason: 'Slippage exceeded',
      updatedAtMs: Date.now(),
    }))

    const { result } = renderHook(() => useDepositAddress({
      ownerAddress: OWNER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await act(async () => {
      await result.current.generateDepositAddress({
        originChainId: RELAY_SOLANA_CHAIN_ID,
        originToken: SOL_USDC,
        refundTo: SOL_REFUND,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => {
      expect(result.current.stage).toBe('refunded')
    })
  })
})
