import { act, renderHook, waitFor } from '@testing-library/react'
import { Result } from 'better-result'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import type { Address } from 'viem'

const clientMocks = vi.hoisted(() => ({
  getStatus: vi.fn(),
  getDepositAddressStatus: vi.fn(),
}))

vi.mock('../../bridge/client', () => ({
  bridgeClient: {
    getStatus: clientMocks.getStatus,
    getDepositAddressStatus: clientMocks.getDepositAddressStatus,
  },
}))

import {
  clearActiveDepositAddress,
  resetBridgeJournalMemoryForTests,
  saveActiveDepositAddress,
  savePendingBridge,
} from '../../bridge/journal'
import {
  getPendingDepositBanner,
  selectDefaultDepositTab,
  usePendingDepositWatcher,
} from '../usePendingDepositWatcher'

const OWNER: Address = '0x1111111111111111111111111111111111111111'
const BASE_USDC = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913' as const

beforeEach(() => {
  vi.clearAllMocks()
  resetBridgeJournalMemoryForTests()
})

describe('usePendingDepositWatcher', () => {
  it('hydrates a persisted Relay deposit address on load and flips to arrived when background poll settles', async () => {
    await saveActiveDepositAddress({
      ownerAddress: OWNER,
      originChainId: 8453,
      originToken: BASE_USDC,
      originTokenSymbol: 'USDC',
      originTokenDecimals: 6,
      depositAddress: '0xA3a94f91e9073343589013950D8ceE140651F849',
      depositAddressType: 'open',
      requestId: `0x${'ab'.repeat(32)}`,
      refundTo: OWNER,
      estimatedUsdgFormatted: '249.82',
      relayerFeeUsd: '0.06',
      gasFeeUsd: '0.001',
      timeEstimateSeconds: 1,
      preBridgeArbUsdgBalance: '0',
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    })

    clientMocks.getDepositAddressStatus.mockResolvedValue(
      Result.ok({
        provider: 'relay',
        status: 'success',
        requestId: `0x${'ab'.repeat(32)}`,
        originTxHash: `0x${'11'.repeat(32)}`,
        destinationTxHash: `0x${'22'.repeat(32)}`,
        receivedUsdgAmount: '249820000',
        revertReason: null,
        updatedAtMs: Date.now(),
      }),
    )

    const onFundsArrived = vi.fn()
    const { result } = renderHook(() =>
      usePendingDepositWatcher({
        ownerAddress: OWNER,
        enabled: true,
        depositAddressEnabled: true,
        modalOpen: false,
        onFundsArrived,
      }),
    )

    await waitFor(() => {
      expect(result.current.depositAddress?.status).toBe('ready')
    })

    expect(result.current.depositAddress).toEqual({
      status: 'ready',
      originChainName: 'Base',
      tokenSymbol: 'USDC',
      amountDisplay: '249.82',
    })
    expect(onFundsArrived).toHaveBeenCalledTimes(1)

    const banner = getPendingDepositBanner(result.current.bridgeDeposit, result.current.depositAddress)
    expect(banner).toEqual({
      tab: 'transfer',
      tone: 'arrived',
      label: '249.82 USDG arrived',
      ctaLabel: 'Deposit to margin',
    })

    // Clearing the active deposit address updates the watcher immediately via journal subscription.
    await act(async () => {
      await clearActiveDepositAddress(OWNER)
    })
    await waitFor(() => {
      expect(result.current.depositAddress).toBeNull()
    })
  })

  it('pauses background polling while the deposit modal is open and hydrates pending bridges on reload', async () => {
    await savePendingBridge({
      ownerAddress: OWNER,
      depositMode: 'owner_wallet',
      originTxHash: `0x${'aa'.repeat(32)}`,
      fromChainId: 8453,
      fromToken: BASE_USDC,
      fromTokenSymbol: 'USDC',
      fromTokenDecimals: 6,
      fromAmount: '100000000',
      tool: 'across',
      toolName: 'Across',
      expectedUsdgAmount: '99850000',
      expectedUsdgMin: '99350000',
      preBridgeArbUsdgBalance: '0',
      createdAtMs: Date.now(),
    })

    const { result } = renderHook(() =>
      usePendingDepositWatcher({
        ownerAddress: OWNER,
        enabled: true,
        depositAddressEnabled: true,
        modalOpen: true,
      }),
    )

    await waitFor(() => {
      expect(result.current.bridgeDeposit?.status).toBe('in_progress')
    })
    expect(clientMocks.getStatus).not.toHaveBeenCalled()
    expect(getPendingDepositBanner(result.current.bridgeDeposit, null)).toEqual({
      tab: 'bridge',
      tone: 'active',
      label: 'Bridge deposit in progress',
      ctaLabel: 'View status',
    })
  })

  it('marks an unused waiting deposit address banner dismissible and clears it on dismiss', async () => {
    await saveActiveDepositAddress({
      ownerAddress: OWNER,
      originChainId: 1,
      originToken: '0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48',
      originTokenSymbol: 'USDC',
      originTokenDecimals: 6,
      depositAddress: '0xA3a94f91e9073343589013950D8ceE140651F849',
      depositAddressType: 'open',
      requestId: `0x${'cd'.repeat(32)}`,
      refundTo: OWNER,
      estimatedUsdgFormatted: '99.92',
      relayerFeeUsd: '0',
      gasFeeUsd: '0',
      timeEstimateSeconds: 1,
      preBridgeArbUsdgBalance: '0',
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    })

    const { result } = renderHook(() =>
      usePendingDepositWatcher({
        ownerAddress: OWNER,
        enabled: true,
        depositAddressEnabled: true,
        modalOpen: true,
      }),
    )

    await waitFor(() => {
      expect(result.current.depositAddress?.status).toBe('waiting')
    })

    expect(getPendingDepositBanner(null, result.current.depositAddress)).toEqual({
      tab: 'transfer',
      tone: 'active',
      label: 'Ethereum USDC deposit active',
      ctaLabel: 'View address',
      dismissible: true,
    })

    act(() => {
      result.current.dismissWaitingDepositAddress()
    })

    await waitFor(() => {
      expect(result.current.depositAddress).toBeNull()
    })
  })
})

describe('selectDefaultDepositTab', () => {
  it('defaults zero-balance Privy embedded wallets to Transfer / CEX and external EVM wallets to Bridge / Swap', () => {
    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: null,
      ownerWalletBalance: 0n,
      tradingAccountBalance: 0n,
      isEmbeddedOwnerWallet: true,
    })).toBe('transfer')

    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: null,
      ownerWalletBalance: 0n,
      tradingAccountBalance: 0n,
      isEmbeddedOwnerWallet: false,
    })).toBe('bridge')
  })

  it('treats dust Arbitrum USDG balances (< 1 USDG) as empty so users still land on Bridge / Transfer', () => {
    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: null,
      ownerWalletBalance: 40_000n, // 0.04 USDG dust
      tradingAccountBalance: 0n,
      isEmbeddedOwnerWallet: true,
    })).toBe('transfer')

    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: null,
      ownerWalletBalance: 999_999n, // 0.999999 USDG dust
      tradingAccountBalance: 500_000n,
      isEmbeddedOwnerWallet: false,
    })).toBe('bridge')

    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: null,
      ownerWalletBalance: 1_000_000n, // 1.00 USDG
      tradingAccountBalance: 0n,
      isEmbeddedOwnerWallet: false,
    })).toBe('direct')
  })

  it('prioritizes arrived funds over existing Arbitrum USDG balances', () => {
    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: {
        status: 'ready',
        originChainName: 'Base',
        tokenSymbol: 'USDC',
        amountDisplay: '249.82',
      },
      ownerWalletBalance: 500_000_000n,
      tradingAccountBalance: 0n,
      isEmbeddedOwnerWallet: false,
    })).toBe('transfer')

    expect(selectDefaultDepositTab({
      isBridgeDepositAvailable: true,
      isDepositAddressAvailable: true,
      pendingBridge: null,
      pendingDepositAddress: null,
      ownerWalletBalance: 500_000_000n,
      tradingAccountBalance: 0n,
      isEmbeddedOwnerWallet: true,
    })).toBe('direct')
  })
})
