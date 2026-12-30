import { act, renderHook, waitFor } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { marginClearinghouseFundingAbi } from '@plether-fi/perps-aa-client'
import { Result } from 'better-result'
import { encodeAbiParameters, encodeEventTopics, type Address, type Hex } from 'viem'

const mockState = vi.hoisted(() => ({
  getPublicClient: vi.fn(),
  getWalletClient: vi.fn(),
  switchChainAsync: vi.fn(),
  getStatus: vi.fn(),
}))

vi.mock('@wagmi/core', () => ({
  getPublicClient: mockState.getPublicClient,
  getWalletClient: mockState.getWalletClient,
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
    getStatus: mockState.getStatus,
  },
}))

vi.mock('../../analytics/perps', () => ({
  trackPerpsBridgeEvent: vi.fn(),
  perpsErrorProperties: () => ({}),
}))

import {
  clearPendingBridge,
  getPendingBridge,
  resetBridgeJournalMemoryForTests,
  savePendingBridge,
} from '../../bridge/journal'
import {
  BRIDGE_DESTINATION_USDG_ADDRESS,
  BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS,
  getBridgeToken,
} from '../../bridge/registry'
import type { BridgeQuote, PendingBridgeRecord } from '../../bridge/types'
import { useBridgeDeposit } from '../useBridgeDeposit'

const OWNER: Address = '0x1111111111111111111111111111111111111111'
const ROUTER: Address = '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE'
const ETH_USDT: Address = '0xdAC17F958D2ee523a2206206994597C13D831ec7'
const BASE_USDC: Address = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913'
const ARB_USDC: Address = '0xaf88d065e77c8cC2239327C5EDb3A432268e5831'
const TRADING_ACCOUNT: Address = '0x2222222222222222222222222222222222222222'
const ADAPTER: Address = '0x4444444444444444444444444444444444444444'
const TX_HASH: Hex = `0x${'cd'.repeat(32)}`
const APPROVE_RESET_HASH: Hex = `0x${'11'.repeat(32)}`
const APPROVE_EXACT_HASH: Hex = `0x${'22'.repeat(32)}`

function createQuote(overrides: Partial<BridgeQuote> = {}): BridgeQuote {
  const now = Date.now()
  return {
    id: 'quote-1',
    provider: 'lifi',
    tool: 'across',
    toolName: 'Across',
    fromChainId: 8453,
    toChainId: 42161,
    fromToken: BASE_USDC,
    toToken: BRIDGE_DESTINATION_USDG_ADDRESS,
    fromAddress: OWNER,
    toAddress: OWNER,
    fromAmount: '100000000',
    toAmount: '99850000',
    toAmountMin: '99350000',
    approvalAddress: ROUTER,
    executionDurationSeconds: 15,
    gasCostsUsd: '0.02',
    feeCostsUsd: '0.10',
    fromAmountUsd: '100.00',
    toAmountUsd: '99.85',
    transactionRequest: {
      chainId: 8453,
      to: ROUTER,
      data: '0xdeadbeef',
      value: '0',
      gasLimit: '250000',
    },
    quotedAtMs: now,
    expiresAtMs: now + 30_000,
    ...overrides,
  }
}

function savedArbitrumSwap(overrides: Partial<PendingBridgeRecord> = {}): PendingBridgeRecord {
  return {
    ownerAddress: OWNER,
    depositMode: 'atomic_margin',
    beneficiary: TRADING_ACCOUNT,
    depositAdapterAddress: ADAPTER,
    originTxHash: TX_HASH,
    fromChainId: 42161,
    fromToken: ARB_USDC,
    fromTokenSymbol: 'USDC',
    fromTokenDecimals: 6,
    fromAmount: '100000000',
    tool: 'nordstern',
    toolName: 'Nordstern Finance',
    expectedUsdgAmount: '99850000',
    expectedUsdgMin: '99350000',
    preBridgeArbUsdgBalance: '0',
    createdAtMs: Date.now(),
    ...overrides,
  }
}

function depositForLog(amount: bigint = 99_740_000n) {
  return {
    address: BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS,
    topics: encodeEventTopics({
      abi: marginClearinghouseFundingAbi,
      eventName: 'DepositFor',
      args: { payer: ADAPTER, account: TRADING_ACCOUNT },
    }),
    data: encodeAbiParameters([{ type: 'uint256' }], [amount]),
  }
}

function sameChainAtomicQuote(): BridgeQuote {
  return createQuote({
    depositMode: 'atomic_margin',
    beneficiary: TRADING_ACCOUNT,
    depositAdapterAddress: ADAPTER,
    fromChainId: 42161,
    fromToken: ARB_USDC,
    tool: 'nordstern',
    toolName: 'Nordstern Finance',
    transactionRequest: { chainId: 42161, to: ROUTER, data: '0xa83cbaa3', value: '0' },
  })
}

beforeEach(async () => {
  vi.clearAllMocks()
  resetBridgeJournalMemoryForTests()
  await clearPendingBridge(OWNER)
})

describe('useBridgeDeposit', () => {
  it('resumes a saved Arbitrum swap from its origin receipt after reopening', async () => {
    await savePendingBridge(savedArbitrumSwap())
    const waitForTransactionReceipt = vi.fn(async () => ({ status: 'success', logs: [depositForLog()] }))
    const sendTransaction = vi.fn()
    mockState.getPublicClient.mockReturnValue({
      chain: { id: 42161, name: 'Arbitrum One' },
      waitForTransactionReceipt,
      readContract: vi.fn(async () => 0n),
    })
    mockState.getWalletClient.mockResolvedValue({ sendTransaction })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: TRADING_ACCOUNT,
      depositAdapterAddress: ADAPTER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await waitFor(() => expect(result.current.stage).toBe('completed'))
    expect(waitForTransactionReceipt).toHaveBeenCalledWith(expect.objectContaining({ hash: TX_HASH }))
    expect(sendTransaction).not.toHaveBeenCalled()
    expect(result.current.creditedAmount).toBe(99_740_000n)
    expect(await getPendingBridge(OWNER)).toBeUndefined()
  })

  it('keeps the submitted hash and later confirms the same swap after a receipt timeout', async () => {
    let resolveLaterReceipt!: (receipt: { status: string; logs: ReturnType<typeof depositForLog>[] }) => void
    const laterReceipt = new Promise<{ status: string; logs: ReturnType<typeof depositForLog>[] }>((resolve) => {
      resolveLaterReceipt = resolve
    })
    const waitForTransactionReceipt = vi.fn()
      .mockRejectedValueOnce(new Error('Timed out waiting for transaction confirmation'))
      .mockImplementationOnce(() => laterReceipt)
    const sendTransaction = vi.fn(async () => TX_HASH)
    mockState.getPublicClient.mockReturnValue({
      chain: { id: 42161, name: 'Arbitrum One' },
      readContract: vi.fn(async ({ functionName }: { functionName: string }) =>
        functionName === 'allowance' ? 100_000_000n : 0n,
      ),
      waitForTransactionReceipt,
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 100_000_000n),
      estimateGas: vi.fn(async () => 300_000n),
    })
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 42161),
      sendTransaction,
    })
    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: TRADING_ACCOUNT,
      depositAdapterAddress: ADAPTER,
      verifyTradingAccount: async () => TRADING_ACCOUNT,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: sameChainAtomicQuote(),
        token: getBridgeToken(42161, ARB_USDC)!,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await act(async () => {
      await result.current.dismissPending()
    })
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })
    await waitFor(() => expect(waitForTransactionReceipt).toHaveBeenCalledTimes(2))
    expect(result.current.stage).toBe('verifying_receipt')
    await act(async () => {
      resolveLaterReceipt({ status: 'success', logs: [depositForLog()] })
    })
    await waitFor(() => expect(result.current.stage).toBe('completed'))
    expect(sendTransaction).toHaveBeenCalledTimes(1)
    expect(result.current.creditedAmount).toBe(99_740_000n)
  })

  it.each(['reverted', 'success'] as const)(
    'allows an acknowledged restart while the first origin receipt is pending and ignores its late %s result',
    async (firstReceiptStatus) => {
      const secondHash: Hex = `0x${'ef'.repeat(32)}`
      type Receipt = { status: string; logs: ReturnType<typeof depositForLog>[] }
      let resolveFirstReceipt!: (receipt: Receipt) => void
      let resolveSecondReceipt!: (receipt: Receipt) => void
      const firstReceipt = new Promise<Receipt>((resolve) => { resolveFirstReceipt = resolve })
      const secondReceipt = new Promise<Receipt>((resolve) => { resolveSecondReceipt = resolve })
      const waitForTransactionReceipt = vi.fn(({ hash }: { hash: Hex }) =>
        hash === TX_HASH ? firstReceipt : secondReceipt,
      )
      const sendTransaction = vi.fn()
        .mockResolvedValueOnce(TX_HASH)
        .mockResolvedValueOnce(secondHash)
      mockState.getPublicClient.mockReturnValue({
        chain: { id: 42161, name: 'Arbitrum One' },
        readContract: vi.fn(async ({ functionName }: { functionName: string }) =>
          functionName === 'allowance' ? 100_000_000n : 0n,
        ),
        waitForTransactionReceipt,
        getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
        getGasPrice: vi.fn(async () => 100_000_000n),
        estimateGas: vi.fn(async () => 300_000n),
      })
      mockState.getWalletClient.mockResolvedValue({
        getAddresses: vi.fn(async () => [OWNER]),
        getChainId: vi.fn(async () => 42161),
        sendTransaction,
      })
      const { result } = renderHook(() => useBridgeDeposit({
        ownerAddress: OWNER,
        tradingAccountAddress: TRADING_ACCOUNT,
        depositAdapterAddress: ADAPTER,
        verifyTradingAccount: async () => TRADING_ACCOUNT,
        connectedChainId: 42161,
        onDepositToMargin: vi.fn(async () => undefined),
      }))
      const params = {
        quote: sameChainAtomicQuote(),
        token: getBridgeToken(42161, ARB_USDC)!,
        preBridgeArbUsdgBalance: 0n,
      }

      let firstRun!: Promise<void>
      act(() => { firstRun = result.current.executeBridge(params) })
      await waitFor(() => expect(waitForTransactionReceipt).toHaveBeenCalledWith(
        expect.objectContaining({ hash: TX_HASH }),
      ))
      expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })

      await act(async () => { await result.current.dismissPending(true) })
      expect(result.current.stage).toBe('idle')
      expect(await getPendingBridge(OWNER)).toBeUndefined()

      let secondRun!: Promise<void>
      act(() => { secondRun = result.current.executeBridge(params) })
      await waitFor(() => expect(sendTransaction).toHaveBeenCalledTimes(2))
      await waitFor(() => expect(result.current.pendingRecord?.originTxHash).toBe(secondHash))
      expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: secondHash })

      await act(async () => {
        resolveFirstReceipt({
          status: firstReceiptStatus,
          logs: firstReceiptStatus === 'success' ? [depositForLog()] : [],
        })
        await firstRun
      })
      expect(result.current.stage).toBe('waiting_origin_tx')
      expect(result.current.pendingRecord?.originTxHash).toBe(secondHash)
      expect(result.current.error).toBeNull()
      expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: secondHash })

      await act(async () => {
        resolveSecondReceipt({ status: 'success', logs: [depositForLog()] })
        await secondRun
      })
      expect(result.current.stage).toBe('completed')
      expect(result.current.creditedAmount).toBe(99_740_000n)
      expect(await getPendingBridge(OWNER)).toBeUndefined()
    },
  )

  it('treats a confirmed origin revert as failed and clears the saved request', async () => {
    await savePendingBridge(savedArbitrumSwap())
    const waitForTransactionReceipt = vi.fn(async () => ({ status: 'reverted', logs: [] }))
    mockState.getPublicClient.mockReturnValue({ waitForTransactionReceipt })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await waitFor(() => expect(result.current.stage).toBe('failed'))
    expect(result.current.error).toContain('reverted')
    expect(await getPendingBridge(OWNER)).toBeUndefined()
    expect(waitForTransactionReceipt).toHaveBeenCalledTimes(1)
  })

  it('keeps a replaced origin transaction for an acknowledged restart', async () => {
    await savePendingBridge(savedArbitrumSwap())
    const replacementHash: Hex = `0x${'ef'.repeat(32)}`
    mockState.getPublicClient.mockReturnValue({
      waitForTransactionReceipt: vi.fn(async ({ onReplaced }: {
        onReplaced: (replacement: { reason: 'replaced'; transaction: { hash: Hex } }) => void
      }) => {
        onReplaced({ reason: 'replaced', transaction: { hash: replacementHash } })
        return { status: 'success', logs: [] }
      }),
    })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await waitFor(() => expect(result.current.stage).toBe('origin_replaced'))
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })
    await act(async () => { await result.current.dismissPending() })
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })
    await act(async () => { await result.current.dismissPending(true) })
    expect(await getPendingBridge(OWNER)).toBeUndefined()
    expect(result.current.stage).toBe('idle')
  })

  it('allows an acknowledged restart when the saved origin receipt remains unavailable', async () => {
    await savePendingBridge(savedArbitrumSwap())
    mockState.getPublicClient.mockReturnValue({
      waitForTransactionReceipt: vi.fn(async () => { throw new Error('Transaction not found') }),
    })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await waitFor(() => expect(result.current.error).toContain('not been confirmed'))
    expect(result.current.stage).toBe('verifying_receipt')
    await act(async () => { await result.current.dismissPending() })
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })
    await act(async () => { await result.current.dismissPending(true) })
    expect(await getPendingBridge(OWNER)).toBeUndefined()
    expect(result.current.stage).toBe('idle')
  })

  it('follows a repriced swap hash through the normal receipt path', async () => {
    await savePendingBridge(savedArbitrumSwap())
    const repricedHash: Hex = `0x${'de'.repeat(32)}`
    mockState.getPublicClient.mockReturnValue({
      waitForTransactionReceipt: vi.fn(async ({ onReplaced }: {
        onReplaced: (replacement: { reason: 'repriced'; transaction: { hash: Hex } }) => void
      }) => {
        onReplaced({ reason: 'repriced', transaction: { hash: repricedHash } })
        return { status: 'success', logs: [depositForLog()] }
      }),
    })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: TRADING_ACCOUNT,
      depositAdapterAddress: ADAPTER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await waitFor(() => expect(result.current.stage).toBe('completed'))
    expect(result.current.status?.sending.txHash).toBe(repricedHash)
    expect(result.current.creditedAmount).toBe(99_740_000n)
    expect(await getPendingBridge(OWNER)).toBeUndefined()
  })

  it('ignores a late receipt after the connected owner changes', async () => {
    await savePendingBridge(savedArbitrumSwap())
    const otherOwner: Address = '0x9999999999999999999999999999999999999999'
    let resolveReceipt!: (receipt: { status: string; logs: ReturnType<typeof depositForLog>[] }) => void
    const receipt = new Promise<{ status: string; logs: ReturnType<typeof depositForLog>[] }>((resolve) => {
      resolveReceipt = resolve
    })
    mockState.getPublicClient.mockReturnValue({
      waitForTransactionReceipt: vi.fn(() => receipt),
    })

    const { result, rerender } = renderHook(
      ({ ownerAddress }: { ownerAddress: Address }) => useBridgeDeposit({
        ownerAddress,
        connectedChainId: 42161,
        onDepositToMargin: vi.fn(async () => undefined),
      }),
      { initialProps: { ownerAddress: OWNER } },
    )
    await waitFor(() => expect(result.current.stage).toBe('verifying_receipt'))
    rerender({ ownerAddress: otherOwner })
    await waitFor(() => expect(result.current.stage).toBe('idle'))
    await act(async () => { resolveReceipt({ status: 'success', logs: [depositForLog()] }) })

    expect(result.current.stage).toBe('idle')
    expect(result.current.creditedAmount).toBe(0n)
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })
    expect(await getPendingBridge(otherOwner)).toBeUndefined()
  })

  it('continues polling provider status for a saved cross-chain bridge', async () => {
    await savePendingBridge(savedArbitrumSwap({
      depositMode: 'owner_wallet',
      beneficiary: undefined,
      depositAdapterAddress: undefined,
      fromChainId: 8453,
      fromToken: BASE_USDC,
      tool: 'across',
    }))
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'PENDING',
      substatus: 'WAIT_SOURCE_CONFIRMATIONS',
      sending: { txHash: TX_HASH, chainId: 8453 },
    }))
    const waitForTransactionReceipt = vi.fn()
    mockState.getPublicClient.mockReturnValue({ waitForTransactionReceipt })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 42161,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await waitFor(() => expect(mockState.getStatus).toHaveBeenCalledWith({
      txHash: TX_HASH,
      fromChainId: 8453,
      bridge: 'across',
    }))
    expect(result.current.stage).toBe('bridging')
    expect(waitForTransactionReceipt).not.toHaveBeenCalled()
  })

  it('keeps a cross-chain origin hash after a receipt timeout and polls provider status', async () => {
    const sendTransaction = vi.fn(async () => TX_HASH)
    mockState.getPublicClient.mockReturnValue({
      chain: { id: 8453, name: 'Base' },
      readContract: vi.fn(async () => 100_000_000n),
      waitForTransactionReceipt: vi.fn(async () => { throw new Error('RPC receipt timed out') }),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 100_000_000n),
      estimateGas: vi.fn(async () => 300_000n),
    })
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 8453),
      sendTransaction,
    })
    let resolveStatus!: (value: unknown) => void
    mockState.getStatus.mockImplementation(() => new Promise((resolve) => {
      resolveStatus = resolve
    }))

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 8453,
      onDepositToMargin: vi.fn(async () => undefined),
    }))
    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote(),
        token: getBridgeToken(8453, BASE_USDC)!,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => expect(mockState.getStatus).toHaveBeenCalledWith({
      txHash: TX_HASH,
      fromChainId: 8453,
      bridge: 'across',
    }))
    expect(result.current.stage).toBe('bridging')
    expect(result.current.error).toContain('not been confirmed')
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: TX_HASH })
    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote(),
        token: getBridgeToken(8453, BASE_USDC)!,
        preBridgeArbUsdgBalance: 0n,
      })
    })
    expect(sendTransaction).toHaveBeenCalledTimes(1)

    await act(async () => {
      resolveStatus(Result.ok({
        status: 'DONE',
        substatus: 'COMPLETED',
        sending: { txHash: TX_HASH, chainId: 8453 },
        receiving: {
          chainId: 42161,
          amount: '99850000',
          token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
        },
      }))
    })
    await waitFor(() => expect(result.current.stage).toBe('ready_to_deposit'))
    expect(result.current.error).toBeNull()
  })

  it('polls provider status using the mined hash after a cross-chain gas repricing', async () => {
    const repricedHash: Hex = `0x${'de'.repeat(32)}`
    mockState.getPublicClient.mockReturnValue({
      chain: { id: 8453, name: 'Base' },
      readContract: vi.fn(async () => 100_000_000n),
      waitForTransactionReceipt: vi.fn(async ({ onReplaced }: {
        onReplaced: (replacement: { reason: 'repriced'; transaction: { hash: Hex } }) => void
      }) => {
        onReplaced({ reason: 'repriced', transaction: { hash: repricedHash } })
        return { status: 'success', logs: [] }
      }),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 100_000_000n),
      estimateGas: vi.fn(async () => 300_000n),
    })
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 8453),
      sendTransaction: vi.fn(async () => TX_HASH),
    })
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'PENDING',
      substatus: 'WAIT_DESTINATION_TRANSACTION',
      sending: { txHash: repricedHash, chainId: 8453 },
    }))

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 8453,
      onDepositToMargin: vi.fn(async () => undefined),
    }))
    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote(),
        token: getBridgeToken(8453, BASE_USDC)!,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => expect(mockState.getStatus).toHaveBeenCalledWith({
      txHash: repricedHash,
      fromChainId: 8453,
      bridge: 'across',
    }))
    expect(result.current.stage).toBe('bridging')
    expect(result.current.status?.sending.txHash).toBe(repricedHash)
    expect(await getPendingBridge(OWNER)).toMatchObject({ originTxHash: repricedHash })
  })

  it('resets Ethereum Mainnet USDT allowance to 0 before exact approval, bridges, and hands off to margin deposit', async () => {
    const ethUsdt = getBridgeToken(1, ETH_USDT)!
    let allowance = 5_000_000n
    const writeContract = vi.fn(async ({ args }: { args: [Address, bigint] }) => {
      allowance = args[1]
      return args[1] === 0n ? APPROVE_RESET_HASH : APPROVE_EXACT_HASH
    })
    const sendTransaction = vi.fn(async () => TX_HASH)
    const onDepositToMargin = vi.fn(async () => undefined)
    const onBalanceRefresh = vi.fn()

    const ethPublicClient = {
      chain: { id: 1, name: 'Ethereum' },
      readContract: vi.fn(async () => allowance),
      waitForTransactionReceipt: vi.fn(async () => ({ status: 'success' })),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 10_000_000_000n),
      estimateGas: vi.fn(async () => 200_000n),
    }
    const arbPublicClient = {
      chain: { id: 42161, name: 'Arbitrum One' },
      readContract: vi.fn(async () => 99_850_000n),
    }

    mockState.getPublicClient.mockImplementation((_cfg: unknown, { chainId }: { chainId: number }) =>
      chainId === 42161 ? arbPublicClient : ethPublicClient,
    )
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 1),
      writeContract,
      sendTransaction,
    })
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'DONE',
      substatus: 'COMPLETED',
      sending: { txHash: TX_HASH, chainId: 1 },
      receiving: {
        txHash: `0x${'ef'.repeat(32)}`,
        chainId: 42161,
        amount: '99850000',
        token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
      },
    }))

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 1,
      currentOwnerUsdgBalance: 0n,
      onBalanceRefresh,
      onDepositToMargin,
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          fromChainId: 1,
          fromToken: ETH_USDT,
          transactionRequest: { chainId: 1, to: ROUTER, data: '0xdeadbeef', value: '0', gasLimit: '250000' },
        }),
        token: ethUsdt,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    expect(writeContract).toHaveBeenCalledTimes(2)
    expect(writeContract.mock.calls[0]?.[0].args).toEqual([ROUTER, 0n])
    expect(writeContract.mock.calls[1]?.[0].args).toEqual([ROUTER, 100_000_000n])
    expect(sendTransaction).toHaveBeenCalledTimes(1)

    await waitFor(() => {
      expect(result.current.stage).toBe('ready_to_deposit')
    })
    expect(result.current.depositableAmount).toBe(99_850_000n)

    mockState.switchChainAsync.mockResolvedValueOnce(undefined)
    await act(async () => {
      await result.current.completeMarginDeposit()
    })
    expect(mockState.switchChainAsync).toHaveBeenCalledWith({ chainId: 42161 })
    expect(onDepositToMargin).toHaveBeenCalledWith(99_850_000n)
    expect(result.current.stage).toBe('completed')
  })

  it('blocks before wallet signing when origin native balance cannot cover gas + messaging fee (tx.value)', async () => {
    const baseUsdc = getBridgeToken(8453, BASE_USDC)!
    const sendTransaction = vi.fn()
    mockState.getPublicClient.mockReturnValue({
      chain: { id: 8453, name: 'Base' },
      readContract: vi.fn(async () => 100_000_000n),
      getBalance: vi.fn(async () => 100_000_000_000_000n), // 0.0001 ETH
      getGasPrice: vi.fn(async () => 1_000_000_000n),
      estimateGas: vi.fn(async () => 200_000n),
    })
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 8453),
      sendTransaction,
    })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 8453,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          transactionRequest: {
            chainId: 8453,
            to: ROUTER,
            data: '0xdeadbeef',
            value: '500000000000000', // 0.0005 ETH LayerZero fee > balance
          },
        }),
        token: baseUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    expect(sendTransaction).not.toHaveBeenCalled()
    expect(result.current.stage).toBe('failed')
    expect(result.current.error).toContain('Insufficient ETH on Base')
  })

  it('transitions to partial_received when LI.FI settles an intermediate token on Arbitrum', async () => {
    const baseUsdc = getBridgeToken(8453, BASE_USDC)!
    mockState.getPublicClient.mockReturnValue({
      chain: { id: 8453, name: 'Base' },
      readContract: vi.fn(async () => 100_000_000n),
      waitForTransactionReceipt: vi.fn(async () => ({ status: 'success' })),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 1_000_000_000n),
      estimateGas: vi.fn(async () => 150_000n),
    })
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 8453),
      sendTransaction: vi.fn(async () => TX_HASH),
    })
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'DONE',
      substatus: 'PARTIAL',
      sending: { txHash: TX_HASH, chainId: 8453 },
      receiving: {
        txHash: `0x${'fe'.repeat(32)}`,
        chainId: 42161,
        amount: '99800000',
        token: {
          address: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831',
          symbol: 'USDC',
          decimals: 6,
        },
      },
    }))

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      connectedChainId: 8453,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote(),
        token: baseUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => {
      expect(result.current.stage).toBe('partial_received')
    })
    expect(result.current.status?.receiving?.token?.symbol).toBe('USDC')
  })

  it('completes a 1-click atomic cross-chain bridge directly into completed after verifying DepositFor log', async () => {
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'
    const destTxHash: Hex = `0x${'ef'.repeat(32)}`
    const baseUsdc = getBridgeToken(8453, BASE_USDC)!
    const onDepositToMargin = vi.fn(async () => undefined)
    const onBalanceRefresh = vi.fn()
    const verifyTradingAccount = vi.fn(async () => tradingAccount)

    const depositForLog = {
      address: BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS,
      topics: encodeEventTopics({
        abi: marginClearinghouseFundingAbi,
        eventName: 'DepositFor',
        args: { payer: adapter, account: tradingAccount },
      }),
      data: encodeAbiParameters([{ type: 'uint256' }], [99_680_000n]),
    }

    const basePublicClient = {
      chain: { id: 8453, name: 'Base' },
      readContract: vi.fn(async () => 100_000_000n),
      waitForTransactionReceipt: vi.fn(async () => ({ status: 'success', logs: [] })),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 1_000_000_000n),
      estimateGas: vi.fn(async () => 150_000n),
    }
    const arbPublicClient = {
      chain: { id: 42161, name: 'Arbitrum One' },
      getTransactionReceipt: vi.fn(async () => ({ status: 'success', logs: [depositForLog] })),
      readContract: vi.fn(async () => 0n),
    }

    mockState.getPublicClient.mockImplementation((_cfg: unknown, { chainId }: { chainId: number }) =>
      chainId === 42161 ? arbPublicClient : basePublicClient,
    )
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 8453),
      sendTransaction: vi.fn(async () => TX_HASH),
    })
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'DONE',
      substatus: 'COMPLETED',
      sending: { txHash: TX_HASH, chainId: 8453 },
      receiving: {
        txHash: destTxHash,
        chainId: 42161,
        amount: '99680000',
        token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
      },
    }))

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: tradingAccount,
      depositAdapterAddress: adapter,
      verifyTradingAccount,
      connectedChainId: 8453,
      onBalanceRefresh,
      onDepositToMargin,
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          depositMode: 'atomic_margin',
          beneficiary: tradingAccount,
          depositAdapterAddress: adapter,
        }),
        token: baseUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => {
      expect(result.current.stage).toBe('completed')
    })
    expect(verifyTradingAccount).toHaveBeenCalledTimes(1)
    expect(result.current.creditedAmount).toBe(99_680_000n)
    expect(onDepositToMargin).not.toHaveBeenCalled()
    expect(onBalanceRefresh).toHaveBeenCalled()
  })

  it('falls back to ready_to_deposit when an atomic bridge returns PARTIAL with USDG delivered to Owner Wallet', async () => {
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'
    const baseUsdc = getBridgeToken(8453, BASE_USDC)!

    const basePublicClient = {
      chain: { id: 8453, name: 'Base' },
      readContract: vi.fn(async () => 100_000_000n),
      waitForTransactionReceipt: vi.fn(async () => ({ status: 'success', logs: [] })),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 1_000_000_000n),
      estimateGas: vi.fn(async () => 150_000n),
    }
    const arbPublicClient = {
      chain: { id: 42161, name: 'Arbitrum One' },
      readContract: vi.fn(async () => 99_650_000n),
    }
    mockState.getPublicClient.mockImplementation((_cfg: unknown, { chainId }: { chainId: number }) =>
      chainId === 42161 ? arbPublicClient : basePublicClient,
    )
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 8453),
      sendTransaction: vi.fn(async () => TX_HASH),
    })
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'DONE',
      substatus: 'PARTIAL',
      sending: { txHash: TX_HASH, chainId: 8453 },
      receiving: {
        txHash: `0x${'fa'.repeat(32)}`,
        chainId: 42161,
        amount: '99650000',
        token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
      },
    }))

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: tradingAccount,
      depositAdapterAddress: adapter,
      verifyTradingAccount: async () => tradingAccount,
      connectedChainId: 8453,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          depositMode: 'atomic_margin',
          beneficiary: tradingAccount,
          depositAdapterAddress: adapter,
        }),
        token: baseUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    await waitFor(() => {
      expect(result.current.stage).toBe('ready_to_deposit')
    })
    expect(result.current.depositableAmount).toBe(99_650_000n)
  })

  it('aborts before wallet signing when Kernel Trading Account verification fails', async () => {
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'
    const baseUsdc = getBridgeToken(8453, BASE_USDC)!
    const sendTransaction = vi.fn()

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: tradingAccount,
      depositAdapterAddress: adapter,
      verifyTradingAccount: async () => '0x9999999999999999999999999999999999999999',
      connectedChainId: 8453,
      onDepositToMargin: vi.fn(async () => undefined),
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          depositMode: 'atomic_margin',
          beneficiary: tradingAccount,
          depositAdapterAddress: adapter,
        }),
        token: baseUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    expect(sendTransaction).not.toHaveBeenCalled()
    expect(result.current.stage).toBe('failed')
    expect(result.current.error).toContain('Margin Account recipient could not be verified')
  })

  it('completes a same-chain Arbitrum atomic swap directly into completed from origin receipt logs', async () => {
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'
    const arbUsdcAddr: Address = '0xaf88d065e77c8cC2239327C5EDb3A432268e5831'
    const arbUsdc = getBridgeToken(42161, arbUsdcAddr)!
    const onDepositToMargin = vi.fn(async () => undefined)

    const depositForLog = {
      address: BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS,
      topics: encodeEventTopics({
        abi: marginClearinghouseFundingAbi,
        eventName: 'DepositFor',
        args: { payer: adapter, account: tradingAccount },
      }),
      data: encodeAbiParameters([{ type: 'uint256' }], [99_740_000n]),
    }

    mockState.getPublicClient.mockReturnValue({
      chain: { id: 42161, name: 'Arbitrum One' },
      readContract: vi.fn(async () => 100_000_000n),
      waitForTransactionReceipt: vi.fn(async () => ({ status: 'success', logs: [depositForLog] })),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 100_000_000n),
      estimateGas: vi.fn(async () => 300_000n),
    })
    mockState.getWalletClient.mockResolvedValue({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => 42161),
      sendTransaction: vi.fn(async () => TX_HASH),
    })

    const { result } = renderHook(() => useBridgeDeposit({
      ownerAddress: OWNER,
      tradingAccountAddress: tradingAccount,
      depositAdapterAddress: adapter,
      verifyTradingAccount: async () => tradingAccount,
      connectedChainId: 42161,
      onDepositToMargin,
    }))

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          depositMode: 'atomic_margin',
          beneficiary: tradingAccount,
          depositAdapterAddress: adapter,
          fromChainId: 42161,
          fromToken: arbUsdcAddr,
          tool: 'nordstern',
          toolName: 'Nordstern Finance',
          transactionRequest: { chainId: 42161, to: ROUTER, data: '0xa83cbaa3', value: '0' },
        }),
        token: arbUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    expect(result.current.stage).toBe('completed')
    expect(result.current.creditedAmount).toBe(99_740_000n)
    expect(onDepositToMargin).not.toHaveBeenCalled()
  })

  it('continues approving and bridging on the first click even if ownerAddress flickers during automatic chain switch, then restores Arbitrum One', async () => {
    const ethUsdcAddr: Address = '0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48'
    const ethUsdc = getBridgeToken(1, ethUsdcAddr)!
    let allowance = 0n
    let activeChainId = 42161
    const writeContract = vi.fn(async ({ args }: { args: [Address, bigint] }) => {
      allowance = args[1]
      return APPROVE_EXACT_HASH
    })
    const sendTransaction = vi.fn(async () => TX_HASH)

    mockState.getPublicClient.mockReturnValue({
      chain: { id: 1, name: 'Ethereum' },
      readContract: vi.fn(async () => allowance),
      waitForTransactionReceipt: vi.fn(async () => ({ status: 'success' })),
      getBalance: vi.fn(async () => 1_000_000_000_000_000_000n),
      getGasPrice: vi.fn(async () => 10_000_000_000n),
      estimateGas: vi.fn(async () => 200_000n),
    })
    mockState.getWalletClient.mockImplementation(async () => ({
      getAddresses: vi.fn(async () => [OWNER]),
      getChainId: vi.fn(async () => activeChainId),
      writeContract,
      sendTransaction,
    }))
    mockState.getStatus.mockResolvedValue(Result.ok({
      status: 'PENDING',
      substatus: 'WAIT_DESTINATION_TRANSACTION',
      sending: { txHash: TX_HASH, chainId: 1 },
    }))

    const { result, rerender } = renderHook(
      ({ ownerAddress, connectedChainId }: { ownerAddress?: Address; connectedChainId: number }) =>
        useBridgeDeposit({
          ownerAddress,
          connectedChainId,
          onDepositToMargin: vi.fn(async () => undefined),
        }),
      { initialProps: { ownerAddress: OWNER as Address | undefined, connectedChainId: 42161 } },
    )

    mockState.switchChainAsync.mockImplementation(async ({ chainId }: { chainId: number }) => {
      // Simulate Privy/wagmi momentarily flickering ownerAddress undefined during chain switch.
      rerender({ ownerAddress: undefined, connectedChainId: activeChainId })
      activeChainId = chainId
      rerender({ ownerAddress: OWNER, connectedChainId: chainId })
    })

    await act(async () => {
      await result.current.executeBridge({
        quote: createQuote({
          fromChainId: 1,
          fromToken: ethUsdcAddr,
          transactionRequest: { chainId: 1, to: ROUTER, data: '0xdeadbeef', value: '0', gasLimit: '250000' },
        }),
        token: ethUsdc,
        preBridgeArbUsdgBalance: 0n,
      })
    })

    expect(writeContract).toHaveBeenCalledTimes(1)
    expect(sendTransaction).toHaveBeenCalledTimes(1)
    expect(result.current.stage).toBe('bridging')
    expect(mockState.switchChainAsync).toHaveBeenCalledWith({ chainId: 1 })
    expect(mockState.switchChainAsync).toHaveBeenCalledWith({ chainId: 42161 })
  })
})
