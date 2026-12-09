vi.mock('../../contracts/perpsAddresses', async () => (await import('../../test/perpsReleaseFixture')).fixturePerpsAddresses)
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { renderHook, waitFor } from '@testing-library/react'
import { type ReactNode } from 'react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { decodeFunctionData, parseAbi, type Address, type Hex } from 'viem'
import { arbitrumSepolia } from 'viem/chains'
import { ERC20_ABI, PERPS_MARGIN_CLEARINGHOUSE_ABI } from '../../contracts/abis'
import { writeGasPaymentPreference } from '../../perps-aa/gasPaymentPreference'
import { kernelSepoliaCanaryPaymaster, kernelSepoliaCanaryProfile } from '../../perps-aa/kernelDeploymentPins'
import { KernelGasReviewCancelled } from '../usePerpsGasReview'

const OWNER = '0x1111111111111111111111111111111111111111' as Address
const ACCOUNT = '0x2222222222222222222222222222222222222222' as Address
const USER_OPERATION_HASH = `0x${'77'.repeat(32)}` as Hex
const TRANSACTION_HASH = `0x${'88'.repeat(32)}` as Hex
const SETTLEMENT_TOKEN = '0x0000000000000000000000000000000000000001' as const
const CLEARINGHOUSE = '0x0000000000000000000000000000000000000002' as const
const kernelScope = { deployment: 'test-kernel', chainId: 421614, sender: ACCOUNT }

const mocks = vi.hoisted(() => ({
  executeSponsoredPerpsAction: vi.fn(),
  writeContractAsync: vi.fn(),
  signTypedDataAsync: vi.fn(),
  estimateFeesPerGas: vi.fn(),
  waitForTransactionReceipt: vi.fn(),
  invalidateQueries: vi.fn(),
  readinessBlocker: vi.fn(),
  quoteAction: vi.fn(),
  deadlineNowMs: 1_800_000_000_000,
  sponsorshipReady: true,
  settlementTokenSupportsEip3009: false,
  settlementTokenEip712Name: null as string | null,
  settlementTokenEip712Version: null as string | null,
}))

vi.mock('../../perps-aa/deadlineClock', () => ({ deadlineNow: () => mocks.deadlineNowMs }))

vi.mock('../../perps-aa/readiness', () => ({
  refreshReadiness: vi.fn(async () => {}),
  currentReadiness: () => undefined,
  readinessBlocker: mocks.readinessBlocker,
  readinessMessage: () => 'Gas sponsorship is temporarily paused.',
}))

vi.mock('wagmi', () => ({
  useWalletClient: () => ({ data: undefined }),
  usePublicClient: () => ({
    chain: arbitrumSepolia,
    estimateFeesPerGas: mocks.estimateFeesPerGas,
    waitForTransactionReceipt: mocks.waitForTransactionReceipt,
  }),
  useWriteContract: () => ({
    writeContractAsync: mocks.writeContractAsync,
  }),
  useSignTypedData: () => ({
    signTypedDataAsync: mocks.signTypedDataAsync,
  }),
}))

vi.mock('../../perps-aa', async (importOriginal) => {
  const actual = await importOriginal<typeof import('../../perps-aa')>()
  const settlementToken = '0x0000000000000000000000000000000000000001' as Address
  const clearinghouse = '0x0000000000000000000000000000000000000002' as Address
  const manifest = {
    version: `perps-aa-kernel-v1:${kernelSepoliaCanaryProfile.deployment}` as const,
    kernel: {
      version: 1 as const,
      perpsRelease: 'v2.1.0',
      profile: kernelSepoliaCanaryProfile,
      readiness: { sponsored: true, eth: true },
      paymaster: kernelSepoliaCanaryPaymaster?.address ?? null,
      protectionCommitsEnabled: true,
      settlementToken,
      marginClearinghouse: clearinghouse,
      cfdEngine: '0x0000000000000000000000000000000000000003' as Address,
      orderRouter: '0x0000000000000000000000000000000000000017' as Address,
      positionProtectionBook: '0x0000000000000000000000000000000000000019' as Address,
    },
    orderInterfaceVersion: 3 as const,
    chainId: 421614,
    entryPoint: kernelSepoliaCanaryProfile.entryPoint,
    entryPointVersion: '0.9' as const,
    smartAccountMode: 'kernel' as const,
    smartAccountVersion: 'kernel-v4-uups' as const,
    smartAccountIndex: '0',
    smartAccountFactory: kernelSepoliaCanaryProfile.factory,
    settlementToken,
    get settlementTokenSupportsEip3009() { return mocks.settlementTokenSupportsEip3009 },
    get settlementTokenEip712Name() { return mocks.settlementTokenEip712Name },
    get settlementTokenEip712Version() { return mocks.settlementTokenEip712Version },
    marginClearinghouse: clearinghouse,
    cfdEngine: '0x0000000000000000000000000000000000000003' as Address,
    orderRouter: '0x0000000000000000000000000000000000000017' as Address,
    orderLifecycleBook: '0x519f57a34fb440c42bfd2d8328d2f80349af3872' as Address,
    policyEvaluator: '0xf550cada6b7d477b23069c8b4f254d19088f28c8' as Address,
    positionProtectionBook: '0x0000000000000000000000000000000000000019' as Address,
    userOperationExplorerUrlTemplate:
      'https://example.com/user-operation/{userOperationHash}',
    transactionExplorerUrlTemplate:
      'https://example.com/transaction/{transactionHash}',
    testnetFaucet: null,
    sponsorshipEnabled: true,
  }
  return {
    ...actual,
    executeSponsoredPerpsAction: mocks.executeSponsoredPerpsAction,
    usePerpsIdentity: () => ({
      status: 'ready',
      ownerAddress: OWNER,
      accountAddress: ACCOUNT,
      chainId: 421614,
      isAaManifestConfigured: true,
      sponsorshipEnabled: mocks.sponsorshipReady,
      manifest,
      identity: null,
      proposedIdentity: null,
      changedIdentityFields: [],
      error: null,
      confirmIdentityAfterContinuityCheck: () => false,
      reloadIdentity: () => undefined,
    }),
    usePerpsAaRuntime: () => ({
      chainId: 421614,
      ownerAddress: OWNER,
      factoryAddress: kernelSepoliaCanaryProfile.factory,
      accountVersion: 'kernel-v4-uups',
      accountIndex: '0',
      manifestVersion: manifest.version,
      smartAccount: {
        accountAddress: ACCOUNT,
        entryPoint: kernelSepoliaCanaryProfile.entryPoint,
      },
      kernel: {
        scope: { ...kernelScope, entryPoint: kernelSepoliaCanaryProfile.entryPoint },
        quoteAction: mocks.quoteAction,
      },
      gasPayment: {
        scope: { ...kernelScope, ownerAddress: OWNER },
        readiness: { eth: true, sponsored: mocks.sponsorshipReady },
      },
    }),
  }
})

import { usePerpsTrading } from '../usePerpsTrading'

function wrapper({ children }: { children: ReactNode }) {
  const queryClient = new QueryClient({
    defaultOptions: { queries: { retry: false } },
  })
  queryClient.invalidateQueries = mocks.invalidateQueries
  return (
    <QueryClientProvider client={queryClient}>
      {children}
    </QueryClientProvider>
  )
}

describe('usePerpsTrading sponsorship route', () => {
  const freshQuote = (mode: 'sponsored' | 'eth' = 'sponsored') => ({
    mode,
    maxNetworkGasWei: mode === 'sponsored' ? 0n : 470_000_000n,
    expiresAt: Math.floor(mocks.deadlineNowMs / 1_000) + 60,
  })
  const autoApprove = async () => {}

  beforeEach(() => {
    vi.clearAllMocks()
    mocks.readinessBlocker.mockReset()
    mocks.sponsorshipReady = true
    mocks.deadlineNowMs = Date.now()
    mocks.settlementTokenSupportsEip3009 = false
    mocks.settlementTokenEip712Name = null
    mocks.settlementTokenEip712Version = null
    mocks.signTypedDataAsync.mockResolvedValue(
      `0x${'11'.repeat(32)}${'22'.repeat(32)}1b` as Hex,
    )
    localStorage.clear()
    mocks.quoteAction.mockImplementation(async () => freshQuote('sponsored'))
    mocks.executeSponsoredPerpsAction.mockResolvedValue({
      userOperationHash: USER_OPERATION_HASH,
      transactionHash: TRANSACTION_HASH,
    })
    mocks.writeContractAsync.mockResolvedValue(TRANSACTION_HASH)
    mocks.estimateFeesPerGas.mockResolvedValue({ maxFeePerGas: 24_048_000n, maxPriorityFeePerGas: 0n })
    mocks.waitForTransactionReceipt.mockResolvedValue({
      status: 'success',
      transactionHash: TRANSACTION_HASH,
    })
  })

  it.each(['fundTradingAccount', 'depositMargin'] as const)('blocks %s before a transfer or sponsorship when paused', async method => {
    mocks.readinessBlocker.mockReturnValue({ component: 'reconciliation', status: 'blocked', reason: 'RECONCILIATION_STALE' })
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current[method](25_000_000n)).rejects.toThrow()
    expect(mocks.writeContractAsync).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('funds the Trading Account with an exact owner-wallet USDG transfer', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.fundTradingAccount(25_000_000n))
      .resolves.toBe(TRANSACTION_HASH)

    expect(mocks.writeContractAsync).toHaveBeenCalledWith(
      expect.objectContaining({
        account: OWNER,
        chainId: 421614,
        address: '0x0000000000000000000000000000000000000001',
        functionName: 'transfer',
        args: [ACCOUNT, 25_000_000n],
      })
    )
    expect(mocks.waitForTransactionReceipt).toHaveBeenCalledWith({
      hash: TRANSACTION_HASH,
    })
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('quotes a fresh owner wallet fee for each Kernel USDG funding attempt', async () => {
    mocks.sponsorshipReady = false
    writeGasPaymentPreference({ ...kernelScope, ownerAddress: OWNER }, 'eth')
    const initialFees = { maxFeePerGas: 24_048_000n, maxPriorityFeePerGas: 0n }
    const refreshedFees = { maxFeePerGas: 24_129_600n, maxPriorityFeePerGas: 0n }
    mocks.estimateFeesPerGas.mockReset().mockResolvedValueOnce(initialFees).mockResolvedValueOnce(refreshedFees)
    mocks.writeContractAsync.mockRejectedValueOnce(new Error('max fee per gas less than block base fee'))
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.fundTradingAccount(1_000_000n)).rejects.toThrow('Gas price was below')
    expect(mocks.writeContractAsync).toHaveBeenCalledTimes(1)
    expect(mocks.waitForTransactionReceipt).not.toHaveBeenCalled()
    expect(mocks.writeContractAsync).toHaveBeenLastCalledWith(expect.objectContaining(initialFees))

    await expect(result.current.fundTradingAccount(1_000_000n)).resolves.toBe(TRANSACTION_HASH)
    expect(mocks.estimateFeesPerGas).toHaveBeenCalledTimes(2)
    expect(mocks.estimateFeesPerGas).toHaveBeenLastCalledWith({
      chain: expect.objectContaining({ id: arbitrumSepolia.id, fees: { baseFeeMultiplier: 2 } }), type: 'eip1559',
    })
    expect(mocks.writeContractAsync).toHaveBeenLastCalledWith(expect.objectContaining({
      ...refreshedFees, account: OWNER, chainId: 421614, address: SETTLEMENT_TOKEN,
      functionName: 'transfer', args: [ACCOUNT, 1_000_000n],
    }))
  })

  it('builds an atomic Trading Account balance deposit without a direct EOA write', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.depositMargin(25_000_000n, 0n, 'account', autoApprove))
      .resolves.toBe(TRANSACTION_HASH)

    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledTimes(1)
    const { action, ownerAddress } = mocks.executeSponsoredPerpsAction.mock.calls[0][0]
    expect(ownerAddress).toBe(OWNER)
    expect(action).toMatchObject({ kind: 'deposit', account: ACCOUNT })
    expect(action.calls).toHaveLength(2)
    expect(action.calls.map(({ to, value }: { to: Address; value: bigint }) => ({ to, value }))).toEqual([
      { to: SETTLEMENT_TOKEN, value: 0n },
      { to: CLEARINGHOUSE, value: 0n },
    ])
    expect(decodeFunctionData({ abi: ERC20_ABI, data: action.calls[0].data })).toEqual({
      functionName: 'approve', args: [CLEARINGHOUSE, 25_000_000n],
    })
    expect(decodeFunctionData({ abi: PERPS_MARGIN_CLEARINGHOUSE_ABI, data: action.calls[1].data })).toEqual({
      functionName: 'depositMargin', args: [25_000_000n],
    })
    expect(mocks.writeContractAsync).not.toHaveBeenCalled()
  })

  it('builds a 3-call EIP-3009 authorized deposit when the settlement token has a pinned EIP-712 domain', async () => {
    mocks.settlementTokenSupportsEip3009 = true
    mocks.settlementTokenEip712Name = 'Global Dollar'
    mocks.settlementTokenEip712Version = '1'
    mocks.deadlineNowMs = 1_900_000_000_000
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.depositMargin(25_000_000n, 0n, 'owner', autoApprove))
      .resolves.toBe(TRANSACTION_HASH)

    expect(mocks.signTypedDataAsync).toHaveBeenCalledWith(expect.objectContaining({
      account: OWNER,
      primaryType: 'ReceiveWithAuthorization',
      domain: expect.objectContaining({
        name: 'Global Dollar',
        version: '1',
        chainId: 421614,
        verifyingContract: SETTLEMENT_TOKEN,
      }),
      message: expect.objectContaining({
        from: OWNER,
        to: ACCOUNT,
        value: 25_000_000n,
        validAfter: 1_900_000_000n - 30n,
        validBefore: 1_900_000_000n + 600n,
      }),
    }))
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledTimes(1)
    const callArg = mocks.executeSponsoredPerpsAction.mock.calls[0][0]
    expect(callArg.authorizationTokenToClearOnConfirmation).toBe(SETTLEMENT_TOKEN)
    expect(callArg.authorizationNonceToClearOnConfirmation).toMatch(/^0x[0-9a-f]{64}$/i)
    expect(callArg.action.calls).toHaveLength(3)
    expect(callArg.action.calls.map(({ to, value }: { to: Address; value: bigint }) => ({ to, value }))).toEqual([
      { to: SETTLEMENT_TOKEN, value: 0n },
      { to: SETTLEMENT_TOKEN, value: 0n },
      { to: CLEARINGHOUSE, value: 0n },
    ])
    const eip3009Abi = parseAbi([
      'function receiveWithAuthorization(address from, address to, uint256 value, uint256 validAfter, uint256 validBefore, bytes32 nonce, uint8 v, bytes32 r, bytes32 s)',
    ])
    const decodedAuth = decodeFunctionData({ abi: eip3009Abi, data: callArg.action.calls[0].data })
    expect(decodedAuth.functionName).toBe('receiveWithAuthorization')
    expect(decodedAuth.args.slice(0, 3)).toEqual([OWNER, ACCOUNT, 25_000_000n])
    expect(decodedAuth.args[6]).toBe(27)
    expect(decodeFunctionData({ abi: ERC20_ABI, data: callArg.action.calls[1].data })).toEqual({
      functionName: 'approve', args: [CLEARINGHOUSE, 25_000_000n],
    })
    expect(decodeFunctionData({ abi: PERPS_MARGIN_CLEARINGHOUSE_ABI, data: callArg.action.calls[2].data })).toEqual({
      functionName: 'depositMargin', args: [25_000_000n],
    })
  })

  it('preserves WALLET_DECLINED when the user rejects EIP-3009 signing', async () => {
    mocks.settlementTokenSupportsEip3009 = true
    mocks.settlementTokenEip712Name = 'Global Dollar'
    mocks.settlementTokenEip712Version = '1'
    mocks.signTypedDataAsync.mockRejectedValueOnce(Object.assign(new Error('User rejected the request.'), { code: 4001 }))
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.depositMargin(10_000_000n, 0n, 'owner', autoApprove)).rejects.toMatchObject({
      message: expect.stringContaining('You declined the request in your wallet.'),
    })
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('still allows Trading Account 2-call deposits when EIP-3009 is enabled', async () => {
    mocks.settlementTokenSupportsEip3009 = true
    mocks.settlementTokenEip712Name = 'Global Dollar'
    mocks.settlementTokenEip712Version = '1'
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.depositMargin(12_000_000n, 0n, 'account', autoApprove))
      .resolves.toBe(TRANSACTION_HASH)

    expect(mocks.signTypedDataAsync).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction.mock.calls[0][0].action.calls).toHaveLength(2)
  })

  it('rejects invalid deposits as explicit preflight failures', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.depositMargin(0n, 0n, 'account', autoApprove)).rejects.toMatchObject({
      message: expect.stringContaining('Enter an amount greater than zero and within the available balance.'),
      cause: expect.objectContaining({ reason: 'INVALID_AMOUNT' }),
    })

    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('withdraws from the Kernel Trading Account to its verified Owner Wallet', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.withdrawMargin(10_000_000n, autoApprove))
      .resolves.toBe(TRANSACTION_HASH)

    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledTimes(1)
    const { action, ownerAddress } = mocks.executeSponsoredPerpsAction.mock.calls[0][0]
    expect(ownerAddress).toBe(OWNER)
    expect(action).toMatchObject({ kind: 'withdraw-to-owner', account: ACCOUNT })
    expect(action.calls).toHaveLength(2)
    expect(action.calls.map(({ to, value }: { to: Address; value: bigint }) => ({ to, value }))).toEqual([
      { to: CLEARINGHOUSE, value: 0n },
      { to: SETTLEMENT_TOKEN, value: 0n },
    ])
    expect(decodeFunctionData({ abi: PERPS_MARGIN_CLEARINGHOUSE_ABI, data: action.calls[0].data })).toEqual({
      functionName: 'withdrawMargin', args: [10_000_000n],
    })
    expect(decodeFunctionData({ abi: ERC20_ABI, data: action.calls[1].data })).toEqual({
      functionName: 'transfer', args: [OWNER, 10_000_000n],
    })
    expect(mocks.writeContractAsync).not.toHaveBeenCalled()
  })

  it('holds an ETH-paid Kernel withdrawal for approval of the exact quote even during a sponsorship outage', async () => {
    mocks.sponsorshipReady = false
    writeGasPaymentPreference({ ...kernelScope, ownerAddress: OWNER }, 'eth')
    const quote = freshQuote('eth')
    mocks.quoteAction.mockResolvedValueOnce(quote)
    const approval = Promise.withResolvers<void>()
    const review = vi.fn(() => approval.promise)
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    const withdrawing = result.current.withdrawMargin(10_000_000n, review)
    await waitFor(() => { expect(review).toHaveBeenCalledExactlyOnceWith(quote) })
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
    approval.resolve()
    await expect(withdrawing).resolves.toBe(TRANSACTION_HASH)
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledExactlyOnceWith(expect.objectContaining({
      action: mocks.quoteAction.mock.calls[0][0],
      kernelQuote: quote,
    }))
    expect(mocks.writeContractAsync).not.toHaveBeenCalled()
  })

  it('rechecks the saved gas mode after approving a Kernel withdrawal quote', async () => {
    mocks.sponsorshipReady = false
    writeGasPaymentPreference({ ...kernelScope, ownerAddress: OWNER }, 'eth')
    const quote = freshQuote('eth')
    mocks.quoteAction.mockResolvedValueOnce(quote)
    const approval = Promise.withResolvers<void>()
    const review = vi.fn(() => approval.promise)
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    const withdrawing = result.current.withdrawMargin(10_000_000n, review)
    const rejected = withdrawing.catch((cause: unknown) => cause)
    await waitFor(() => { expect(review).toHaveBeenCalledExactlyOnceWith(quote) })
    writeGasPaymentPreference({ ...kernelScope, ownerAddress: OWNER }, 'sponsored')
    approval.resolve()

    await expect(rejected).resolves.toMatchObject({ cause: { message: 'The gas setting changed. Review a fresh quote to continue.' } })
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('returns gas review cancellation without recording a failed deposit', async () => {
    mocks.sponsorshipReady = false
    writeGasPaymentPreference({ ...kernelScope, ownerAddress: OWNER }, 'eth')
    const quote = freshQuote('eth')
    mocks.quoteAction.mockResolvedValueOnce(quote)
    const cause = new KernelGasReviewCancelled()
    const review = vi.fn().mockRejectedValue(cause)
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.depositMargin(10_000_000n, 0n, 'account', review)).rejects.toBe(cause)
    expect(review).toHaveBeenCalledExactlyOnceWith(quote)
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('never exposes direct payable order finalization for a sponsored account', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.executeOrder(1n)).rejects.toThrow(
      'keeper-operated'
    )
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
    expect(mocks.writeContractAsync).not.toHaveBeenCalled()
  })
})
