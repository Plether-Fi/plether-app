import type { PerpsActionPlan } from '@plether-fi/perps-aa-client'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { encodeAbiParameters, encodeErrorResult, encodeEventTopics, keccak256, parseAbiItem, type Address, type PublicClient, type WalletClient } from 'viem'
import { entryPoint09Address } from 'viem/account-abstraction'
import { arbitrumSepolia } from 'viem/chains'
import { PERPS_ORDER_POLICY_EVALUATOR_ABI } from '../../contracts/abis'
import { PERPS_ARBITRUM_SEPOLIA } from '../../contracts/perpsAddresses'
import type { PersistedPerpsOrderRequestV3 } from '../../contracts/perpsOrderV3'
import { writeGasPaymentPreference } from '../gasPaymentPreference'
import { createKernelRuntime } from '../kernelRuntime'
import { readReviewedActionState } from '../reviewedActionState'
import { KernelRpcError, type KernelPreparedOperation } from '../kernelRpc'
import type { KernelPerpsAaDeploymentManifest } from '../manifest'

const { activeAttempt, fetchQuote, sign, save, submit, recordWallet, getAttempt, refresh, verifyAccountAtBlock, verifyAccountAndStateAtBlock, getNonce, fetchManifest, serverNow, getBlock, getBytecode, paymaster } = vi.hoisted(() => ({
  activeAttempt: vi.fn(), fetchQuote: vi.fn(), sign: vi.fn(), save: vi.fn(), submit: vi.fn(), recordWallet: vi.fn(), getAttempt: vi.fn(), refresh: vi.fn(),
  verifyAccountAtBlock: vi.fn(), verifyAccountAndStateAtBlock: vi.fn(), getNonce: vi.fn(), fetchManifest: vi.fn(), serverNow: vi.fn(), getBlock: vi.fn(), getBytecode: vi.fn(),
  paymaster: '0x4444444444444444444444444444444444444444' as Address,
}))
vi.mock('../kernelDeploymentPins', async importOriginal => ({
  ...await importOriginal<typeof import('../kernelDeploymentPins')>(),
  kernelSepoliaCanaryPaymaster: { address: paymaster, codeHash: (await import('viem')).keccak256('0x01') },
}))
vi.mock('../kernelAccount', async importOriginal => {
  const actual = await importOriginal<typeof import('../kernelAccount')>()
  return { ...actual, verifyKernelTradingAccountAtBlock: verifyAccountAtBlock, verifyKernelAccountAndStateAtBlock: verifyAccountAndStateAtBlock,
    createKernelTradingAccount: async () => ({ address: sender, factoryArgs: { factory, factoryData: '0x01' }, getNonce, signUserOperation: sign }) }
})
vi.mock('../kernelRpc', async importOriginal => {
  const actual = await importOriginal<typeof import('../kernelRpc')>()
  return { ...actual, prepareKernelOperation: fetchQuote, fetchKernelManifest: fetchManifest, assertKernelPreparedOperation: vi.fn() }
})
vi.mock('../kernelOperationJournal', () => ({
  kernelAttemptScopeKey: () => 'test-scope',
  getActiveKernelAttempt: activeAttempt,
  withKernelOperationLane: <T,>(_scope: unknown, work: () => Promise<T>) => work(),
  saveKernelSignedAttempt: save,
  submitKernelAttempt: submit,
  recordKernelWalletResponse: recordWallet,
  getKernelAttempt: getAttempt,
  refreshKernelAttempt: refresh,
}))
vi.mock('../deadlineClock', () => ({
  deadlineNow: serverNow,
  refreshDeadlineClock: async () => ({ now: serverNow }),
  observeOnchainBlockClock: vi.fn((ts: bigint) => ({ now: () => Number(ts) * 1_000 })),
}))
vi.mock('../readiness', () => ({ refreshReadiness: vi.fn(), currentReadiness: vi.fn(), readinessBlocker: vi.fn(), readinessMessage: vi.fn() }))

const owner: Address = '0x1111111111111111111111111111111111111111'
const sender: Address = '0x2222222222222222222222222222222222222222'
const factory: Address = '0x3333333333333333333333333333333333333333'
const hash = `0x${'12'.repeat(32)}` as const
const code = '0x01'
const codeHash = keccak256(code)
const profile = {
  deployment: 'kernel-sepolia', chainId: 421614, entryPoint: entryPoint09Address, entryPointVersion: '0.9',
  accountVersion: 'kernel-v4-uups', accountIndex: 0, factory, implementation: factory, validator: factory,
  entryPointCodeHash: codeHash, factoryCodeHash: codeHash, implementationCodeHash: codeHash,
  validatorCodeHash: codeHash, accountCodeHash: codeHash,
} as const
const manifest: KernelPerpsAaDeploymentManifest = {
  ...PERPS_ARBITRUM_SEPOLIA,
  version: 'perps-aa-kernel-v1:kernel-sepolia', entryPointVersion: '0.9', entryPoint: entryPoint09Address,
  kernel: { ...PERPS_ARBITRUM_SEPOLIA, version: 1, profile, paymaster, readiness: { eth: true, sponsored: true },
    protectionCommitsEnabled: false, perpsRelease: 'v2.0.0' },
  chainId: 421614, orderInterfaceVersion: 3, smartAccountMode: 'kernel', smartAccountFactory: factory,
  smartAccountVersion: 'kernel-v4-uups', smartAccountIndex: '0', sponsorshipEnabled: true,
  settlementTokenSupportsEip3009: false, settlementTokenEip712Name: null, settlementTokenEip712Version: null,
  userOperationExplorerUrlTemplate: 'https://example.test/op/{userOperationHash}',
  transactionExplorerUrlTemplate: 'https://example.test/tx/{transactionHash}', testnetFaucet: null,
}
const action: PerpsActionPlan = { kind: 'settle-claim', account: sender, calls: [{ to: factory, value: 0n, data: '0x1234' }] }
const publicClient = {
  chain: arbitrumSepolia,
  getBlockNumber: async () => 100n,
  getBlock,
  getBytecode,
  readContract: async () => ({ orderId: 0n }),
} as unknown as PublicClient
const walletClient = {
  account: { address: owner }, chain: arbitrumSepolia, getAddresses: async () => [owner], getChainId: async () => 421614,
} as unknown as WalletClient

const createRuntime = () => createKernelRuntime({ manifest, ownerAddress: owner, walletClient, publicClient })

beforeEach(() => {
  localStorage.clear()
  vi.clearAllMocks()
  refresh.mockReset()
  serverNow.mockReturnValue(1_000_000)
  getBlock.mockImplementation(async ({ blockNumber }: { blockNumber?: bigint }) => ({ number: blockNumber ?? 100n, hash, timestamp: 1_000n }))
  getNonce.mockResolvedValue(0n)
  fetchManifest.mockResolvedValue(manifest.kernel)
  getBytecode.mockResolvedValue(code)
  verifyAccountAtBlock.mockImplementation(async (_client: unknown, _profile: unknown, _owner: unknown, blockNumber: bigint) =>
    ({ address: sender, ownerAddress: owner, deployed: blockNumber > 100n, blockNumber }))
  verifyAccountAndStateAtBlock.mockImplementation(async (client: PublicClient, _profile: unknown, _manifest: unknown, _owner: unknown, _expected: unknown, blockNumber: bigint, options: { action: PerpsActionPlan['kind']; clientOrderId?: `0x${string}`; includeExecutionWindow?: boolean }) => ({
    address: sender,
    ownerAddress: owner,
    deployed: blockNumber > 100n,
    blockNumber,
    expectedNonce: await getNonce({ blockNumber }),
    reviewedState: await readReviewedActionState(client, manifest, sender, {
      action: options.action,
      clientOrderId: options.clientOrderId,
    }),
    ...(options?.includeExecutionWindow ? { maxExecutionWindowSeconds: 60n } : {}),
  }))
  fetchQuote.mockImplementation(async (_manifest: unknown, input: { mode: 'sponsored' | 'eth'; callData: `0x${string}`; factory?: Address; expectedNonce: bigint }) => ({
    version: 1, entryPoint: entryPoint09Address, preparationId: hash, userOperationHash: hash,
    mode: input.mode, maxNetworkGasWei: 35n, expiresAt: 1_100, recoveryToken: 'local-test',
    operation: { sender, callData: input.callData, nonce: input.expectedNonce, factory: input.factory,
      ...(input.mode === 'sponsored' ? { paymaster } : {}) },
  } satisfies Omit<KernelPreparedOperation, 'operation'> & { operation: Pick<KernelPreparedOperation['operation'], 'sender' | 'callData' | 'nonce' | 'factory' | 'paymaster'> }))
})

afterEach(() => vi.unstubAllEnvs())

describe('Kernel review execution', () => {
  it('uses one recent latest block for single-RTT account/state verification and refuses a changed header on verifyAccount', async () => {
    const runtime = await createRuntime()
    expect(getBlock.mock.calls.slice(0, 2)).toEqual([[{ blockTag: 'latest' }], [{ blockNumber: 100n }]])
    getNonce.mockResolvedValue(4n)
    getBlock.mockResolvedValueOnce({ number: 101n, hash, timestamp: 1_000n })
    await runtime.kernel.quoteAction(action)
    expect(verifyAccountAndStateAtBlock).toHaveBeenLastCalledWith(
      publicClient, profile, manifest, owner, sender, 101n,
      expect.objectContaining({ action: action.kind }),
    )
    expect(fetchQuote.mock.calls[0][1]).toMatchObject({ expectedNonce: 4n })
    expect(fetchQuote.mock.calls[0][1]).not.toHaveProperty('factory')

    // Reusing a prefetched context avoids any redundant verification RPCs.
    verifyAccountAndStateAtBlock.mockClear()
    const prefetched = {
      deployed: true,
      factory: undefined,
      expectedNonce: 5n,
      reviewedState: 'v1:no-position-binding',
      blockNumber: 102n,
      blockTimestamp: 1_000n,
    }
    await runtime.kernel.quoteAction(action, undefined, undefined, prefetched)
    expect(verifyAccountAndStateAtBlock).not.toHaveBeenCalled()
    expect(fetchQuote.mock.calls[1][1]).toMatchObject({ expectedNonce: 5n })

    // verifyAccount still performs the full header recheck.
    getBlock.mockResolvedValueOnce({ number: 101n, hash, timestamp: 1_000n })
      .mockResolvedValueOnce({ number: 101n, hash: codeHash, timestamp: 1_000n })
    await expect(runtime.kernel.verifyAccount()).rejects.toThrow('verification block changed')
  })

  it('does not trust a stale latest block when initializing the Trading Account', async () => {
    getBlock.mockResolvedValueOnce({ number: 100n, hash, timestamp: 969n })
    await expect(createRuntime()).rejects.toThrow('latest Arbitrum Sepolia block is unavailable')
    expect(verifyAccountAtBlock).not.toHaveBeenCalled()
  })

  it('keeps the account stable and rejects a reviewed quote after switching away and back', async () => {
    const runtime = await createRuntime()
    const sponsored = await runtime.kernel.quoteAction(action)
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const paid = await runtime.kernel.quoteAction(action)
    writeGasPaymentPreference(runtime.gasPayment.scope, 'sponsored')

    expect(fetchQuote.mock.calls.map(([, intent]) => intent)).toEqual([
      expect.objectContaining({ mode: 'sponsored', sender, factory, factoryData: '0x01', expectedNonce: 0n }),
      expect.objectContaining({ mode: 'eth', sender, factory, factoryData: '0x01', expectedNonce: 0n }),
    ])
    expect(paid).toMatchObject({ mode: 'eth', maxNetworkGasWei: 35n })
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: sponsored }))
      .rejects.toThrow('gas setting changed')
    expect(sign).not.toHaveBeenCalled()
  })

  it('binds the approved quote to the exact action and saves the signed operation before relay', async () => {
    const runtime = await createRuntime()
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const quote = await runtime.kernel.quoteAction(action)
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, kernelQuote: quote,
      action: { ...action, calls: [{ ...action.calls[0], value: 1n }] } })).rejects.toThrow('Review the gas fee')
    expect(sign).not.toHaveBeenCalled()

    sign.mockResolvedValue('0x01')
    save.mockImplementation(async stored => stored)
    getAttempt.mockResolvedValue({ phase: 'submitted' })
    refresh.mockResolvedValue({ phase: 'included', receipt: { success: true,
      receipt: { status: 'success', transactionHash: hash, blockNumber: 105n, blockHash: hash } } })
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote }))
      .resolves.toMatchObject({ userOperationHash: hash, transactionHash: hash })
    expect(save).toHaveBeenCalledWith(expect.objectContaining({ prepared: expect.objectContaining({ mode: 'eth' }), signature: '0x01' }))
    expect(save.mock.invocationCallOrder[0]).toBeLessThan(submit.mock.invocationCallOrder[0])
    expect(verifyAccountAtBlock).toHaveBeenLastCalledWith(publicClient, profile, owner, 105n, sender)
  })

  it('checks exact gas mode availability again before requesting a signature', async () => {
    const runtime = await createRuntime()
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const quote = await runtime.kernel.quoteAction(action)
    fetchManifest.mockResolvedValueOnce({ ...manifest.kernel, readiness: { eth: false, sponsored: true } })
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote }))
      .rejects.toMatchObject({ reason: 'PAYMENT_MODE_UNAVAILABLE' })
    expect(sign).not.toHaveBeenCalled()
    expect(save).not.toHaveBeenCalled()
  })

  it('verifies deployment on observed receipt and confirms a live receipt while journal reconciliation continues', async () => {
    const runtime = await createRuntime()
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const quote = await runtime.kernel.quoteAction(action)
    const onIncluded = vi.fn()
    const onStatus = vi.fn()
    sign.mockResolvedValue('0x01')
    save.mockImplementation(async stored => stored)
    getAttempt.mockResolvedValue({ phase: 'submitted' })
    const observedReceipt = { success: true, receipt: { blockNumber: 104n, blockHash: hash, status: 'success', transactionHash: hash } }
    refresh.mockResolvedValueOnce({ phase: 'submitted', observedReceipt })
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote, onIncluded, onStatus }))
      .resolves.toMatchObject({ transactionHash: hash, receipt: observedReceipt })
    expect(refresh).toHaveBeenCalledOnce()
    expect(submit).toHaveBeenCalledOnce()
    expect(verifyAccountAtBlock).toHaveBeenLastCalledWith(publicClient, profile, owner, 104n, sender)
    expect(onIncluded).toHaveBeenCalledOnce()
    expect(onStatus).toHaveBeenCalledWith('confirmed')

    onIncluded.mockClear()
    refresh.mockResolvedValueOnce({ phase: 'submitted', observedReceipt })
    verifyAccountAtBlock.mockResolvedValueOnce({ address: sender, ownerAddress: owner, deployed: false, blockNumber: 104n })
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote, onIncluded, onStatus }))
      .rejects.toMatchObject({ reason: 'ACCOUNT_NOT_TRUSTED' })
    expect(onIncluded).not.toHaveBeenCalled()
  })

  it('confirms a sponsored Sepolia action from its live receipt while journal reconciliation continues', async () => {
    const runtime = await createRuntime()
    const quote = await runtime.kernel.quoteAction(action)
    const onIncluded = vi.fn()
    const onStatus = vi.fn()
    sign.mockResolvedValue('0x01')
    save.mockImplementation(async stored => stored)
    getAttempt.mockResolvedValue({ phase: 'submitted' })
    const observedReceipt = { success: true, receipt: { blockNumber: 104n, blockHash: hash, status: 'success', transactionHash: hash } }
    refresh.mockResolvedValueOnce({ phase: 'submitted', observedReceipt })

    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote, onIncluded, onStatus }))
      .resolves.toMatchObject({ transactionHash: hash, receipt: observedReceipt })
    expect(refresh).toHaveBeenCalledOnce()
    expect(onIncluded).toHaveBeenCalledOnce()
    expect(onStatus).toHaveBeenCalledWith('confirmed')
  })

  it('requires the reviewed sponsor contract bytecode before opening the wallet', async () => {
    const runtime = await createRuntime()
    const quote = await runtime.kernel.quoteAction(action)
    const execute = () => runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote })
    getBytecode.mockResolvedValueOnce('0x02')
    await expect(execute()).rejects.toThrow('sponsorship contract does not match')
    expect(sign).not.toHaveBeenCalled()

    const walletDecline = new Error('Wallet declined')
    sign.mockRejectedValueOnce(walletDecline)
    await expect(execute()).rejects.toBe(walletDecline)
    expect(getBytecode).toHaveBeenLastCalledWith({ address: paymaster, blockNumber: 100n })
    expect(sign).toHaveBeenCalledOnce()
    expect(save).not.toHaveBeenCalled()
  })

  it('binds a quote to the live root nonce and rejects nonce changes before or during signing', async () => {
    const runtime = await createRuntime()
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    getNonce.mockResolvedValue(4n)
    const quote = await runtime.kernel.quoteAction(action)
    expect(fetchQuote).toHaveBeenLastCalledWith(manifest.kernel, expect.objectContaining({ expectedNonce: 4n }), undefined)
    const execute = () => runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote })

    getNonce.mockResolvedValueOnce(5n)
    await expect(execute()).rejects.toThrow('nonce changed')
    expect(sign).not.toHaveBeenCalled()

    sign.mockImplementationOnce(async () => {
      getNonce.mockResolvedValueOnce(5n)
      return '0x01'
    })
    await expect(execute()).rejects.toThrow('nonce changed')
    expect(sign).toHaveBeenCalledOnce()
    expect(save).not.toHaveBeenCalled()
    expect(submit).not.toHaveBeenCalled()
  })

  it('requires over 30 seconds of order submission time both before and after the wallet prompt', async () => {
    const runtime = await createRuntime()
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const quote = await runtime.kernel.quoteAction(action, undefined, hash)
    const execute = (submitBy: string) => runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action,
      kernelQuote: quote, orderRequestV3: { submitBy, clientOrderId: hash } as PersistedPerpsOrderRequestV3 })

    await expect(execute('1030')).rejects.toThrow('order deadline is too close')
    expect(sign).not.toHaveBeenCalled()

    sign.mockImplementationOnce(async () => {
      serverNow.mockReturnValue(1_001_000)
      return '0x01'
    })
    await expect(execute('1031')).rejects.toThrow('order deadline is too close')
    expect(sign).toHaveBeenCalledOnce()
    expect(save).not.toHaveBeenCalled()
    expect(submit).not.toHaveBeenCalled()
  })

  it.each([
    { kind: 'settle-claim', estimate: 1_260_000n, executionGas: 1_600_000n },
    { kind: 'place-order', estimate: 4_200_000n, executionGas: 4_000_000n },
    { kind: 'place-protected-order', estimate: 4_300_000n, executionGas: 4_000_000n },
    { kind: 'cancel-protection-and-close', estimate: 4_300_000n, executionGas: 4_000_000n },
  ] as const)('saves the exact fee-free $kind operation before requesting the owner wallet transaction', async ({ kind, estimate, executionGas }) => {
    const estimateGas = vi.fn(async () => estimate)
    const walletAction = { ...action, kind }
    const directClient = { ...publicClient, estimateGas, request: async () => `0x${estimate.toString(16)}`,
      estimateFeesPerGas: async () => ({ maxFeePerGas: 1n, maxPriorityFeePerGas: 0n }),
      getBalance: async () => 6_000_000n,
      readContract: async ({ functionName }: { functionName: string }) => functionName === 'gasEstimateL1Component' ? [10_000n] : 0n,
      call: async () => ({}),
      getTransactionCount: async () => 17 } as unknown as PublicClient
    getBlock.mockImplementation(async ({ blockNumber }: { blockNumber?: bigint }) => ({ number: blockNumber ?? 101n, hash, timestamp: 1_000n }))
    const sendTransaction = vi.fn(async () => hash)
    const runtime = await createKernelRuntime({ manifest, ownerAddress: owner, publicClient: directClient,
      walletClient: { ...walletClient, sendTransaction } as WalletClient, payEthFromWallet: true })
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const quote = await runtime.kernel.quoteAction(walletAction)
    expect(quote).toMatchObject({ mode: 'eth', payer: 'wallet' })
    expect(fetchQuote).not.toHaveBeenCalled()
    sign.mockResolvedValue('0x01')
    save.mockImplementation(async input => ({ ...input, phase: 'sending' }))
    recordWallet.mockResolvedValue(undefined)
    getAttempt.mockResolvedValue({ phase: 'submitted' })
    refresh.mockResolvedValue({ phase: 'included', receipt: { success: true, receipt: { status: 'success', transactionHash: hash } } })
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action: walletAction, kernelQuote: quote }))
      .resolves.toMatchObject({ transactionHash: hash })
    expect(sign).toHaveBeenCalledWith(expect.objectContaining({
      callGasLimit: executionGas, maxFeePerGas: 0n, maxPriorityFeePerGas: 0n,
    }))
    expect(save).toHaveBeenCalledWith(expect.objectContaining({ walletSubmission: { fromBlock: 101n, nonce: 17 } }))
    expect(sendTransaction).toHaveBeenCalledWith(expect.objectContaining({ account: owner, to: entryPoint09Address.toLowerCase(),
      gas: estimate * 11n / 10n, maxFeePerGas: 1n, nonce: 17, value: 0n }))
    expect(save.mock.invocationCallOrder[0]).toBeLessThan(sendTransaction.mock.invocationCallOrder[0]!)
    expect(submit).not.toHaveBeenCalled()
    expect(recordWallet).toHaveBeenCalledWith(expect.any(Object), hash)
  })

  it('extracts EntryPoint UserOperationRevertReason bytes and tx hash onto BundlerRequestError', async () => {
    const runtime = await createRuntime()
    const quote = await runtime.kernel.quoteAction(action)
    sign.mockResolvedValue('0x01')
    save.mockImplementation(async stored => stored)
    getAttempt.mockResolvedValue({ phase: 'submitted' })
    const revertData = encodeErrorResult({
      abi: PERPS_ORDER_POLICY_EVALUATOR_ABI,
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_750_000n],
    })
    const revertEvent = parseAbiItem(
      'event UserOperationRevertReason(bytes32 indexed userOpHash, address indexed sender, uint256 nonce, bytes revertReason)'
    )
    const revertLog = {
      address: entryPoint09Address,
      topics: encodeEventTopics({ abi: [revertEvent], args: { userOpHash: hash, sender } }),
      data: encodeAbiParameters(
        [{ name: 'nonce', type: 'uint256' }, { name: 'revertReason', type: 'bytes' }],
        [0n, revertData],
      ),
      blockHash: hash,
      blockNumber: 105n,
      logIndex: 1,
      removed: false,
      transactionHash: hash,
      transactionIndex: 0,
    }
    refresh.mockResolvedValueOnce({
      phase: 'included',
      receipt: {
        entryPoint: entryPoint09Address,
        userOpHash: hash,
        sender,
        nonce: 0n,
        success: false,
        actualGasCost: 87_135_752_933_240n,
        actualGasUsed: 871_357n,
        logs: [revertLog],
        receipt: { status: 'success', transactionHash: hash, blockNumber: 105n, blockHash: hash, logs: [revertLog] },
      },
    })

    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote }))
      .rejects.toMatchObject({
        name: 'BundlerRequestError',
        terminalStatus: 'execution-reverted',
        onchainIncluded: true,
        transactionHash: hash,
        userOperationHash: hash,
        revertSource: 'user_op',
        revertData: revertData.toLowerCase(),
        revertSelector: revertData.slice(0, 10).toLowerCase(),
        contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      })
  })

  it('overlaps pre-sign manifest, nonce, and paymaster bytecode checks on one verified block and preserves error precedence', async () => {
    const runtime = await createRuntime()
    const quote = await runtime.kernel.quoteAction(action)
    getBlock.mockClear()
    getBytecode.mockClear()
    getNonce.mockClear()
    fetchManifest.mockClear()

    let releaseManifest!: (value: typeof manifest.kernel) => void
    fetchManifest.mockImplementationOnce(() => new Promise(resolve => { releaseManifest = resolve }))
    const walletDecline = new Error('Wallet declined')
    sign.mockRejectedValueOnce(walletDecline)

    const pending = runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote })
    await vi.waitFor(() => {
      expect(fetchManifest).toHaveBeenCalledOnce()
      expect(getNonce).toHaveBeenCalledWith({ blockNumber: 100n })
      expect(getBytecode).toHaveBeenCalledWith({ address: paymaster, blockNumber: 100n })
    })
    // Both nonce and paymaster bytecode share a single latestBlock + checkBlock pair before signing.
    expect(getBlock).toHaveBeenCalledTimes(2)
    expect(sign).not.toHaveBeenCalled()

    releaseManifest(manifest.kernel)
    await expect(pending).rejects.toBe(walletDecline)
    expect(sign).toHaveBeenCalledOnce()

    // Manifest unavailability takes precedence over paymaster bytecode mismatch.
    fetchManifest.mockResolvedValueOnce({ ...manifest.kernel, readiness: { eth: true, sponsored: false } })
    getBytecode.mockResolvedValueOnce('0x02')
    await expect(runtime.kernel.execute({ runtime, manifest, ownerAddress: owner, action, kernelQuote: quote }))
      .rejects.toMatchObject({ reason: 'PAYMENT_MODE_UNAVAILABLE' })
  })

  it('keeps Pay from wallet working during Alto and unplanned gateway outages, while respecting an explicit wallet soft kill-switch', async () => {
    const directClient = {
      ...publicClient,
      estimateGas: vi.fn(async () => 1_260_000n),
      estimateFeesPerGas: async () => ({ maxFeePerGas: 1n, maxPriorityFeePerGas: 0n }),
      getBalance: async () => 6_000_000n,
      readContract: async ({ functionName }: { functionName: string }) => functionName === 'gasEstimateL1Component' ? [10_000n] : 0n,
      call: async () => ({}),
      getTransactionCount: async () => 19,
    } as unknown as PublicClient
    getBlock.mockImplementation(async ({ blockNumber }: { blockNumber?: bigint }) => ({ number: blockNumber ?? 101n, hash, timestamp: 1_000n }))
    const sendTransaction = vi.fn(async () => hash)
    const directWallet = { ...walletClient, sendTransaction } as WalletClient

    // 1) Alto down (eth: false, sponsored: false), wallet: true -> Pay from wallet still succeeds.
    const altoDownManifest: KernelPerpsAaDeploymentManifest = {
      ...manifest,
      sponsorshipEnabled: false,
      kernel: { ...manifest.kernel, readiness: { eth: false, sponsored: false, wallet: true } },
    }
    const altoDownRuntime = await createKernelRuntime({
      manifest: altoDownManifest, ownerAddress: owner, publicClient: directClient, walletClient: directWallet, payEthFromWallet: true,
    })
    writeGasPaymentPreference(altoDownRuntime.gasPayment.scope, 'eth')
    const altoDownQuote = await altoDownRuntime.kernel.quoteAction(action)
    expect(altoDownQuote).toMatchObject({ mode: 'eth', payer: 'wallet' })

    // Pre-sign manifest check receives wallet: true (Alto still down), and no second manifest check runs before sendTransaction.
    fetchManifest.mockClear()
    fetchManifest.mockResolvedValueOnce(altoDownManifest.kernel)
    sign.mockResolvedValueOnce('0x01')
    save.mockImplementationOnce(async input => ({ ...input, phase: 'sending' }))
    recordWallet.mockResolvedValueOnce(undefined)
    getAttempt.mockResolvedValueOnce({ phase: 'submitted' })
    refresh.mockResolvedValueOnce({ phase: 'included', receipt: { success: true, receipt: { status: 'success', transactionHash: hash } } })
    await expect(altoDownRuntime.kernel.execute({
      runtime: altoDownRuntime, manifest: altoDownManifest, ownerAddress: owner, action, kernelQuote: altoDownQuote,
    })).resolves.toMatchObject({ transactionHash: hash })
    expect(fetchManifest).toHaveBeenCalledOnce()
    expect(fetchManifest).toHaveBeenCalledWith(undefined, 4_000)

    // 2) Unplanned gateway outage (5xx) + stale pre-sleep server clock -> fallback manifest + Pay from wallet still succeeds.
    serverNow.mockReturnValue(1_000_000)
    getBlock.mockImplementation(async ({ blockNumber }: { blockNumber?: bigint }) => ({ number: blockNumber ?? 101n, hash, timestamp: 4_600n }))
    const offlineManifest: KernelPerpsAaDeploymentManifest = {
      ...manifest,
      sponsorshipEnabled: false,
      kernel: { ...manifest.kernel, paymaster: null, readiness: { eth: false, sponsored: false, wallet: true }, gatewayUnavailable: true },
    }
    const offlineRuntime = await createKernelRuntime({
      manifest: offlineManifest, ownerAddress: owner, publicClient: directClient, walletClient: directWallet, payEthFromWallet: true,
    })
    expect(offlineRuntime.gasPayment.gatewayUnavailable).toBe(true)
    const offlineQuote = await offlineRuntime.kernel.quoteAction(action)
    fetchManifest.mockRejectedValueOnce(new KernelRpcError('SERVICE_UNAVAILABLE', 'Gateway offline', true))
    sign.mockResolvedValueOnce('0x01')
    save.mockImplementationOnce(async input => ({ ...input, phase: 'sending' }))
    recordWallet.mockResolvedValueOnce(undefined)
    getAttempt.mockResolvedValueOnce({ phase: 'submitted' })
    refresh.mockResolvedValueOnce({ phase: 'included', receipt: { success: true, receipt: { status: 'success', transactionHash: hash } } })
    await expect(offlineRuntime.kernel.execute({
      runtime: offlineRuntime, manifest: offlineManifest, ownerAddress: owner, action, kernelQuote: offlineQuote,
    })).resolves.toMatchObject({ transactionHash: hash })

    // 3) Explicit soft kill-switch (gateway reachable and returns wallet: false) -> blocks Pay from wallet.
    getBlock.mockImplementation(async ({ blockNumber }: { blockNumber?: bigint }) => ({ number: blockNumber ?? 101n, hash, timestamp: 1_000n }))
    const killSwitchQuote = await altoDownRuntime.kernel.quoteAction(action)
    fetchManifest.mockResolvedValueOnce({ ...manifest.kernel, readiness: { eth: false, sponsored: false, wallet: false } })
    await expect(altoDownRuntime.kernel.execute({
      runtime: altoDownRuntime, manifest: altoDownManifest, ownerAddress: owner, action, kernelQuote: killSwitchQuote,
    })).rejects.toMatchObject({ reason: 'PAYMENT_MODE_UNAVAILABLE' })
  })
})
