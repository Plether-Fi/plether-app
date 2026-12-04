vi.mock('../../contracts/perpsAddresses', async () => (await import('../../test/perpsReleaseFixture')).fixturePerpsAddresses)
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { renderHook } from '@testing-library/react'
import { type ReactNode } from 'react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { encodeAbiParameters, encodeEventTopics, encodeFunctionData, getAddress, type AbiParameter, type Address, type Hex } from 'viem'
import { hashOrderReceiptV5, orderLifecycleV5Abi, type OrderReceiptV5 } from '@plether-fi/perps-aa-client'
import { relaxedProtectionCloseLimits } from '../../contracts/positionProtection'
import {
  PERPS_ARBITRUM_SEPOLIA,
  PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
} from '../../contracts/perpsAddresses'
import type { PreparedPerpsOrderV3 } from '../../contracts/perpsOrderV3'
import { usePerpsTrading } from '../usePerpsTrading'
import * as orderV2 from '../../contracts/perpsOrderV3'
import * as orderPreparation from '../../contracts/preparePerpsOrderV3'
import * as deploymentBindings from '../../contracts/verifyPerpsV3Bindings'
import * as analytics from '../../analytics/client'
import { PERPS_POSITION_PROTECTION_BOOK_ABI } from '../../contracts/abis'
import { observeDeadlineResponse } from '../../perps-aa/deadlineClock'
import { SponsorRequestError } from '../../perps-aa/errors'
import type { KernelActionQuote } from '../../perps-aa/kernelRuntime'
import { KernelRpcError } from '../../perps-aa/kernelRpc'

const OWNER = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B' as Address
const ACCOUNT = '0x9314586D4068C73B23a64d7406Ca8FfEeCc2cBFc' as Address
const USER_OPERATION_HASH = `0x${'77'.repeat(32)}` as Hex
const TRANSACTION_HASH = `0x${'88'.repeat(32)}` as Hex
const CLIENT_ORDER_ID = `0x${'12'.repeat(32)}` as Hex
const CONFIG_HASH = `0x${'34'.repeat(32)}` as Hex
const REVIEWED_BLOCK_HASH = `0x${'56'.repeat(32)}` as Hex
const ORDER_LIFECYCLE_BOOK = '0x1111111111111111111111111111111111111111' as Address

const mocks = vi.hoisted(() => ({
  identityReady: false,
  intentResolution: 0,
  resolvedOrderId: 0n,
  protectionParent: 42n,
  getBlock: vi.fn(),
  getContractEvents: vi.fn(),
  getTransactionReceipt: vi.fn(),
  readContract: vi.fn(),
  simulateContract: vi.fn(),
  waitForTransactionReceipt: vi.fn(),
  writeContractAsync: vi.fn(),
  signTypedDataAsync: vi.fn(),
  executeSponsoredPerpsAction: vi.fn(),
  quoteAction: vi.fn(),
  readReviewContext: undefined as ReturnType<typeof vi.fn> | undefined,
  invalidateQueries: vi.fn(),
  parseEventLogs: vi.fn(),
}))

vi.mock('viem', async (importOriginal) => {
  const actual = await importOriginal<typeof import('viem')>()
  return {
    ...actual,
    parseEventLogs: mocks.parseEventLogs,
  }
})

vi.mock('../../contracts/positionProtection', async (importOriginal) => ({
  ...await importOriginal<typeof import('../../contracts/positionProtection')>(),
  PROTECTION_RELEASE_ENABLED: true,
}))

vi.mock('wagmi', () => ({
  useWalletClient: () => ({ data: undefined }),
  usePublicClient: () => ({
    getBlock: mocks.getBlock,
    getContractEvents: mocks.getContractEvents,
    getTransactionReceipt: mocks.getTransactionReceipt,
    readContract: mocks.readContract,
    simulateContract: mocks.simulateContract,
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
  const manifest = {
    version: 'perps-aa-kernel-v1:kernel-sepolia-direct-v1',
    orderInterfaceVersion: 3,
    chainId: 421614,
    entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009' as Address,
    entryPointVersion: '0.9' as const,
    smartAccountMode: 'kernel' as const,
    smartAccountVersion: 'kernel-v4-uups' as const,
    smartAccountIndex: '0',
    smartAccountFactory: '0x4444444444444444444444444444444444444444' as Address,
    settlementToken: '0x0000000000000000000000000000000000000001' as Address,
    settlementTokenSupportsEip3009: false,
    settlementTokenEip712Name: null,
    settlementTokenEip712Version: null,
    marginClearinghouse: '0x0000000000000000000000000000000000000002' as Address,
    cfdEngine: '0x0000000000000000000000000000000000000003' as Address,
    orderRouter: '0x0000000000000000000000000000000000000017' as Address,
    orderLifecycleBook: '0x1111111111111111111111111111111111111111' as Address,
    positionProtectionBook: '0x0000000000000000000000000000000000000019' as Address,
    policyEvaluator: '0x2222222222222222222222222222222222222222' as Address,
    userOperationExplorerUrlTemplate:
      'https://example.com/user-operation/{userOperationHash}',
    transactionExplorerUrlTemplate:
      'https://example.com/transaction/{transactionHash}',
    testnetFaucet: null,
    sponsorshipEnabled: true,
    kernel: {
      deployment: 'kernel-sepolia-direct-v1',
      perpsRelease: 'v2.1.0',
      rpcUrl: '/api/perps/v1/aa/kernel/rpc',
      protectionCommitsEnabled: true,
    },
  }

  return {
    ...actual,
    executeSponsoredPerpsAction: mocks.executeSponsoredPerpsAction,
    usePerpsAaRuntime: () => mocks.identityReady
      ? {
          chainId: 421614,
          ownerAddress: OWNER,
          factoryAddress: '0x4444444444444444444444444444444444444444',
          accountVersion: 'kernel-v4-uups',
          accountIndex: '0',
          manifestVersion: manifest.version,
          smartAccount: {
            accountAddress: ACCOUNT,
            entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009',
          },
          gasPayment: {
            scope: {
              chainId: 421614,
              deployment: 'kernel-sepolia-direct-v1',
              ownerAddress: OWNER,
              sender: ACCOUNT,
            },
            readiness: { sponsored: true, eth: true },
            paysEthFromWallet: true,
          },
          kernel: {
            scope: {
              chainId: 421614,
              deployment: 'kernel-sepolia-direct-v1',
              sender: ACCOUNT,
              entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009',
            },
            quoteAction: mocks.quoteAction,
            ...(mocks.readReviewContext ? { readReviewContext: mocks.readReviewContext } : {}),
          },
        }
      : undefined,
    usePerpsIdentity: () => mocks.identityReady
      ? {
          status: 'ready',
          ownerAddress: OWNER,
          accountAddress: ACCOUNT,
          chainId: 421614,
          isAaManifestConfigured: true,
          sponsorshipEnabled: true,
          manifest,
          identity: null,
          proposedIdentity: null,
          changedIdentityFields: [],
          error: null,
          confirmIdentityAfterContinuityCheck: () => false,
          reloadIdentity: () => undefined,
        }
      : {
          status: 'blocked',
          ownerAddress: OWNER,
          accountAddress: undefined,
          chainId: 421614,
          isAaManifestConfigured: true,
          sponsorshipEnabled: false,
          manifest: null,
          identity: null,
          proposedIdentity: null,
          changedIdentityFields: [],
          error: {
            code: 'SPONSORSHIP_MANIFEST_REQUIRED',
            message: 'Perps is sponsorship-only on testnet.',
          },
          confirmIdentityAfterContinuityCheck: () => false,
          reloadIdentity: () => undefined,
        },
  }
})

function wrapper({ children }: { children: ReactNode }) {
  const queryClient = new QueryClient({
    defaultOptions: {
      queries: { retry: false },
    },
  })
  queryClient.invalidateQueries = mocks.invalidateQueries

  return (
    <QueryClientProvider client={queryClient}>
      {children}
    </QueryClientProvider>
  )
}

function sponsoredResult() {
  return {
    userOperationHash: USER_OPERATION_HASH,
    transactionHash: TRANSACTION_HASH,
    receipt: {
      success: true,
      logs: [{
        address: PERPS_ARBITRUM_SEPOLIA.orderRouter,
      }, {
        address: ORDER_LIFECYCLE_BOOK,
      }, {
        address: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
      }],
      receipt: {
        transactionHash: TRANSACTION_HASH,
        logs: [],
        status: 'success',
      },
    },
  }
}

function freshKernelQuote(action: KernelActionQuote['action'] = 'place-order'): KernelActionQuote {
  return {
    action,
    mode: 'sponsored',
    payer: 'sponsor',
    maxNetworkGasWei: 1_000_000_000_000n,
    expiresAt: Math.floor(Date.now() / 1_000) + 300,
    prepared: {
      userOperationHash: USER_OPERATION_HASH,
      mode: 'sponsored',
    } as KernelActionQuote['prepared'],
  }
}

function preparedOrder(): PreparedPerpsOrderV3 {
  const request = {
    clientOrderId: CLIENT_ORDER_ID,
    side: 0,
    sizeDelta: 100_000_000_000_000_000_000n,
    marginDelta: 200_000_000n,
    targetPrice: 98_398_300n,
    isClose: false,
    bounds: {
      submitBy: 1_700_000_300n, executionWindowSeconds: 60,
      allowedExecutionModes: 1,
      expectedConfigHash: CONFIG_HASH,
      maxExecutionBountyAssets: 10_000n,
      maxExecutionNotionalAssets: 1_000_000_000n,
      maxGrossAccountDebitAssets: 200_010_000n,
      maxActionChargeAssets: 2_000_000n,
      maxExplicitFeesAssets: 2_000_000n,
      maxPostPositionSize: 100_000_000_000_000_000_000n,
      minPostSettlementBalanceAssets: 700_000_000n,
      minPostPositionEquityAssets: 198_000_000n,
      maxPostLeverageBps: 50_000,
    },
  } as const
  return {
    account: ACCOUNT,
    manifestVersion: 'perps-aa-kernel-v1:kernel-sepolia-direct-v1',
    orderRouter: PERPS_ARBITRUM_SEPOLIA.orderRouter,
    orderLifecycleBook: ORDER_LIFECYCLE_BOOK,
    request,
    executionBountyAssets: request.bounds.maxExecutionBountyAssets,
    reviewedBlockNumber: 123n,
    reviewedBlockHash: REVIEWED_BLOCK_HASH,
    reviewedPrice: 98_300_000n,
    protection: {
      submitBy: request.bounds.submitBy, executionWindowSeconds: 60,
      executionMode: 1,
      executionBountyAssets: request.bounds.maxExecutionBountyAssets,
    },
    kernelQuote: freshKernelQuote('place-order'),
  }
}

function commitInput() {
  return {
    direction: 'long' as const,
    notionalAssets: 1_000_000_000n,
    sizeDelta: 100_000_000_000_000_000_000n,
    marginAssets: 200_000_000n,
    oraclePrice: 98_300_000n,
    slippagePercent: 0.1,
    isClose: false,
    selectedMaxLeverageBps: 50_000,
    preparedOrder: preparedOrder(),
  }
}

describe('usePerpsTrading', () => {
  beforeEach(() => {
    vi.resetAllMocks()
    observeDeadlineResponse(new Response(null, { headers: { Date: new Date(Date.now()).toUTCString() } }), performance.now())
    mocks.identityReady = false
    mocks.readReviewContext = undefined
    mocks.intentResolution = 0
    mocks.resolvedOrderId = 0n
    mocks.protectionParent = 42n
    mocks.getBlock.mockResolvedValue({ number: 123n, timestamp: 1_700_000_000n })
    mocks.simulateContract.mockResolvedValue({})
    mocks.quoteAction.mockImplementation(async (action: { kind: KernelActionQuote['action'] }) => freshKernelQuote(action.kind))
    mocks.executeSponsoredPerpsAction.mockResolvedValue(sponsoredResult())
    mocks.parseEventLogs.mockImplementation(({ eventName }: { eventName: string }) =>
      eventName === 'IntentRegistered'
        ? [{ args: { account: ACCOUNT, clientOrderId: CLIENT_ORDER_ID, orderId: 42n } }]
        : eventName === 'PositionProtectionCreated' ? [{ args: { account: ACCOUNT, protectionId: 7n, parentOrderId: mocks.protectionParent } }]
        : eventName === 'PositionProtectionCancelled' ? [{ args: { account: ACCOUNT, protectionId: 7n } }]
        : [{ args: { account: ACCOUNT, orderId: 42n } }]
    )
    mocks.readContract.mockImplementation(({ functionName }: { functionName: string }) => {
      switch (functionName) {
        case 'maxExecutionWindowSeconds':
          return 60n
        case 'getPendingOrders':
          return []
        case 'maxPendingOrders':
          return 10n
        case 'getTraderAccount':
          return {
            equityAssets: 900_000_000n,
            withdrawableAssets: 500_000_000n,
            pendingOrderMarginAssets: 250_000_000n,
            pendingExecutionBountyAssets: 10_000n,
          }
        case 'previewOpenCommitRevertCode':
        case 'previewOpenRevertCode':
          return 0
        case 'previewClose':
          return { valid: true, invalidReason: 0 }
        case 'resolveClientIntent':
          return [mocks.intentResolution, mocks.resolvedOrderId, CONFIG_HASH]
        case 'clientIntent':
          return {
            orderId: mocks.resolvedOrderId,
            requestHash: CONFIG_HASH,
          }
        default:
          throw new Error(`Unexpected readContract call: ${functionName}`)
      }
    })
  })

  describe('position protection management', () => {
    const params = { takeProfitTriggerPrice: 98_500_000n, stopLossTriggerPrice: 0n, closeLimits: relaxedProtectionCloseLimits() }

    beforeEach(() => {
      mocks.identityReady = true
      vi.spyOn(deploymentBindings, 'verifyPerpsV3DeploymentBindings').mockResolvedValue({
        positionProtectionBook: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
        blockNumber: 123n,
        block: { number: 123n, timestamp: 1_700_000_000n, hash: REVIEWED_BLOCK_HASH },
      })
      vi.spyOn(deploymentBindings, 'verifyProtectionDeployment').mockResolvedValue()
      mocks.parseEventLogs.mockReturnValue([{ args: { account: ACCOUNT, protectionId: 7n } }])
    })

    afterEach(() => {
      vi.restoreAllMocks()
    })

    it.each([
      ['create', 'createPositionProtection', 'PositionProtectionCreated'],
      ['replace', 'replacePositionProtection', 'PositionProtectionReplaced'],
      ['cancel', 'cancelPositionProtection', 'PositionProtectionCancelled'],
    ] as const)('simulates and sponsors %s from the Trading Account with the reviewed triggers', async (action, functionName, eventName) => {
      const args = action === 'create' ? [params] : action === 'replace' ? [7n, params] : [7n]
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })
      const onStatus = vi.fn()

      await expect(result.current.managePositionProtection({
        action,
        protectionId: action === 'create' ? undefined : 7n,
        params: action === 'cancel' ? undefined : params,
        onStatus,
        reviewGas: async () => {},
      })).resolves.toEqual({ protectionId: 7n, hash: TRANSACTION_HASH })

      expect(mocks.simulateContract).toHaveBeenCalledExactlyOnceWith({
        account: ACCOUNT,
        address: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
        abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
        functionName,
        args,
      })
      expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledWith(expect.objectContaining({
        ownerAddress: OWNER,
        onStatus,
        action: expect.objectContaining({
          kind: `${action}-protection`,
          account: ACCOUNT,
          calls: [{
            to: getAddress(PERPS_ARBITRUM_SEPOLIA.positionProtectionBook),
            value: 0n,
            data: encodeFunctionData({ abi: PERPS_POSITION_PROTECTION_BOOK_ABI, functionName, args }),
          }],
        }),
        protectionIntent: expect.objectContaining({
          takeProfitTriggerPrice: action === 'cancel' ? '0' : '98500000',
          stopLossTriggerPrice: '0',
          protectionId: action === 'create' ? undefined : '7',
        }),
      }))
      expect(mocks.parseEventLogs).toHaveBeenCalledWith(expect.objectContaining({
        eventName,
        logs: [{ address: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook }],
      }))
      expect(mocks.invalidateQueries).toHaveBeenCalledOnce()
      expect(mocks.writeContractAsync).not.toHaveBeenCalled()
    })

    it('decodes the reported settlement shortfall and stops before sponsorship', async () => {
      const failure = new Error('Execution reverted for an unknown reason.', {
        cause: { code: 3, message: 'execution reverted', data: '0x024ec6ee' },
      })
      mocks.simulateContract.mockRejectedValueOnce(failure)
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })

      await expect(result.current.managePositionProtection({ action: 'create', params })).rejects.toMatchObject({
        message: expect.stringContaining('Not enough free USDG to reserve TP/SL keeper rewards. Deposit USDG into your margin account and retry.\n\nSupport reference: '),
        cause: failure,
      })
      expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
      expect(mocks.writeContractAsync).not.toHaveBeenCalled()
    })

    it.each(['create', 'replace', 'cancel'] as const)('gives a TP/SL fallback when %s simulation has no revert data', async action => {
      const failure = new Error('Execution reverted for an unknown reason. Raw Call Arguments: from: 0x123')
      mocks.simulateContract.mockRejectedValueOnce(failure)
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })

      await expect(result.current.managePositionProtection({ action, protectionId: 7n, params })).rejects.toMatchObject({
        message: expect.stringContaining('TP/SL could not be updated because the RPC did not return a readable contract error. Refresh your position, pending orders, and free margin, then retry.\n\nSupport reference: '),
        cause: failure,
      })
      expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
    })

    it('normalizes a sponsorship failure and preserves its cause', async () => {
      const failure = new SponsorRequestError({ reason: 'PAYMASTER_PAUSED', message: 'provider details', retryable: true })
      mocks.executeSponsoredPerpsAction.mockRejectedValueOnce(failure)
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })

      await expect(result.current.managePositionProtection({ action: 'create', params, reviewGas: async () => {} })).rejects.toMatchObject({
        message: expect.stringContaining('Plether gas sponsorship is temporarily paused.\n\nSupport reference: '),
        cause: failure,
      })
    })

    it.each([
      [{ args: { account: OWNER, protectionId: 7n } }],
      [{ args: { account: ACCOUNT, protectionId: 8n } }],
    ])('rejects an included event for a different account or protection', event => {
      mocks.parseEventLogs.mockReturnValue([event])
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })

      return expect(result.current.managePositionProtection({ action: 'replace', protectionId: 7n, params, reviewGas: async () => {} }))
        .rejects.toThrow('operation was included but its protection event could not be reconciled')
    })
  })

  it('commits protected opens atomically and reconciles the unique parent/protection pair', async () => {
    mocks.identityReady = true
    mocks.getBlock.mockResolvedValue({ number: 456n, timestamp: 1_700_000_600n })
    const input = commitInput()
    input.preparedOrder.positionProtection = { book: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook, params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() }, triggerBountyAssets: 200_000n, executionBountyAssets: 0n }
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).resolves.toMatchObject({ orderId: 42n, protectionId: 7n })
    const finalized = { ...input.preparedOrder.request, bounds: { ...input.preparedOrder.request.bounds, submitBy: 1_700_000_720n, executionWindowSeconds: 60 } }
    expect(mocks.simulateContract).toHaveBeenCalledWith(expect.objectContaining({
      address: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
      functionName: 'commitOpenOrderWithProtection',
      args: [finalized, input.preparedOrder.positionProtection.params],
    }))
    expect(mocks.simulateContract.mock.calls[0]?.[0]).not.toHaveProperty('gas')
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledWith(expect.objectContaining({ action: expect.objectContaining({ kind: 'place-protected-order' }), protectionIntent: expect.objectContaining({ takeProfitTriggerPrice: '90000000', stopLossTriggerPrice: '110000000' }) }))
  })

  it('never rebuilds an already committed protected-open composite', async () => {
    mocks.identityReady = true
    mocks.intentResolution = 1
    mocks.resolvedOrderId = 42n
    const input = commitInput()
    input.preparedOrder.positionProtection = { book: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook, params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 0n, closeLimits: relaxedProtectionCloseLimits() }, triggerBountyAssets: 200_000n, executionBountyAssets: 0n }
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).rejects.toThrow('cannot be resubmitted')
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('rejects a protection event linked to a different opening order', async () => {
    mocks.identityReady = true
    mocks.protectionParent = 43n
    const input = commitInput()
    input.preparedOrder.positionProtection = { book: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook, params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 0n, closeLimits: relaxedProtectionCloseLimits() }, triggerBountyAssets: 200_000n, executionBountyAssets: 0n }
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).rejects.toThrow('unique protection record')
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledOnce()
  })

  it('commits atomic TP/SL cancel-and-close and reconciles PositionProtectionCancelled', async () => {
    mocks.identityReady = true
    mocks.getBlock.mockResolvedValue({ number: 456n, timestamp: 1_700_000_600n })
    const base = commitInput()
    const input = {
      ...base,
      isClose: true,
      marginAssets: 0n,
      preparedOrder: {
        ...base.preparedOrder,
        request: {
          ...base.preparedOrder.request,
          isClose: true,
          marginDelta: 0n,
          bounds: { ...base.preparedOrder.request.bounds, maxExecutionBountyAssets: 0n, minPostSettlementBalanceAssets: 0n },
        },
        executionBountyAssets: 0n,
        cancelPositionProtection: {
          book: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
          protectionId: 7n,
          triggerBountyAssets: 250_000n,
          takeProfitTriggerPrice: 90_000_000n,
          stopLossTriggerPrice: 110_000_000n,
        },
      },
    }
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).resolves.toMatchObject({
      orderId: 42n,
      cancelledProtectionId: 7n,
    })
    const finalized = {
      ...input.preparedOrder.request,
      bounds: { ...input.preparedOrder.request.bounds, submitBy: 1_700_000_720n, executionWindowSeconds: 60 },
    }
    expect(mocks.simulateContract).toHaveBeenCalledWith(expect.objectContaining({
      address: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
      functionName: 'cancelPositionProtectionAndCommitClose',
      args: [7n, finalized],
    }))
    expect(mocks.simulateContract.mock.calls[0]?.[0]).not.toHaveProperty('gas')
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledWith(expect.objectContaining({
      action: expect.objectContaining({ kind: 'cancel-protection-and-close' }),
      protectionIntent: expect.objectContaining({ protectionId: '7' }),
    }))
  })

  it('rejects an atomic cancel-and-close receipt when PositionProtectionCancelled does not reconcile', async () => {
    mocks.identityReady = true
    mocks.parseEventLogs.mockImplementation(({ eventName }: { eventName: string }) =>
      eventName === 'IntentRegistered'
        ? [{ args: { account: ACCOUNT, clientOrderId: CLIENT_ORDER_ID, orderId: 42n } }]
        : eventName === 'PositionProtectionCancelled' ? [{ args: { account: ACCOUNT, protectionId: 99n } }]
        : [{ args: { account: ACCOUNT, orderId: 42n } }]
    )
    const base = commitInput()
    const input = {
      ...base,
      isClose: true,
      marginAssets: 0n,
      preparedOrder: {
        ...base.preparedOrder,
        request: {
          ...base.preparedOrder.request,
          isClose: true,
          marginDelta: 0n,
          bounds: { ...base.preparedOrder.request.bounds, maxExecutionBountyAssets: 0n, minPostSettlementBalanceAssets: 0n },
        },
        executionBountyAssets: 0n,
        cancelPositionProtection: {
          book: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
          protectionId: 7n,
          triggerBountyAssets: 250_000n,
          takeProfitTriggerPrice: 90_000_000n,
          stopLossTriggerPrice: 0n,
        },
      },
    }
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).rejects.toThrow('TP/SL cancellation could not be reconciled')
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledOnce()
  })

  it('never exposes a direct owner-wallet approval path', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.approveSettlementTokenForMargin(25_000_000n))
      .rejects.toThrow('Direct USDG approvals are disabled')
  })

  it('blocks order submission until the Trading Account is ready', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder(commitInput())).rejects.toThrow(
      'Confirm the Plether Trading Account before committing an order'
    )

    expect(mocks.simulateContract).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('passes explicit Max intent and cancellation to the review', async () => {
    mocks.identityReady = true
    const prepare = vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockResolvedValue(preparedOrder())
    const maxSize = true
    const signal = new AbortController().signal
    try {
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })
      await result.current.prepareOrder({ ...commitInput(), maxSize, signal })
      expect(prepare).toHaveBeenCalledWith(expect.anything(), expect.anything(), expect.objectContaining({ maxSize, signal }))
      expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
    } finally {
      prepare.mockRestore()
    }
  })

  describe('order review stage timings', () => {
    const event = 'perps order review stage finished'
    let elapsed: number

    beforeEach(() => {
      mocks.identityReady = true
      elapsed = 0
      vi.spyOn(performance, 'now').mockImplementation(() => elapsed)
      vi.spyOn(analytics, 'captureAnalyticsEvent').mockImplementation(() => {})
    })

    afterEach(() => vi.restoreAllMocks())

    it.each([
      { reuse: false, source: 'fresh_review', checkDuration: 120, gasDuration: 240 },
      { reuse: true, source: 'reused_review', checkDuration: 0, gasDuration: 360 },
    ])('times order checks and gas quotation separately for $source', async ({
      reuse, source, checkDuration, gasDuration,
    }) => {
      const existingPrepared = preparedOrder()
      const prepare = vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockImplementation(async () => {
        elapsed = 120
        return preparedOrder()
      })
      mocks.getBlock.mockImplementation(async () => {
        elapsed = 80
        return { number: 123n, timestamp: 1_700_000_000n }
      })
      const quote = freshKernelQuote()
      mocks.quoteAction.mockImplementation(async () => {
        elapsed = 360
        return quote
      })

      const { result } = renderHook(() => usePerpsTrading(), { wrapper })
      await expect(result.current.prepareOrder({
        ...commitInput(),
        reviewGas: true,
        existingPrepared: reuse ? existingPrepared : undefined,
      })).resolves.toMatchObject({ kernelQuote: quote })

      expect(prepare).toHaveBeenCalledTimes(reuse ? 0 : 1)
      expect(mocks.getBlock).toHaveBeenCalledTimes(reuse ? 1 : 0)
      expect(analytics.captureAnalyticsEvent).toHaveBeenCalledTimes(2)
      expect(analytics.captureAnalyticsEvent).toHaveBeenNthCalledWith(1, event, {
        surface: 'perps', stage: 'order_checks', reason_code: source, outcome: 'ready', duration_ms: checkDuration,
      })
      expect(analytics.captureAnalyticsEvent).toHaveBeenNthCalledWith(2, event, {
        surface: 'perps', stage: 'gas_quote', reason_code: source, outcome: 'ready', duration_ms: gasDuration,
      })
    })

    it('times a gas quote failure after the order checks succeed', async () => {
      vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockResolvedValue(preparedOrder())
      mocks.quoteAction.mockImplementation(async () => {
        elapsed = 180
        throw new Error('Private quote failure details')
      })

      const { result } = renderHook(() => usePerpsTrading(), { wrapper })
      await expect(result.current.prepareOrder({ ...commitInput(), reviewGas: true })).rejects.toThrow()

      expect(analytics.captureAnalyticsEvent).toHaveBeenNthCalledWith(1, event, {
        surface: 'perps', stage: 'order_checks', reason_code: 'fresh_review', outcome: 'ready', duration_ms: 0,
      })
      expect(analytics.captureAnalyticsEvent).toHaveBeenNthCalledWith(2, event, {
        surface: 'perps', stage: 'gas_quote', reason_code: 'fresh_review', outcome: 'failed', duration_ms: 180,
      })
    })

    it('records cancelled checks when a stale preparation finishes after abort', async () => {
      const controller = new AbortController()
      vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockImplementation(async () => {
        elapsed = 150
        controller.abort()
        return preparedOrder()
      })

      const { result } = renderHook(() => usePerpsTrading(), { wrapper })
      await expect(result.current.prepareOrder({
        ...commitInput(), reviewGas: true, signal: controller.signal,
      })).rejects.toThrow()

      expect(mocks.quoteAction).not.toHaveBeenCalled()
      expect(analytics.captureAnalyticsEvent).toHaveBeenCalledExactlyOnceWith(event, {
        surface: 'perps', stage: 'order_checks', reason_code: 'fresh_review', outcome: 'cancelled', duration_ms: 150,
      })
    })
  })

  it('preserves the reviewed assessment when leverage validation rejects preparation', async () => {
    mocks.identityReady = true
    const reviewSummary = { worstPostLeverageBps: 50_001n } as orderV2.PerpsOrderReviewSummary
    const error = new orderPreparation.PerpsOrderReviewError(reviewSummary, new Error('Leverage limit exceeded'))
    const prepare = vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockRejectedValue(error)
    try {
      const { result } = renderHook(() => usePerpsTrading(), { wrapper })
      await expect(result.current.prepareOrder(commitInput())).rejects.toBe(error)
      expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
    } finally {
      prepare.mockRestore()
    }
  })

  it('rejects an unaligned close before simulation or signing', async () => {
    mocks.identityReady = true
    const unalignedSizeDelta = 100_000_000_000_000_000_001n
    const basePreparedOrder = preparedOrder()
    const closePreparedOrder: PreparedPerpsOrderV3 = {
      ...basePreparedOrder,
      request: {
        ...basePreparedOrder.request,
        sizeDelta: unalignedSizeDelta,
        marginDelta: 0n,
        isClose: true,
      },
    }

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder({
      ...commitInput(),
      sizeDelta: unalignedSizeDelta,
      marginAssets: 0n,
      isClose: true,
      preparedOrder: closePreparedOrder,
    })).rejects.toThrow('Order size must use 100 plDXY increments')

    expect(mocks.simulateContract).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('rejects an unaligned explicit close while preparing its protections', async () => {
    mocks.identityReady = true
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.prepareOrder({
      direction: 'long',
      notionalAssets: 1_000_000_000n,
      sizeDelta: 100_000_000_000_000_000_001n,
      marginAssets: 0n,
      oraclePrice: 98_300_000n,
      slippagePercent: 0.1,
      isClose: true,
      selectedMaxLeverageBps: 50_000,
    })).rejects.toThrow('Order size must use 100 plDXY increments')

    expect(mocks.getBlock).not.toHaveBeenCalled()
    expect(mocks.simulateContract).not.toHaveBeenCalled()
  })

  it('keeps manual finalization and cleanup keeper-only', async () => {
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.executeOrder(42n))
      .rejects.toThrow('Order finalization is keeper-operated')
    await expect(result.current.cleanupExpiredOrder(42n))
      .rejects.toThrow('Expired-order cleanup is keeper-operated')
  })

  it('authenticates terminal evidence using the receipt clock rather than the RPC log block', async () => {
    mocks.identityReady = true
    const safeBlock = 302_300_000n
    const terminalBlock = 11_604_786n
    const terminalTime = 1_788_167_807n
    const rpcLogBlock = 302_299_900n
    const event = orderLifecycleV5Abi.find(item => item.type === 'event' && item.name === 'OrderFinalized')!
    function zero(parameter: AbiParameter): unknown {
      if (parameter.type === 'tuple' && 'components' in parameter) return Object.fromEntries(parameter.components.map(part => [part.name, zero(part)]))
      if (parameter.type === 'address') return `0x${'00'.repeat(20)}`
      if (parameter.type === 'bool') return false
      if (parameter.type.startsWith('bytes')) return `0x${'00'.repeat(Number(parameter.type.slice(5)))}`
      return Number(parameter.type.replace(/\D/g, '')) <= 48 ? 0 : 0n
    }
    const empty = zero(event.inputs[6]) as OrderReceiptV5
    const receipt: OrderReceiptV5 = { ...empty, orderId: 12n, account: ACCOUNT, clientOrderId: CLIENT_ORDER_ID,
      status: 3, reason: 8, executionMode: 1, executionPrice: 98_750_341n,
      failure: { ...empty.failure, constraint: 2 } }
    const receiptHash = hashOrderReceiptV5({ chainId: 421614n, book: ORDER_LIFECYCLE_BOOK,
      router: PERPS_ARBITRUM_SEPOLIA.orderRouter, terminalBlock, terminalTime, receipt })
    mocks.getBlock.mockResolvedValue({ number: safeBlock, timestamp: 1_788_168_000n })
    mocks.readContract.mockResolvedValue({ account: ACCOUNT, status: 3, reason: 8, terminalBlock, receiptHash })
    const log = {
      address: ORDER_LIFECYCLE_BOOK, blockNumber: rpcLogBlock,
      transactionHash: TRANSACTION_HASH, blockHash: REVIEWED_BLOCK_HASH, removed: false,
      topics: encodeEventTopics({ abi: orderLifecycleV5Abi, eventName: 'OrderFinalized', args: {
        orderId: receipt.orderId, account: receipt.account, clientOrderId: receipt.clientOrderId,
      } }),
      data: encodeAbiParameters(event.inputs.filter(part => !part.indexed), [receiptHash, terminalBlock, terminalTime, receipt]),
      args: { ...receipt, terminalBlock, terminalTime, receiptHash, receipt },
    }
    mocks.getContractEvents.mockImplementation(async ({ fromBlock, toBlock }: { fromBlock: bigint; toBlock: bigint }) => {
      if (toBlock - fromBlock >= 1_000n) throw new Error('Public log range exceeds 1000 blocks')
      return [log]
    })
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.readOrderLifecycleOutcome(12n)).resolves.toEqual({
      orderId: 12n, account: ACCOUNT, clientOrderId: CLIENT_ORDER_ID, status: 3,
      terminalReason: 8, executionMode: 1, terminalBlock, terminalTime,
      executionPrice: 98_750_341n, failedConstraint: 2, receiptHash, receipt,
      transactionHash: TRANSACTION_HASH, transactionBlockNumber: rpcLogBlock, transactionBlockHash: REVIEWED_BLOCK_HASH,
    })
    expect(mocks.readContract).toHaveBeenCalledWith(expect.objectContaining({
      address: ORDER_LIFECYCLE_BOOK, functionName: 'terminalOutcome', args: [12n], blockNumber: safeBlock,
    }))
    expect(mocks.getContractEvents).toHaveBeenCalledWith(expect.objectContaining({
      fromBlock: safeBlock - 999n, toBlock: safeBlock,
    }))

    mocks.getContractEvents.mockResolvedValue([{ ...log,
      data: encodeAbiParameters(event.inputs.filter(part => !part.indexed), [receiptHash, rpcLogBlock, terminalTime, receipt]),
    }])
    await expect(result.current.readOrderLifecycleOutcome(12n)).rejects.toThrow('authenticated history')
  })

  it('forwards managed sponsored operation status changes', async () => {
    mocks.identityReady = true
    const onStatus = vi.fn()
    const onIncluded = vi.fn()
    mocks.executeSponsoredPerpsAction.mockImplementationOnce(async (input) => {
      input.onStatus?.('awaiting-signature')
      input.onStatus?.('submitting')
      input.onStatus?.('confirming')
      input.onIncluded?.(sponsoredResult())
      return sponsoredResult()
    })

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder({
      ...commitInput(),
      onStatus,
      onIncluded,
    })).resolves.toEqual({
      account: ACCOUNT,
      clientOrderId: CLIENT_ORDER_ID,
      hash: TRANSACTION_HASH,
      userOperationHash: USER_OPERATION_HASH,
      orderId: 42n,
      replayed: false,
    })

    expect(onStatus.mock.calls).toEqual([
      ['awaiting-signature'],
      ['submitting'],
      ['confirming'],
    ])
    expect(onIncluded).toHaveBeenCalledOnce()
    expect(onIncluded).toHaveBeenCalledWith({
      account: ACCOUNT,
      clientOrderId: CLIENT_ORDER_ID,
      hash: TRANSACTION_HASH,
      userOperationHash: USER_OPERATION_HASH,
      orderId: 42n,
      replayed: false,
    })
    expect(mocks.invalidateQueries).toHaveBeenCalledOnce()
    expect(mocks.parseEventLogs).toHaveBeenCalledWith(
      expect.objectContaining({
        logs: [{
          address: PERPS_ARBITRUM_SEPOLIA.orderRouter,
        }],
      })
    )
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledWith(
      expect.objectContaining({
        ownerAddress: OWNER,
        action: expect.objectContaining({
          kind: 'place-order',
          account: ACCOUNT,
        }),
      })
    )
  })

  it('commits the exact leverage-buffered margin from final review', async () => {
    mocks.identityReady = true
    const reviewed = preparedOrder()
    reviewed.request.marginDelta = 201_500_000n

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder({
      ...commitInput(),
      preparedOrder: reviewed,
    })).resolves.toMatchObject({ orderId: 42n })

    expect(mocks.simulateContract).toHaveBeenCalledWith(
      expect.objectContaining({
        args: [expect.objectContaining({
          marginDelta: 201_500_000n,
        })],
      })
    )
  })

  it('accepts the relaxed web leverage bound after leverage was reviewed', async () => {
    mocks.identityReady = true
    const reviewed = preparedOrder()
    reviewed.request.bounds.maxPostLeverageBps = 0xffff_ffff

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder({
      ...commitInput(),
      preparedOrder: reviewed,
    })).resolves.toMatchObject({ orderId: 42n })
    expect(mocks.simulateContract).toHaveBeenCalledOnce()
  })

  it('rejects an OrderCommitted log that belongs to another account', async () => {
    mocks.identityReady = true
    mocks.parseEventLogs.mockReturnValue([{
      args: {
        account: OWNER,
        orderId: 99n,
      },
    }])

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder(commitInput())).rejects.toThrow(
      'no unique matching OrderCommitted event was found'
    )
  })

  it.each([false, true])('sets the deadline at confirmation while preserving every reviewed term (close=%s)', async isClose => {
    mocks.identityReady = true
    mocks.getBlock.mockResolvedValue({ number: 456n, timestamp: 1_700_000_600n })
    const input = commitInput()
    input.isClose = isClose
    input.preparedOrder.request.isClose = isClose
    if (isClose) {
      input.preparedOrder.request.marginDelta = 0n
      input.preparedOrder.request.bounds.minPostSettlementBalanceAssets = 0n
      input.preparedOrder.request.bounds.maxExecutionBountyAssets = 0n
    }
    const reviewed = structuredClone(input.preparedOrder)
    const expected = { ...reviewed.request, bounds: { ...reviewed.request.bounds, submitBy: 1_700_000_720n, executionWindowSeconds: 60 } }
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await result.current.commitOrder(input)

    expect(mocks.getBlock).toHaveBeenCalledExactlyOnceWith({ blockTag: 'latest' })
    expect(mocks.readContract).toHaveBeenCalledWith(expect.objectContaining({
      address: reviewed.orderRouter, functionName: 'maxExecutionWindowSeconds', blockNumber: 456n,
    }))
    expect(mocks.simulateContract).toHaveBeenCalledWith(expect.objectContaining({
      functionName: 'commitOrder', args: [expected],
    }))
    expect(mocks.simulateContract.mock.calls[0]?.[0]).not.toHaveProperty('gas')
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledWith(expect.objectContaining({
      orderRequestV3: orderV2.persistPerpsOrderRequestV3(ACCOUNT, expected),
    }))
    expect(input.preparedOrder).toEqual(reviewed)
    expect(mocks.readContract).not.toHaveBeenCalledWith(expect.objectContaining({ functionName: 'getLatestPrice' }))
  })

  it('preserves the finalized request when confirmation is retried after a failed attempt', async () => {
    mocks.identityReady = true
    mocks.getBlock.mockResolvedValue({ number: 456n, timestamp: 1_700_000_600n })
    mocks.executeSponsoredPerpsAction.mockRejectedValueOnce(new Error('Network unavailable'))
    const input = commitInput()
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).rejects.toThrow()
    const first = mocks.executeSponsoredPerpsAction.mock.calls[0][0].orderRequestV3
    mocks.getBlock.mockResolvedValue({ number: 789n, timestamp: 1_700_001_200n })

    await result.current.commitOrder(input)

    expect(mocks.getBlock).toHaveBeenCalledOnce()
    expect(mocks.executeSponsoredPerpsAction.mock.calls[1][0].orderRequestV3).toEqual(first)
    expect(mocks.readContract).toHaveBeenLastCalledWith(expect.objectContaining({
      functionName: 'resolveClientIntent', args: [ACCOUNT, orderV2.restorePerpsOrderRequestV3(first)],
    }))
  })

  it('allows retry after a deadline read fails without simulating or signing the failed request', async () => {
    mocks.identityReady = true
    mocks.getBlock.mockRejectedValueOnce(new Error('Block unavailable'))
    const input = commitInput()
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(input)).rejects.toThrow()
    expect(mocks.simulateContract).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
    await result.current.commitOrder(input)
    expect(mocks.getBlock).toHaveBeenCalledTimes(2)
    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledOnce()
  })

  it('does not sign if current-state simulation rejects the finalized request', async () => {
    mocks.identityReady = true
    mocks.getBlock.mockResolvedValue({ number: 456n, timestamp: 1_700_000_600n })
    mocks.simulateContract.mockRejectedValueOnce(new Error('Order no longer valid'))
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    await expect(result.current.commitOrder(commitInput())).rejects.toThrow()
    expect(mocks.simulateContract).toHaveBeenCalledWith(expect.objectContaining({
      args: [expect.objectContaining({ bounds: expect.objectContaining({ submitBy: 1_700_000_720n, executionWindowSeconds: 60 }) })],
    }))
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('returns an exact replay without creating another UserOperation', async () => {
    mocks.identityReady = true
    mocks.intentResolution = 1
    mocks.resolvedOrderId = 42n
    const onIncluded = vi.fn()

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder({
      ...commitInput(),
      onIncluded,
    })).resolves.toEqual({
      account: ACCOUNT,
      clientOrderId: CLIENT_ORDER_ID,
      orderId: 42n,
      replayed: true,
    })

    expect(onIncluded).toHaveBeenCalledWith({
      account: ACCOUNT,
      clientOrderId: CLIENT_ORDER_ID,
      orderId: 42n,
      replayed: true,
    })
    expect(mocks.getBlock).not.toHaveBeenCalled()
    expect(mocks.simulateContract).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('blocks a conflicting client order ID before simulation or signing', async () => {
    mocks.identityReady = true
    mocks.intentResolution = 2
    mocks.resolvedOrderId = 99n

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.commitOrder(commitInput())).rejects.toThrow(
      'this client order ID is already bound to a different immutable request'
    )
    expect(mocks.simulateContract).not.toHaveBeenCalled()
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('returns a support reference without exposing a diagnostic dump when pre-submission simulation fails', async () => {
    mocks.identityReady = true
    mocks.simulateContract.mockRejectedValueOnce(new Error('Transaction failed'))

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    const failure = await result.current.commitOrder(commitInput()).catch((error: unknown) => error)
    expect(failure).toBeInstanceOf(Error)
    expect((failure as Error).message).toMatch(
      /^Commit was not submitted, or the wallet\/RPC did not return a transaction hash\. No order was created\.\n\nSupport reference: tx-[0-9a-f-]{36}$/
    )
    expect(mocks.simulateContract).toHaveBeenCalledTimes(2)

    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('enriches opaque viem commitOrder simulation errors instead of surfacing raw viem copy', async () => {
    mocks.identityReady = true
    const opaqueViemError = Object.assign(
      new Error('An unknown error occurred while executing the contract function "commitOrder".'),
      {
        shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
        cause: { code: -32000, details: 'intrinsic gas too low' },
      },
    )
    mocks.simulateContract.mockRejectedValueOnce(opaqueViemError)
    mocks.simulateContract.mockRejectedValueOnce(opaqueViemError)

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    const failure = await result.current.commitOrder(commitInput()).catch((error: unknown) => error)
    expect(failure).toBeInstanceOf(Error)
    expect((failure as Error).message).toMatch(
      /^Commit was not submitted, or the wallet\/RPC did not return a transaction hash\. No order was created\.\n\nSupport reference: tx-[0-9a-f-]{36}$/
    )
    expect((failure as Error).message).not.toContain('executing the contract function')
    expect(mocks.simulateContract).toHaveBeenCalledTimes(2)
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('surfaces rate-limit and RPC-unavailable causes wrapped in viem commitOrder errors without extra simulation retries', async () => {
    mocks.identityReady = true
    const rateLimited = Object.assign(
      new Error('An unknown error occurred while executing the contract function "commitOrder".'),
      {
        shortMessage: 'An unknown error occurred while executing the contract function "commitOrder".',
        cause: { code: -32005, details: 'RPC rate limit exceeded' },
      },
    )
    mocks.simulateContract.mockRejectedValueOnce(rateLimited)

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    const rateFailure = await result.current.commitOrder(commitInput()).catch((error: unknown) => error)
    expect(rateFailure).toBeInstanceOf(Error)
    expect((rateFailure as Error).message).toMatch(
      /^Too many requests are in progress\. Wait a moment, check account activity, and try again\.\n\nSupport reference: tx-[0-9a-f-]{36}$/
    )
    expect(mocks.simulateContract).toHaveBeenCalledTimes(1)
    expect(mocks.executeSponsoredPerpsAction).not.toHaveBeenCalled()
  })

  it('shows the transaction hash and support reference without a diagnostic dump when submission fails opaquely', async () => {
    mocks.identityReady = true
    const failedHash = `0x${'11'.repeat(32)}` as Hex
    const diagnosticCanary = 'private-rpc-diagnostic-canary'
    mocks.executeSponsoredPerpsAction.mockRejectedValueOnce(
      new Error('Transaction failed', {
        cause: new Error(`Failed transaction: ${failedHash}`, {
          cause: new Error(`Request body: {"calldata":"${diagnosticCanary}"}`),
        }),
      })
    )

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    const failure = await result.current.commitOrder(commitInput()).catch((error: unknown) => error)
    expect(failure).toBeInstanceOf(Error)
    const message = (failure as Error).message
    expect(message.split('\n\n')).toEqual([
      `The transaction reverted onchain without returning a specific contract reason. Market price or account state may have changed between review and confirmation. Refresh account state and review a fresh order.\nTransaction: ${failedHash}`,
      expect.stringMatching(/^Support reference: tx-[0-9a-f-]{36}$/),
    ])
    expect(message).not.toContain(diagnosticCanary)
    expect(message).not.toMatch(/Request body:|Current account state:|calldata/i)
  })

  it('adds isolated margin through the Trading Account and invalidates only perps reads', async () => {
    mocks.identityReady = true

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })

    await expect(result.current.addPositionMargin(250_000_000n, async () => {}))
      .resolves.toBe(TRANSACTION_HASH)

    expect(mocks.executeSponsoredPerpsAction).toHaveBeenCalledWith(
      expect.objectContaining({
        ownerAddress: OWNER,
        action: expect.objectContaining({
          kind: 'add-margin',
          account: ACCOUNT,
          calls: [
            expect.objectContaining({
              to: getAddress(PERPS_ARBITRUM_SEPOLIA.cfdEngine),
              value: 0n,
            }),
          ],
        }),
      })
    )
    expect(mocks.invalidateQueries).toHaveBeenCalled()
    const invalidateOptions = mocks.invalidateQueries.mock.calls[0][0] as {
      predicate: (query: { queryKey: readonly unknown[] }) => boolean
    }
    expect(invalidateOptions.predicate({ queryKey: ['perps', 'protections', ACCOUNT] })).toBe(true)
    expect(invalidateOptions.predicate({ queryKey: ['perps', 'max-open', 421614, ACCOUNT] })).toBe(true)
    expect(invalidateOptions.predicate({ queryKey: ['perps', 'protection-events', '7'] })).toBe(true)
    expect(invalidateOptions.predicate({
      queryKey: ['readContracts', {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        contracts: [{
          address: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
          functionName: 'positions',
        }],
      }],
    })).toBe(true)
    expect(invalidateOptions.predicate({
      queryKey: ['readContracts', {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        contracts: [{
          address: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
          functionName: 'riskParams',
        }],
      }],
    })).toBe(false)
    expect(invalidateOptions.predicate({
      queryKey: ['readContract', {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: '0x0000000000000000000000000000000000000001',
      }],
    })).toBe(false)
    expect(invalidateOptions.predicate({
      queryKey: ['readContract', {
        chainId: 11155111,
        address: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
      }],
    })).toBe(false)
    expect(invalidateOptions.predicate({
      queryKey: ['protocol', 'status'],
    })).toBe(false)
  })
  describe('receipt-targeted execution hints', () => {
    function fixture() {
      mocks.identityReady = true
      const blockHash = `0x${'cd'.repeat(32)}` as Hex
      const txBlock = 302_299_900n
      const terminalBlock = 11_604_786n // Authenticated V5 clock is distinct from receipt L2 block.
      const terminalTime = 1_788_167_807n
      const event = orderLifecycleV5Abi.find(item => item.type === 'event' && item.name === 'OrderFinalized')!
      function zero(parameter: AbiParameter): unknown {
        if (parameter.type === 'tuple' && 'components' in parameter) return Object.fromEntries(parameter.components.map(part => [part.name, zero(part)]))
        if (parameter.type === 'address') return `0x${'00'.repeat(20)}`
        if (parameter.type === 'bool') return false
        if (parameter.type.startsWith('bytes')) return `0x${'00'.repeat(Number(parameter.type.slice(5)))}`
        return Number(parameter.type.replace(/\D/g, '')) <= 48 ? 0 : 0n
      }
      const empty = zero(event.inputs[6]) as OrderReceiptV5
      const receipt: OrderReceiptV5 = {...empty,orderId:12n,account:ACCOUNT,clientOrderId:CLIENT_ORDER_ID,
        status:2,reason:0,executionMode:1,executionPrice:98_750_341n}
      const receiptHash = hashOrderReceiptV5({chainId:421614n,book:ORDER_LIFECYCLE_BOOK,
        router:PERPS_ARBITRUM_SEPOLIA.orderRouter,terminalBlock,terminalTime,receipt})
      const log = {address:ORDER_LIFECYCLE_BOOK,transactionHash:TRANSACTION_HASH,blockNumber:txBlock,blockHash,removed:false,
        topics:encodeEventTopics({abi:orderLifecycleV5Abi,eventName:'OrderFinalized',args:{orderId:receipt.orderId,account:receipt.account,clientOrderId:receipt.clientOrderId}}),
        data:encodeAbiParameters(event.inputs.filter(part=>!part.indexed),[receiptHash,terminalBlock,terminalTime,receipt])}
      const transaction = {transactionHash:TRANSACTION_HASH,blockNumber:txBlock,blockHash,status:'success',logs:[log]}
      const candidate = {state:'submitted' as const,orderId:12n,orderRouter:PERPS_ARBITRUM_SEPOLIA.orderRouter,
        account:ACCOUNT,clientOrderId:CLIENT_ORDER_ID,commitTxHash:REVIEWED_BLOCK_HASH,
        transactionHash:TRANSACTION_HASH,requiredConfirmations:1}
      mocks.getTransactionReceipt.mockResolvedValue(transaction)
      mocks.getBlock.mockImplementation(async(input:{blockTag?:string;blockNumber?:bigint})=>
        input.blockTag==='latest'?{number:txBlock+1n,hash:REVIEWED_BLOCK_HASH}:{number:txBlock,hash:blockHash})
      mocks.readContract.mockResolvedValue({account:ACCOUNT,status:2,reason:0,terminalBlock,receiptHash})
      const {result}=renderHook(()=>usePerpsTrading(),{wrapper})
      return {result,candidate,transaction,txBlock,blockHash,log,receiptHash}
    }
    it('verifies an exact receipt at the unchanged confirmation depth without scanning logs',async()=>{
      const f=fixture()
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).resolves.toMatchObject({
        orderId:12n,status:2,terminalBlock:11_604_786n,transactionBlockNumber:f.txBlock,
        transactionBlockHash:f.blockHash,transactionHash:TRANSACTION_HASH,receiptHash:f.receiptHash})
      expect(mocks.readContract).toHaveBeenCalledWith(expect.objectContaining({blockNumber:f.txBlock}))
      expect(mocks.getContractEvents).not.toHaveBeenCalled()
    })
    it('keeps a successful batch transaction pending when this order has no matching finalization',async()=>{
      const f=fixture();mocks.getTransactionReceipt.mockResolvedValue({...f.transaction,logs:[]})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).resolves.toBeUndefined()
    })
    it('rejects duplicate matching receipt events and a block replaced during verification',async()=>{
      const f=fixture()
      mocks.getTransactionReceipt.mockResolvedValue({...f.transaction,logs:[f.log,f.log]})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).resolves.toBeUndefined()
      mocks.getTransactionReceipt.mockResolvedValue(f.transaction)
      let inclusionReads=0
      mocks.getBlock.mockImplementation(async(input:{blockTag?:string})=>input.blockTag==='latest'
        ?{number:f.txBlock+1n,hash:REVIEWED_BLOCK_HASH}
        :{number:f.txBlock,hash:++inclusionReads===1?f.blockHash:REVIEWED_BLOCK_HASH})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).rejects.toMatchObject({name:'KeeperExecutionReorgedError'})
    })
    it('does not interpret a reverted transaction as a failed order',async()=>{
      const f=fixture();mocks.getTransactionReceipt.mockResolvedValue({...f.transaction,status:'reverted'})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).resolves.toBeUndefined()
      expect(mocks.readContract).not.toHaveBeenCalled()
    })
    it('waits for required depth and rejects mismatched account, client ID and receipt identity',async()=>{
      const f=fixture();mocks.getBlock.mockResolvedValue({number:f.txBlock,hash:f.blockHash})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,{...f.candidate,requiredConfirmations:0})).resolves.toBeUndefined()
      expect(mocks.getTransactionReceipt).not.toHaveBeenCalled()
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).resolves.toBeUndefined()
      expect(mocks.readContract).not.toHaveBeenCalled()
      mocks.getBlock.mockResolvedValue({number:f.txBlock+1n,hash:f.blockHash})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,{...f.candidate,account:`0x${'ab'.repeat(20)}`})).resolves.toBeUndefined()
      await expect(f.result.current.readOrderLifecycleOutcome(12n,{...f.candidate,clientOrderId:`0x${'ab'.repeat(32)}`})).resolves.toBeUndefined()
      mocks.getTransactionReceipt.mockResolvedValue({...f.transaction,transactionHash:REVIEWED_BLOCK_HASH})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).resolves.toBeUndefined()
    })
    it('detects a replaced receipt block even when the new chain has no terminal summary',async()=>{
      const f=fixture();mocks.getBlock.mockResolvedValue({number:f.txBlock+1n,hash:REVIEWED_BLOCK_HASH})
      mocks.readContract.mockResolvedValue({status:1})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,f.candidate)).rejects.toMatchObject({name:'KeeperExecutionReorgedError'})
      expect(mocks.getContractEvents).not.toHaveBeenCalled()
    })
    it('rechecks a previously verified block before a receipt lookup and preserves RPC outages',async()=>{
      const f=fixture()
      mocks.getTransactionReceipt.mockRejectedValue(new Error('temporarily unavailable'))
      await expect(f.result.current.readOrderLifecycleOutcome(12n,{...f.candidate,observedInclusion:{blockNumber:f.txBlock,blockHash:f.blockHash}})).rejects.toThrow('temporarily unavailable')
      mocks.getTransactionReceipt.mockClear();mocks.getBlock.mockResolvedValue({number:f.txBlock,hash:REVIEWED_BLOCK_HASH})
      await expect(f.result.current.readOrderLifecycleOutcome(12n,{...f.candidate,observedInclusion:{blockNumber:f.txBlock,blockHash:f.blockHash}})).rejects.toMatchObject({name:'KeeperExecutionReorgedError'})
      expect(mocks.getTransactionReceipt).not.toHaveBeenCalled()
    })
  })

  it('skips commit simulation on happy-path cold review for deployed accounts and falls back to decoded simulation on SIMULATION_FAILED', async () => {
    mocks.identityReady = true
    const reviewed = {
      ...preparedOrder(),
      reviewSummary: {
        requiredMarginAssets: 200_000_000n,
        executionBountyAssets: 10_000n,
        requiredFundingAssets: 200_010_000n,
        availableFundingAssets: 900_000_000n,
        worstPostLeverageBps: 50_000n,
        reviewedBlockNumber: 300_000_000n,
        reviewedBlockHash: REVIEWED_BLOCK_HASH,
        reviewedPrice: 98_500_000n,
      },
    }
    mocks.getBlock.mockResolvedValue({ number: 300_000_000n, timestamp: 1_700_000_000n, hash: REVIEWED_BLOCK_HASH })
    mocks.readReviewContext = vi.fn(async () => ({
      deployed: true,
      expectedNonce: 7n,
      reviewedState: 'v1:test',
      blockNumber: 300_000_000n,
      blockTimestamp: 1_700_000_000n,
    }))
    const prepareSpy = vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockResolvedValue(reviewed as PreparedPerpsOrderV3)
    const simSpy = vi.spyOn(orderPreparation, 'simulateReviewedPerpsOrderV3').mockResolvedValue()
    mocks.quoteAction.mockResolvedValueOnce(freshKernelQuote())

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    const input = {
      direction: 'long' as const,
      notionalAssets: 100_000_000n,
      sizeDelta: 100_000_000_000_000_000_000n,
      marginAssets: 200_000_000n,
      oraclePrice: 98_500_000n,
      slippagePercent: 0.5,
      isClose: false,
      selectedMaxLeverageBps: 50_000,
      reviewGas: true,
    }

    // Happy path: no standalone commit simulation on deployed account
    await result.current.prepareOrder(input)
    expect(prepareSpy).toHaveBeenCalledWith(expect.anything(), expect.anything(), expect.objectContaining({ skipCommitSimulation: true }))
    expect(simSpy).not.toHaveBeenCalled()

    // Non-simulation gateway error (e.g. insufficient gas): does not trigger fallback simulation
    mocks.quoteAction.mockRejectedValueOnce(new KernelRpcError('INSUFFICIENT_GAS_ETH', 'Not enough ETH for gas'))
    await expect(result.current.prepareOrder(input)).rejects.toThrow('needs more ETH to cover network gas')
    expect(simSpy).not.toHaveBeenCalled()

    // Simulation gateway error: falls back to simulateReviewedPerpsOrderV3 to surface decoded revert
    mocks.quoteAction.mockRejectedValueOnce(new KernelRpcError('SIMULATION_FAILED', 'Transaction rejected during simulation'))
    simSpy.mockRejectedValueOnce(new Error('Decoded OrderRouter revert'))
    await expect(result.current.prepareOrder(input)).rejects.toThrow('Decoded OrderRouter revert')
    expect(simSpy).toHaveBeenCalledOnce()
  })

  it('prefetches Kernel review context during background warming and reuses it on review without extra RPC RTTs', async () => {
    mocks.identityReady = true
    const serverTimeSeconds = 1_700_000_000n
    observeDeadlineResponse(
      new Response(null, { headers: { Date: new Date(Number(serverTimeSeconds) * 1_000).toUTCString() } }),
      performance.now(),
    )
    const block = { number: 300_000_000n, timestamp: serverTimeSeconds, hash: REVIEWED_BLOCK_HASH }
    const reviewContext = {
      deployed: true,
      expectedNonce: 7n,
      reviewedState: 'v1:warm-prefetched',
      blockNumber: block.number,
      blockTimestamp: block.timestamp,
    }
    const base = preparedOrder()
    const warmReviewed: PreparedPerpsOrderV3 = {
      ...base,
      request: {
        ...base.request,
        bounds: { ...base.request.bounds, submitBy: serverTimeSeconds + 120n },
      },
      reviewSummary: {
        requiredMarginAssets: 200_000_000n,
        executionBountyAssets: 10_000n,
        requiredFundingAssets: 200_010_000n,
        availableFundingAssets: 900_000_000n,
        worstPostLeverageBps: 50_000n,
        reviewedBlockNumber: block.number,
        reviewedBlockHash: REVIEWED_BLOCK_HASH,
        reviewedPrice: 98_500_000n,
      },
    }
    mocks.getBlock.mockResolvedValue(block)
    mocks.readReviewContext = vi.fn(async () => reviewContext)
    const prepareSpy = vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockResolvedValue(warmReviewed)
    const simSpy = vi.spyOn(orderPreparation, 'simulateReviewedPerpsOrderV3').mockResolvedValue()
    const quote = freshKernelQuote()
    mocks.quoteAction.mockResolvedValueOnce(quote)

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    const input = {
      direction: 'long' as const,
      notionalAssets: 100_000_000n,
      sizeDelta: 100_000_000_000_000_000_000n,
      marginAssets: 200_000_000n,
      oraclePrice: 98_500_000n,
      slippagePercent: 0.5,
      isClose: false,
      selectedMaxLeverageBps: 50_000,
    }

    try {
      // 1. Background warming overlaps order review + Kernel context and skips standalone commit sim
      const warmed = await result.current.prepareOrder({ ...input, reviewGas: false })
      expect(mocks.getBlock).toHaveBeenCalledTimes(1)
      expect(mocks.readReviewContext).toHaveBeenCalledTimes(1)
      expect(prepareSpy).toHaveBeenCalledWith(expect.anything(), expect.anything(), expect.objectContaining({
        pinnedBlock: block,
        skipCommitSimulation: true,
      }))
      expect(simSpy).not.toHaveBeenCalled()
      expect(mocks.quoteAction).not.toHaveBeenCalled()

      // 2. Opening Review reuses the prefetched context directly with 0 extra getBlock / readReviewContext calls
      const reviewed = await result.current.prepareOrder({ ...input, reviewGas: true, existingPrepared: warmed })
      expect(reviewed.kernelQuote).toBe(quote)
      expect(mocks.getBlock).toHaveBeenCalledTimes(1)
      expect(mocks.readReviewContext).toHaveBeenCalledTimes(1)
      expect(prepareSpy).toHaveBeenCalledTimes(1)
      expect(mocks.quoteAction).toHaveBeenCalledWith(
        expect.anything(),
        undefined,
        warmed.request.clientOrderId,
        reviewContext,
      )

      // 3. Simulation failure on the reused order still falls back to simulateReviewedPerpsOrderV3
      mocks.quoteAction.mockRejectedValueOnce(new KernelRpcError('SIMULATION_FAILED', 'Transaction rejected during simulation'))
      simSpy.mockRejectedValueOnce(new Error('Decoded OrderRouter revert'))
      await expect(result.current.prepareOrder({ ...input, reviewGas: true, existingPrepared: warmed }))
        .rejects.toThrow('Decoded OrderRouter revert')
      expect(simSpy).toHaveBeenCalledOnce()
    } finally {
      prepareSpy.mockRestore()
      simSpy.mockRestore()
    }
  })

  it('refreshes block and review context on warm reuse when the prefetched deadline margin is tight', async () => {
    mocks.identityReady = true
    const serverTimeSeconds = 1_700_000_000n
    observeDeadlineResponse(
      new Response(null, { headers: { Date: new Date(Number(serverTimeSeconds) * 1_000).toUTCString() } }),
      performance.now(),
    )
    const block = { number: 300_000_000n, timestamp: serverTimeSeconds, hash: REVIEWED_BLOCK_HASH }
    const freshBlock = { number: 300_000_004n, timestamp: serverTimeSeconds + 1n, hash: REVIEWED_BLOCK_HASH }
    const base = preparedOrder()
    const tightDeadlineOrder: PreparedPerpsOrderV3 = {
      ...base,
      request: {
        ...base.request,
        // Only 40s left, below the 60s reuse floor
        bounds: { ...base.request.bounds, submitBy: serverTimeSeconds + 40n },
      },
    }
    mocks.getBlock.mockResolvedValueOnce(block).mockResolvedValueOnce(freshBlock)
    mocks.readReviewContext = vi.fn(async ({ block: pinned }) => ({
      deployed: true,
      expectedNonce: 7n,
      reviewedState: 'v1:fresh',
      blockNumber: pinned?.number ?? freshBlock.number,
      blockTimestamp: pinned?.timestamp ?? freshBlock.timestamp,
      maxExecutionWindowSeconds: 60n,
    }))
    const prepareSpy = vi.spyOn(orderPreparation, 'preparePerpsOrderV3').mockResolvedValue(tightDeadlineOrder)
    mocks.quoteAction.mockResolvedValueOnce(freshKernelQuote())

    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    const input = {
      direction: 'long' as const,
      notionalAssets: 100_000_000n,
      sizeDelta: 100_000_000_000_000_000_000n,
      marginAssets: 200_000_000n,
      oraclePrice: 98_500_000n,
      slippagePercent: 0.5,
      isClose: false,
      selectedMaxLeverageBps: 50_000,
    }

    try {
      const warmed = await result.current.prepareOrder({ ...input, reviewGas: false })
      await result.current.prepareOrder({ ...input, reviewGas: true, existingPrepared: warmed })
      expect(mocks.getBlock).toHaveBeenCalledTimes(2)
      expect(mocks.readReviewContext).toHaveBeenCalledTimes(2)
      expect(mocks.readReviewContext).toHaveBeenLastCalledWith(expect.objectContaining({
        block: freshBlock,
        includeExecutionWindow: true,
      }))
    } finally {
      prepareSpy.mockRestore()
    }
  })

  it('forwards exact maxExecutionWindowSeconds above 60s and uses previewOpenCommitRevertCode on undecoded open failures', async () => {
    mocks.identityReady = true
    mocks.getBlock.mockResolvedValue({ number: 456n, timestamp: 1_700_000_600n })
    mocks.readContract.mockImplementation(({ functionName }: { functionName: string }) => {
      switch (functionName) {
        case 'maxExecutionWindowSeconds':
          return 90n
        case 'resolveClientIntent':
          return [mocks.intentResolution, mocks.resolvedOrderId, CONFIG_HASH]
        case 'previewOpenCommitRevertCode':
          return 11
        default:
          throw new Error(`Unexpected readContract call: ${functionName}`)
      }
    })
    const { result } = renderHook(() => usePerpsTrading(), { wrapper })
    const input = commitInput()
    await expect(result.current.commitOrder(input)).resolves.toMatchObject({ orderId: 42n })
    expect(mocks.simulateContract).toHaveBeenCalledWith(expect.objectContaining({
      args: [expect.objectContaining({
        bounds: expect.objectContaining({ executionWindowSeconds: 90 }),
      })],
    }))

    // When commit reverts without decodable bytes, diagnostics call previewOpenCommitRevertCode with executionBountyAssets.
    const failInput = commitInput()
    mocks.simulateContract.mockRejectedValue(new Error('execution reverted'))
    await expect(result.current.commitOrder(failInput)).rejects.toThrow('protocol numeric limits')
    expect(mocks.readContract).toHaveBeenCalledWith(expect.objectContaining({
      functionName: 'previewOpenCommitRevertCode',
      args: [
        ACCOUNT,
        0,
        failInput.sizeDelta,
        failInput.marginAssets,
        failInput.oraclePrice,
        failInput.preparedOrder.executionBountyAssets,
      ],
    }))
  })

})
