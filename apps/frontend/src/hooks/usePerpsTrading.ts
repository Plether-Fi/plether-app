import { buildCancelProtectionAndCloseV3Action, buildPlaceOrderV3Action, buildProtectedOpenV3Action } from '../perps-aa/orderActionV3'
import { captureAnalyticsEvent } from '../analytics/client'
import { reportedTransactionError } from '../analytics/transactionErrors'
import { currentReadiness, readinessBlocker, readinessMessage, refreshReadiness } from '../perps-aa/readiness'
import { isExplicitSignatureRejection, KernelObservedPendingError, SponsorRequestError } from '../perps-aa/errors'
import { useCallback, useLayoutEffect, useMemo, useRef } from 'react'
import type { PerpsKeeperExecutionProgress } from './usePerpsHistory'
import { KeeperExecutionReorgedError } from '../utils/keeperExecutionCanonicality'
import { useQueryClient } from '@tanstack/react-query'
import { isAddressEqual, parseEventLogs, type Address, type Hex } from 'viem'
import { usePublicClient, useSignTypedData, useWriteContract, useWalletClient } from 'wagmi'
import {
  decodeVerifiedOrderFinalized,
  buildAddMarginAction,
  buildAuthorizedDepositAction,
  buildReceiveWithAuthorizationTypedData,
  buildSettleTraderClaimAction,
  buildSmartAccountBalanceDepositAction,
  buildWithdrawToOwnerAction,
  buildCreateProtectionAction,
  buildReplaceProtectionAction,
  buildCancelProtectionAction,
  type PerpsActionPlan,
  type SponsoredExecutionStatus,
} from '@plether-fi/perps-aa-client'
import {
  ERC20_ABI,
  PERPS_CFD_ENGINE_LENS_ABI,
  PERPS_ORDER_LIFECYCLE_BOOK_ABI,
  PERPS_ORDER_ROUTER_ABI,
  PERPS_POSITION_PROTECTION_BOOK_ABI,
} from '../contracts/abis'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK, PERPS_SETTLEMENT_TOKEN_LABEL, PERPS_RELEASE_IS_DEPLOYED } from '../contracts/perpsAddresses'
import {
  preparePerpsOrderV3,
  simulateReviewedPerpsOrderV3,
  PerpsOrderFundingShortfallError,
  PerpsOrderReviewError,
} from '../contracts/preparePerpsOrderV3'
import {
  generatePerpsClientOrderId,
  PERPS_CLIENT_INTENT_RESOLUTION,
  PERPS_LIFECYCLE_STATUS,
  persistPerpsOrderRequestV3,
  type PreparedPerpsOrderV3,
  type PerpsExecutionMode,
  type PerpsFailedConstraint,
  type PerpsLifecycleStatus,
  type PerpsLifecycleOutcomeSnapshot,
  type PerpsOrderRequestV3,
  type PerpsTerminalReason,
} from '../contracts/perpsOrderV3'
import {
  executeSponsoredPerpsAction,
  clearDepositAuthorization,
  getOrCreateDepositAuthorization,
  sponsorReasonMessage,
  findSponsorRequestError,
  SponsoredPreflightError,
  type ExecuteSponsoredPerpsActionResult,
  usePerpsAaRuntime,
  usePerpsIdentity,
} from '../perps-aa'
import {
  directionToPerpsSide,
  notionalAssetsToQuantizedSizeDelta,
  quantizePerpsPositionSize,
  type PerpsDirection,
} from '../utils/perps'
import { COMMIT_UNDECODED_FALLBACK_MESSAGE, getPerpsCloseInvalidReasonMessage, getPerpsErrorMessage, getPerpsOpenRevertMessage } from '../utils/perpsErrors'
import { persistProtectionIntent, relaxedProtectionCloseLimits, PROTECTION_RELEASE_ENABLED, type PositionProtectionParams } from '../contracts/positionProtection'
import { verifyPerpsV3DeploymentBindings, verifyProtectionDeployment } from '../contracts/verifyPerpsV3Bindings'
import { deadlineNow } from '../perps-aa/deadlineClock'
import { readGasPaymentPreference } from '../perps-aa/gasPaymentPreference'
import { estimateKernelOwnerTransactionFees } from '../perps-aa/kernelEthFunding'
import { depositKernelMarginFromOwner } from '../perps-aa/kernelMarginFunding'
import type { KernelActionQuote, KernelReviewContext } from '../perps-aa/kernelRuntime'
import { isKernelGasModeReady, KernelRpcError } from '../perps-aa/kernelRpc'
import type { KernelPerpsAaSmartAccountRuntime, PerpsAaSmartAccountRuntime } from '../perps-aa/runtimeContext'
import { KernelGasReviewCancelled, kernelQuoteIsFresh } from './usePerpsGasReview'

interface PrepareOrderInput {
  direction: PerpsDirection
  notionalAssets: bigint
  sizeDelta?: bigint
  marginAssets: bigint
  oraclePrice: bigint
  slippagePercent: number
  isClose: boolean
  selectedMaxLeverageBps: number
  positionProtection?: PositionProtectionParams
  cancelProtectionId?: bigint
  maxSize?: boolean
  signal?: AbortSignal
  reviewGas?: boolean
  /** Fresh background preparation to reuse when only a Kernel gas quote is needed. */
  existingPrepared?: PreparedPerpsOrderV3
}

interface CommitOrderInput extends PrepareOrderInput {
  preparedOrder: PreparedPerpsOrderV3
  onStatus?: (status: SponsoredExecutionStatus) => void
  onIncluded?: (result: CommitOrderResult) => void
}

export interface CommitOrderResult {
  account: Address
  clientOrderId: Hex
  hash?: Hex
  userOperationHash?: Hex
  orderId: bigint
  replayed: boolean
  protectionId?: bigint
  cancelledProtectionId?: bigint
}

interface ExecuteOrderResult {
  hash: Hex
  executionPrice?: bigint
  failedReason?: number
}

export type ReviewKernelGas = (quote: KernelActionQuote) => Promise<void>

const PERPS_CONTRACT_ADDRESSES = new Set(
  Object.values(PERPS_ARBITRUM_SEPOLIA)
    .map((address) => address.toLowerCase())
)
const PERPS_DYNAMIC_READ_FUNCTIONS = new Set([
  'allowance',
  'balanceOf',
  'getAccountLedgerSnapshot',
  'getActivePositionProtection',
  'getFreeBuyingPowerAssets',
  'getPendingOrderView',
  'getPendingOrders',
  'orderTiming',
  'getPoolLiquidityView',
  'getPosition',
  'getProtocolStatus',
  'getTraderAccount',
  'isFadWindow',
  'positions',
  'previewClose',
  'previewOpen',
  'sides',
])

function isPerpsContractAddress(value: unknown): boolean {
  return typeof value === 'string' && PERPS_CONTRACT_ADDRESSES.has(value.toLowerCase())
}

function isPerpsDynamicContractQuery(queryKey: readonly unknown[]): boolean {
  const [queryType, parameters] = queryKey
  if (queryType !== 'readContract' && queryType !== 'readContracts') return false
  if (typeof parameters !== 'object' || parameters === null) return false

  const queryParameters = parameters as {
    chainId?: unknown
    address?: unknown
    functionName?: unknown
    contracts?: { address?: unknown; functionName?: unknown }[]
  }
  if (
    queryParameters.chainId !== undefined &&
    queryParameters.chainId !== PERPS_ARBITRUM_SEPOLIA_CHAIN_ID
  ) {
    return false
  }
  if (
    isPerpsContractAddress(queryParameters.address) &&
    typeof queryParameters.functionName === 'string' &&
    PERPS_DYNAMIC_READ_FUNCTIONS.has(queryParameters.functionName)
  ) return true
  if (!Array.isArray(queryParameters.contracts)) return false

  return queryParameters.contracts.some(
    (contract) =>
      isPerpsContractAddress(contract.address) &&
      typeof contract.functionName === 'string' &&
      PERPS_DYNAMIC_READ_FUNCTIONS.has(contract.functionName)
  )
}

interface CleanupExpiredOrderResult {
  hash: Hex
}

type PerpsPublicClient = NonNullable<ReturnType<typeof usePublicClient>>
type CommitOrderArgs = readonly [PerpsOrderRequestV3]

// Once confirmation starts, this request is immutable across retries. Preparation
// objects are replaced only by an explicit new review (with a new client order ID).
const confirmationRequests = new WeakMap<PreparedPerpsOrderV3, Promise<PerpsOrderRequestV3>>()

interface PrefetchedReviewEntry {
  context: KernelReviewContext
  actionKind: PerpsActionPlan['kind']
  clientOrderId: Hex
  capturedAt: number
  skippedCommitSimulation: boolean
}

// Reuses the Kernel review context prefetched during background warming so
// opening Review on a warm or joined preparation skips redundant getBlock +
// readReviewContext RPC round trips before quoting gas.
const prefetchedReviewContexts = new WeakMap<PreparedPerpsOrderV3, PrefetchedReviewEntry>()
const PREFETCHED_REVIEW_CONTEXT_MAX_AGE_MS = 10_000
const REUSED_ORDER_MIN_DEADLINE_SECONDS = 60n

function getFreshPrefetchedReviewEntry(
  prepared: PreparedPerpsOrderV3,
  actionKind: PerpsActionPlan['kind'],
): PrefetchedReviewEntry | undefined {
  const entry = prefetchedReviewContexts.get(prepared)
  if (entry?.actionKind !== actionKind || entry.clientOrderId !== prepared.request.clientOrderId) {
    return undefined
  }
  if (performance.now() - entry.capturedAt >= PREFETCHED_REVIEW_CONTEXT_MAX_AGE_MS) {
    return undefined
  }
  try {
    const nowSeconds = BigInt(Math.ceil(deadlineNow() / 1_000))
    if (prepared.request.bounds.submitBy < nowSeconds + REUSED_ORDER_MIN_DEADLINE_SECONDS) {
      return undefined
    }
  } catch {
    return undefined
  }
  return entry
}

function finalizeOrderDeadlineFromReview(
  prepared: PreparedPerpsOrderV3,
  blockTimestamp: bigint,
  maxExecutionWindow: bigint,
): PerpsOrderRequestV3 {
  const submitBy = blockTimestamp + 120n
  if (maxExecutionWindow <= 0n || maxExecutionWindow > 0xffff_ffffn || submitBy > (1n << 64n) - 1n) {
    throw new Error('Invalid order deadline')
  }
  const executionWindowSeconds = Number(maxExecutionWindow)
  const finalized = { ...prepared.request, bounds: { ...prepared.request.bounds, submitBy, executionWindowSeconds } }
  confirmationRequests.set(prepared, Promise.resolve(finalized))
  return finalized
}

function finalizeOrderDeadline(client: PerpsPublicClient, prepared: PreparedPerpsOrderV3): Promise<PerpsOrderRequestV3> {
  const existing = confirmationRequests.get(prepared)
  if (existing) return existing
  const pending = (async () => {
    const block = await client.getBlock({ blockTag: 'latest' })
    const maxExecutionWindow = await client.readContract({
      address: prepared.orderRouter,
      abi: PERPS_ORDER_ROUTER_ABI,
      functionName: 'maxExecutionWindowSeconds',
      blockNumber: block.number,
    })
    const submitBy = block.timestamp + 120n
    if (maxExecutionWindow <= 0n || maxExecutionWindow > 0xffff_ffffn || submitBy > (1n << 64n) - 1n) {
      throw new Error('Invalid order deadline')
    }
    const executionWindowSeconds = Number(maxExecutionWindow)
    return { ...prepared.request, bounds: { ...prepared.request.bounds, submitBy, executionWindowSeconds } }
  })()
  confirmationRequests.set(prepared, pending)
  // A failed read creates no request and is safe to retry. Once created, even a
  // simulation/signing failure must not silently change this immutable intent.
  void pending.catch(() => { confirmationRequests.delete(prepared) })
  return pending
}

const TX_HASH_PATTERN = /0x[a-fA-F0-9]{64}/

function isPerpsCommitDebugEnabled(): boolean {
  if (import.meta.env.MODE === 'test') return false
  if (import.meta.env.DEV) return true

  try {
    return globalThis.localStorage.getItem('PLETHER_PERPS_DEBUG') === '1'
  } catch {
    return false
  }
}

function debugPerpsCommit(stage: string, details?: Record<string, unknown>): void {
  if (!isPerpsCommitDebugEnabled()) return
  if (details === undefined) {
    console.info(`[perps:commit] ${stage}`)
    return
  }
  console.info(`[perps:commit] ${stage}`, details)
}

function requireClient<T>(client: T | undefined): T {
  if (!client) {
    throw new Error('Wallet client is not ready')
  }
  return client
}

function requireIncludedTransactionHash(input: {
  transactionHash?: Hex
  userOperationHash: Hex
}): Hex {
  if (!input.transactionHash) {
    throw new Error(
      `Sponsored operation ${input.userOperationHash} was included without a transaction hash. Refresh activity before retrying.`
    )
  }
  return input.transactionHash
}

function commitOrderResult(
  result: ExecuteSponsoredPerpsActionResult,
  expected: {
    accountAddress: Address
    orderRouter: Address
    orderLifecycleBook: Address
    clientOrderId: Hex
    positionProtectionBook?: Address
    cancelledPositionProtection?: { book: Address; protectionId: bigint }
  }
): CommitOrderResult {
  const hash = requireIncludedTransactionHash(result)
  if (
    !result.receipt.success ||
    result.receipt.receipt.status !== 'success'
  ) {
    throw new Error(
      'The sponsored commit UserOperation reverted before creating an order.'
    )
  }

  const committed = parseEventLogs({
    abi: PERPS_ORDER_ROUTER_ABI,
    eventName: 'OrderCommitted',
    logs: result.receipt.logs.filter((log) =>
      isAddressEqual(log.address, expected.orderRouter)
    ),
  }).filter((event) =>
    isAddressEqual(event.args.account, expected.accountAddress)
  )
  if (committed.length !== 1) {
    throw new Error(
      'Sponsored commit was included, but no unique matching OrderCommitted event was found. Refresh account state before retrying.'
    )
  }
  const registered = parseEventLogs({
    abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
    eventName: 'IntentRegistered',
    logs: result.receipt.logs.filter((log) =>
      isAddressEqual(log.address, expected.orderLifecycleBook)
    ),
  }).filter((event) =>
    isAddressEqual(event.args.account, expected.accountAddress) &&
    event.args.clientOrderId.toLowerCase() === expected.clientOrderId.toLowerCase()
  )
  if (
    registered.length !== 1 ||
    registered[0].args.orderId !== committed[0].args.orderId
  ) {
    throw new Error(
      'Sponsored commit was included, but its matching IntentRegistered lifecycle evidence was not found. Refresh account state before retrying.'
    )
  }

  const expectedBook = expected.positionProtectionBook
  const protectionEvents = expectedBook === undefined ? [] : parseEventLogs({
    abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
    eventName: 'PositionProtectionCreated',
    logs: result.receipt.logs.filter(log => isAddressEqual(log.address, expectedBook)),
  }).filter(event => isAddressEqual(event.args.account, expected.accountAddress) && event.args.parentOrderId === committed[0].args.orderId)
  if (expected.positionProtectionBook && protectionEvents.length !== 1) {
    throw new Error('The protected open was included but its unique protection record could not be reconciled. Refresh activity before another submission.')
  }
  const cancelledExpected = expected.cancelledPositionProtection
  const cancelledProtectionEvents = cancelledExpected === undefined ? [] : parseEventLogs({
    abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
    eventName: 'PositionProtectionCancelled',
    logs: result.receipt.logs.filter(log => isAddressEqual(log.address, cancelledExpected.book)),
  }).filter(event => isAddressEqual(event.args.account, expected.accountAddress) && event.args.protectionId === cancelledExpected.protectionId)
  if (cancelledExpected && cancelledProtectionEvents.length !== 1) {
    throw new Error('The close was included but its TP/SL cancellation could not be reconciled. Refresh protections and activity before another submission.')
  }
  return {
    account: expected.accountAddress,
    clientOrderId: expected.clientOrderId,
    hash,
    userOperationHash: result.userOperationHash,
    orderId: committed[0].args.orderId,
    replayed: false,
    protectionId: protectionEvents[0]?.args.protectionId,
    cancelledProtectionId: cancelledProtectionEvents[0]?.args.protectionId,
  }
}

function readRecordValue(value: unknown, key: string, index: number): unknown {
  if (value && typeof value === 'object' && key in value) {
    return (value as Record<string, unknown>)[key]
  }
  if (Array.isArray(value)) return value[index]
  return undefined
}

function readBoolean(value: unknown, key: string, index: number): boolean | undefined {
  const rawValue = readRecordValue(value, key, index)
  return typeof rawValue === 'boolean' ? rawValue : undefined
}

function readNumber(value: unknown, key: string, index: number): number | undefined {
  const rawValue = readRecordValue(value, key, index)
  if (typeof rawValue === 'number') return rawValue
  if (typeof rawValue === 'bigint') return Number(rawValue)
  if (typeof rawValue === 'string') return Number(rawValue)
  return undefined
}

function findTransactionHash(value: unknown, depth = 0): Hex | undefined {
  if (depth > 6 || value === undefined || value === null) return undefined
  if (typeof value === 'string') {
    return TX_HASH_PATTERN.exec(value)?.[0] as Hex | undefined
  }
  if (typeof value !== 'object') return undefined

  if (value instanceof Error) {
    const withHash = value as Error & { transactionHash?: unknown; cause?: unknown }
    return findTransactionHash(withHash.transactionHash, depth + 1) ??
      findTransactionHash(withHash.message, depth + 1) ??
      findTransactionHash(withHash.cause, depth + 1)
  }

  for (const nestedValue of Object.values(value as Record<string, unknown>)) {
    const hash = findTransactionHash(nestedValue, depth + 1)
    if (hash) return hash
  }
  return undefined
}

function isSimulationQuoteFailure(error: unknown): boolean {
  if (error instanceof KernelRpcError) {
    return error.reason === 'SIMULATION_FAILED'
  }
  const message = error instanceof Error ? error.message.toLowerCase() : ''
  return message.includes('revert') || message.includes('simulation')
}

function shouldEnrichCommitFailure(message: string): boolean {
  if (message === COMMIT_UNDECODED_FALLBACK_MESSAGE) return true

  const lowerMessage = message.toLowerCase()
  return lowerMessage === 'transaction failed' ||
    lowerMessage === 'execution reverted' ||
    lowerMessage.includes('missing revert data') ||
    lowerMessage.includes('could not decode') ||
    lowerMessage.includes('did not return a contract error')
}

async function describeCommitFailure({
  client,
  address,
  hash,
  intro,
  args,
  isClose,
  side,
  sizeDelta,
  marginDelta,
  oraclePrice,
  executionBountyAssets,
  cancelProtection,
}: {
  client: PerpsPublicClient
  address: Address
  hash?: Hex
  intro: string
  args: CommitOrderArgs
  isClose: boolean
  side: number
  sizeDelta: bigint
  marginDelta: bigint
  oraclePrice: bigint
  executionBountyAssets: bigint
  cancelProtection?: { book: Address; protectionId: bigint }
}): Promise<{ message: string; simulationError?: unknown }> {
  const hasTransactionHash = hash !== undefined
  let previewFailure: string | undefined

  try {
    if (!isClose) {
      const openRevertCode = await client.readContract({
        address: PERPS_ARBITRUM_SEPOLIA.cfdEngineLens,
        abi: PERPS_CFD_ENGINE_LENS_ABI,
        functionName: 'previewOpenCommitRevertCode',
        args: [address, side, sizeDelta, marginDelta, oraclePrice, executionBountyAssets],
      })
      if (openRevertCode !== 0) {
        previewFailure = getPerpsOpenRevertMessage(openRevertCode)
      }
    } else {
      const closePreview = await client.readContract({
        address: PERPS_ARBITRUM_SEPOLIA.cfdEngineLens,
        abi: PERPS_CFD_ENGINE_LENS_ABI,
        functionName: 'previewClose',
        args: [address, sizeDelta, oraclePrice],
      })
      const isValidClose = readBoolean(closePreview, 'valid', 0)
      if (isValidClose === false) {
        previewFailure = getPerpsCloseInvalidReasonMessage(readNumber(closePreview, 'invalidReason', 1))
      }
    }
  } catch {
    // Best-effort diagnostic only.
  }

  try {
    // Omit gas on read-only eth_call simulations so Arbitrum Nitro skips L1
    // poster calldata gas charging (gasForL1) and enforces its node rpc.gascap.
    if (cancelProtection) {
      await client.simulateContract({
        account: address,
        address: cancelProtection.book,
        abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
        functionName: 'cancelPositionProtectionAndCommitClose',
        args: [cancelProtection.protectionId, args[0]],
      })
    } else {
      await client.simulateContract({
        account: address,
        address: PERPS_ARBITRUM_SEPOLIA.orderRouter,
        abi: PERPS_ORDER_ROUTER_ABI,
        functionName: 'commitOrder',
        args,
      })
    }
  } catch (simulationError) {
    const simulationMessage = getPerpsErrorMessage(simulationError, 'commit')
    if (simulationMessage && simulationMessage !== COMMIT_UNDECODED_FALLBACK_MESSAGE) {
      return {
        message: hasTransactionHash
          ? `The transaction reverted onchain. ${simulationMessage}`
          : simulationMessage,
        simulationError,
      }
    }
  }

  if (previewFailure) {
    return {
      message: hasTransactionHash
        ? `The transaction reverted onchain. ${previewFailure}`
        : previewFailure,
    }
  }

  if (hasTransactionHash) {
    return {
      message: 'The transaction reverted onchain without returning a specific contract reason. Market price or account state may have changed between review and confirmation. Refresh account state and review a fresh order.',
    }
  }

  return { message: intro }
}

export function usePerpsTrading() {
  const identity = usePerpsIdentity()
  const address = identity.accountAddress
  const aaRuntime = usePerpsAaRuntime()
  const { data: walletClient } = useWalletClient({ chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID })
  const publicClient = usePublicClient({ chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID })
  const { signTypedDataAsync } = useSignTypedData()
  const { writeContractAsync } = useWriteContract()
  const queryClient = useQueryClient()
  const liveAccount = useRef({ runtime: aaRuntime, identity })
  useLayoutEffect(() => {
    liveAccount.current = { runtime: aaRuntime, identity }
  }, [aaRuntime, identity])

  const requireCurrentKernelRuntime = useCallback((runtime: KernelPerpsAaSmartAccountRuntime) => {
    const { runtime: current, identity: liveIdentity } = liveAccount.current
    const expected = runtime.kernel.scope
    if (!current || liveIdentity.status !== 'ready' ||
        !liveIdentity.accountAddress || !isAddressEqual(liveIdentity.accountAddress, expected.sender) ||
        !liveIdentity.ownerAddress || !isAddressEqual(liveIdentity.ownerAddress, runtime.ownerAddress) ||
        current.kernel.scope.chainId !== expected.chainId ||
        current.kernel.scope.deployment !== expected.deployment ||
        !isAddressEqual(current.kernel.scope.sender, expected.sender) ||
        !isAddressEqual(current.kernel.scope.entryPoint, expected.entryPoint) ||
        !isAddressEqual(current.ownerAddress, runtime.ownerAddress)) {
      throw new Error('The Trading Account changed. Review the action again.')
    }
    return current
  }, [])

  const requireCurrentKernelQuote = useCallback((runtime: PerpsAaSmartAccountRuntime, quote?: KernelActionQuote) => {
    const current = requireCurrentKernelRuntime(runtime)
    if (!quote || !kernelQuoteIsFresh(quote)) {
      throw new Error('Review a current network gas quote before approving this Trading Account action.')
    }
    const { mode } = readGasPaymentPreference(current.gasPayment.scope)
    if (quote.mode !== mode) throw new Error('The gas setting changed. Review a fresh quote to continue.')
    const expectWalletPayer = mode === 'eth' && current.gasPayment.paysEthFromWallet === true
    if ((quote.payer === 'wallet') !== expectWalletPayer) {
      throw new Error('The gas setting changed. Review a fresh quote to continue.')
    }
    if (!isKernelGasModeReady(current.gasPayment.readiness, quote.mode, current.gasPayment.paysEthFromWallet)) {
      throw new Error(mode === 'sponsored' ? 'Gas sponsorship is currently unavailable.' : 'Paying gas with ETH is currently unavailable.')
    }
  }, [requireCurrentKernelRuntime])

  const approveKernelAction = useCallback(async (runtime: PerpsAaSmartAccountRuntime, action: PerpsActionPlan, reviewGas?: ReviewKernelGas) => {
    if (!reviewGas) throw new Error('Review the network gas before approving this Trading Account action.')
    const quote = await runtime.kernel.quoteAction(action)
    requireCurrentKernelQuote(runtime, quote)
    await reviewGas(quote)
    requireCurrentKernelQuote(runtime, quote)
    return quote
  }, [requireCurrentKernelQuote])

  const invalidatePerpsReads = useCallback(() => {
    void queryClient.invalidateQueries({
      predicate: (query) =>
        isPerpsDynamicContractQuery(query.queryKey) ||
        query.queryKey[0] === 'kernel-eth-funding' ||
        (query.queryKey[0] === 'perps' && (query.queryKey[1] === 'protections' || query.queryKey[1] === 'protection-events' || query.queryKey[1] === 'max-open' || query.queryKey[1] === 'open-margin')),
    })
  }, [queryClient])

  const requireTradingExecution = useCallback((forWrite = true) => {
    if (!PERPS_RELEASE_IS_DEPLOYED) {
      throw new SponsoredPreflightError({ reason: 'MANIFEST_UNAVAILABLE', message: 'The perps release is prepared and has not been deployed.' })
    }
    if (!identity.isAaManifestConfigured) {
      throw new SponsoredPreflightError({
        reason: 'MANIFEST_NOT_CONFIGURED',
        message:
          'Perps is sponsorship-only on testnet. Direct owner-wallet transactions are disabled.',
      })
    }
    if (identity.status !== 'ready' || !identity.accountAddress || !identity.ownerAddress) {
      throw new SponsoredPreflightError({
        reason: 'IDENTITY_NOT_READY',
        message:
          identity.error?.message ??
          'Confirm the Plether Trading Account before submitting this action.',
        cause: identity.error,
      })
    }
    if (!identity.manifest) {
      throw new SponsoredPreflightError({
        reason: 'MANIFEST_UNAVAILABLE',
        message: 'The reviewed gas-sponsorship manifest is unavailable.',
      })
    }
    if (
      identity.manifest.chainId !== PERPS_ARBITRUM_SEPOLIA_CHAIN_ID ||
      !isAddressEqual(identity.manifest.settlementToken, PERPS_ARBITRUM_SEPOLIA.settlementToken) ||
      !isAddressEqual(
        identity.manifest.marginClearinghouse,
        PERPS_ARBITRUM_SEPOLIA.marginClearinghouse
      ) ||
      !isAddressEqual(identity.manifest.cfdEngine, PERPS_ARBITRUM_SEPOLIA.cfdEngine) ||
      !isAddressEqual(identity.manifest.orderRouter, PERPS_ARBITRUM_SEPOLIA.orderRouter)
    ) {
      throw new SponsoredPreflightError({
        reason: 'MANIFEST_MISMATCH',
        message:
          'The gas-sponsorship manifest does not match this frontend deployment. Your action was not sent.',
      })
    }
    if (!aaRuntime) {
      throw new SponsoredPreflightError({
        reason: 'RUNTIME_UNAVAILABLE',
        message:
          'The reviewed smart-account wallet adapter is unavailable. Your action was not sent.',
      })
    }
    if (forWrite) {
      const { mode } = readGasPaymentPreference(aaRuntime.gasPayment.scope)
      if (!isKernelGasModeReady(aaRuntime.gasPayment.readiness, mode, aaRuntime.gasPayment.paysEthFromWallet)) {
        throw new Error(mode === 'sponsored' ? 'Gas sponsorship is currently unavailable.' : 'Paying gas with ETH is currently unavailable.')
      }
    }

    return {
      manifest: identity.manifest,
      ownerAddress: identity.ownerAddress,
      accountAddress: identity.accountAddress,
      runtime: aaRuntime,
    }
  }, [aaRuntime, identity])

  const approveSettlementTokenForMargin = useCallback(async (_amount: bigint) => {
    throw new Error(
      `Direct ${PERPS_SETTLEMENT_TOKEN_LABEL} approvals are disabled. Sponsored deposits execute atomically through the Trading Account.`
    )
  }, [])

  const fundTradingAccount = useCallback(async (amount: bigint) => {
    try {
      if (amount <= 0n) {
        throw new Error('Funding amount must be greater than zero')
      }

      const sponsored = requireTradingExecution()
      const client = requireClient(publicClient)
      const [, ownerFees] = await Promise.all([
        refreshReadiness(),
        estimateKernelOwnerTransactionFees(client),
      ])
      const blocker = readinessBlocker(currentReadiness(), 'deposit', undefined, true)
      if (blocker) throw new SponsorRequestError({ reason: blocker.reason, message: readinessMessage(blocker.reason), retryable: true })
      const hash = await writeContractAsync({
        account: sponsored.ownerAddress,
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: sponsored.manifest.settlementToken,
        abi: ERC20_ABI,
        functionName: 'transfer',
        args: [sponsored.accountAddress, amount],
        ...ownerFees,
      })
      const receipt = await client.waitForTransactionReceipt({ hash })
      if (receipt.status === 'reverted') {
        throw new Error('Trading Account funding transaction reverted')
      }

      invalidatePerpsReads()
      return hash
    } catch (error) {
      throw reportedTransactionError(error, getPerpsErrorMessage(error, 'fund'), { surface: 'perps', action: 'fund' })
    }
  }, [
    invalidatePerpsReads,
    publicClient,
    requireTradingExecution,
    writeContractAsync,
  ])

  const depositMarginFromOwnerWallet = useCallback(async (amount: bigint, onStage?: (stage: 'approving' | 'depositing') => void) => {
    const progress: { stage: 'preparing' | 'approving' | 'depositing'; approved: boolean } = {
      stage: 'preparing',
      approved: false,
    }
    try {
      const { runtime } = requireTradingExecution()
      if (!runtime.gasPayment.paysEthFromWallet || !walletClient) {
        throw new Error('Connect an eligible Owner Wallet to deposit margin directly.')
      }
      const { revision } = readGasPaymentPreference(runtime.gasPayment.scope)
      await refreshReadiness()
      const blocker = readinessBlocker(currentReadiness(), 'deposit', undefined, true)
      if (blocker) throw new SponsorRequestError({ reason: blocker.reason, message: readinessMessage(blocker.reason), retryable: true })
      return await depositKernelMarginFromOwner({
        client: requireClient(publicClient), wallet: walletClient, runtime, amount,
        onStage: next => {
          if (progress.stage === 'approving' && next === 'depositing') progress.approved = true
          progress.stage = next
          onStage?.(next)
        },
        requireCurrent: () => {
          const current = requireCurrentKernelRuntime(runtime)
          const preference = readGasPaymentPreference(current.gasPayment.scope)
          if (!current.gasPayment.paysEthFromWallet ||
              !isKernelGasModeReady(current.gasPayment.readiness, 'eth', true) ||
              preference.mode !== 'eth' || preference.revision !== revision) {
            throw new Error('Select Pay from wallet in Gas settings before depositing from the Owner Wallet.')
          }
        },
      })
    } catch (error) {
      const baseMessage = getPerpsErrorMessage(error, 'deposit')
      const message = progress.approved
        ? `USDG approval succeeded, but the Margin Account deposit did not complete. Retry to deposit without approving again. ${baseMessage}`
        : baseMessage
      throw reportedTransactionError(error, message, { surface: 'perps', action: 'deposit', stage: progress.stage })
    } finally {
      invalidatePerpsReads()
    }
  }, [invalidatePerpsReads, publicClient, requireCurrentKernelRuntime, requireTradingExecution, walletClient])

  const depositMargin = useCallback(async (
    amount: bigint,
    _allowance?: bigint,
    source?: 'owner' | 'account',
    reviewGas?: ReviewKernelGas,
  ) => {
    try {
      if (!address) {
        throw new SponsoredPreflightError({
          reason: 'TRADING_ACCOUNT_UNAVAILABLE',
          message: 'Confirm the Plether Trading Account before depositing margin',
        })
      }
      if (amount <= 0n) {
        throw new SponsoredPreflightError({
          reason: 'INVALID_AMOUNT',
          message: 'Deposit amount must be greater than zero',
        })
      }

      const sponsored = requireTradingExecution()
      await refreshReadiness()
      const blocker = readinessBlocker(currentReadiness(), 'deposit', undefined, true)
      if (blocker) throw new SponsorRequestError({ reason: blocker.reason, message: readinessMessage(blocker.reason), retryable: true })
      const hasOwnerAuthorizationDomain =
        sponsored.manifest.settlementTokenSupportsEip3009 &&
        Boolean(sponsored.manifest.settlementTokenEip712Name) &&
        Boolean(sponsored.manifest.settlementTokenEip712Version)
      const useOwnerAuthorization = source === 'owner' || (
        source === undefined &&
        hasOwnerAuthorizationDomain
      )
      let action: PerpsActionPlan
      let authorizationNonce: Hex | undefined
      if (useOwnerAuthorization) {
        if (
          !sponsored.manifest.settlementTokenSupportsEip3009 ||
          !sponsored.manifest.settlementTokenEip712Name ||
          !sponsored.manifest.settlementTokenEip712Version
        ) {
          throw new SponsoredPreflightError({
            reason: 'OWNER_AUTHORIZATION_UNAVAILABLE',
            message:
              'Transfer USDG to your Trading Account, then deposit it into your Margin Account.',
          })
        }
        try {
          const authorization = getOrCreateDepositAuthorization({
            chainId: sponsored.manifest.chainId,
            ownerAddress: sponsored.ownerAddress,
            accountAddress: sponsored.accountAddress,
            token: sponsored.manifest.settlementToken,
            amount,
            nowSeconds: BigInt(Math.floor(deadlineNow() / 1_000)),
          })
          authorizationNonce = authorization.nonce
          const typedData = buildReceiveWithAuthorizationTypedData({
            name: sponsored.manifest.settlementTokenEip712Name,
            version: sponsored.manifest.settlementTokenEip712Version,
            chainId: sponsored.manifest.chainId,
            verifyingContract: sponsored.manifest.settlementToken,
          }, authorization)
          const authorizationSignature = await signTypedDataAsync({
            ...typedData,
            account: sponsored.ownerAddress,
          })
          action = buildAuthorizedDepositAction({
            account: sponsored.accountAddress,
            settlementToken: sponsored.manifest.settlementToken,
            clearinghouse: sponsored.manifest.marginClearinghouse,
            authorization,
            authorizationSignature,
          })
        } catch (error) {
          if (isExplicitSignatureRejection(error)) throw error
          throw new SponsoredPreflightError({
            reason: 'OWNER_AUTHORIZATION_FAILED',
            message: error instanceof Error
              ? error.message
              : 'Unable to authorize the owner-funded margin deposit.',
            cause: error,
          })
        }
      } else {
        try {
          action = buildSmartAccountBalanceDepositAction({
            account: sponsored.accountAddress,
            settlementToken: sponsored.manifest.settlementToken,
            clearinghouse: sponsored.manifest.marginClearinghouse,
            amount,
          })
        } catch (error) {
          throw new SponsoredPreflightError({
            reason: 'ACTION_BUILD_FAILED',
            message: 'Unable to build the sponsored margin deposit.',
            cause: error,
          })
        }
      }
      const kernelQuote = await approveKernelAction(sponsored.runtime, action, reviewGas)
      const result = await executeSponsoredPerpsAction({
        manifest: sponsored.manifest,
        ownerAddress: sponsored.ownerAddress,
        action,
        runtime: sponsored.runtime,
        kernelQuote,
        authorizationTokenToClearOnConfirmation: useOwnerAuthorization
          ? sponsored.manifest.settlementToken
          : undefined,
        authorizationNonceToClearOnConfirmation: authorizationNonce,
      })
      const hash = requireIncludedTransactionHash(result)
      invalidatePerpsReads()
      return hash
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled || error instanceof KernelObservedPendingError) throw error
      const sponsorError = findSponsorRequestError(error)
      if (sponsorError) throw reportedTransactionError(error, sponsorReasonMessage(sponsorError), { surface: 'perps', action: 'deposit' })
      throw reportedTransactionError(error, getPerpsErrorMessage(error, 'deposit'), { surface: 'perps', action: 'deposit' })
    }
  }, [
    address,
    approveKernelAction,
    invalidatePerpsReads,
    requireTradingExecution,
    signTypedDataAsync,
  ])

  const withdrawMargin = useCallback(async (amount: bigint, reviewGas?: ReviewKernelGas) => {
    try {
      if (!address) {
        throw new Error('Confirm the Plether Trading Account before withdrawing margin')
      }
      if (amount <= 0n) {
        throw new Error('Withdraw amount must be greater than zero')
      }

      const sponsored = requireTradingExecution()
      const action = buildWithdrawToOwnerAction({
        account: sponsored.accountAddress,
        owner: sponsored.ownerAddress,
        settlementToken: sponsored.manifest.settlementToken,
        clearinghouse: sponsored.manifest.marginClearinghouse,
        amount,
        })
      const result = await executeSponsoredPerpsAction({
        manifest: sponsored.manifest,
        ownerAddress: sponsored.ownerAddress,
        action,
        runtime: sponsored.runtime,
        kernelQuote: await approveKernelAction(sponsored.runtime, action, reviewGas),
      })
      const hash = requireIncludedTransactionHash(result)
      invalidatePerpsReads()
      return hash
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled || error instanceof KernelObservedPendingError) throw error
      const sponsorError = findSponsorRequestError(error)
      if (sponsorError) throw reportedTransactionError(error, sponsorReasonMessage(sponsorError), { surface: 'perps', action: 'withdraw' })
      throw reportedTransactionError(error, getPerpsErrorMessage(error, 'withdraw'), { surface: 'perps', action: 'withdraw' })
    }
  }, [address, approveKernelAction, invalidatePerpsReads, requireTradingExecution])

  const addPositionMargin = useCallback(async (amount: bigint, reviewGas?: ReviewKernelGas) => {
    try {
      if (!address) {
        throw new Error('Confirm the Plether Trading Account before adding position margin')
      }
      if (amount <= 0n) {
        throw new Error('Position margin amount must be greater than zero')
      }

      const sponsored = requireTradingExecution()
      const action = buildAddMarginAction({
        account: sponsored.accountAddress,
        cfdEngine: sponsored.manifest.cfdEngine,
        amount,
      })
      const result = await executeSponsoredPerpsAction({
        manifest: sponsored.manifest,
        ownerAddress: sponsored.ownerAddress,
        action,
        runtime: sponsored.runtime,
        kernelQuote: await approveKernelAction(sponsored.runtime, action, reviewGas),
      })
      const hash = requireIncludedTransactionHash(result)
      invalidatePerpsReads()
      return hash
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled || error instanceof KernelObservedPendingError) throw error
      const sponsorError = findSponsorRequestError(error)
      if (sponsorError) throw reportedTransactionError(error, sponsorReasonMessage(sponsorError), { surface: 'perps', action: 'addPositionMargin' })
      throw reportedTransactionError(error, getPerpsErrorMessage(error, 'addPositionMargin'), { surface: 'perps', action: 'addPositionMargin' })
    }
  }, [address, approveKernelAction, invalidatePerpsReads, requireTradingExecution])

  const prepareOrder = useCallback(async ({
    direction,
    notionalAssets,
    sizeDelta: sizeDeltaOverride,
    marginAssets,
    oraclePrice,
    slippagePercent,
    isClose,
    selectedMaxLeverageBps,
    positionProtection,
    cancelProtectionId,
    maxSize,
    signal,
    reviewGas = false,
    existingPrepared,
  }: PrepareOrderInput): Promise<PreparedPerpsOrderV3> => {
    let stage: 'order_checks' | 'gas_quote' = 'order_checks'
    let source: 'background' | 'fresh_review' | 'reused_review' = reviewGas ? 'fresh_review' : 'background'
    let stageStartedAt = performance.now()
    const finishStage = (outcome: 'ready' | 'failed') => {
      captureAnalyticsEvent('perps order review stage finished', {
        surface: 'perps',
        stage,
        duration_ms: performance.now() - stageStartedAt,
        reason_code: source,
        outcome: signal?.aborted ? 'cancelled' : outcome,
      })
    }
    try {
      if (!address) {
        throw new Error(
          'Confirm the Plether Trading Account before reviewing an order'
        )
      }
      if (notionalAssets <= 0n) {
        throw new Error('Order size must be greater than zero')
      }
      if (oraclePrice <= 0n) throw new Error('PLXY Perp price is not available')
      const requestedSizeDelta = sizeDeltaOverride ?? notionalAssetsToQuantizedSizeDelta(
        notionalAssets,
        oraclePrice
      )
      if (requestedSizeDelta <= 0n) throw new Error('Order size is too small')
      if (quantizePerpsPositionSize(requestedSizeDelta, 'down') !== requestedSizeDelta) {
        throw new Error('Order size must use 100 PLXY increments')
      }
      const sizeDelta = requestedSizeDelta
      const sponsored = requireTradingExecution()
      if (positionProtection && !PROTECTION_RELEASE_ENABLED) throw new Error('TP/SL is not enabled for this release yet')
      if (positionProtection && !sponsored.manifest.kernel.protectionCommitsEnabled) {
        throw new Error('New TP/SL protections are currently unavailable for this Trading Account.')
      }
      const client = requireClient(publicClient)
      const side = directionToPerpsSide(direction)
      const canReuseExistingPrepared = Boolean(
        reviewGas &&
        existingPrepared &&
        isAddressEqual(existingPrepared.account, sponsored.accountAddress) &&
        existingPrepared.manifestVersion === sponsored.manifest.version &&
        isAddressEqual(existingPrepared.orderRouter, sponsored.manifest.orderRouter) &&
        isAddressEqual(existingPrepared.orderLifecycleBook, sponsored.manifest.orderLifecycleBook) &&
        existingPrepared.request.side === side &&
        existingPrepared.request.isClose === isClose &&
        (maxSize === true || existingPrepared.request.sizeDelta === sizeDelta) &&
        Boolean(existingPrepared.positionProtection) === Boolean(positionProtection) &&
        (existingPrepared.cancelPositionProtection?.protectionId ?? 0n) === (cancelProtectionId ?? 0n)
      )
      if (canReuseExistingPrepared) source = 'reused_review'
      const readReviewContext = sponsored.runtime.kernel.readReviewContext
      const actionKind = positionProtection
        ? 'place-protected-order'
        : cancelProtectionId !== undefined && cancelProtectionId > 0n
          ? 'cancel-protection-and-close'
          : 'place-order'
      const reusablePrefetched = canReuseExistingPrepared && existingPrepared
        ? getFreshPrefetchedReviewEntry(existingPrepared, actionKind)
        : undefined
      const needsSharedBlock = Boolean(readReviewContext) && !reusablePrefetched
      let sharedBlock: { number: bigint; hash: Hex; timestamp: bigint } | undefined
      if (needsSharedBlock) {
        const [, latest] = await Promise.all([
          refreshReadiness(),
          client.getBlock({ blockTag: 'latest' }),
        ])
        sharedBlock = latest
      } else {
        await refreshReadiness()
      }
      const blocker = readinessBlocker(currentReadiness(), isClose ? 'close' : 'open', undefined, true)
      if (blocker) throw new SponsorRequestError({ reason: blocker.reason, message: readinessMessage(blocker.reason), retryable: true })
      signal?.throwIfAborted()

      let prepared: PreparedPerpsOrderV3
      let prefetchedContext: Awaited<ReturnType<NonNullable<typeof readReviewContext>>> | undefined
      let skippedCommitSimulation = false
      if (canReuseExistingPrepared && existingPrepared) {
        prepared = { ...existingPrepared, kernelQuote: undefined }
        if (reusablePrefetched) {
          prefetchedContext = reusablePrefetched.context
          skippedCommitSimulation = reusablePrefetched.skippedCommitSimulation
        }
      } else if (readReviewContext && sharedBlock) {
        const clientOrderId = generatePerpsClientOrderId()
        const [preparedOrder, reviewContext] = await Promise.all([
          preparePerpsOrderV3(client, sponsored.manifest, {
            account: sponsored.accountAddress,
            direction,
            side,
            sizeDelta,
            marginDelta: isClose ? 0n : marginAssets,
            slippagePercent,
            isClose,
            selectedMaxLeverageBps,
            clientOrderId,
            positionProtection,
            maxSize,
            pinnedBlock: sharedBlock,
            skipCommitSimulation: true,
            signal,
          }),
          readReviewContext({ action: actionKind, clientOrderId, block: sharedBlock }),
        ])
        signal?.throwIfAborted()
        // Deployed accounts immediately simulate the exact Kernel execute(commitOrder)
        // call inside quoteAction; counterfactual accounts still run commitOrder simulation here.
        if (!reviewContext.deployed && preparedOrder.reviewSummary) {
          await simulateReviewedPerpsOrderV3(client, {
            preparedOrder,
            reviewSummary: preparedOrder.reviewSummary,
          })
        } else {
          skippedCommitSimulation = true
        }
        prepared = preparedOrder
        prefetchedContext = reviewContext
        if (!reviewGas) {
          prefetchedReviewContexts.set(prepared, {
            context: reviewContext,
            actionKind,
            clientOrderId: prepared.request.clientOrderId,
            capturedAt: performance.now(),
            skippedCommitSimulation,
          })
        }
      } else {
        prepared = await preparePerpsOrderV3(client, sponsored.manifest, {
          account: sponsored.accountAddress,
          direction,
          side,
          sizeDelta,
          marginDelta: isClose ? 0n : marginAssets,
          slippagePercent,
          isClose,
          selectedMaxLeverageBps,
          positionProtection,
          maxSize,
          signal,
        })
      }
      signal?.throwIfAborted()
      if (reviewGas) {
        finishStage('ready')
        stage = 'gas_quote'
        stageStartedAt = performance.now()
        let request: PerpsOrderRequestV3
        if (canReuseExistingPrepared) {
          if (reusablePrefetched && prefetchedContext) {
            confirmationRequests.set(prepared, Promise.resolve(prepared.request))
            request = prepared.request
          } else if (readReviewContext && sharedBlock) {
            prefetchedContext = await readReviewContext({
              action: actionKind,
              clientOrderId: prepared.request.clientOrderId,
              block: sharedBlock,
              includeExecutionWindow: true,
            })
            request = finalizeOrderDeadlineFromReview(
              prepared,
              sharedBlock.timestamp,
              prefetchedContext.maxExecutionWindowSeconds ?? BigInt(prepared.protection.executionWindowSeconds),
            )
          } else {
            request = await finalizeOrderDeadline(client, prepared)
          }
        } else {
          confirmationRequests.set(prepared, Promise.resolve(prepared.request))
          request = prepared.request
        }
        signal?.throwIfAborted()
        const protection = prepared.positionProtection
        const cancelProtection = prepared.cancelPositionProtection
        const action = protection
          ? buildProtectedOpenV3Action({ account: address, book: protection.book, request, params: protection.params })
          : cancelProtection
            ? buildCancelProtectionAndCloseV3Action({ account: address, book: cancelProtection.book, protectionId: cancelProtection.protectionId, request })
            : buildPlaceOrderV3Action({ account: address, orderRouter: prepared.orderRouter, request })
        try {
          prepared.kernelQuote = prefetchedContext
            ? await sponsored.runtime.kernel.quoteAction(action, signal, request.clientOrderId, prefetchedContext)
            : await sponsored.runtime.kernel.quoteAction(action, signal, request.clientOrderId)
        } catch (quoteError) {
          if (skippedCommitSimulation && !signal?.aborted && prepared.reviewSummary && isSimulationQuoteFailure(quoteError)) {
            await simulateReviewedPerpsOrderV3(client, {
              preparedOrder: prepared,
              reviewSummary: prepared.reviewSummary,
            })
          }
          throw quoteError
        }
      }
      finishStage('ready')
      return prepared
    } catch (error) {
      finishStage('failed')
      if (error instanceof PerpsOrderFundingShortfallError || error instanceof PerpsOrderReviewError) throw error
      const sponsorError = findSponsorRequestError(error)
      if (sponsorError) throw reportedTransactionError(error, sponsorReasonMessage(sponsorError), { surface: 'perps', action: 'review' })
      throw new Error(getPerpsErrorMessage(error, 'review'), { cause: error })
    }
  }, [address, publicClient, requireTradingExecution])

  const commitOrder = useCallback(async ({
    direction,
    notionalAssets,
    sizeDelta: sizeDeltaOverride,
    marginAssets,
    oraclePrice,
    isClose,
    preparedOrder,
    onStatus,
    onIncluded,
  }: CommitOrderInput): Promise<CommitOrderResult> => {
    let diagnosticClient: PerpsPublicClient | undefined
    let diagnosticArgs: CommitOrderArgs | undefined
    let diagnosticSide: number | undefined
    let diagnosticSizeDelta: bigint | undefined
    let diagnosticMarginDelta: bigint | undefined
    let diagnosticHash: Hex | undefined

    try {
      debugPerpsCommit('start', {
        address,
        direction,
        notionalAssets,
        sizeDeltaOverride,
        marginAssets,
        oraclePrice,
        isClose,
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
      })
      if (!address) {
        throw new Error('Confirm the Plether Trading Account before committing an order')
      }
      if (notionalAssets <= 0n) {
        throw new Error('Order size must be greater than zero')
      }
      const side = directionToPerpsSide(direction)
      const sizeDelta = sizeDeltaOverride ?? preparedOrder.request.sizeDelta
      if (sizeDelta <= 0n) {
        throw new Error('Order size is too small')
      }
      if (quantizePerpsPositionSize(sizeDelta, 'down') !== sizeDelta) {
        throw new Error('Order size must use 100 PLXY increments')
      }
      let request = await (confirmationRequests.get(preparedOrder) ?? preparedOrder.request)
      const protection = preparedOrder.positionProtection
      const cancelProtection = preparedOrder.cancelPositionProtection
      if (protection && cancelProtection) {
        throw new Error('An order cannot both create and cancel TP/SL in the same submission.')
      }
      if (protection && !PROTECTION_RELEASE_ENABLED) throw new Error('TP/SL is not enabled for this release yet')
      const marginDelta = request.marginDelta
      if (
        !isAddressEqual(preparedOrder.account, address) ||
        request.side !== side ||
        request.sizeDelta !== sizeDelta ||
        request.isClose !== isClose
      ) {
        throw new Error(
          'The trade changed after final review. Review fresh execution protections before signing.'
        )
      }
      const client = requireClient(publicClient)
      diagnosticClient = client
      debugPerpsCommit('client-ready')
      const sponsored = requireTradingExecution()
      if (
        sponsored.manifest.version !== preparedOrder.manifestVersion ||
        !isAddressEqual(sponsored.manifest.orderRouter, preparedOrder.orderRouter) ||
        !isAddressEqual(
          sponsored.manifest.orderLifecycleBook,
          preparedOrder.orderLifecycleBook
        )
      ) {
        throw new Error(
          'The reviewed deployment changed. Review the order again before signing.'
        )
      }

      const [resolution, resolvedOrderId] = await client.readContract({
        address: preparedOrder.orderLifecycleBook,
        abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
        functionName: 'resolveClientIntent',
        args: [address, request],
      })
      if (resolution === PERPS_CLIENT_INTENT_RESOLUTION.CONFLICT) {
        throw new Error(
          'Order integrity error: this client order ID is already bound to a different immutable request.'
        )
      }
      if (resolution === PERPS_CLIENT_INTENT_RESOLUTION.EXACT_REPLAY) {
        if (protection) throw new Error('This protected open already exists. Refresh protections and order history; it cannot be resubmitted.')
        const intent = await client.readContract({
          address: preparedOrder.orderLifecycleBook,
          abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
          functionName: 'clientIntent',
          args: [address, request.clientOrderId],
        })
        if (intent.orderId !== resolvedOrderId || resolvedOrderId === 0n) {
          throw new Error(
            'Order integrity error: lifecycle replay records are inconsistent.'
          )
        }
        const replayedResult: CommitOrderResult = {
          account: address,
          clientOrderId: request.clientOrderId,
          orderId: resolvedOrderId,
          replayed: true,
        }
        onIncluded?.(replayedResult)
        invalidatePerpsReads()
        return replayedResult
      }
      if (resolution !== PERPS_CLIENT_INTENT_RESOLUTION.UNUSED) {
        throw new Error('Order integrity error: unknown client-intent resolution')
      }

      request = await finalizeOrderDeadline(client, preparedOrder)
      const args = [request] as const
      diagnosticArgs = args
      diagnosticSide = side
      diagnosticSizeDelta = sizeDelta
      diagnosticMarginDelta = marginDelta
      debugPerpsCommit('args-ready', {
        side,
        sizeDelta,
        marginDelta,
        targetPrice: request.targetPrice,
        clientOrderId: request.clientOrderId,
        submitBy: request.bounds.submitBy,
        executionWindowSeconds: request.bounds.executionWindowSeconds,
        isClose,
      })

      requireCurrentKernelQuote(sponsored.runtime, preparedOrder.kernelQuote)
      const action = protection
        ? buildProtectedOpenV3Action({ account: address, book: protection.book, request, params: protection.params })
        : cancelProtection
          ? buildCancelProtectionAndCloseV3Action({ account: address, book: cancelProtection.book, protectionId: cancelProtection.protectionId, request })
          : buildPlaceOrderV3Action({ account: address, orderRouter: sponsored.manifest.orderRouter, request })
      // Omit gas on read-only eth_call simulations so Arbitrum Nitro skips L1
      // poster calldata gas charging (gasForL1) and enforces its node rpc.gascap.
      if (protection) {
        if (!isAddressEqual(protection.book, sponsored.manifest.positionProtectionBook)) throw new Error('The reviewed protection deployment changed')
        await client.simulateContract({
          account: address,
          address: protection.book,
          abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
          functionName: 'commitOpenOrderWithProtection',
          args: [request, protection.params],
        })
      } else if (cancelProtection) {
        if (!isAddressEqual(cancelProtection.book, sponsored.manifest.positionProtectionBook)) throw new Error('The reviewed protection deployment changed')
        await client.simulateContract({
          account: address,
          address: cancelProtection.book,
          abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
          functionName: 'cancelPositionProtectionAndCommitClose',
          args: [cancelProtection.protectionId, request],
        })
      } else await client.simulateContract({
        account: address,
        address: sponsored.manifest.orderRouter,
        abi: PERPS_ORDER_ROUTER_ABI,
        functionName: 'commitOrder',
        args,
      })

      const expectedCommit = {
        accountAddress: sponsored.accountAddress,
        orderRouter: sponsored.manifest.orderRouter,
        orderLifecycleBook: preparedOrder.orderLifecycleBook,
        clientOrderId: request.clientOrderId,
        positionProtectionBook: protection?.book,
        cancelledPositionProtection: cancelProtection
          ? { book: cancelProtection.book, protectionId: cancelProtection.protectionId }
          : undefined,
      }
      requireCurrentKernelQuote(sponsored.runtime, preparedOrder.kernelQuote)
      const result = await executeSponsoredPerpsAction({
        manifest: sponsored.manifest,
        ownerAddress: sponsored.ownerAddress,
        action,
        runtime: sponsored.runtime,
        kernelQuote: preparedOrder.kernelQuote,
        orderRequestV3: persistPerpsOrderRequestV3(address, request),
        protectionIntent: protection
          ? persistProtectionIntent(protection.book, protection.params)
          : cancelProtection
            ? persistProtectionIntent(cancelProtection.book, {
                takeProfitTriggerPrice: cancelProtection.takeProfitTriggerPrice,
                stopLossTriggerPrice: cancelProtection.stopLossTriggerPrice,
                closeLimits: relaxedProtectionCloseLimits(),
              }, cancelProtection.protectionId)
            : undefined,
        onStatus,
        onIncluded: (includedResult) => {
          const includedCommit = commitOrderResult(
            includedResult,
            expectedCommit
          )
          diagnosticHash = includedCommit.hash
          onIncluded?.(includedCommit)
        },
      })
      const committedResult = commitOrderResult(result, expectedCommit)
      diagnosticHash = committedResult.hash
      invalidatePerpsReads()
      return committedResult
    } catch (error) {
      if (error instanceof KernelObservedPendingError) throw error
      const sponsorError = findSponsorRequestError(error)
      if (sponsorError) {
        throw reportedTransactionError(error, sponsorReasonMessage(sponsorError), { surface: 'perps', action: 'commit' })
      }
      const message = getPerpsErrorMessage(error, 'commit')
      debugPerpsCommit('failed', {
        message: error instanceof Error ? error.message : String(error),
        normalizedMessage: message,
      })
      if (
        shouldEnrichCommitFailure(message) &&
        diagnosticClient !== undefined &&
        address !== undefined &&
        diagnosticArgs !== undefined &&
        diagnosticSide !== undefined &&
        diagnosticSizeDelta !== undefined &&
        diagnosticMarginDelta !== undefined
      ) {
        const failureHash = diagnosticHash ?? findTransactionHash(error)
        const enriched = await describeCommitFailure({
          client: diagnosticClient,
          address,
          hash: failureHash,
          intro: failureHash === undefined
            ? 'Commit was not submitted, or the wallet/RPC did not return a transaction hash. No order was created.'
            : 'Commit failed before an order was created, and the RPC did not return a decodable contract error.',
          args: diagnosticArgs,
          isClose,
          side: diagnosticSide,
          sizeDelta: diagnosticSizeDelta,
          marginDelta: diagnosticMarginDelta,
          oraclePrice,
          executionBountyAssets: preparedOrder.executionBountyAssets,
          cancelProtection: preparedOrder.cancelPositionProtection
            ? { book: preparedOrder.cancelPositionProtection.book, protectionId: preparedOrder.cancelPositionProtection.protectionId }
            : undefined,
        })
        const reportSource = enriched.simulationError
          ? Object.assign(new Error(enriched.message, { cause: error }), {
              error: enriched.simulationError,
              ...(failureHash ? { transactionHash: failureHash } : {}),
            })
          : error
        throw reportedTransactionError(
          reportSource,
          enriched.message,
          { surface: 'perps', action: 'commit' }
        )
      }

      throw reportedTransactionError(error, message, { surface: 'perps', action: 'commit' })
    }
  }, [address, invalidatePerpsReads, publicClient, requireCurrentKernelQuote, requireTradingExecution])

  const executeOrder = useCallback(async (_orderId: bigint): Promise<ExecuteOrderResult> => {
    throw new Error(
      'Order finalization is keeper-operated for sponsored Trading Accounts and never asks the owner wallet for native gas.'
    )
  }, [])

  const readOrderLifecycleOutcome = useCallback(async (
    orderId: bigint,
    candidate?: PerpsKeeperExecutionProgress & { observedInclusion?: { blockNumber: bigint; blockHash: Hex } },
  ): Promise<PerpsLifecycleOutcomeSnapshot | undefined> => {
    const client = requireClient(publicClient)
    const sponsored = requireTradingExecution(false)
    const confirmOnInclusion = sponsored.runtime.kernel.readBundledInclusion !== undefined
    if (candidate) {
      if (candidate.orderId !== orderId || !isAddressEqual(candidate.account, sponsored.accountAddress)
        || !isAddressEqual(candidate.orderRouter, sponsored.manifest.orderRouter)
        || !Number.isSafeInteger(candidate.requiredConfirmations) || candidate.requiredConfirmations < 1
        || candidate.requiredConfirmations > 10_000) return undefined
      if (candidate.observedInclusion) {
        const known = await client.getBlock({ blockNumber: candidate.observedInclusion.blockNumber })
        if (known.hash.toLowerCase() !== candidate.observedInclusion.blockHash.toLowerCase()) {
          throw new KeeperExecutionReorgedError(candidate.transactionHash)
        }
      }
      const [transaction, head] = await Promise.all([
        client.getTransactionReceipt({ hash: candidate.transactionHash }),
        client.getBlock({ blockTag: 'latest' }),
      ])
      if (transaction.transactionHash.toLowerCase() !== candidate.transactionHash.toLowerCase()
        || transaction.status !== 'success') return undefined
      const depth = confirmOnInclusion ? 0n : BigInt(candidate.requiredConfirmations)
      const ready = head.number >= transaction.blockNumber + depth
      const [includedResult, terminalResult] = await Promise.allSettled([
        client.getBlock({ blockNumber: transaction.blockNumber }),
        ready ? client.readContract({
          address: sponsored.manifest.orderLifecycleBook, abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
          functionName: 'terminalOutcome', args: [orderId], blockNumber: head.number - depth,
        }) : Promise.resolve(undefined),
      ])
      // A replaced inclusion is authoritative even if the terminal read now
      // returns Pending or fails. Inspect it before handling the other result.
      if (includedResult.status === 'rejected') throw includedResult.reason
      const included = includedResult.value
      if (included.hash.toLowerCase() !== transaction.blockHash.toLowerCase()) {
        throw new KeeperExecutionReorgedError(candidate.transactionHash)
      }
      if (terminalResult.status === 'rejected') throw terminalResult.reason
      const terminal = terminalResult.value
      if (terminal === undefined) return undefined
      if (terminal.status !== PERPS_LIFECYCLE_STATUS.EXECUTED && terminal.status !== PERPS_LIFECYCLE_STATUS.FAILED) return undefined
      const matched = transaction.logs.flatMap(log => {
        if (!isAddressEqual(log.address, sponsored.manifest.orderLifecycleBook)
          || log.transactionHash.toLowerCase() !== transaction.transactionHash.toLowerCase()
          || log.blockHash.toLowerCase() !== transaction.blockHash.toLowerCase()
          || log.blockNumber !== transaction.blockNumber || log.removed || log.topics.length === 0) return []
        try {
          const verified = decodeVerifiedOrderFinalized({
            chainId: BigInt(sponsored.manifest.chainId), book: sponsored.manifest.orderLifecycleBook,
            router: sponsored.manifest.orderRouter, summary: terminal,
            log: { address: log.address, data: log.data, topics: log.topics as [Hex, ...Hex[]] },
          })
          return verified.receipt.orderId === orderId && isAddressEqual(verified.receipt.account, candidate.account)
            && verified.receipt.clientOrderId.toLowerCase() === candidate.clientOrderId.toLowerCase() ? [verified] : []
        } catch { return [] }
      })
      if (matched.length !== 1) return undefined
      const canonical = await client.getBlock({ blockNumber: transaction.blockNumber })
      if (canonical.hash.toLowerCase() !== transaction.blockHash.toLowerCase()) {
        throw new KeeperExecutionReorgedError(candidate.transactionHash)
      }
      const verified = matched[0]
      return { orderId, account: verified.receipt.account, clientOrderId: verified.receipt.clientOrderId,
        status: verified.receipt.status as PerpsLifecycleStatus,
        terminalReason: verified.receipt.reason as PerpsTerminalReason,
        executionMode: verified.receipt.executionMode as PerpsExecutionMode,
        terminalBlock: verified.terminalBlock, terminalTime: verified.terminalTime,
        executionPrice: verified.receipt.executionPrice,
        failedConstraint: verified.receipt.failure.constraint as PerpsFailedConstraint,
        receiptHash: verified.receiptHash, receipt: verified.receipt, transactionHash: transaction.transactionHash,
        transactionBlockNumber: transaction.blockNumber, transactionBlockHash: transaction.blockHash }
    }

    const head = await client.getBlock({ blockTag: confirmOnInclusion ? 'latest' : 'safe' })
    const terminal = await client.readContract({
      address: sponsored.manifest.orderLifecycleBook,
      abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
      functionName: 'terminalOutcome',
      args: [orderId],
      blockNumber: head.number,
    })
    if (terminal.status !== PERPS_LIFECYCLE_STATUS.EXECUTED && terminal.status !== PERPS_LIFECYCLE_STATUS.FAILED) return undefined
    // The V5 book stores the authenticated terminal summary; full economics
    // come from its canonical receipt event, never from an invented RPC tuple.
    const events = await client.getContractEvents({
      address: sponsored.manifest.orderLifecycleBook,
      abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
      eventName: 'OrderFinalized',
      args: { orderId },
      // Public RPC allows 1,000 blocks inclusive; older evidence comes from indexed history.
      fromBlock: head.number > BigInt(PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK) + 999n
        ? head.number - 999n : BigInt(PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK),
      toBlock: head.number,
      strict: true,
    })
    const event = events.find(log => !log.removed && log.args.receiptHash === terminal.receiptHash && log.args.account.toLowerCase() === terminal.account.toLowerCase())
    if (!event) return undefined
    if (confirmOnInclusion) {
      if (event.blockNumber === head.number) {
        const canonicalHead = await client.getBlock({ blockNumber: head.number })
        if (canonicalHead.hash !== head.hash || canonicalHead.hash !== event.blockHash) return undefined
      } else {
        const [canonicalHead, canonicalEvent] = await Promise.all([
          client.getBlock({ blockNumber: head.number }), client.getBlock({ blockNumber: event.blockNumber }),
        ])
        if (canonicalHead.hash !== head.hash || canonicalEvent.hash !== event.blockHash) return undefined
      }
    }
    const verified = decodeVerifiedOrderFinalized({
      chainId: BigInt(sponsored.manifest.chainId), book: sponsored.manifest.orderLifecycleBook,
      router: sponsored.manifest.orderRouter, summary: terminal,
      log: { address: event.address, data: event.data, topics: event.topics },
    })
    const outcome = { ...verified.receipt, terminalBlock: verified.terminalBlock,
      terminalTime: verified.terminalTime, receiptHash: verified.receiptHash,
      failedConstraint: verified.receipt.failure.constraint }
    const status = outcome.status
    if (
      status !== PERPS_LIFECYCLE_STATUS.EXECUTED &&
      status !== PERPS_LIFECYCLE_STATUS.FAILED
    ) {
      return undefined
    }

    return {
      orderId,
      account: outcome.account,
      clientOrderId: outcome.clientOrderId,
      status: status as PerpsLifecycleStatus,
      terminalReason: outcome.reason as PerpsTerminalReason,
      executionMode: outcome.executionMode as PerpsExecutionMode,
      terminalBlock: outcome.terminalBlock,
      terminalTime: outcome.terminalTime,
      executionPrice: outcome.executionPrice,
      failedConstraint: outcome.failedConstraint as PerpsFailedConstraint,
      receiptHash: outcome.receiptHash,
      receipt: verified.receipt,
      transactionHash: event.transactionHash,
      transactionBlockNumber: event.blockNumber,
      transactionBlockHash: event.blockHash,
    }
  }, [publicClient, requireTradingExecution])

  const cleanupExpiredOrder = useCallback(async (
    _orderId: bigint
  ): Promise<CleanupExpiredOrderResult> => {
    throw new Error(
      'Expired-order cleanup is keeper-operated for sponsored Trading Accounts and never submits from the owner wallet.'
    )
  }, [])

  const settleTraderClaim = useCallback(async (reviewGas?: ReviewKernelGas) => {
    try {
      if (!address) {
        throw new Error('Confirm the Plether Trading Account before settling a claim')
      }

      const sponsored = requireTradingExecution()
      const action = buildSettleTraderClaimAction({
        account: sponsored.accountAddress,
        cfdEngine: sponsored.manifest.cfdEngine,
      })
      const result = await executeSponsoredPerpsAction({
        manifest: sponsored.manifest,
        ownerAddress: sponsored.ownerAddress,
        action,
        runtime: sponsored.runtime,
        kernelQuote: await approveKernelAction(sponsored.runtime, action, reviewGas),
      })
      const hash = requireIncludedTransactionHash(result)
      invalidatePerpsReads()
      return hash
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled || error instanceof KernelObservedPendingError) throw error
      const sponsorError = findSponsorRequestError(error)
      if (sponsorError) throw reportedTransactionError(error, sponsorReasonMessage(sponsorError), { surface: 'perps', action: 'settleClaim' })
      throw reportedTransactionError(error, getPerpsErrorMessage(error, 'settleClaim'), { surface: 'perps', action: 'settleClaim' })
    }
  }, [address, approveKernelAction, invalidatePerpsReads, requireTradingExecution])

  const abandonDepositAuthorization = useCallback(() => {
    if (
      !identity.manifest ||
      !identity.ownerAddress ||
      !identity.accountAddress
    ) {
      return
    }
    clearDepositAuthorization({
      chainId: identity.manifest.chainId,
      ownerAddress: identity.ownerAddress,
      accountAddress: identity.accountAddress,
      token: identity.manifest.settlementToken,
    })
  }, [identity.accountAddress, identity.manifest, identity.ownerAddress])

  const managePositionProtection = useCallback(async (input: {
    action: 'create' | 'replace' | 'cancel'
    protectionId?: bigint
    params?: PositionProtectionParams
    onStatus?: (status: SponsoredExecutionStatus) => void
    reviewGas?: ReviewKernelGas
  }) => {
    try {
      const sponsored = requireTradingExecution()
      const client = requireClient(publicClient)
      if (input.action !== 'cancel' && !PROTECTION_RELEASE_ENABLED) throw new Error('TP/SL is not enabled for this release yet')
      if (input.action !== 'cancel' && !sponsored.manifest.kernel.protectionCommitsEnabled) {
        throw new Error('New TP/SL protections are currently unavailable for this Trading Account.')
      }
      await Promise.all([
        verifyPerpsV3DeploymentBindings(client, sponsored.manifest),
        verifyProtectionDeployment(client, sponsored.manifest),
      ])
      const book = sponsored.manifest.positionProtectionBook
      const account = sponsored.accountAddress
      if (input.action !== 'create' && input.protectionId === undefined) throw new Error('Select a protection first')
      if (input.action !== 'cancel' && input.params === undefined) throw new Error('Enter TP/SL triggers first')
      const protectionId = input.protectionId ?? 0n
      const params = input.params ?? { takeProfitTriggerPrice: 0n, stopLossTriggerPrice: 0n, closeLimits: relaxedProtectionCloseLimits() }
      const action = input.action === 'cancel'
        ? buildCancelProtectionAction({ account, book, protectionId })
        : input.action === 'replace'
          ? buildReplaceProtectionAction({ account, book, protectionId, params })
          : buildCreateProtectionAction({ account, book, params })
      const simulation = { account, address: book, abi: PERPS_POSITION_PROTECTION_BOOK_ABI } as const
      if (input.action === 'cancel') {
        await client.simulateContract({ ...simulation, functionName: 'cancelPositionProtection', args: [protectionId] })
      } else if (input.action === 'replace') {
        await client.simulateContract({ ...simulation, functionName: 'replacePositionProtection', args: [protectionId, params] })
      } else {
        await client.simulateContract({ ...simulation, functionName: 'createPositionProtection', args: [params] })
      }
      const result = await executeSponsoredPerpsAction({
        manifest: sponsored.manifest, ownerAddress: sponsored.ownerAddress, runtime: sponsored.runtime, action,
        kernelQuote: await approveKernelAction(sponsored.runtime, action, input.reviewGas),
        protectionIntent: persistProtectionIntent(book, params, input.protectionId),
        onStatus: input.onStatus,
      })
      const eventName = input.action === 'create' ? 'PositionProtectionCreated' : input.action === 'replace' ? 'PositionProtectionReplaced' : 'PositionProtectionCancelled'
      const events = parseEventLogs({ abi: PERPS_POSITION_PROTECTION_BOOK_ABI, eventName, logs: result.receipt.logs.filter(log => isAddressEqual(log.address, book)) })
        .filter(event => isAddressEqual(event.args.account, account) && (input.protectionId === undefined || event.args.protectionId === input.protectionId))
      invalidatePerpsReads()
      if (events.length !== 1) throw new Error('The operation was included but its protection event could not be reconciled. Refresh protections before another submission.')
      return { protectionId: events[0].args.protectionId, hash: result.transactionHash }
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled || error instanceof KernelObservedPendingError) throw error
      const sponsorError = findSponsorRequestError(error)
      throw reportedTransactionError(error, sponsorError ? sponsorReasonMessage(sponsorError) : getPerpsErrorMessage(error, 'protection'), { surface: 'perps', action: 'protection' })
    }
  }, [approveKernelAction, invalidatePerpsReads, publicClient, requireTradingExecution])

  return useMemo(() => ({
    managePositionProtection,
    approveSettlementTokenForMargin,
    fundTradingAccount,
    depositMarginFromOwnerWallet,
    depositMargin,
    refreshAccount: invalidatePerpsReads,
    abandonDepositAuthorization,
    withdrawMargin,
    addPositionMargin,
    prepareOrder,
    commitOrder,
    settleTraderClaim,
    readOrderLifecycleOutcome,
    executeOrder,
    cleanupExpiredOrder,
  }), [
    managePositionProtection,
    approveSettlementTokenForMargin,
    fundTradingAccount,
    depositMarginFromOwnerWallet,
    depositMargin,
    invalidatePerpsReads,
    abandonDepositAuthorization,
    withdrawMargin,
    addPositionMargin,
    prepareOrder,
    commitOrder,
    settleTraderClaim,
    readOrderLifecycleOutcome,
    executeOrder,
    cleanupExpiredOrder,
  ])
}
