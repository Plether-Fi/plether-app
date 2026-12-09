import { observeOnchainBlockClock, refreshDeadlineClock } from '../perps-aa/deadlineClock'
import {
  decodeAbiParameters,
  decodeErrorResult,
  encodeDeployData,
  isAddress,
  isAddressEqual,
  isHex,
  zeroAddress,
  type Address,
  type Hex,
  type PublicClient,
} from 'viem'
import {
  PERPS_CFD_CLOSE_PREVIEW_ABI,
  PERPS_CFD_ENGINE_ABI,
  PERPS_CFD_ENGINE_LENS_ABI,
  PERPS_ORDER_LIFECYCLE_BOOK_ABI,
  PERPS_ORDER_POLICY_EVALUATOR_ABI,
  PERPS_ORDER_ROUTER_ABI,
  PERPS_PLETHER_ORACLE_ABI,
  PERPS_POSITION_PROTECTION_BOOK_ABI,
} from './abis'
import {
  PERPS_ORDER_REVIEW_HELPER_ABI,
  PERPS_ORDER_REVIEW_HELPER_BYTECODE,
  PERPS_ORDER_REVIEW_HELPER_OUTPUT_ABI,
} from './generated/perpsOrderReviewHelper'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_RELEASE as release, PERPS_RELEASE_IS_DEPLOYED } from './perpsAddresses'
import { PERPS_NETWORK_NAME } from './perpsChain'
import {
  derivePerpsExecutionBounds,
  generatePerpsClientOrderId,
  type PerpsExecutionAssessment,
  type PerpsExecutionMode,
  type PerpsOrderReviewSummary,
  type PreparedPerpsOrderV3,
  type PerpsOrderRequestV3,
} from './perpsOrderV3'
import { ORDER_V3_INTENT_TYPEHASH, type PerpsV3ReviewBlock } from './verifyPerpsV3Bindings'
import type { PerpsAaDeploymentManifest } from '../perps-aa/manifest'
import type { PerpsDirection } from '../utils/perps'
import { validateProtectionParams, type PositionProtectionParams } from './positionProtection'
import { getPerpsOpenRevertMessage } from '../utils/perpsErrors'
import { preparationFailure, withPreparationStep } from '../utils/perpsPreparationDiagnostics'

const ZERO_HASH: Hex = `0x${'0'.repeat(64)}`
const UINT32_MAX = 0xffff_ffff
const DEADLINE_CLOCK_MAX_AGE_MS = 15_000

const REVIEW_HELPER_ABI = [
  ...PERPS_ORDER_REVIEW_HELPER_ABI,
  ...PERPS_CFD_ENGINE_LENS_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_POLICY_EVALUATOR_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_CLOSE_PREVIEW_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_ROUTER_ABI.filter(item => item.type === 'error'),
  ...PERPS_CFD_ENGINE_ABI.filter(item => item.type === 'error'),
  ...PERPS_PLETHER_ORACLE_ABI.filter(item => item.type === 'error'),
  ...PERPS_ORDER_LIFECYCLE_BOOK_ABI.filter(item => item.type === 'error'),
  ...PERPS_POSITION_PROTECTION_BOOK_ABI.filter(item => item.type === 'error'),
] as const

const BINDING_LABELS: Record<number, string> = {
  1: 'Router Engine',
  2: 'Router lifecycle Book',
  3: 'Router policy evaluator',
  4: 'Router position-protection Book',
  5: 'Lifecycle Router',
  6: 'Lifecycle Engine',
  7: 'Lifecycle Clearinghouse',
  8: 'Lifecycle HousePool',
  9: 'Engine Clearinghouse',
  10: 'Engine Pool',
  11: 'Public lens Engine',
  12: 'Public lens Router',
  13: 'Public lens HousePool',
  14: 'Position-protection Router',
}

export interface PreparePerpsOrderV3Input {
  account: Address
  direction: PerpsDirection
  side: number
  sizeDelta: bigint
  marginDelta: bigint
  slippagePercent: number
  isClose: boolean
  selectedMaxLeverageBps: number
  clientOrderId?: Hex
  positionProtection?: PositionProtectionParams
  /** Refresh the maximum within selected leverage at the reviewed block. */
  maxSize?: boolean
  /** Reuse a block header already fetched by the caller for single-block overlap. */
  pinnedBlock?: PerpsV3ReviewBlock
  /** Skip standalone commitOrder simulation when the caller immediately simulates
   * the exact Kernel execute(commitOrder) batch (e.g. during gas quoting). */
  skipCommitSimulation?: boolean
  signal?: AbortSignal
}

export interface ReviewedPerpsOrderV3 {
  preparedOrder: PreparedPerpsOrderV3
  reviewSummary: PerpsOrderReviewSummary
}

export class PerpsOrderPositionConflictError extends Error {
  constructor() {
    super(getPerpsOpenRevertMessage(1))
    this.name = 'PerpsOrderPositionConflictError'
  }
}

export class PerpsOrderFundingShortfallError extends Error {
  readonly reviewedOrder: ReviewedPerpsOrderV3
  readonly shortfallAssets: bigint

  constructor(reviewedOrder: ReviewedPerpsOrderV3, shortfallAssets: bigint) {
    super('The reviewed order needs more free margin than the account currently has.')
    this.name = 'PerpsOrderFundingShortfallError'
    this.reviewedOrder = reviewedOrder
    this.shortfallAssets = shortfallAssets
  }
}

export class PerpsOrderReviewError extends Error {
  readonly reviewSummary: PerpsOrderReviewSummary
  readonly reason: 'validation' | 'leverage'

  constructor(reviewSummary: PerpsOrderReviewSummary, cause: unknown, reason: 'validation' | 'leverage' = 'validation') {
    super(cause instanceof Error ? cause.message : 'The reviewed order is invalid', { cause })
    this.name = 'PerpsOrderReviewError'
    this.reviewSummary = reviewSummary
    this.reason = reason
  }
}

function maximum(values: bigint[]): bigint {
  return values.reduce((result, value) => value > result ? value : result, 0n)
}

function validateInput(input: PreparePerpsOrderV3Input): void {
  if (input.sizeDelta <= 0n) throw new Error('Order size must be positive')
  if (input.isClose && input.marginDelta !== 0n) {
    throw new Error('Close orders must use zero margin delta')
  }
  if (input.positionProtection && input.isClose) {
    throw new Error('Protection can only be attached to a fresh open')
  }
  if (
    !input.isClose && (
      !Number.isInteger(input.selectedMaxLeverageBps) ||
      input.selectedMaxLeverageBps <= 0 ||
      input.selectedMaxLeverageBps > UINT32_MAX
    )
  ) {
    throw new Error('Selected maximum leverage is invalid')
  }
}

function requireSameAddress(label: string, actual: Address, expected: Address): void {
  if (!isAddressEqual(actual, expected)) {
    throw new Error(`${label} binding mismatch: expected ${expected}, received ${actual}`)
  }
}

function resolvePinConfig(manifest: PerpsAaDeploymentManifest, input: PreparePerpsOrderV3Input): {
  closePreview: Address
  closePreviewCodeHash: Hex
  protectionBookCodeHash: Hex
  orderRouterCodeHash: Hex
  orderLifecycleBookCodeHash: Hex
} {
  if (!PERPS_RELEASE_IS_DEPLOYED) throw new Error('The perps release is prepared and unavailable.')
  let closePreview: Address = zeroAddress
  let closePreviewCodeHash: Hex = ZERO_HASH
  if (input.isClose) {
    const pin = release.contracts.cfdClosePreview
    if (!pin.address || !isAddress(pin.address) || !pin.runtimeCodeHash) {
      throw preparationFailure(new Error('Close review deployment pins are missing.'), 'deployment_verification')
    }
    if (manifest.chainId !== release.network.chainId) {
      throw preparationFailure(new Error(`Close review requires ${PERPS_NETWORK_NAME}.`), 'deployment_verification')
    }
    requireSameAddress('Close preview Engine', manifest.cfdEngine, PERPS_ARBITRUM_SEPOLIA.cfdEngine)
    requireSameAddress('Close preview Router', manifest.orderRouter, PERPS_ARBITRUM_SEPOLIA.orderRouter)
    requireSameAddress('Close preview execution evaluator', manifest.policyEvaluator, PERPS_ARBITRUM_SEPOLIA.policyEvaluator)
    if (isAddressEqual(pin.address, manifest.policyEvaluator)) {
      throw preparationFailure(new Error('Close review is unavailable: preview aliases the execution evaluator.'), 'deployment_verification')
    }
    closePreview = pin.address
    closePreviewCodeHash = pin.runtimeCodeHash
  }
  let protectionBookCodeHash: Hex = ZERO_HASH
  let orderRouterCodeHash: Hex = ZERO_HASH
  let orderLifecycleBookCodeHash: Hex = ZERO_HASH
  if (input.positionProtection || input.isClose) {
    if (manifest.chainId !== release.network.chainId) {
      throw preparationFailure(new Error(`TP/SL requires the reviewed ${PERPS_NETWORK_NAME} release`), 'deployment_verification')
    }
    const requirePinnedCodeHash = (
      key: 'positionProtectionBook' | 'orderRouter' | 'orderLifecycleBook',
      address: Address,
    ): Hex => {
      const contract = release.contracts[key]
      if (!contract.address || !contract.runtimeCodeHash) {
        throw preparationFailure(new Error('Protection deployment pins are missing.'), 'deployment_verification')
      }
      requireSameAddress(`TP/SL ${key}`, address, contract.address)
      return contract.runtimeCodeHash
    }
    protectionBookCodeHash = requirePinnedCodeHash('positionProtectionBook', manifest.positionProtectionBook)
    orderRouterCodeHash = requirePinnedCodeHash('orderRouter', manifest.orderRouter)
    orderLifecycleBookCodeHash = requirePinnedCodeHash('orderLifecycleBook', manifest.orderLifecycleBook)
  }
  return {
    closePreview,
    closePreviewCodeHash,
    protectionBookCodeHash,
    orderRouterCodeHash,
    orderLifecycleBookCodeHash,
  }
}

function extractRevertData(error: unknown): { errorName?: string; args?: readonly unknown[] } | undefined {
  let current: unknown = error
  for (let depth = 0; depth < 6 && current && typeof current === 'object'; depth += 1) {
    const record = current as {
      data?: Hex | { errorName?: string; args?: readonly unknown[] }
      errorName?: string
      args?: readonly unknown[]
      cause?: unknown
    }
    if (record.data && typeof record.data === 'object' && record.data.errorName) return record.data
    if (typeof record.data === 'string' && isHex(record.data) && record.data.length >= 10) {
      try {
        const decoded = decodeErrorResult({ abi: REVIEW_HELPER_ABI, data: record.data })
        return { errorName: decoded.errorName, args: decoded.args }
      } catch {
        // Not a known ABI custom error; continue walking cause chain.
      }
    }
    if (typeof record.errorName === 'string') return { errorName: record.errorName, args: record.args }
    current = record.cause
  }
  return undefined
}

function mapHelperError(error: unknown, isClose: boolean): unknown {
  const revert = extractRevertData(error)
  if (!revert?.errorName?.startsWith('ReviewHelper__')) return error
  const args = revert.args ?? []
  switch (revert.errorName) {
    case 'ReviewHelper__BindingMismatch': {
      const label = BINDING_LABELS[Number(args[0])] ?? 'Deployment'
      return preparationFailure(
        new Error(`${label} binding mismatch: expected ${String(args[1])}, received ${String(args[2])}`),
        'deployment_verification',
      )
    }
    case 'ReviewHelper__InvalidIntentTypehash':
      return preparationFailure(
        new Error('Lifecycle Book does not implement the V3 signed order interface'),
        'deployment_verification',
      )
    case 'ReviewHelper__InvalidChainId':
      return preparationFailure(
        new Error(isClose ? `Close review requires ${PERPS_NETWORK_NAME}.` : `Order review requires ${PERPS_NETWORK_NAME}.`),
        'deployment_verification',
      )
    case 'ReviewHelper__CodeHashMismatch': {
      const code = Number(args[0])
      if (code === 1) {
        return preparationFailure(
          new Error('Close review is unavailable: preview bytecode does not match the verified deployment.'),
          'deployment_verification',
        )
      }
      const key = code === 2 ? 'positionProtectionBook' : code === 3 ? 'orderRouter' : 'orderLifecycleBook'
      return preparationFailure(
        new Error(`TP/SL ${key} bytecode does not match ${release.release.version ?? 'the reviewed release'}`),
        'deployment_verification',
      )
    }
    case 'ReviewHelper__ConfigHashUnavailable':
      return new Error('The execution configuration hash is unavailable')
    case 'ReviewHelper__ActiveProtectionExists':
      return new Error(
        `Position protection #${String(args[0])} is active. Cancel or finalize it before placing a discretionary order.`
      )
    case 'ReviewHelper__ActiveProtectionTriggered':
      return new Error(
        `Position protection #${String(args[0])} has already triggered a close. Open the TP/SL tab to monitor its progress.`
      )
    case 'ReviewHelper__ActiveProtectionPendingOrders':
      return new Error(
        `Wait for pending orders to finish before closing a position with active TP/SL #${String(args[0])}.`
      )
    case 'ReviewHelper__CloseNoOpenPosition':
      return new Error('There is no open position for this account.')
    case 'ReviewHelper__CloseSideMismatch':
      return new Error('Reduce-only side does not match your current position.')
    case 'ReviewHelper__ActiveProtectionRequiresFullClose':
      return new Error(
        `Position protection #${String(args[0])} is active. Close the full position to remove TP/SL in one transaction, or remove TP/SL first for a partial reduction.`
      )
    case 'ReviewHelper__PendingOrderLimitReached':
      return new Error(
        `This account already has ${String(args[0])} pending orders, which is the current limit.`
      )
    case 'ReviewHelper__PriceUnavailable':
      return new Error('The current PLXY price is unavailable')
    case 'ReviewHelper__InvalidExecutionWindow':
      return new Error('The deployment cannot support the reviewed execution window')
    case 'ReviewHelper__ProtectedOpenHasPosition':
      return new Error('Protected opens require an account with no position')
    case 'ReviewHelper__PositionConflict':
      return preparationFailure(new PerpsOrderPositionConflictError(), 'preflight', 'getPosition')
    case 'ReviewHelper__InsufficientMarginBudget':
      return new Error('Available margin cannot fund an opening order after execution rewards.')
    case 'ReviewHelper__OpenPreviewInvalid':
    case 'ReviewHelper__MaxSizeInvalid':
      return new Error(getPerpsOpenRevertMessage(Number(args[0])))
    case 'ReviewHelper__OpenLeverageExceeded':
      return new Error('Available margin cannot fund this order at the selected leverage. Reduce size or deposit more margin.')
    case 'ReviewHelper__MaxSizeZero':
    case 'ReviewHelper__NoPositiveEquity':
      return new Error('Available margin cannot fund an opening order at the selected leverage.')
    case 'ReviewHelper__CloseReplayExists':
      return new Error(`Close order #${String(args[0])} already exists. Follow its status before preparing another close.`)
    case 'ReviewHelper__CloseInvalidMode':
      return new Error('Close review returned an invalid execution mode.')
    case 'ReviewHelper__CloseReviewChanged':
      return preparationFailure(
        new Error('Close review changed at the reviewed block. Refresh and try again.'),
        'order_assessment',
        'previewClose',
      )
    case 'ReviewHelper__InvalidExecutionMode':
      return new Error('The policy evaluator returned an invalid execution mode')
    case 'ReviewHelper__SearchLimitExceeded':
      return new Error('Maximum size leverage search did not converge')
    default:
      return error
  }
}

export async function reviewPerpsOrderV3(
  client: PublicClient,
  manifest: PerpsAaDeploymentManifest,
  input: PreparePerpsOrderV3Input
): Promise<ReviewedPerpsOrderV3> {
  input.signal?.throwIfAborted()
  validateInput(input)
  const pins = resolvePinConfig(manifest, input)

  // Obtain one coherent block header and ensure the server deadline clock is
  // fresh in parallel. When the readiness poller already observed a fresh
  // clock, refreshDeadlineClock resolves synchronously without a network call.
  // In gateway-offline wallet-paid fallback mode, seed from the verified block timestamp.
  const [block, clockError] = await Promise.all([
    input.pinnedBlock
      ? Promise.resolve(input.pinnedBlock)
      : withPreparationStep('deployment_verification', undefined, () => client.getBlock({ blockTag: 'latest' })),
    refreshDeadlineClock(input.signal, { maxAgeMs: DEADLINE_CLOCK_MAX_AGE_MS }).then(
      () => undefined,
      (error: unknown) => (error instanceof Error ? error : new Error('Server time is unavailable. Refresh the review before approving this order.', { cause: error })),
    ),
  ])
  if (clockError !== undefined) {
    if (manifest.kernel.gatewayUnavailable === true && typeof block.timestamp === 'bigint' && block.timestamp > 0n) {
      if (typeof observeOnchainBlockClock === 'function') {
        observeOnchainBlockClock(block.timestamp)
      }
    } else {
      throw clockError
    }
  }
  input.signal?.throwIfAborted()
  if (block.number > 0xffff_ffff_ffff_ffffn) {
    throw new Error('The reviewed block number cannot fit the V3 order format')
  }

  const clientOrderId = input.clientOrderId ?? generatePerpsClientOrderId()
  const unlimitedSlippage = !Number.isFinite(input.slippagePercent)
  const slippageBps = unlimitedSlippage ? 0n : BigInt(Math.round(input.slippagePercent * 100))
  const targetPriceUp = input.isClose ? input.direction === 'long' : input.direction === 'short'

  const deployData = encodeDeployData({
    abi: PERPS_ORDER_REVIEW_HELPER_ABI,
    bytecode: PERPS_ORDER_REVIEW_HELPER_BYTECODE,
    args: [
      {
        expectedChainId: BigInt(manifest.chainId),
        intentTypehash: ORDER_V3_INTENT_TYPEHASH,
        orderRouter: manifest.orderRouter,
        orderLifecycleBook: manifest.orderLifecycleBook,
        cfdEngine: manifest.cfdEngine,
        marginClearinghouse: manifest.marginClearinghouse,
        housePool: PERPS_ARBITRUM_SEPOLIA.housePool,
        policyEvaluator: manifest.policyEvaluator,
        positionProtectionBook: manifest.positionProtectionBook,
        perpsPublicLens: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        cfdEngineLens: PERPS_ARBITRUM_SEPOLIA.cfdEngineLens,
        pletherOracle: PERPS_ARBITRUM_SEPOLIA.pletherOracle,
        closePreview: pins.closePreview,
        closePreviewCodeHash: pins.closePreviewCodeHash,
        protectionBookCodeHash: pins.protectionBookCodeHash,
        orderRouterCodeHash: pins.orderRouterCodeHash,
        orderLifecycleBookCodeHash: pins.orderLifecycleBookCodeHash,
      },
      {
        account: input.account,
        clientOrderId,
        side: input.side,
        sizeDelta: input.sizeDelta,
        marginDelta: input.marginDelta,
        slippageBps,
        unlimitedSlippage,
        targetPriceUp,
        isClose: input.isClose,
        hasProtection: Boolean(input.positionProtection),
        maxSize: Boolean(input.maxSize),
        selectedMaxLeverageBps: input.isClose ? 0 : input.selectedMaxLeverageBps,
      },
    ],
  })

  let output
  try {
    output = await withPreparationStep('order_assessment', 'reviewOrder', async () => {
      const { data } = await client.call({
        data: deployData,
        blockNumber: block.number,
      })
      if (!data || data === '0x') {
        throw new Error('Order review helper returned empty data')
      }
      const [decoded] = decodeAbiParameters(PERPS_ORDER_REVIEW_HELPER_OUTPUT_ABI, data)
      return decoded
    })
  } catch (error) {
    throw mapHelperError(error, input.isClose)
  }
  input.signal?.throwIfAborted()

  let protection: PreparedPerpsOrderV3['positionProtection']
  if (input.positionProtection) {
    validateProtectionParams(input.positionProtection, input.direction, output.lastMarkPrice, output.capPrice)
    protection = {
      book: manifest.positionProtectionBook,
      params: { ...input.positionProtection },
      triggerBountyAssets: output.protectionTriggerBountyAssets,
      executionBountyAssets: 0n,
    }
  }
  const cancelPositionProtection = output.cancelProtectionId > 0n
    ? {
        book: manifest.positionProtectionBook,
        protectionId: output.cancelProtectionId,
        triggerBountyAssets: output.cancelProtectionTriggerBountyAssets,
        takeProfitTriggerPrice: output.cancelProtectionTakeProfitTriggerPrice,
        stopLossTriggerPrice: output.cancelProtectionStopLossTriggerPrice,
      }
    : undefined

  const finalAssessments = output.finalAssessments as unknown as PerpsExecutionAssessment[]
  const executionMode = output.executionMode as PerpsExecutionMode
  const request: PerpsOrderRequestV3 = {
    clientOrderId,
    side: input.side,
    sizeDelta: output.reviewedSizeDelta,
    marginDelta: output.reviewedMarginDelta,
    targetPrice: output.targetPrice,
    isClose: input.isClose,
    bounds: output.bounds,
  }
  const requiredFundingAssets = input.isClose
    ? 0n
    : output.reviewedMarginDelta +
      output.bounds.maxExecutionBountyAssets +
      (protection ? protection.triggerBountyAssets + protection.executionBountyAssets : 0n)

  const reviewSummary: PerpsOrderReviewSummary = {
    ...(input.isClose ? { commitmentCarryAssets: output.commitmentCarryAssets } : {}),
    requiredMarginAssets: output.reviewedMarginDelta,
    executionBountyAssets: output.executionBountyAssets,
    requiredFundingAssets,
    availableFundingAssets: output.freeBuyingPowerAssets,
    worstPostLeverageBps: maximum(finalAssessments.map((assessment) => assessment.postLeverageBps)),
    reviewedBlockNumber: block.number,
    reviewedBlockHash: block.hash,
    reviewedPrice: output.currentPrice,
    currentAssessment: finalAssessments[0],
  }

  try {
    derivePerpsExecutionBounds({
      submitBy: output.bounds.submitBy,
      executionWindowSeconds: output.executionWindowSeconds,
      expectedConfigHash: output.expectedConfigHash,
      executionBountyAssets: output.executionBountyAssets,
      selectedMaxLeverageBps: UINT32_MAX,
      assessments: finalAssessments,
    })
  } catch (error) {
    throw new PerpsOrderReviewError(reviewSummary, error)
  }
  if (!input.isClose && reviewSummary.worstPostLeverageBps > BigInt(input.selectedMaxLeverageBps)) {
    throw new PerpsOrderReviewError(
      reviewSummary,
      new Error(
        `Highest reviewed leverage is ${(Number(reviewSummary.worstPostLeverageBps) / 10_000).toString()}x, above your selected ${(input.selectedMaxLeverageBps / 10_000).toString()}x limit.`
      ),
      'leverage',
    )
  }

  const preparedOrder: PreparedPerpsOrderV3 = {
    account: input.account,
    manifestVersion: manifest.version,
    orderRouter: manifest.orderRouter,
    orderLifecycleBook: manifest.orderLifecycleBook,
    request,
    executionBountyAssets: output.executionBountyAssets,
    reviewedBlockNumber: block.number,
    reviewedBlockHash: block.hash,
    reviewedPrice: output.currentPrice,
    protection: {
      submitBy: output.bounds.submitBy,
      executionWindowSeconds: output.executionWindowSeconds,
      executionMode,
      executionBountyAssets: output.executionBountyAssets,
    },
    ...(protection ? { positionProtection: protection } : {}),
    ...(cancelPositionProtection ? { cancelPositionProtection } : {}),
    reviewSummary,
  }
  return { preparedOrder, reviewSummary }
}

export async function simulateReviewedPerpsOrderV3(
  client: PublicClient,
  reviewedOrder: ReviewedPerpsOrderV3,
): Promise<void> {
  // Omit gas on read-only eth_call simulations so Arbitrum Nitro skips L1
  // poster calldata gas charging (gasForL1) and enforces its node rpc.gascap.
  const protection = reviewedOrder.preparedOrder.positionProtection
  if (protection) {
    await withPreparationStep('commit_simulation', 'commitOpenOrderWithProtection', () => client.simulateContract({
      account: reviewedOrder.preparedOrder.account,
      address: protection.book,
      abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
      functionName: 'commitOpenOrderWithProtection',
      args: [reviewedOrder.preparedOrder.request, protection.params],
      blockNumber: reviewedOrder.reviewSummary.reviewedBlockNumber,
    }))
    return
  }
  const cancelProtection = reviewedOrder.preparedOrder.cancelPositionProtection
  if (cancelProtection) {
    await withPreparationStep('commit_simulation', 'cancelPositionProtectionAndCommitClose', () => client.simulateContract({
      account: reviewedOrder.preparedOrder.account,
      address: cancelProtection.book,
      abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
      functionName: 'cancelPositionProtectionAndCommitClose',
      args: [cancelProtection.protectionId, reviewedOrder.preparedOrder.request],
      blockNumber: reviewedOrder.reviewSummary.reviewedBlockNumber,
    }))
    return
  }
  await withPreparationStep('commit_simulation', 'commitOrder', () => client.simulateContract({
    account: reviewedOrder.preparedOrder.account,
    address: reviewedOrder.preparedOrder.orderRouter,
    abi: PERPS_ORDER_ROUTER_ABI,
    functionName: 'commitOrder',
    args: [reviewedOrder.preparedOrder.request],
    blockNumber: reviewedOrder.reviewSummary.reviewedBlockNumber,
  }))
}

export async function preparePerpsOrderV3(
  client: PublicClient,
  manifest: PerpsAaDeploymentManifest,
  input: PreparePerpsOrderV3Input
): Promise<PreparedPerpsOrderV3> {
  const reviewedOrder = await withPreparationStep('review_validation', undefined, () => reviewPerpsOrderV3(client, manifest, input))
  if (
    !input.isClose &&
    reviewedOrder.reviewSummary.requiredFundingAssets >
      reviewedOrder.reviewSummary.availableFundingAssets
  ) {
    throw preparationFailure(new PerpsOrderFundingShortfallError(
      reviewedOrder,
      reviewedOrder.reviewSummary.requiredFundingAssets -
        reviewedOrder.reviewSummary.availableFundingAssets
    ), 'funding_check')
  }
  input.signal?.throwIfAborted()
  if (!input.skipCommitSimulation) {
    await simulateReviewedPerpsOrderV3(client, reviewedOrder)
  }
  return reviewedOrder.preparedOrder
}
