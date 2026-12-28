import { getPerpsErrorMessage } from '../utils/perpsErrors'
import { reportedTransactionError } from '../analytics/transactionErrors'
import { useDepositOnConnect } from '../hooks/useDepositOnConnect'
import { useAnimatedHeight } from '../hooks/useAnimatedHeight'
import { useContentTransition } from '../hooks/useContentTransition'
import { useBridgeConfig } from '../hooks/useBridgeConfig'
import {
  getPendingDepositBanner,
  selectDefaultDepositTab,
  usePendingDepositWatcher,
} from '../hooks/usePendingDepositWatcher'
import { lazyWithRetry as lazy } from '../utils/lazyWithRetry'
import { readinessBlocker, readinessMessage, useTradingReadiness } from '../perps-aa/readiness'
import { type CSSProperties, type ReactNode, Suspense, useCallback, useEffect, useId, useLayoutEffect, useMemo, useRef, useState } from 'react'
import type { SponsoredExecutionStatus } from '@plether-fi/perps-aa-client'
import { useChainId, useReadContracts } from 'wagmi'
import { formatUnits, zeroAddress, type Hex } from 'viem'
import { useWalletActions } from '../wallet/useWalletActions'
import { PERPS_CFD_ENGINE_LENS_ABI } from '../contracts/abis'
import { PERPS_DECIMALS } from '../contracts/perpsConstants'
import { PERPS_SETTLEMENT_TOKEN_LABEL, PERPS_ARBITRUM_SEPOLIA, PERPS_ARBITRUM_SEPOLIA_CHAIN_ID } from '../contracts/perpsAddresses'
import { PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import {
  executionModeOracleFrozen,
  PERPS_EXECUTION_MODE_LABELS,
  PERPS_FAILED_CONSTRAINT_LABELS,
  PERPS_LIFECYCLE_STATUS,
  PERPS_TERMINAL_REASON_LABELS,
  type PreparedPerpsOrderV3,
  type PerpsLifecycleOutcomeSnapshot,
} from '../contracts/perpsOrderV3'
import { usePerpsMaxOpenQuote } from '../hooks/usePerpsMaxOpenQuote'
import { usePerpsOpenMargin } from '../hooks/usePerpsOpenMargin'
import { useLiveNowSeconds } from '../hooks/useLiveNowSeconds'
import { openPreviewLeverageBps } from '../contracts/perpsOpenMargin'
import { perpsMaxOpenMarginBudget } from '../contracts/perpsMaxOpen'
import { usePerpsOrderPreparation, orderPreparationKey } from '../hooks/usePerpsOrderPreparation'
import { PerpsReviewFooter } from './PerpsReviewFooter'
import { PerpsGasReview } from './PerpsGasReview'
import { KernelGasReviewCancelled, kernelQuoteIsFresh, useKernelGasApproval, usePerpsGasReview } from '../hooks/usePerpsGasReview'
import { useKernelAttempts } from '../perps-aa/useKernelAttempts'
import { kernelAttemptBlocksFollowUp } from '../perps-aa/kernelOperationJournal'
import { KernelObservedPendingError } from '../perps-aa/errors'
import { perpsReviewChanges } from '../utils/perpsReviewChanges'
import { PerpsOrderFundingShortfallError, PerpsOrderReviewError } from '../contracts/preparePerpsOrderV3'
import type { BasketLatest } from '../api'
import type { PerpsMarketPhase } from '../utils/perpsMarketSchedule'
import type {
  PerpsOrderHistoryRow,
  PerpsPendingOrder,
  PerpsPosition,
} from '../hooks'
import { usePerpsTrading, useSwitchToArbitrumSepolia, waitForPerpsOrderTerminal } from '../hooks'
import type { PerpsKeeperExecutionProgress } from '../hooks/usePerpsHistory'
import { KeeperExecutionReorgedError } from '../utils/keeperExecutionCanonicality'
import { economicsFromVerifiedOrderReceipt } from '../utils/verifiedOrderEconomics'
import { getExplorerTxUrl } from '../utils/explorer'
import {
  getInsightsPositionUrl,
  getInsightsSponsoredOperationUrl,
  getInsightsTradingAccountUrl,
  getInsightsTxUrl,
  getInsightsWalletUrl,
} from '../utils/insights'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import { useSettingsStore } from '../stores/settingsStore'
import { isSepoliaDeployment } from '../utils/deployment'
import {
  findBundlerRequestError,
  usePerpsIdentity,
} from '../perps-aa'
import {
  directionToPerpsSide,
  formatDisplayDxyPrice,
  formatPerpsNumber,
  formatPerpsPositionSize,
  formatSignedPerpsAssets,
  formatPerpsAssets,
  getOpenSlippageOptions,
  getPerpsTargetPrice,
  notionalAssetsToQuantizedSizeDelta,
  notionalAssetsToSizeDelta,
  oraclePriceToDisplayDxyPrice,
  parsePerpsPositionSize,
  parsePerpsAssets,
  perpsSideToDirection,
  quantizedDxyExposureFromContractNotional,
  quantizePerpsPositionSize,
  sizeDeltaToNotionalAssets,
  type PerpsDirection,
  type PerpsOracleFreshness,
} from '../utils/perps'
import { formatQuantityInput, unformatQuantityInput } from '../utils/quantityInput'
import {
  calculateRawBasketOracleConfidenceSpreadPercent,
  formatAdverseConfidenceMultiplier,
  formatAdverseOracleConfidenceSpread,
  formatOracleConfidenceSpreadPercent,
} from '../utils/perpsOracleConfidence'
import {
  perpsChainState,
  perpsConnectedState,
  perpsErrorCategory,
  perpsErrorProperties,
  perpsSizeBucket,
  trackPerpsBridgeEvent,
  trackPerpsButtonClicked,
  trackPerpsMarginLifecycle,
  trackPerpsOrderLifecycle,
  trackPerpsValidationBlocked,
  trackPerpsValidationState,
  type PerpsAnalyticsProperties,
} from '../analytics/perps'
import { getPreparationFailureProperties } from '../utils/perpsPreparationDiagnostics'
import {
  getPerpsCloseInvalidReasonMessage,
  getPerpsOpenRevertMessage,
} from '../utils/perpsErrors'
import { getOpenCapacityUnavailableMessage } from '../utils/perpsTradeTicketMessages'
import { getPerpsOrderFailureContext } from '../utils/perpsOrderFailure'
import { DOCS_LINKS } from '../config/docs'
import { formatLiquidationPrice } from '../utils/perpsRisk'
import { PerpsFinalizationConfetti } from './PerpsFinalizationConfetti'
import { ProtectionInputs, ProtectionPriceSummary } from './ProtectionInputs'
import { EMPTY_PROTECTION_DRAFT, protectionParamsFromInputs, validateProtectionParams, type PositionProtection, type PositionProtectionParams } from '../contracts/positionProtection'
import type { ProtectionConfiguration } from '../hooks/useProtectionConfiguration'
import {
  Alert,
  Button,
  CopyButton,
  INFO_TOOLTIP_PANEL_CLASS_NAME,
  INFO_TOOLTIP_TRIGGER_CLASS_NAME,
  InfoTooltip,
  InsightsLinkButton,
  Input,
  Modal,
  ModalActions,
  ModalDisclosure,
  ModalSection,
  ModalStatusCard,
  SegmentedTabs,
  ModalStepper,
  TokenAmount,
  TokenLabel,
  Tooltip,
  TransactionHashLink,
  type TooltipDocsLink,
} from './ui'
import { PRESET_BUTTON_CLASS, PRESET_BUTTON_SELECTED_CLASS, PRESET_BUTTON_UNSELECTED_CLASS } from './ui/presetButtonStyles'

const PerpsBridgeDepositTab = lazy(() => import('./PerpsBridgeDepositTab').then((module) => ({ default: module.PerpsBridgeDepositTab })))
const PerpsDepositAddressTab = lazy(() => import('./PerpsDepositAddressTab').then((module) => ({ default: module.PerpsDepositAddressTab })))

type Direction = PerpsDirection
export type TradeLifecycleState =
  | 'preview'
  | 'commitPreparing'
  | 'commitPending'
  | 'commitConfirmed'
  | 'revealPending'
  | 'selfExecuteAvailable'
  | 'selfExecutePending'
  | 'selfExecuteFailed'
  | 'executed'
  | 'failed'
type OrderLifecycleStep = 'preview' | 'commit' | 'reveal'
type MarginAction = 'deposit' | 'withdraw'
type MarginActionStatus = 'idle' | 'pending' | 'funding' | 'approving' | 'depositing' | 'failed'
type CleanupStatus = 'idle' | 'pending' | 'failed'
interface PerpsOrderReviewSnapshot {
  preparationKey?: string
  identityKey?: string
  positionProtection?: PositionProtectionParams
  cancelProtectionId?: bigint
  maxSize?: boolean
  direction: Direction
  notionalAssets: bigint
  sizeDelta: bigint
  marginAssets: bigint
  oraclePrice: bigint
  slippagePercent: number
  isClose: boolean
  selectedMaxLeverageBps: number
}

function readMutableRef<T>(ref: { current: T }): T {
  return ref.current
}

interface PreviewRowBase {
  label: string
  value: ReactNode
  tone?: 'default' | 'positive' | 'warning' | 'muted'
}

type PreviewRow = PreviewRowBase & (
  | {
      tooltip?: undefined
      tooltipDocsLink?: never
    }
  | {
      tooltip: ReactNode
      tooltipDocsLink: TooltipDocsLink
    }
)

interface ContractResult {
  status: 'failure' | 'success'
  result?: unknown
  error?: unknown
}

type TradePreviewRequest =
  | {
      kind: 'close'
      account: `0x${string}`
      sizeDelta: bigint
      oraclePrice: bigint
    }
  | {
      kind: 'open'
      account: `0x${string}`
      side: ReturnType<typeof directionToPerpsSide>
      sizeDelta: bigint
      marginDelta: bigint
      oraclePrice: bigint
    }

interface OpenPreviewView {
  valid: boolean
  invalidReason: number
  failureCategory: number
  executionPrice: bigint
  sizeDelta: bigint
  notionalAssets: bigint
  marginDeltaAssets: bigint
  vpiAssets: bigint
  executionFeeAssets: bigint
  tradeCostAssets: bigint
  poolRebatePayoutAssets: bigint
  pendingCarryAssets: bigint
  initialMarginRequirementAssets: bigint
  maintenanceMarginAssets: bigint
  postSize: bigint
  postMarginAssets: bigint
  postEntryPrice: bigint
  postVpiAccrued: bigint
  postUnrealizedPnlAssets: bigint
  postEquityAssets: bigint
  postHealthBps: bigint
  postLiquidatable: boolean
  hasLiquidationPrice: boolean
  liquidationPrice: bigint
}

interface ClosePreviewView {
  valid: boolean
  invalidReason: number
  executionPrice: bigint
  sizeDelta: bigint
  realizedPnlAssets: bigint
  vpiDeltaAssets: bigint
  vpiAssets: bigint
  executionFeeAssets: bigint
  remainingSize: bigint
  remainingMargin: bigint
  frozenSpreadAssets: bigint
  frozenSpreadPaidAssets: bigint
  frozenSpreadWaivedAssets: bigint
}

interface PerpsTradeTicketProps {
  autoDepositOnConnect?: boolean
  initialLifecycleState?: TradeLifecycleState
  initialReviewOpen?: boolean
  initialDirection?: Direction
  initialOrderQuantity?: string
  initialReduceOnly?: boolean
  initialLeverage?: number
  initialMarginAction?: MarginAction
  initialMarginActionAmount?: string
  initialIntradayLeverageConfirmationOpen?: boolean
  initialOrderId?: bigint
  initialCommitTxHash?: string
  initialExecuteTxHash?: string
  /** Static UserOperation hash for deterministic stories and tests. */
  initialUserOperationHash?: string
  /** Static sponsored-operation status for deterministic stories and tests. */
  initialCommitExecutionStatus?: SponsoredExecutionStatus
  /** Static delayed-wallet warning for deterministic stories and tests. */
  initialWalletRequestWarning?: string
  initialFinalExecutionPrice?: bigint
  initialFinalExecutionOraclePrice?: bigint
  initialFinalExecutionOracleFrozen?: boolean
  initialFinalExecutionEconomicsVersion?: number
  /** Static exact VPI evidence for deterministic stories and tests. */
  initialFinalVpiAssets?: bigint
  /** Static committed VPI estimate for deterministic stories and tests. */
  initialCommittedVpiAssets?: bigint
  /** Static committed position VPI balance for deterministic stories and tests. */
  initialCommittedPositionVpiAccrued?: bigint
  /** Static full-close intent for deterministic finalized stories and tests. */
  initialCommittedIsFullClose?: boolean
  initialCommittedSizeDelta?: bigint
  /** Static submitted position side for deterministic finalized stories and tests. */
  initialCommittedDirection?: PerpsDirection
  initialFlowError?: string
  /** Static terminal failure evidence for non-live stories and design review. */
  initialFailedOrder?: PerpsOrderHistoryRow
  /** Static committed display-price limit for deterministic stories and tests. */
  initialCommittedTargetPrice?: number | null
  closePositionRequestId?: number
  currentPositionSide?: Direction
  currentPositionAmount?: string
  enableLiveTrading?: boolean
  showFinalizationProgress?: boolean
  oraclePriceRaw?: bigint
  oraclePublishTime?: number
  oraclePriceDisplay?: string
  latestBasket?: BasketLatest
  adverseConfidenceMultiplierBps?: string
  oracleFrozen?: boolean
  /** Static preview data for non-live stories and design review. Ignored when live trading is enabled. */
  openPreviewFixture?: OpenPreviewView
  /** Static preview data for non-live stories and design review. Ignored when live trading is enabled. */
  closePreviewFixture?: ClosePreviewView
  /** Static validation message for non-live stories and design review. Ignored when live trading is enabled. */
  validationErrorFixture?: string
  /** Static V3 protections for deterministic stories and design review. Ignored when live trading is enabled. */
  executionProtectionsFixture?: PreparedPerpsOrderV3
  oracleFreshness?: PerpsOracleFreshness
  oracleFreshnessTooltip?: string
  availableToTradeRaw?: bigint
  availableToTradeAmount?: string
  settlementBalanceAssetsRaw?: bigint
  positionEquityAssetsRaw?: bigint
  withdrawableAssetsRaw?: bigint
  walletAssetsRaw?: bigint
  ownerWalletAssetsRaw?: bigint
  tradingAccountAssetsRaw?: bigint
  marginAllowanceAssets?: bigint
  accountError?: Error | null
  currentPosition?: PerpsPosition
  pendingOrders?: PerpsPendingOrder[]
  orderHistory?: PerpsOrderHistoryRow[]
  ordersIndexedThroughBlockRaw?: bigint
  pendingOrderCount?: number
  activePositionProtectionId?: bigint
  activePositionProtection?: PositionProtection
  protectionConfiguration?: ProtectionConfiguration
  protectionCapPrice?: bigint
  maxPendingOrders?: bigint
  firstPendingOrderId?: bigint
  firstPendingOrderExpiryTime?: bigint
  longOpenCapacityAssets?: bigint
  shortOpenCapacityAssets?: bigint
  minOpenNotionalAssets?: bigint
  minNewPositionNotionalAssets?: bigint
  maintenanceMarginBps?: bigint
  fadMarginBps?: bigint
  initialMarginBps?: bigint
  executionFeeBps?: bigint
  minOpenSlippageToleranceBps?: bigint
  marketPhase?: PerpsMarketPhase
  marketCurrentDuration?: string
  onAccountRefresh?: () => Promise<unknown>
}

const MOCK_PREVIEW_PRICE = 0.9909
const TRADE_PREVIEW_DEBOUNCE_MS = 150
const PREVIEW_MARKET_REFRESH_INTERVAL_MS = 10_000
const AVAILABLE_TO_TRADE_AMOUNT = '18 420'
const CURRENT_POSITION_AMOUNT = '8 200'
const ORDER_ID = '0x7f21...9c04'
const COMMIT_TX = '0x4a6b9f1e7c2d8a5b3c9012f4e6d7c8b9a0f123456789abcdef0123456788e2'
const EXECUTE_TX = '0xa91d6c4f83b27e10d55a4c0e29f8b6a73219d4e5c8b70af11223344556634bf'

function useDebouncedValue<T>(value: T, delayMs: number): T {
  const [debouncedValue, setDebouncedValue] = useState(value)

  useEffect(() => {
    if (Object.is(value, debouncedValue)) return undefined

    const timeout = globalThis.setTimeout(() => {
      setDebouncedValue(value)
    }, delayMs)

    return () => {
      globalThis.clearTimeout(timeout)
    }
  }, [debouncedValue, delayMs, value])

  return debouncedValue
}
const CLOSE_SLIPPAGE_OPTIONS = [0, 0.05, 0.25, 0.5, 1]
const MIN_OPEN_SLIPPAGE_PERCENT = 0.25
const DEFAULT_LIVE_SLIPPAGE = 0.25
const DEFAULT_ORACLE_FROZEN_SLIPPAGE = 0
const CONNECT_WALLET_ACTION_BUTTON_CLASS = '!border-brand-orange !bg-brand-orange !text-app-bg enabled:hover:!border-content-primary enabled:hover:!bg-content-primary enabled:hover:!shadow-[0_0_16px_-4px_rgba(255,245,249,0.4)]'
const EXECUTION_FEE_BPS = 4
const ASSETS_UNIT = 1_000_000n
const PREVIEW_ASSETS_DECIMALS = 1
const OPEN_BOUNTY_BPS_RAW = 1n
const MIN_OPEN_BOUNTY_ASSETS_RAW = 10_000n
const MAX_OPEN_BOUNTY_ASSETS_RAW = 250_000n
const SUMMARY_CLOSE_DUST_ASSETS_RAW = 10_000n
const ORACLE_PRICE_FRESH_SECONDS = 60
const DEFAULT_LEVERAGE = 10
const DEFAULT_MAX_LEVERAGE = 50
const UNCONSTRAINED_PREVIEW_BUDGET_FLOOR_ASSETS = 10_000_000_000n
const DISCONNECTED_PRESET_SIZES = [
  1_500n * 10n ** 18n,
  5_000n * 10n ** 18n,
  20_000n * 10n ** 18n,
  100_000n * 10n ** 18n,
] as const
const PREVIEW_LOADING_VALUE = 'Loading'
const PREVIEW_UNAVAILABLE_VALUE = 'Unavailable'
const PREVIEW_EMPTY_VALUE = '--'
const COMPACT_PREVIEW_ROW_LABELS = new Set([
  'PLXY Perp price',
  'Order exposure',
  'Required margin',
  'Estimated initial margin',
  'Max slippage',
  'Execution limit',
  'Liquidation price',
  'Estimated fee',
  'Position VPI balance',
  'VPI',
])
const VPI_PRICE_IMPACT_TOOLTIP =
  'Virtual Price Impact (VPI) is the protocol skew adjustment for a trade. It is calculated from trade size, direction, current long/short skew, available pool depth, and the protocol VPI factor. Positive values are a cost; negative values are a rebate.'
const CLOSE_VPI_TOOLTIP =
  'For a close or reduction, positive VPI is paid from the Margin Account and negative VPI is credited to the Margin Account in USDG after the lifetime VPI clamp. A credit is not sent directly to the owner wallet. The preview can change before execution.'
const POSITION_VPI_BALANCE_TOOLTIP =
  'The position\'s signed net VPI over its lifecycle. Net paid VPI can support a future closing credit. A provisional credit has already been added to your USDG balance, remains excluded from risk equity, and may be reconciled on close. Partial-reduction limits are applied automatically to the VPI estimate.'
const ORACLE_CONFIDENCE_SPREAD_TOOLTIP =
  'Execution uses the adverse side of the Pyth confidence range for opens and for live or FAD-only closes. Oracle-frozen voluntary closes/reductions waive that price shift and use the separate frozen close spread instead; confidence-width validation still applies.'
const FROZEN_CLOSE_SPREAD_TOOLTIP =
  'Oracle-frozen closes/reductions use this fixed LP-owned spread instead of the adverse-confidence price shift to protect LPs from price uncertainty. Wait until the market reopens to avoid this spread.'
const DIRECTION_TOOLTIP =
  'LONG USD benefits when the displayed price rises; SHORT USD benefits when it falls. The underlying FX basket moves in the opposite direction.'
const ORDER_EXPOSURE_TOOLTIP =
  'The entered Order quantity valued at the current PLXY Perp price. A full close uses the exact remaining quantity.'
const REQUIRED_MARGIN_TOOLTIP =
  'Includes the collateral needed to keep the worst reviewed execution at or below your selected leverage after fees, charges, price movement, and protocol rounding.'
const ESTIMATED_INITIAL_MARGIN_TOOLTIP =
  'The position margin implied by order notional and selected leverage before final VPI, fees, execution reward, adverse price review, and protocol rounding are applied.'
const EXECUTION_LIMIT_TOOLTIP =
  'The worst oracle execution price you accept. It does not limit VPI, fees, carry, execution rewards, or a frozen-close spread.'
const MAINTENANCE_MARGIN_TOOLTIP =
  'The minimum position equity required to avoid price liquidation. At or below this amount, the entire position can be liquidated.'
const EXECUTION_REWARD_TOOLTIP =
  `${PERPS_SETTLEMENT_TOKEN_LABEL} reserved for whoever finalizes or clears the order. It can still be paid if the order fails or expires.`
const MANUAL_FINALIZATION_TOOLTIP =
  'Unless marked Sponsored, manual finalization requires ETH for network gas and the Pyth update fee.'
const KEEPER_REVEAL_GRACE_MS = 20_000
const KEEPER_REVEAL_PROGRESS_MS = 250
const FINALIZATION_MESSAGE_ROTATE_MS = 4_000
// Keep 5s headroom below CloudFront's 60s origin_read_timeout so long-poll
// expirations return a clean JSON { timedOut: true } instead of a 504.
const ORDER_TERMINAL_WAIT_SECONDS = 55
const ORDER_TERMINAL_RETRY_DELAY_MS = 2_000
const ORDER_EXECUTION_EVIDENCE_POLL_MS = 60_000
const FINALIZATION_LOADING_MESSAGES = [
  {
    title: 'Waiting for verified market data',
    subtitle: 'Using signed oracle data for the order window before settling the trade.',
  },
  {
    title: 'Reducing MEV exposure',
    subtitle: 'Your order was committed before the final settlement price is used.',
  },
  {
    title: 'Limiting value extraction',
    subtitle: 'Settling from committed order parameters instead of a last-second click race.',
  },
  {
    title: 'Checking price limits',
    subtitle: 'Comparing the final market price with your acceptable price.',
  },
  {
    title: 'Confirming settlement conditions',
    subtitle: 'Checking the order is ready, unexpired, and eligible to finalize.',
  },
  {
    title: 'Preparing onchain finalization',
    subtitle: 'Submitting the transaction that settles the committed order.',
  },
  {
    title: 'Verifying the final price',
    subtitle: 'Reading the price that will be recorded for this order.',
  },
  {
    title: 'Checking margin accounting',
    subtitle: 'Calculating margin, fees, and resulting position size together.',
  },
  {
    title: 'Keeping collateral accounting consistent',
    subtitle: 'Matching collateral changes to the new position state.',
  },
  {
    title: 'Verifying solvency after execution',
    subtitle: 'Checking the account remains properly collateralized after settlement.',
  },
  {
    title: 'Checking protocol solvency',
    subtitle: 'Verifying system accounting remains collateral-backed.',
  },
  {
    title: 'Reconciling exposure against collateral',
    subtitle: 'Comparing position exposure against the margin backing it.',
  },
  {
    title: 'Making the button race irrelevant',
    subtitle: 'Automatic finalization gets the first chance before manual action appears.',
  },
] as const
type FinalizationLoadingMessage = (typeof FINALIZATION_LOADING_MESSAGES)[number]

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

function randomFinalizationMessage(currentTitle?: string, shownTitles?: ReadonlySet<string>): FinalizationLoadingMessage {
  const unseenMessages = FINALIZATION_LOADING_MESSAGES.filter((message) => (
    message.title !== currentTitle && !shownTitles?.has(message.title)
  ))
  const fallbackMessages = FINALIZATION_LOADING_MESSAGES.filter((message) => message.title !== currentTitle)
  const messages = unseenMessages.length > 0
    ? unseenMessages
    : fallbackMessages.length > 0
      ? fallbackMessages
      : FINALIZATION_LOADING_MESSAGES

  return messages[Math.floor(Math.random() * messages.length)]
}

function isPythExpiryMessage(message: string): boolean {
  const lowerMessage = message.toLowerCase()
  return (
    lowerMessage.includes('pyth price data expired') ||
    lowerMessage.includes('stale-price error') ||
    lowerMessage.includes('historical pyth update was unavailable') ||
    lowerMessage.includes('historical price data was unavailable') ||
    lowerMessage.includes('router could not use the historical pyth update') ||
    lowerMessage.includes('historical pyth update was rejected') ||
    lowerMessage.includes('historical price data was rejected') ||
    lowerMessage.includes('hermes rate limit reached') ||
    lowerMessage.includes('price data service rate limit reached')
  )
}

function isHermesRateLimitMessage(message: string): boolean {
  const lowerMessage = message.toLowerCase()
  return lowerMessage.includes('hermes rate limit reached') ||
    lowerMessage.includes('price data service rate limit reached')
}

function isHistoricalPythRejectedMessage(message: string): boolean {
  const lowerMessage = message.toLowerCase()
  return lowerMessage.includes('historical pyth update was rejected') ||
    lowerMessage.includes('historical price data was rejected')
}

function isRevealNotReadyMessage(message: string): boolean {
  const lowerMessage = message.toLowerCase()
  return lowerMessage.includes('execution must happen after the commit block') ||
    lowerMessage.includes('reveal is not ready yet') ||
    lowerMessage.includes('order reveal is not ready yet')
}

function isRetryableSelfExecuteMessage(message: string): boolean {
  return isPythExpiryMessage(message) || isRevealNotReadyMessage(message)
}

function isOrderNoLongerPendingMessage(message: string): boolean {
  return message.toLowerCase().includes('no longer pending')
}

function isTerminalOrderFailureMessage(message: string): boolean {
  return message.toLowerCase().startsWith('order failed:')
}

function terminalOrderFailureMessage(order: PerpsOrderHistoryRow): string {
  return `Order failed: ${getPerpsOrderFailureContext(order, {}).explanation}`
}

function lifecycleOutcomeHistoryRow(
  outcome: PerpsLifecycleOutcomeSnapshot
): PerpsOrderHistoryRow {
  const executed = outcome.status === PERPS_LIFECYCLE_STATUS.EXECUTED
  const terminalReason = executed
    ? 'Executed'
    : PERPS_TERMINAL_REASON_LABELS[outcome.terminalReason]
      ?? `Unknown (${outcome.terminalReason.toString()})`
  const failedConstraint = outcome.failedConstraint === 0
    ? undefined
    : PERPS_FAILED_CONSTRAINT_LABELS[outcome.failedConstraint]
      ?? `Unknown (${outcome.failedConstraint.toString()})`

  return {
    orderId: outcome.orderId,
    time: outcome.terminalTime === 0n
      ? '--'
      : new Date(Number(outcome.terminalTime) * 1_000).toLocaleString('en-US'),
    market: 'PLXY Perp',
    side: '--',
    type: 'Order',
    price: outcome.executionPrice === 0n
      ? '--'
      : formatDisplayDxyPrice(outcome.executionPrice),
    size: '--',
    status: executed ? 'Executed' : 'Failed',
    account: outcome.account,
    clientOrderId: outcome.clientOrderId,
    receiptHash: outcome.receiptHash,
    terminalBlockNumberRaw: outcome.transactionBlockNumber ?? outcome.terminalBlock,
    terminalBlockHash: outcome.transactionBlockHash,
    revealTxHash: outcome.transactionHash,
    terminalReason,
    executionMode: PERPS_EXECUTION_MODE_LABELS[outcome.executionMode],
    failedConstraint,
    executionPriceRaw: outcome.executionPrice === 0n
      ? undefined
      : outcome.executionPrice,
    ...(outcome.receipt ? economicsFromVerifiedOrderReceipt(outcome.receipt) : {}),
  }
}

function hasCompleteExecutionEvidence(order: PerpsOrderHistoryRow): boolean {
  if (order.status !== 'Executed') return true

  const executionOracleFrozen =
    order.executionOracleFrozen ?? executionModeOracleFrozen(order.executionMode)
  const executionPrice = order.executionPriceRaw ?? order.activityPriceRaw
  if (
    order.receiptHash === undefined
    || order.executionEconomicsVersion !== 2
    || order.vpiAssetsRaw === undefined
    || executionPrice === undefined
    || executionOracleFrozen === undefined
  ) {
    return false
  }

  if (
    historyOrderIsClose(order) === true &&
    historyPostPositionSize(order) === undefined
  ) {
    return false
  }

  return executionOracleFrozen
    ? order.frozenCloseSpreadAssetsRaw !== undefined
    : order.executionOraclePriceRaw !== undefined
}

function terminalOrderKey(order: PerpsOrderHistoryRow): string {
  return [
    order.orderId.toString(),
    order.status,
    order.clientOrderId.toLowerCase(),
    order.commitTxHash?.toLowerCase() ?? '',
    order.revealTxHash?.toLowerCase() ?? '',
    order.terminalBlockNumberRaw?.toString() ?? '',
  ].join(':')
}

function orderMatchesCommittedIdentity(
  order: PerpsOrderHistoryRow,
  identity: {
    account: string
    clientOrderId: string
    hash?: string
    orderId: bigint
  }
): boolean {
  if (order.orderId !== identity.orderId) return false
  return order.account.toLowerCase() === identity.account.toLowerCase()
    && order.clientOrderId.toLowerCase() === identity.clientOrderId.toLowerCase()
}

const ORDER_LIFECYCLE_STEPS: { id: OrderLifecycleStep; label: string }[] = [
  { id: 'preview', label: 'Preview' },
  { id: 'commit', label: 'Commit' },
  { id: 'reveal', label: 'Finalize' },
]

function parseAmount(value: string): number {
  const parsed = Number(value.replaceAll(',', '').replaceAll(' ', ''))
  return Number.isFinite(parsed) ? parsed : 0
}

function formatPreviewAssetsRaw(value: bigint | undefined): string {
  if (value === undefined) return '--'
  return formatPerpsNumber(Number(value) / Number(ASSETS_UNIT), PREVIEW_ASSETS_DECIMALS, PREVIEW_ASSETS_DECIMALS)
}

function formatAssetsRaw(value: bigint | undefined): ReactNode {
  return <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPreviewAssetsRaw(value)} />
}

function formatOrderQuantity(value: bigint | undefined): ReactNode {
  return <TokenAmount amount={formatPerpsPositionSize(value)} token="PLXY" />
}

function orderDetailRows(
  orderDxyExposureAssets: bigint | undefined,
  orderSizeDelta: bigint | undefined
): PreviewRow[] {
  return [
    {
      label: 'Order quantity',
      value: formatOrderQuantity(orderSizeDelta),
    },
    {
      label: 'Order exposure',
      value: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(orderDxyExposureAssets)} />,
      tooltip: ORDER_EXPOSURE_TOOLTIP,
      tooltipDocsLink: DOCS_LINKS.orderExposure,
    },
  ]
}

function formatTradeVpi(
  value: bigint | undefined,
  phase: 'estimate' | 'final',
  fallback: ReactNode = 'Unavailable',
  fallbackTone?: PreviewRow['tone']
): Pick<PreviewRow, 'value' | 'tone'> {
  if (value === undefined) return { value: fallback, tone: fallbackTone }
  if (value === 0n) return { value: 'No VPI' }

  const isCredit = value < 0n
  const absolute = isCredit ? -value : value
  const action = isCredit
    ? phase === 'estimate' ? 'Credit' : 'Credited'
    : phase === 'estimate' ? 'Pay' : 'Paid'
  const formattedAmount = formatPreviewAssetsRaw(absolute)

  return {
    value: (
      <span
        aria-label={`${action} ${formattedAmount} ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
        className="inline-flex items-baseline justify-end gap-1.5 whitespace-nowrap"
      >
        <span>{action}</span>
        <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formattedAmount} />
      </span>
    ),
    tone: isCredit ? 'positive' : 'warning',
  }
}

function formatVpiBalance(
  value: bigint | undefined,
  fallback: ReactNode = 'Unavailable',
  fallbackTone?: PreviewRow['tone']
): Pick<PreviewRow, 'value' | 'tone'> {
  if (value === undefined) return { value: fallback, tone: fallbackTone }
  if (value === 0n) return { value: 'No VPI balance' }

  const isProvisionalCredit = value < 0n
  const absolute = isProvisionalCredit ? -value : value
  const status = isProvisionalCredit ? 'Provisional credit' : 'Net paid'
  const compactStatus = isProvisionalCredit ? 'Credit' : 'Paid'
  const formattedAmount = formatPreviewAssetsRaw(absolute)

  return {
    value: (
      <span
        aria-label={`${status} ${formattedAmount} ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
        className="inline-flex items-baseline justify-end gap-1.5 whitespace-nowrap"
      >
        <span>{compactStatus}</span>
        <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formattedAmount} />
      </span>
    ),
    tone: isProvisionalCredit ? 'positive' : 'warning',
  }
}

function historyOrderIsClose(order: PerpsOrderHistoryRow | undefined): boolean | undefined {
  if (order === undefined) return undefined
  if (order.type === 'Close') return true
  if (order.type === 'Open') return false
  return undefined
}

function historyOrderDirection(order: PerpsOrderHistoryRow | undefined): PerpsDirection | undefined {
  return order?.side === 'Long' ? 'long' : order?.side === 'Short' ? 'short' : undefined
}

function historyPostPositionSize(order: PerpsOrderHistoryRow | undefined): bigint | undefined {
  if (order?.status !== 'Executed') return undefined
  const value = order.receiptEconomics?.postPositionSize
  if (value === undefined) return undefined
  try {
    return BigInt(value)
  } catch {
    return undefined
  }
}

function assetsRawToNumber(value: bigint | undefined): number {
  if (value === undefined) return 0
  return Number(value) / Number(ASSETS_UNIT)
}

function readResult(data: readonly ContractResult[] | undefined, index: number): unknown {
  const item = data?.[index]
  if (item?.status !== 'success') return undefined
  return item.result
}

function readFailure(data: readonly ContractResult[] | undefined, index: number): unknown {
  const item = data?.[index]
  if (item?.status !== 'failure') return undefined
  return item.error ?? true
}

function tupleValue(value: unknown, index: number, key: string): unknown {
  if (value && typeof value === 'object' && key in value) {
    return (value as Record<string, unknown>)[key]
  }

  if (Array.isArray(value)) return value[index]
  return undefined
}

function tupleBigInt(value: unknown, index: number, key: string): bigint {
  const raw = tupleValue(value, index, key)
  if (typeof raw === 'bigint') return raw
  if (typeof raw === 'number') return BigInt(raw)
  if (typeof raw === 'string') return BigInt(raw)
  return 0n
}

function parseOpenPreview(value: unknown): OpenPreviewView | undefined {
  if (!value) return undefined

  return {
    valid: Boolean(tupleValue(value, 0, 'valid')),
    invalidReason: Number(tupleValue(value, 1, 'invalidReason') ?? 0),
    failureCategory: Number(tupleValue(value, 2, 'failureCategory') ?? 0),
    executionPrice: tupleBigInt(value, 3, 'executionPrice'),
    sizeDelta: tupleBigInt(value, 4, 'sizeDelta'),
    notionalAssets: tupleBigInt(value, 5, 'notionalAssets'),
    marginDeltaAssets: tupleBigInt(value, 6, 'marginDeltaAssets'),
    vpiAssets: tupleBigInt(value, 7, 'vpiAssets'),
    executionFeeAssets: tupleBigInt(value, 8, 'executionFeeAssets'),
    tradeCostAssets: tupleBigInt(value, 9, 'tradeCostAssets'),
    poolRebatePayoutAssets: tupleBigInt(value, 10, 'poolRebatePayoutAssets'),
    pendingCarryAssets: tupleBigInt(value, 11, 'pendingCarryAssets'),
    initialMarginRequirementAssets: tupleBigInt(value, 12, 'initialMarginRequirementAssets'),
    maintenanceMarginAssets: tupleBigInt(value, 13, 'maintenanceMarginAssets'),
    postSize: tupleBigInt(value, 14, 'postSize'),
    postMarginAssets: tupleBigInt(value, 15, 'postMarginAssets'),
    postEntryPrice: tupleBigInt(value, 16, 'postEntryPrice'),
    postVpiAccrued: tupleBigInt(value, 17, 'postVpiAccrued'),
    postUnrealizedPnlAssets: tupleBigInt(value, 18, 'postUnrealizedPnlAssets'),
    postEquityAssets: tupleBigInt(value, 19, 'postEquityAssets'),
    postHealthBps: tupleBigInt(value, 20, 'postHealthBps'),
    postLiquidatable: Boolean(tupleValue(value, 21, 'postLiquidatable')),
    hasLiquidationPrice: Boolean(tupleValue(value, 22, 'hasLiquidationPrice')),
    liquidationPrice: tupleBigInt(value, 23, 'liquidationPrice'),
  }
}

function parseClosePreview(value: unknown): ClosePreviewView | undefined {
  if (!value) return undefined

  return {
    valid: Boolean(tupleValue(value, 0, 'valid')),
    invalidReason: Number(tupleValue(value, 1, 'invalidReason') ?? 0),
    executionPrice: tupleBigInt(value, 2, 'executionPrice'),
    sizeDelta: tupleBigInt(value, 3, 'sizeDelta'),
    realizedPnlAssets: tupleBigInt(value, 4, 'realizedPnlAssets'),
    vpiDeltaAssets: tupleBigInt(value, 5, 'vpiDeltaAssets'),
    vpiAssets: tupleBigInt(value, 6, 'vpiAssets'),
    executionFeeAssets: tupleBigInt(value, 7, 'executionFeeAssets'),
    remainingSize: tupleBigInt(value, 14, 'remainingSize'),
    remainingMargin: tupleBigInt(value, 15, 'remainingMargin'),
    frozenSpreadAssets: tupleBigInt(value, 20, 'frozenSpreadAssets'),
    frozenSpreadPaidAssets: tupleBigInt(value, 21, 'frozenSpreadPaidAssets'),
    frozenSpreadWaivedAssets: tupleBigInt(value, 22, 'frozenSpreadWaivedAssets'),
  }
}

function formatPercent(value: number): string {
  if (value === 0) return 'Exact'
  if (!Number.isFinite(value)) return 'Infinity'

  return `${value.toLocaleString('en-US', {
    maximumFractionDigits: 3,
    minimumFractionDigits: 0,
  })}%`
}

function formatLeverage(value: number): string {
  return `${value.toString()}x`
}

function formatLeverageRaw(notionalAssets: bigint | undefined, marginAssets: bigint | undefined): string {
  if (notionalAssets === undefined || marginAssets === undefined || marginAssets <= 0n) return '--'
  return `${formatPerpsNumber(Number(notionalAssets) / Number(marginAssets), 2)}x`
}

function formatLeverageBps(leverageBps: bigint | undefined): string {
  if (leverageBps === undefined || leverageBps <= 0n) return '--'
  return `${formatPerpsNumber(Number(leverageBps) / 10_000, leverageBps % 100n === 0n ? 2 : 4)}x`
}

function formatBpsPercent(value: bigint | undefined): string {
  if (value === undefined) return 'Unavailable'
  return formatPercent(Number(value) / 100)
}

function formatDuration(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds <= 0) return 'now'

  const days = Math.floor(seconds / 86_400)
  const hours = Math.floor((seconds % 86_400) / 3_600)
  const minutes = Math.floor((seconds % 3_600) / 60)
  const remainingSeconds = seconds % 60
  const parts = [
    days > 0 ? `${days.toString()}d` : '',
    hours > 0 ? `${hours.toString()}h` : '',
    minutes > 0 ? `${minutes.toString()}m` : '',
    days === 0 && hours === 0 ? `${remainingSeconds.toString()}s` : '',
  ].filter(Boolean)

  return parts.join(' ')
}

function clampBigInt(value: bigint, min: bigint, max: bigint): bigint {
  if (value < min) return min
  if (value > max) return max
  return value
}

function minBigInt(a: bigint, b: bigint): bigint {
  return a < b ? a : b
}

function maxBigInt(a: bigint, b: bigint): bigint {
  return a > b ? a : b
}

function estimateOpenBountyAssetsRaw(notionalAssets: bigint): bigint {
  if (notionalAssets <= 0n) return 0n
  const rawBounty = (notionalAssets * OPEN_BOUNTY_BPS_RAW) / 10_000n
  return clampBigInt(rawBounty, MIN_OPEN_BOUNTY_ASSETS_RAW, MAX_OPEN_BOUNTY_ASSETS_RAW)
}

function executionFeeAssetsRaw(notionalAssets: bigint, executionFeeBps: bigint): bigint {
  if (notionalAssets <= 0n || executionFeeBps <= 0n) return 0n
  return (notionalAssets * executionFeeBps) / 10_000n
}

function leverageBoundaryFromMarginBps(marginBps: bigint | undefined): number | undefined {
  if (marginBps === undefined || marginBps <= 0n) return undefined

  const cap = Number(10_000n / marginBps)
  if (!Number.isFinite(cap) || cap <= 0) return undefined

  return cap
}

function estimatedEntryMaxLeverage({
  maintenanceMarginBps,
  initialMarginBps,
}: {
  maintenanceMarginBps: bigint | undefined
  initialMarginBps: bigint | undefined
}): number | undefined {
  if (
    maintenanceMarginBps === undefined ||
    maintenanceMarginBps <= 0n ||
    initialMarginBps === undefined ||
    initialMarginBps <= 0n
  ) return undefined

  return leverageBoundaryFromMarginBps(maxBigInt(maintenanceMarginBps, initialMarginBps))
}

function directionLabel(direction: Direction): string {
  return direction === 'long' ? 'Long PLXY Perp' : 'Short PLXY Perp'
}

function OrderSummaryRawAmount({ value }: { value: bigint }) {
  return <span className="break-words sm:whitespace-nowrap">{formatPerpsAssets(value)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span>
}

function formatOptionalPrice(value: number | null | undefined): string {
  if (value === null) return 'Market'
  if (value === undefined || !Number.isFinite(value)) return '--'
  return value.toFixed(4)
}

function formatOracleAge(ageSeconds: number): string {
  if (!Number.isFinite(ageSeconds) || ageSeconds < 0) return 'unknown age'
  if (ageSeconds < 60) return `${ageSeconds.toString()}s ago`

  const minutes = Math.floor(ageSeconds / 60)
  const seconds = ageSeconds % 60
  if (minutes < 60) return seconds > 0 ? `${minutes.toString()}m ${seconds.toString()}s ago` : `${minutes.toString()}m ago`

  const hours = Math.floor(minutes / 60)
  const remainingMinutes = minutes % 60
  if (hours < 24) return remainingMinutes > 0 ? `${hours.toString()}h ${remainingMinutes.toString()}m ago` : `${hours.toString()}h ago`

  const days = Math.floor(hours / 24)
  const remainingHours = hours % 24
  return remainingHours > 0 ? `${days.toString()}d ${remainingHours.toString()}h ago` : `${days.toString()}d ago`
}

function DxyPricePreviewValue({
  value,
  publishTime,
  freshness: freshnessOverride,
  freshnessTooltip: freshnessTooltipOverride,
}: {
  value: ReactNode
  publishTime?: number
  freshness?: PerpsOracleFreshness
  freshnessTooltip?: string
}) {
  const needsLiveAge = publishTime !== undefined && (freshnessTooltipOverride === undefined || freshnessOverride === undefined)
  const liveNowSeconds = useLiveNowSeconds(5_000, needsLiveAge)

  const ageSeconds = publishTime === undefined ? undefined : Math.max(0, liveNowSeconds - publishTime)
  const inferredFreshness = ageSeconds === undefined ? undefined : ageSeconds <= ORACLE_PRICE_FRESH_SECONDS ? 'fresh' : 'stale'
  const freshness = freshnessOverride ?? inferredFreshness
  const dotClass = freshness === 'fresh'
    ? 'bg-positive'
    : freshness === 'market-closed'
      ? 'bg-warning'
      : freshness === 'stale'
        ? 'bg-brand-orange'
        : 'bg-[#FFAB96]'
  const freshnessTooltip = freshnessTooltipOverride ?? (
    freshness === 'checking'
      ? 'checking backend for a fresh update'
      : ageSeconds === undefined ? undefined : `updated ${formatOracleAge(ageSeconds)}`
  )

  return (
    <span className="inline-flex min-h-6 max-w-full flex-wrap items-center justify-end gap-2">
      {freshness && freshnessTooltip ? (
        <Tooltip title="PLXY Perp price" content={freshnessTooltip} position="top" className={INFO_TOOLTIP_PANEL_CLASS_NAME}>
          <span
            role="img"
            aria-label={`PLXY Perp price ${freshness}`}
            className={`h-2 w-2 shrink-0 rounded-full ${dotClass}`}
            tabIndex={0}
          />
        </Tooltip>
      ) : null}
      <span>{value}</span>
    </span>
  )
}

function displayDxyPriceNumber(rawOraclePrice: bigint | undefined): number | undefined {
  const formatted = formatDisplayDxyPrice(rawOraclePrice)
  if (formatted === '--') return undefined
  const value = Number(formatted.replaceAll(' ', ''))
  return Number.isFinite(value) ? value : undefined
}

function absBigInt(value: bigint): bigint {
  return value < 0n ? -value : value
}

function formatConfidenceSpread(value: bigint | undefined, midpointPrice: bigint | undefined): string {
  if (value === undefined || midpointPrice === undefined || midpointPrice <= 0n) return 'Unavailable'
  if (value === 0n) return '0.0000%'
  const percent = (Number(value) / Number(midpointPrice)) * 100
  if (!Number.isFinite(percent)) return 'Unavailable'
  return `~${formatPerpsNumber(percent, 4, 4)}%`
}

function dxyExposureToSizeDelta(dxyExposureAssets: bigint, rawOraclePrice: bigint | undefined): bigint | undefined {
  const displayDxyPrice = oraclePriceToDisplayDxyPrice(rawOraclePrice)
  if (displayDxyPrice === undefined || displayDxyPrice <= 0n) return undefined
  return notionalAssetsToSizeDelta(dxyExposureAssets, displayDxyPrice)
}

function TxHashActions({ hash }: { hash: string }) {
  return (
    <TransactionHashLink
      hash={hash}
      href={getExplorerTxUrl(PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, hash)}
      ariaLabel="Open tx on Plether Insights"
      size="md"
      tone="primary"
      className="justify-end"
    />
  )
}

function CopyableValue({
  ariaLabel,
  value,
}: {
  ariaLabel: string
  value: string
}) {
  return (
    <span className="inline-flex min-w-0 max-w-full items-center justify-end gap-1.5">
      <span className="min-w-0 truncate" title={value}>{value}</span>
      <CopyButton value={value} ariaLabel={ariaLabel} size="xs" />
    </span>
  )
}

function UserOperationHashActions({
  hash,
  accountAddress,
  mode,
}: {
  hash: string
  accountAddress?: string
  mode?: 'sponsored' | 'eth'
}) {
  const explorerUrl = mode === 'eth' && accountAddress
    ? getInsightsTradingAccountUrl(accountAddress, { op: hash })
    : getInsightsSponsoredOperationUrl(hash)

  return (
    <TransactionHashLink
      hash={hash}
      href={explorerUrl}
      ariaLabel="Open UserOperation on Plether Insights"
      copyAriaLabel="Copy UserOperation hash"
      size="md"
      tone="primary"
      className="justify-end"
    />
  )
}

function previewToneClass(tone: PreviewRow['tone']): string {
  if (tone === 'positive') return 'text-positive'
  if (tone === 'warning') return 'text-brand-peach'
  if (tone === 'muted') return 'text-content-secondary'
  return 'text-content-primary'
}

function PreviewRows({
  rows,
  onSlippageClick,
  slippageConfig,
}: {
  rows: PreviewRow[]
  onSlippageClick?: () => void
  slippageConfig?: ReactNode
}) {
  const slippageValueId = useId()
  return (
    <dl className="space-y-2">
      {rows.map((row) => {
        if (row.label === 'Max slippage' && onSlippageClick) {
          return (
            <div key={row.label} className="grid text-sm text-[#FFAB96] transition-colors hover:text-content-primary">
              <dt className="col-start-1 row-start-1">
                <button
                  type="button"
                  aria-expanded={Boolean(slippageConfig)}
                  aria-describedby={slippageValueId}
                  className="group flex min-h-6 w-full items-start text-left"
                  onClick={onSlippageClick}
                >
                  <span className="button-underline-label">{row.label}</span>
                </button>
              </dt>
              <dd id={slippageValueId} className="pointer-events-none col-start-1 row-start-1 flex min-h-6 items-center justify-end whitespace-nowrap font-normal">
                {row.value}
              </dd>
              {slippageConfig ? <dd>{slippageConfig}</dd> : null}
            </div>
          )
        }

        return (
          <div key={row.label} className="flex min-h-6 min-w-0 flex-nowrap items-start justify-between gap-x-3 text-sm">
            <dt className="inline-flex min-w-0 items-center gap-1.5 text-content-secondary">
              <span className="min-w-0 overflow-hidden text-ellipsis whitespace-nowrap" title={row.label}>
                {row.label}
              </span>
              {row.tooltip ? (
                <Tooltip
                  title={row.label}
                  content={row.tooltip}
                  position="bottom-end"
                  className={INFO_TOOLTIP_PANEL_CLASS_NAME}
                  docsLink={row.tooltipDocsLink}
                >
                  <span
                    role="img"
                    aria-label={`${row.label} info`}
                    className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}
                    tabIndex={0}
                  >
                    i
                  </span>
                </Tooltip>
              ) : null}
            </dt>
            <dd className={`ml-auto flex min-h-6 shrink-0 items-center justify-end whitespace-nowrap text-right font-normal ${previewToneClass(row.tone)}`}>{row.value}</dd>
          </div>
        )
      })}
    </dl>
  )
}

function lifecycleStep(state: TradeLifecycleState): OrderLifecycleStep {
  if (state === 'preview') return 'preview'
  if (state === 'commitPreparing' || state === 'commitPending' || state === 'commitConfirmed' || state === 'failed') return 'commit'
  return 'reveal'
}

function oppositeDirection(direction: Direction): Direction {
  return direction === 'long' ? 'short' : 'long'
}

function buildOrderSummary({
  currentPositionSide,
  currentPositionDxyExposureAssets,
  direction,
  isReduceOnly,
  leverage,
  dxyExposureAssets,
}: {
  currentPositionSide: Direction
  currentPositionDxyExposureAssets: bigint
  direction: Direction
  isReduceOnly: boolean
  leverage: number
  dxyExposureAssets: bigint
}): ReactNode {
  const orderAmount = <OrderSummaryRawAmount value={dxyExposureAssets} />
  const selectedDirection = directionLabel(direction)
  const currentDirection = directionLabel(currentPositionSide)
  const remainingPositionDxyExposureAssets = currentPositionDxyExposureAssets > dxyExposureAssets
    ? currentPositionDxyExposureAssets - dxyExposureAssets
    : 0n
  const isFullClose = currentPositionDxyExposureAssets > 0n && remainingPositionDxyExposureAssets <= SUMMARY_CLOSE_DUST_ASSETS_RAW

  if (currentPositionDxyExposureAssets <= 0n) {
    if (isReduceOnly) {
      return <>You are submitting a reduce-only {selectedDirection} order with {orderAmount} PLXY Perp exposure.</>
    }
    return <>You are opening a {selectedDirection} position with {orderAmount} PLXY Perp exposure at up to {formatLeverage(leverage)} leverage.</>
  }

  if (isReduceOnly) {
    if (isFullClose) return <>You are closing your {currentDirection} position.</>
    return <>You are reducing your {currentDirection} exposure by {orderAmount} to <OrderSummaryRawAmount value={remainingPositionDxyExposureAssets} />.</>
  }

  if (direction === currentPositionSide) {
    return <>You are increasing your {selectedDirection} exposure by {orderAmount} to <OrderSummaryRawAmount value={currentPositionDxyExposureAssets + dxyExposureAssets} />.</>
  }

  if (!isFullClose && dxyExposureAssets < currentPositionDxyExposureAssets) {
    return <>You are reducing your {currentDirection} exposure by {orderAmount} to <OrderSummaryRawAmount value={remainingPositionDxyExposureAssets} />.</>
  }

  if (isFullClose) {
    return <>You are closing your {currentDirection} position.</>
  }

  return <>You are closing your {currentDirection} position and opening a {directionLabel(oppositeDirection(currentPositionSide))} position with <OrderSummaryRawAmount value={dxyExposureAssets - currentPositionDxyExposureAssets} /> PLXY Perp exposure.</>
}

function OrderLifecycleSteps({
  currentStep,
}: {
  currentStep: OrderLifecycleStep
}) {
  return <ModalStepper steps={ORDER_LIFECYCLE_STEPS} currentStepId={currentStep} />
}

function PendingStateCard({
  title,
  description,
  progressPercent,
  showAnimatedDots = false,
}: {
  title: string
  description: ReactNode
  progressPercent?: number
  showAnimatedDots?: boolean
}) {
  const descriptionKey = typeof description === 'string' || typeof description === 'number'
    ? String(description)
    : title

  return (
    <ModalStatusCard
      tone="pending"
      progressPercent={progressPercent}
      progressLabel="Price finalization progress"
      className="min-h-52"
      title={
        <div className="flex min-h-[5.25rem] max-w-full items-center justify-center sm:min-h-14">
          <AnimatedLineSwap
            contentKey={title}
            suffix={showAnimatedDots ? <AnimatedTitleDots /> : null}
            className="min-w-0 max-w-full text-center"
          >
            {title}
          </AnimatedLineSwap>
        </div>
      }
      description={
        <div className="mx-auto flex min-h-[4.5rem] max-w-md items-start justify-center sm:min-h-12">
          <AnimatedLineSwap contentKey={descriptionKey} delayMs={180} className="max-w-full text-center">
            {description}
          </AnimatedLineSwap>
        </div>
      }
    />
  )
}

type LineSwapPhase = 'idle' | 'running'

const LINE_SWAP_TRANSITION_MS = 1_200

function AnimatedLineSwap({
  contentKey,
  children,
  delayMs = 0,
  suffix,
  className = '',
}: {
  contentKey: string
  children: ReactNode
  delayMs?: number
  suffix?: ReactNode
  className?: string
}) {
  const [displayedContent, setDisplayedContent] = useState<{
    key: string
    targetKey?: string
    current: ReactNode
    outgoing?: ReactNode
    phase: LineSwapPhase
  }>(() => ({
    key: contentKey,
    current: children,
    phase: 'idle',
  }))

  useEffect(() => {
    if (displayedContent.key === contentKey) return undefined

    const prefersReducedMotion = typeof window.matchMedia === 'function' &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches

    let startTimeout: number | undefined
    let endTimeout: number | undefined

    if (prefersReducedMotion) {
      startTimeout = window.setTimeout(() => {
        setDisplayedContent({
          key: contentKey,
          current: children,
          phase: 'idle',
        })
      }, 0)
    } else {
      startTimeout = window.setTimeout(() => {
        setDisplayedContent((current) => ({
          key: current.key,
          targetKey: contentKey,
          current: children,
          outgoing: current.current,
          phase: 'running',
        }))

        endTimeout = window.setTimeout(() => {
          setDisplayedContent((current) => (
            current.targetKey === contentKey
              ? { key: contentKey, current: current.current, phase: 'idle' }
              : current
          ))
        }, delayMs + LINE_SWAP_TRANSITION_MS)
      }, 0)
    }

    return () => {
      window.clearTimeout(startTimeout)
      if (endTimeout !== undefined) {
        window.clearTimeout(endTimeout)
      }
    }
  }, [children, contentKey, delayMs, displayedContent.key])

  const animationDelayStyle: CSSProperties = { animationDelay: `${delayMs.toString()}ms` }

  return (
    <span className={`relative block overflow-hidden ${className}`}>
      {displayedContent.outgoing === undefined ? null : (
        <span
          className="perps-line-swap-out absolute inset-x-0 top-0 block transform-gpu motion-reduce:hidden"
          style={animationDelayStyle}
          aria-hidden="true"
        >
          {displayedContent.outgoing}
        </span>
      )}
      <span
        className={displayedContent.phase === 'running' ? 'perps-line-swap-in relative block transform-gpu' : 'relative block transform-gpu'}
        style={displayedContent.phase === 'running' ? animationDelayStyle : undefined}
      >
        <LineSwapContentWithSuffix content={displayedContent.current} suffix={suffix} />
      </span>
    </span>
  )
}

function LineSwapContentWithSuffix({ content, suffix }: { content: ReactNode; suffix?: ReactNode }) {
  if (suffix === undefined || suffix === null) return <>{content}</>
  if (typeof content !== 'string') {
    return (
      <>
        {content}
        {'\u2060'}
        {suffix}
      </>
    )
  }

  return (
    <>
      <span>{content}</span>
      {'\u2060'}
      {suffix}
    </>
  )
}

function AnimatedTitleDots() {
  const [dotCount, setDotCount] = useState(0)

  useEffect(() => {
    const interval = window.setInterval(() => {
      setDotCount((current) => current === 3 ? 0 : current + 1)
    }, 1_000)

    return () => {
      window.clearInterval(interval)
    }
  }, [])

  return (
    <span className="ml-0.5 inline-block w-4 text-left" aria-hidden="true">
      {'.'.repeat(dotCount)}
    </span>
  )
}

function SuccessStateCard({
  title,
  description,
  celebrate = false,
}: {
  title: string
  description: string
  celebrate?: boolean
}) {
  const [celebrationKey, setCelebrationKey] = useState(0)
  const [celebrationOrigin, setCelebrationOrigin] = useState<{
    x: number
    y: number
    stageWidth: number
    stageHeight: number
    direction: 'up' | 'down'
  }>()

  return (
    <ModalStatusCard
      tone="success"
      title={title}
      description={description}
      className="min-h-52"
      backgroundEffect={
        celebrate ? (
          <PerpsFinalizationConfetti key={celebrationKey} origin={celebrationOrigin} />
        ) : undefined
      }
      interactiveAriaLabel={celebrate ? 'Replay celebration confetti' : undefined}
      onClick={
        celebrate
          ? (event) => {
              const bounds = event.currentTarget.getBoundingClientRect()
              const x = event.detail === 0
                ? bounds.width / 2
                : Math.min(Math.max(event.clientX - bounds.left, 0), bounds.width)
              const y = event.detail === 0
                ? bounds.height / 2
                : Math.min(Math.max(event.clientY - bounds.top, 0), bounds.height)
              const direction = y > bounds.height / 2 ? 'up' : 'down'

              setCelebrationOrigin({
                x,
                y,
                stageWidth: Math.max(bounds.width, 1),
                stageHeight: Math.max(direction === 'up' ? y : bounds.height - y, 1),
                direction,
              })
              setCelebrationKey((currentKey) => currentKey + 1)
            }
          : undefined
      }
    />
  )
}

function FailedStateCard({ title, description, referenceSource = description }: { title: string; description: string; referenceSource?: string }) {
  const reference = /Support reference: ((?:tx-)?[0-9a-f-]{36})/i.exec(referenceSource)?.[1]
  const txHashPattern = /\b(?:Transaction|Tx): (0x[0-9a-f]{64})\.?/i
  const txHash = txHashPattern.exec(description)?.[1] ?? txHashPattern.exec(referenceSource)?.[1]
  const explanation = description
    .replace(/\s*Support reference: (?:tx-)?[0-9a-f-]{36}/i, '')
    .replace(/\s*\b(?:Transaction|Tx): 0x[0-9a-f]{64}\.?/i, '')
    .trim()

  return (
    <ModalStatusCard
      tone="error"
      title={title}
      description={explanation}
      descriptionAlign="left"
      className="min-h-52"
    >
      {txHash ? (
        <div className="flex w-full min-w-0 flex-wrap items-center gap-2 text-left text-xs text-content-secondary">
          <span>Transaction:</span>
          <TransactionHashLink
            hash={txHash}
            href={getInsightsTxUrl(txHash)}
            ariaLabel="View failed transaction on Plether Insights"
            size="sm"
            tone="secondary"
          />
        </div>
      ) : null}
      {reference ? (
        <p className={`${txHash ? 'mt-2' : ''} w-full min-w-0 text-left text-xs text-content-secondary`}>
          Support reference: <code className="select-all [overflow-wrap:anywhere]">{reference}</code>
        </p>
      ) : null}
    </ModalStatusCard>
  )
}

function AccountContextRow({
  label,
  value,
  valueTone = 'default',
  onClick,
  disabled = false,
}: {
  label: string
  value: ReactNode
  valueTone?: 'default' | 'positive'
  onClick: () => void
  disabled?: boolean
}) {
  const valueColor = valueTone === 'positive' ? 'text-positive' : 'text-content-primary'

  return (
    <button
      type="button"
      disabled={disabled}
      className="group flex w-full min-w-0 cursor-pointer flex-wrap items-start justify-between gap-x-3 gap-y-1 text-left text-sm transition-colors hover:text-content-primary disabled:cursor-default disabled:hover:text-inherit focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96]"
      onClick={onClick}
    >
      <span className="min-w-0 flex-1 text-content-secondary">{label}</span>
      <span className={`button-underline-label ml-auto max-w-full min-w-0 break-words text-right font-semibold ${valueColor}`}>{value}</span>
    </button>
  )
}

interface AccountSummaryRowBaseProps {
  label: string
  value: ReactNode
  tone?: 'default' | 'positive' | 'negative'
}

type AccountSummaryRowProps = AccountSummaryRowBaseProps & (
  | {
      tooltip?: undefined
      tooltipDocsLink?: never
    }
  | {
      tooltip: ReactNode
      tooltipDocsLink: TooltipDocsLink
    }
)

function AccountSummaryRow({
  label,
  value,
  tone = 'default',
  tooltip,
  tooltipDocsLink,
}: AccountSummaryRowProps) {
  const valueClass = tone === 'positive'
    ? 'text-positive'
    : tone === 'negative'
      ? 'text-brand-orange'
      : 'text-content-primary'

  return (
    <div className="flex min-w-0 flex-wrap items-start justify-between gap-x-3 gap-y-1 text-sm">
      <span className="inline-flex min-w-0 flex-1 flex-wrap items-center gap-1.5 text-content-secondary">
        {label}
        {tooltip ? (
          <Tooltip
            title={label}
            content={tooltip}
            position="bottom-end"
            className={INFO_TOOLTIP_PANEL_CLASS_NAME}
            docsLink={tooltipDocsLink}
          >
            <span
              role="img"
              aria-label={`${label} info`}
              className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}
              tabIndex={0}
            >
              i
            </span>
          </Tooltip>
        ) : null}
      </span>
      <span className={`ml-auto max-w-full min-w-0 break-words text-right font-semibold ${valueClass}`}>{value}</span>
    </div>
  )
}

function isNumericInput(value: string): boolean {
  return /^\d*(?:\.\d*)?$/.test(value)
}

interface PerpsValidationIssue {
  reason: string
  message: string
  reasonCode?: string
}

function openRevertValidationReason(code: number | undefined): string {
  switch (code) {
    case 1: return 'opposing_position'
    case 2: return 'market_degraded'
    case 3: return 'size_or_capacity'
    case 4: return 'market_skew_cap'
    case 5:
    case 6:
    case 9: return 'margin_shortfall'
    case 7: return 'pool_liquidity_insufficient'
    case 8: return 'invalid_size_quantum'
    case 10: return 'vpi_reserve_underfunded'
    default: return 'open_preview_invalid'
  }
}

function closeInvalidValidationReason(reason: number | undefined): string {
  switch (reason) {
    case 1: return 'no_position'
    case 2:
    case 4: return 'size_or_capacity'
    case 3: return 'partial_close_unhealthy'
    case 5: return 'invalid_size_quantum'
    case 6: return 'vpi_reserve_underfunded'
    default: return 'close_preview_invalid'
  }
}

function preparationValidationReason(error: unknown): string {
  const properties = getPreparationFailureProperties(error)
  if (properties.error_code === 'funding_shortfall') return 'margin_shortfall'
  if (properties.error_code === 'review_leverage') return 'leverage_limit'
  if (properties.error_code === 'review_validation') return 'review_validation'
  if (properties.error_code === 'MUST_CLOSE_OPPOSING') return 'opposing_position'
  if (properties.error_code === 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight') return 'slippage'
  if (properties.error_code === 'timeout') return 'timeout_or_expired'
  if (properties.error_code === 'review_expired') return 'timeout_or_expired'
  if (properties.error_code === 'network_failure') return 'network_or_chain'
  const category = perpsErrorCategory(error)
  return category !== 'unknown' ? category : 'review_preparation_failed'
}

function validationReasonCategory(message: string): string {
  const normalized = message.toLowerCase()
  if (normalized.includes('connect wallet')) return 'connect_wallet'
  if (normalized.includes('switch to')) return 'wrong_chain'
  if (normalized.includes('trading account action')) return 'trading_account_operation_pending'
  if (normalized.includes('confirm the plether trading account')) return 'trading_account_not_ready'
  if (normalized.includes('gas sponsorship') || normalized.includes('paying gas with eth')) return 'gas_mode_unavailable'
  if (normalized.includes('position protection #')) return 'active_position_protection'
  if (normalized.includes('tp/sl')) return 'invalid_protection_triggers'
  if (normalized.includes('100 plxy') || normalized.includes('100 pldxy')) return 'invalid_size_quantum'
  if (normalized.includes('slippage')) return 'slippage'
  if (normalized.includes('price') || normalized.includes('oracle')) return 'oracle_unavailable'
  if (normalized.includes('order size') || normalized.includes('minimum') || normalized.includes('max') || normalized.includes('available to reduce')) return 'size_or_capacity'
  if (normalized.includes('pending order') || normalized.includes('expired') || normalized.includes('already closing the full current position')) return 'pending_order_limit'
  if (normalized.includes('deposit') || normalized.includes('margin') || normalized.includes('leverage')) return 'margin_shortfall'
  if (normalized.includes('no current position')) return 'no_position'
  if (normalized.includes('one-step flips')) return 'one_step_flip'
  if (normalized.includes('preview') || normalized.includes('margin quote')) return 'preview_unavailable'
  return 'unknown'
}

const EMPTY_PENDING_ORDERS: PerpsPendingOrder[] = []
const EMPTY_ORDER_HISTORY: PerpsOrderHistoryRow[] = []

export function PerpsTradeTicket({
  autoDepositOnConnect = false,
  initialLifecycleState = 'preview',
  initialReviewOpen = false,
  initialDirection = 'long',
  initialOrderQuantity = '0',
  initialReduceOnly = false,
  initialLeverage = DEFAULT_LEVERAGE,
  initialMarginAction,
  initialMarginActionAmount = '',
  initialIntradayLeverageConfirmationOpen = false,
  initialOrderId,
  initialCommitTxHash,
  initialExecuteTxHash,
  initialUserOperationHash,
  initialCommitExecutionStatus,
  initialWalletRequestWarning,
  initialFinalExecutionPrice,
  initialFinalExecutionOraclePrice,
  initialFinalExecutionOracleFrozen,
  initialFinalExecutionEconomicsVersion,
  initialFinalVpiAssets,
  initialCommittedVpiAssets,
  initialCommittedPositionVpiAccrued,
  initialCommittedIsFullClose,
  initialCommittedSizeDelta,
  initialCommittedDirection,
  initialFlowError,
  initialFailedOrder,
  initialCommittedTargetPrice,
  closePositionRequestId,
  currentPositionSide = 'long',
  currentPositionAmount,
  enableLiveTrading = false,
  showFinalizationProgress = false,
  oraclePriceRaw,
  oraclePublishTime,
  oraclePriceDisplay,
  latestBasket,
  adverseConfidenceMultiplierBps,
  oracleFrozen = false,
  openPreviewFixture,
  closePreviewFixture,
  validationErrorFixture,
  executionProtectionsFixture,
  oracleFreshness,
  oracleFreshnessTooltip,
  availableToTradeRaw,
  availableToTradeAmount,
  settlementBalanceAssetsRaw,
  positionEquityAssetsRaw,
  withdrawableAssetsRaw,
  walletAssetsRaw,
  ownerWalletAssetsRaw,
  tradingAccountAssetsRaw,
  marginAllowanceAssets,
  accountError,
  currentPosition,
  pendingOrders = EMPTY_PENDING_ORDERS,
  orderHistory = EMPTY_ORDER_HISTORY,
  ordersIndexedThroughBlockRaw,
  pendingOrderCount,
  activePositionProtectionId = 0n,
  activePositionProtection,
  protectionConfiguration,
  protectionCapPrice,
  maxPendingOrders,
  firstPendingOrderId,
  firstPendingOrderExpiryTime,
  longOpenCapacityAssets,
  shortOpenCapacityAssets,
  minOpenNotionalAssets,
  minNewPositionNotionalAssets,
  maintenanceMarginBps,
  fadMarginBps,
  initialMarginBps,
  executionFeeBps,
  minOpenSlippageToleranceBps,
  marketPhase = 'open',
  marketCurrentDuration,
  onAccountRefresh,
}: PerpsTradeTicketProps) {
  const {
    connect,
    ready: walletReady,
    configured: walletConfigured,
    modalOpen: walletModalOpen,
    connectionError: walletConnectionError,
    wallets,
  } = useWalletActions()
  const openSepoliaWelcome = useSettingsStore(state => state.openSepoliaWelcome)
  const identity = usePerpsIdentity()
  const address = identity.accountAddress
  const isConnected = identity.ownerAddress !== undefined
  const isSponsoredAccountConfigured = identity.isAaManifestConfigured
  const gasReview = usePerpsGasReview()
  const { attempts: kernelAttempts } = useKernelAttempts(gasReview?.kernelScope)
  const pendingKernelOperation = kernelAttempts.find(attempt => kernelAttemptBlocksFollowUp(attempt, { mode: gasReview?.preference.mode }))
  const kernelOperationPending = pendingKernelOperation !== undefined
  const kernelInclusionObserved = pendingKernelOperation?.observedReceipt
  const kernelPendingMessage = kernelInclusionObserved
    ? !kernelInclusionObserved.success
      ? 'The Trading Account action reverted and is awaiting confirmation.'
      : 'The last Trading Account action was included. Settlement is still in progress.'
    : 'A Trading Account action is pending.'
  const kernelPaymentMode = gasReview?.preference.mode
  const payingFromWallet = kernelPaymentMode === 'eth' && gasReview?.paysEthFromWallet
  const tradingReadiness = useTradingReadiness(enableLiveTrading && isSponsoredAccountConfigured)
  const sponsorshipBlocker = enableLiveTrading && isSponsoredAccountConfigured
    ? readinessBlocker(tradingReadiness, 'deposit', undefined, kernelPaymentMode === 'eth')
    : undefined
  const sponsorshipPauseMessage = sponsorshipBlocker ? readinessMessage(sponsorshipBlocker.reason)
    : gasReview && !gasReview.available
      ? kernelPaymentMode === 'sponsored' ? 'Gas sponsorship is currently unavailable.' : 'Paying gas with ETH is currently unavailable.'
      : undefined
  const marginGasApproval = useKernelGasApproval(gasReview, {
    autoConfirm: true,
    blocked: Boolean(sponsorshipPauseMessage) || kernelOperationPending,
  })
  const chainId = useChainId()
  const { switchToArbitrumSepolia, switchError: networkSwitchError } = useSwitchToArbitrumSepolia()
  const {
    abandonDepositAuthorization,
    fundTradingAccount,
    depositMarginFromOwnerWallet,
    depositMargin,
    withdrawMargin,
    prepareOrder,
    commitOrder,
    readOrderLifecycleOutcome,
    executeOrder,
    cleanupExpiredOrder,
  } = usePerpsTrading()
  const marginActionRequest = usePerpsUiStore((s) => s.marginActionRequest)
  const clearMarginActionRequest = usePerpsUiStore((s) => s.clearMarginActionRequest)
  const [direction, setDirection] = useState<Direction>(initialDirection)
  const [isReduceOnlyState, setIsReduceOnlyState] = useState(initialReduceOnly)
  const isReduceOnlyDisabled = enableLiveTrading && !isConnected
  const isReduceOnly = isReduceOnlyDisabled ? false : isReduceOnlyState
  const [isIntradayLeverageEnabled, setIsIntradayLeverageEnabled] = useState(false)
  const [isIntradayLeverageConfirmationOpen, setIsIntradayLeverageConfirmationOpen] = useState(
    initialIntradayLeverageConfirmationOpen
  )
  const [orderQuantity, setOrderQuantity] = useState(initialOrderQuantity)
  const [isFullCloseIntent, setIsFullCloseIntent] = useState(false)
  const [isMaxOpenIntent, setIsMaxOpenIntent] = useState(false)
  const [leverage, setLeverage] = useState(initialLeverage)
  const [leverageInputDraft, setLeverageInputDraft] = useState<{ base: number; text: string } | undefined>(undefined)
  const [slippage, setSlippage] = useState(
    oracleFrozen ? DEFAULT_ORACLE_FROZEN_SLIPPAGE : DEFAULT_LIVE_SLIPPAGE
  )
  const [lifecycleState, setLifecycleState] = useState<TradeLifecycleState>(initialLifecycleState)
  const [isReviewOpen, setIsReviewOpen] = useState(initialReviewOpen)
  const [isSlippageConfigOpen, setIsSlippageConfigOpen] = useState(false)
  const [isPreviewExpanded, setIsPreviewExpanded] = useState(false)
  const [reviewSnapshot, setReviewSnapshot] = useState<PerpsOrderReviewSnapshot | undefined>()
  const [protectionDraft, setProtectionDraft] = useState(EMPTY_PROTECTION_DRAFT)
  const [isProtectionEnabled, setIsProtectionEnabled] = useState(false)
  const [orderId, setOrderId] = useState<bigint | undefined>(initialOrderId)
  const [commitTxHash, setCommitTxHash] = useState<string | undefined>(initialCommitTxHash)
  const [executeTxHash, setExecuteTxHash] = useState<string | undefined>(initialExecuteTxHash)
  const [keeperExecution, setKeeperExecution] = useState<PerpsKeeperExecutionProgress | undefined>()
  const fastExecutionProofRef = useRef<{
    candidate: PerpsKeeperExecutionProgress
    blockNumber: bigint
    blockHash: Hex
  } | undefined>(undefined)
  const executionCursorRef = useRef<{ identity: string; version?: string } | undefined>(undefined)
  const fastExecutionEpochRef = useRef(0)
  const [finalExecutionPrice, setFinalExecutionPrice] = useState<bigint | undefined>(initialFinalExecutionPrice)
  const [finalExecutionOraclePrice, setFinalExecutionOraclePrice] = useState<bigint | undefined>(
    initialFinalExecutionOraclePrice
  )
  const [finalExecutionOracleFrozen, setFinalExecutionOracleFrozen] = useState<boolean | undefined>(
    initialFinalExecutionOracleFrozen
  )
  const [finalExecutionEconomicsVersion, setFinalExecutionEconomicsVersion] =
    useState<number | undefined>(initialFinalExecutionEconomicsVersion)
  const [finalPostPositionSize, setFinalPostPositionSize] = useState<bigint | undefined>()
  const [finalVpiAssets, setFinalVpiAssets] = useState<bigint | undefined>(initialFinalVpiAssets)
  const [committedVpiAssets, setCommittedVpiAssets] = useState<bigint | undefined>(initialCommittedVpiAssets)
  const [committedPositionVpiAccrued, setCommittedPositionVpiAccrued] = useState<bigint | undefined>(
    initialCommittedPositionVpiAccrued
  )
  const [committedShowsPositionVpiBalance, setCommittedShowsPositionVpiBalance] = useState(
    initialCommittedPositionVpiAccrued !== undefined
  )
  const [committedClientOrderId, setCommittedClientOrderId] = useState<string | undefined>()
  const [committedSizeDelta, setCommittedSizeDelta] = useState<bigint | undefined>(initialCommittedSizeDelta)
  const [committedDirection, setCommittedDirection] = useState<PerpsDirection | undefined>(initialCommittedDirection)
  const [committedMarginDelta, setCommittedMarginDelta] = useState<bigint | undefined>()
  const [committedExecutionBountyAssets, setCommittedExecutionBountyAssets] = useState<bigint | undefined>()
  const [committedSlippage, setCommittedSlippage] = useState<number | undefined>()
  const [committedTargetPrice, setCommittedTargetPrice] = useState<number | null | undefined>(initialCommittedTargetPrice)
  const [committedIsClose, setCommittedIsClose] = useState<boolean | undefined>(
    initialReduceOnly ? true : undefined
  )
  const [committedIsFullClose, setCommittedIsFullClose] = useState<boolean | undefined>(
    initialCommittedIsFullClose
  )
  const [failedOrder, setFailedOrder] = useState<PerpsOrderHistoryRow | undefined>(
    enableLiveTrading ? undefined : initialFailedOrder
  )
  const [flowError, setFlowError] = useState<string | undefined>(() => initialFlowError ?? (
    !enableLiveTrading && initialFailedOrder ? terminalOrderFailureMessage(initialFailedOrder) : undefined
  ))
  const [marginAction, setMarginAction] = useState<MarginAction | null>(initialMarginAction ?? null)
  const [marginActionAmount, setMarginActionAmount] = useState(initialMarginActionAmount)
  const [marginDepositSource, setMarginDepositSource] = useState<'owner' | 'account'>('owner')
  const [depositTab, setDepositTab] = useState<'direct' | 'bridge' | 'transfer'>('direct')
  const [isBridgeSigningBusy, setIsBridgeSigningBusy] = useState(false)
  // Connected owners need background deposit tracking even with the modal closed.
  const bridgeConfig = useBridgeConfig({ enabled: enableLiveTrading && (isConnected || marginAction === 'deposit') })
  const isBridgeDepositAvailable = enableLiveTrading && bridgeConfig.isEnabled
  const isDepositAddressAvailable = isBridgeDepositAvailable && bridgeConfig.config?.depositAddressEnabled === true
  const isEmbeddedOwnerWallet = Boolean(
    identity.ownerAddress &&
    Array.isArray(wallets) &&
    wallets.some(
      (wallet) =>
        wallet.embedded &&
        wallet.address.toLowerCase() === identity.ownerAddress?.toLowerCase(),
    ),
  )
  const pendingDeposits = usePendingDepositWatcher({
    ownerAddress: identity.ownerAddress,
    enabled: isBridgeDepositAvailable,
    depositAddressEnabled: isDepositAddressAvailable,
    modalOpen: marginAction === 'deposit',
    onFundsArrived: () => {
      void onAccountRefresh?.()
    },
  })
  const pendingDepositBanner = getPendingDepositBanner(
    pendingDeposits.bridgeDeposit,
    pendingDeposits.depositAddress,
  )
  const marginDepositSourceName = useId()
  const [marginActionStatus, setMarginActionStatus] = useState<MarginActionStatus>('idle')
  const [marginActionError, setMarginActionError] = useState<{ message: string; cause: unknown }>()
  const [confirmedDirectDeposit, setConfirmedDirectDeposit] = useState<{
    amountRaw: bigint
    txHash?: string
  } | null>(null)
  const activeDepositTab =
    marginAction === 'deposit' && isBridgeDepositAvailable
      ? depositTab === 'transfer' && !isDepositAddressAvailable
        ? 'direct'
        : depositTab
      : 'direct'
  const marginModalContentKey =
    marginAction === 'withdraw'
      ? 'withdraw'
      : activeDepositTab === 'direct' && confirmedDirectDeposit !== null
        ? 'direct-confirmed'
        : activeDepositTab
  const marginModalTransition = useContentTransition(marginModalContentKey, {
    active: marginAction !== null,
  })
  const displayedMarginView = marginModalTransition.displayedKey
  const ExternalDepositTab = displayedMarginView === 'bridge' && isBridgeDepositAvailable
    ? PerpsBridgeDepositTab
    : displayedMarginView === 'transfer' && isDepositAddressAvailable
      ? PerpsDepositAddressTab
      : undefined
  const [locallyConfirmedFundingBalances, setLocallyConfirmedFundingBalances] = useState<{
    ownerWallet: bigint
    tradingAccount: bigint
  } | null>(null)
  const [pendingMarginDisplaySnapshot, setPendingMarginDisplaySnapshot] = useState<{
    address?: string
    availableToTrade?: string
    settlementBalance?: bigint
    withdrawable?: bigint
  } | null>(null)
  const [cleanupStatus, setCleanupStatus] = useState<CleanupStatus>('idle')
  const [cleanupError, setCleanupError] = useState<string | undefined>()
  const hasPendingExpiryTimer =
    firstPendingOrderExpiryTime !== undefined ||
    pendingOrders.some((order) => order.expiryTime !== undefined)
  const nowSeconds = useLiveNowSeconds(1_000, hasPendingExpiryTimer)
  const [keeperRevealDeadlineMs, setKeeperRevealDeadlineMs] = useState<number | undefined>()
  const [keeperRevealNowMs, setKeeperRevealNowMs] = useState(() => Date.now())
  const [finalizationLoadingMessage, setFinalizationLoadingMessage] = useState<FinalizationLoadingMessage>(FINALIZATION_LOADING_MESSAGES[0])
  const [walletRequestWarning, setWalletRequestWarning] = useState<string | undefined>(
    initialWalletRequestWarning
  )
  const [commitExecutionStatus, setCommitExecutionStatus] = useState<
    SponsoredExecutionStatus | undefined
  >(
    initialCommitExecutionStatus ??
      (initialLifecycleState === 'commitPending' ? 'awaiting-signature' : undefined)
  )
  const onAccountRefreshRef = useRef(onAccountRefresh)
  const orderWaitStartedForRef = useRef<bigint | undefined>(undefined)
  const handledTerminalOrderKeyRef = useRef<string | undefined>(undefined)
  const handledTerminalBlockNumberRef = useRef<bigint | undefined>(undefined)
  const handledTerminalBlockHashRef = useRef<string | undefined>(undefined)
  const rejectedTerminalRef = useRef<{
    terminalKey: string
    blockHash?: string
    provenOrphan?: boolean
  } | undefined>(undefined)
  const executionEvidencePollRef = useRef<{
    terminalKey: string
    deadlineMs: number
    exhausted: boolean
  } | undefined>(undefined)
  const commitAttemptIdRef = useRef(0)
  const includedCommitAttemptRef = useRef<number | undefined>(undefined)
  const includedCommitIdentityRef = useRef<{
    account: string
    clientOrderId: string
    hash?: string
    orderId: bigint
  } | undefined>(undefined)
  const deferredSafeConfirmationErrorRef = useRef<{
    account: string
    clientOrderId: string
    hash?: string
    message: string
    orderId: bigint
  } | undefined>(undefined)
  const orderHistoryRef = useRef(orderHistory)
  useLayoutEffect(() => {
    orderHistoryRef.current = orderHistory
  }, [orderHistory])
  const handledMarginActionRequestRef = useRef<number | undefined>(undefined)
  const handledClosePositionRequestRef = useRef<number | undefined>(undefined)
  const terminalLifecycleTrackedRef = useRef<TradeLifecycleState | undefined>(undefined)
  const finalizationShownTitlesRef = useRef<Set<string>>(new Set([FINALIZATION_LOADING_MESSAGES[0].title]))
  const maintenanceBoundaryLeverage = leverageBoundaryFromMarginBps(maintenanceMarginBps)
  const fadBoundaryLeverage = leverageBoundaryFromMarginBps(fadMarginBps)
  const initialMarginBoundaryLeverage = leverageBoundaryFromMarginBps(initialMarginBps)
  const intradayEntryMaxLeverage = estimatedEntryMaxLeverage({
    maintenanceMarginBps,
    initialMarginBps,
  })
  const intradayMaxLeverage = intradayEntryMaxLeverage ?? DEFAULT_MAX_LEVERAGE
  const canEnableIntradayLeverage = intradayEntryMaxLeverage !== undefined &&
    intradayEntryMaxLeverage > DEFAULT_MAX_LEVERAGE
  const effectiveIntradayLeverageEnabled = canEnableIntradayLeverage && isIntradayLeverageEnabled
  const maxLeverage = effectiveIntradayLeverageEnabled ? intradayMaxLeverage : DEFAULT_MAX_LEVERAGE
  const activeLeverage = isReviewOpen && reviewSnapshot ? reviewSnapshot.selectedMaxLeverageBps / 10_000 : Math.min(leverage, maxLeverage)
  const leverageInputValue = leverageInputDraft?.base === activeLeverage ? leverageInputDraft.text : activeLeverage.toString()
  const latestKernelOrderAttempt = useMemo(() => {
    if (!committedClientOrderId) return undefined
    const target = committedClientOrderId.toLowerCase()
    return kernelAttempts.find((attempt) =>
      (attempt.action === 'place-order' || attempt.action === 'place-protected-order' || attempt.action === 'cancel-protection-and-close') &&
      attempt.orderRequestV3?.clientOrderId.toLowerCase() === target
    )
  }, [committedClientOrderId, kernelAttempts])
  const commitPendingTitle =
    commitExecutionStatus === 'journaling'
      ? 'Saving signed transaction'
      : commitExecutionStatus === 'submitting'
        ? payingFromWallet ? 'Confirm gas payment in your wallet' : gasReview ? 'Submitting Trading Account transaction' : 'Submitting sponsored transaction'
        : commitExecutionStatus === 'confirming'
          ? kernelInclusionObserved
            ? !kernelInclusionObserved.success
              ? 'Execution reverted, awaiting confirmation'
              : 'Transaction included'
            : 'Waiting for on-chain confirmation'
          : commitExecutionStatus === 'confirmed'
            ? 'Transaction confirmed'
            : 'Waiting for wallet confirmation'
  const commitOperationLabel = gasReview ? 'UserOperation' : 'sponsored UserOperation'
  const commitPendingDescription =
    commitExecutionStatus === 'journaling'
      ? `Your wallet approved the ${commitOperationLabel}. Plether is saving its recovery record before submission.`
      : commitExecutionStatus === 'submitting'
        ? payingFromWallet ? `Approve the ${PERPS_NETWORK_NAME} transaction in your Owner Wallet to pay for gas.`
          : `Your wallet approved the ${commitOperationLabel}. Plether is submitting it to the network.`
        : commitExecutionStatus === 'confirming'
          ? kernelInclusionObserved ? kernelPendingMessage
            : `Your wallet approved the ${commitOperationLabel} and it was submitted. Plether is waiting for on-chain confirmation.`
          : commitExecutionStatus === 'confirmed'
            ? `The ${commitOperationLabel} is confirmed on-chain. Plether is loading the committed order.`
            : gasReview ? 'Confirm the reviewed Trading Account transaction in your owner wallet.' : isSponsoredAccountConfigured
              ? 'Confirm the final sponsored UserOperation in your owner wallet. Plether has already installed the gas sponsorship.'
              : 'Confirm the commit transaction in your wallet, then wait for it to be included onchain.'

  useEffect(() => {
    onAccountRefreshRef.current = onAccountRefresh
  }, [onAccountRefresh])

  useEffect(() => {
    if ((!enableLiveTrading && !showFinalizationProgress) || lifecycleState !== 'revealPending') return

    // eslint-disable-next-line react-hooks/set-state-in-effect -- initialize keeper reveal countdown window on entering revealPending
    setKeeperRevealDeadlineMs((currentDeadline) => currentDeadline ?? Date.now() + KEEPER_REVEAL_GRACE_MS)
    setKeeperRevealNowMs(Date.now())
    finalizationShownTitlesRef.current = new Set([FINALIZATION_LOADING_MESSAGES[0].title])
    setFinalizationLoadingMessage(FINALIZATION_LOADING_MESSAGES[0])
  }, [enableLiveTrading, lifecycleState, orderId, showFinalizationProgress])

  useEffect(() => {
    if ((!enableLiveTrading && !showFinalizationProgress) || lifecycleState !== 'revealPending' || keeperRevealDeadlineMs === undefined) return undefined

    const progressInterval = window.setInterval(() => {
      setKeeperRevealNowMs(Date.now())
    }, KEEPER_REVEAL_PROGRESS_MS)
    const messageInterval = window.setInterval(() => {
      setFinalizationLoadingMessage((currentMessage) => {
        const nextMessage = randomFinalizationMessage(currentMessage.title, finalizationShownTitlesRef.current)
        finalizationShownTitlesRef.current.add(nextMessage.title)
        return nextMessage
      })
    }, FINALIZATION_MESSAGE_ROTATE_MS)

    const timeout = window.setTimeout(() => {
      setKeeperRevealNowMs(Date.now())
      if (!isSponsoredAccountConfigured) {
        setLifecycleState((currentState) => (
          currentState === 'revealPending' ? 'selfExecuteAvailable' : currentState
        ))
      }
    }, Math.max(0, keeperRevealDeadlineMs - Date.now()))

    return () => {
      window.clearInterval(progressInterval)
      window.clearInterval(messageInterval)
      window.clearTimeout(timeout)
    }
  }, [enableLiveTrading, isSponsoredAccountConfigured, keeperRevealDeadlineMs, lifecycleState, showFinalizationProgress])

  useEffect(() => {
    if (
      isSponsoredAccountConfigured &&
      (
        lifecycleState === 'selfExecuteAvailable' ||
        lifecycleState === 'selfExecutePending'
      )
    ) {
      // eslint-disable-next-line react-hooks/set-state-in-effect -- sponsored accounts cannot self-execute; keep lifecycle in revealPending
      setLifecycleState('revealPending')
    }
  }, [isSponsoredAccountConfigured, lifecycleState])

  const applyTerminalOrder = useCallback((
    order: PerpsOrderHistoryRow,
    isCanonicalHistory = false
  ) => {
    if (order.status === 'Committed') return false
    const includedIdentity = includedCommitIdentityRef.current
    if (
      includedIdentity !== undefined &&
      !orderMatchesCommittedIdentity(order, includedIdentity)
    ) {
      return false
    }
    const nextTerminalOrderKey = terminalOrderKey(order)
    const nextTerminalBlockHash = order.terminalBlockHash?.toLowerCase()
    const rejectedTerminal = rejectedTerminalRef.current
    if (rejectedTerminal?.provenOrphan && (
      nextTerminalBlockHash === undefined || nextTerminalBlockHash === rejectedTerminal.blockHash
    )) return false
    if (rejectedTerminal?.terminalKey === nextTerminalOrderKey) {
      const provesDifferentCanonicalBlock =
        rejectedTerminal.blockHash !== undefined
        && nextTerminalBlockHash !== undefined
        && rejectedTerminal.blockHash !== nextTerminalBlockHash
      if (!isCanonicalHistory && !provesDifferentCanonicalBlock) return false
    }
    if (rejectedTerminal !== undefined) {
      rejectedTerminalRef.current = undefined
    }
    setKeeperExecution(undefined)
    if (isCanonicalHistory) {
      fastExecutionProofRef.current = undefined
      fastExecutionEpochRef.current += 1
    }
    const hasSameTerminalBase =
      handledTerminalOrderKeyRef.current === nextTerminalOrderKey
    const hasKnownBlockHashReplacement =
      hasSameTerminalBase
      && handledTerminalBlockHashRef.current !== undefined
      && nextTerminalBlockHash !== undefined
      && handledTerminalBlockHashRef.current !== nextTerminalBlockHash
    const isSameTerminalOrder =
      hasSameTerminalBase && !hasKnownBlockHashReplacement
    if (hasKnownBlockHashReplacement) {
      executionEvidencePollRef.current = undefined
    }
    if (hasCompleteExecutionEvidence(order)) {
      executionEvidencePollRef.current = undefined
    } else if (executionEvidencePollRef.current?.terminalKey !== nextTerminalOrderKey) {
      executionEvidencePollRef.current = {
        terminalKey: nextTerminalOrderKey,
        deadlineMs: Date.now() + ORDER_EXECUTION_EVIDENCE_POLL_MS,
        exhausted: false,
      }
    }

    setFailedOrder((current) => order.status === 'Executed' ? undefined : (
      isSameTerminalOrder && current !== undefined
        ? {
            ...current,
            ...order,
            executionPriceRaw: order.executionPriceRaw ?? current.executionPriceRaw,
            receiptEconomics: order.receiptEconomics ?? current.receiptEconomics,
            revealTxHash: order.revealTxHash ?? current.revealTxHash,
          }
        : order
    ))

    const terminalDirection = historyOrderDirection(order)
    if (terminalDirection !== undefined) setCommittedDirection(terminalDirection)
    const terminalCloseIntent = historyOrderIsClose(order)
    if (terminalCloseIntent !== undefined) {
      setCommittedIsClose(terminalCloseIntent)
    }

    if (order.status === 'Executed') {
      const indexedExecutionPrice = order.executionPriceRaw ?? order.activityPriceRaw
      const indexedExecutionOracleFrozen =
        order.executionOracleFrozen ?? executionModeOracleFrozen(order.executionMode)
      setFinalExecutionPrice((current) => (
        isSameTerminalOrder && indexedExecutionPrice === undefined
          ? current
          : indexedExecutionPrice
      ))
      setFinalExecutionOraclePrice((current) => (
        isSameTerminalOrder && order.executionOraclePriceRaw === undefined
          ? current
          : order.executionOraclePriceRaw
      ))
      setFinalExecutionOracleFrozen((current) => (
        isSameTerminalOrder && indexedExecutionOracleFrozen === undefined
          ? current
          : indexedExecutionOracleFrozen
      ))
      setFinalVpiAssets((current) => (
        isSameTerminalOrder && order.vpiAssetsRaw === undefined
          ? current
          : order.vpiAssetsRaw
      ))
      setFinalExecutionEconomicsVersion((current) => (
        isSameTerminalOrder && order.executionEconomicsVersion === undefined
          ? current
          : order.executionEconomicsVersion
      ))
      const indexedPostPositionSize = historyPostPositionSize(order)
      setFinalPostPositionSize((current) => (
        isSameTerminalOrder && indexedPostPositionSize === undefined
          ? current
          : indexedPostPositionSize
      ))
    } else if (!isSameTerminalOrder) {
      setFinalExecutionPrice(undefined)
      setFinalExecutionOraclePrice(undefined)
      setFinalExecutionOracleFrozen(undefined)
      setFinalExecutionEconomicsVersion(undefined)
      setFinalPostPositionSize(undefined)
      setFinalVpiAssets(undefined)
    }

    if (isSameTerminalOrder) {
      if (
        handledTerminalBlockHashRef.current === undefined
        && nextTerminalBlockHash !== undefined
      ) {
        handledTerminalBlockHashRef.current = nextTerminalBlockHash
      }
      return true
    }
    handledTerminalOrderKeyRef.current = nextTerminalOrderKey
    handledTerminalBlockNumberRef.current = order.terminalBlockNumberRaw
    handledTerminalBlockHashRef.current = nextTerminalBlockHash

    setCommitTxHash((current) => current ?? order.commitTxHash)
    setExecuteTxHash(order.revealTxHash)

    if (order.status === 'Executed') {
      setFlowError(undefined)
      setLifecycleState('executed')
      const refreshAccount = onAccountRefreshRef.current
      if (refreshAccount !== undefined) {
        void (async () => {
          try {
            await refreshAccount()
          } catch {
            // The order is already terminal. Show its result even if the
            // follow-up account read fails; the normal polling can retry it.
          }
        })()
      }
    } else {
      setFlowError(
        reportedTransactionError(
          {
            reason: 'CONTRACT_REVERTED',
            onchainIncluded: true,
            ...(order.revealTxHash ? { transactionHash: order.revealTxHash } : {}),
          },
          terminalOrderFailureMessage(order),
          { surface: 'perps', action: 'order_execution', stage: 'finalization' }
        ).message
      )
      setLifecycleState('selfExecuteFailed')
      void onAccountRefreshRef.current?.()
    }
    return true
  }, [])

  const rewindHandledTerminalOrder = useCallback((provenOrphan = false) => {
    const rewindStartedAt = Date.now()
    const rejectedTerminalKey = handledTerminalOrderKeyRef.current
    if (rejectedTerminalKey !== undefined) {
      rejectedTerminalRef.current = {
        terminalKey: rejectedTerminalKey,
        blockHash: handledTerminalBlockHashRef.current,
        provenOrphan,
      }
    }
    handledTerminalOrderKeyRef.current = undefined
    handledTerminalBlockNumberRef.current = undefined
    handledTerminalBlockHashRef.current = undefined
    executionEvidencePollRef.current = undefined
    orderWaitStartedForRef.current = undefined
    setExecuteTxHash(undefined)
    setKeeperExecution(undefined)
    fastExecutionProofRef.current = undefined
    fastExecutionEpochRef.current += 1
    setFinalExecutionPrice(undefined)
    setFinalExecutionOraclePrice(undefined)
    setFinalExecutionOracleFrozen(undefined)
    setFinalExecutionEconomicsVersion(undefined)
    setFinalPostPositionSize(undefined)
    setFinalVpiAssets(undefined)
    setFailedOrder(undefined)
    setFlowError(undefined)
    setKeeperRevealDeadlineMs(rewindStartedAt + KEEPER_REVEAL_GRACE_MS)
    setKeeperRevealNowMs(rewindStartedAt)
    setLifecycleState('revealPending')
  }, [])

  useEffect(() => {
    fastExecutionProofRef.current = undefined
    fastExecutionEpochRef.current += 1
    executionCursorRef.current = undefined
    return () => {
      setKeeperExecution(undefined)
    }
  }, [address, orderId])

  useEffect(() => {
    const candidate = keeperExecution ?? fastExecutionProofRef.current?.candidate
    if (!enableLiveTrading || !candidate || orderId !== candidate.orderId
      || address?.toLowerCase() !== candidate.account.toLowerCase()) return undefined
    const cancelled = { current: false }
    const epoch = fastExecutionEpochRef.current
    const isCancelled = () => readMutableRef(cancelled) || epoch !== fastExecutionEpochRef.current
    let timer: number | undefined
    const startedAt = Date.now()
    const verify = async () => {
      if (isCancelled()) return
      try {
        const proof = fastExecutionProofRef.current
        const outcome = await readOrderLifecycleOutcome(candidate.orderId, {
          ...candidate,
          ...(proof?.candidate.transactionHash === candidate.transactionHash
            ? { observedInclusion: { blockNumber: proof.blockNumber, blockHash: proof.blockHash } } : {}),
        })
        if (isCancelled()) return
        if (outcome?.transactionBlockNumber !== undefined && outcome.transactionBlockHash !== undefined) {
          fastExecutionProofRef.current = { candidate, blockNumber: outcome.transactionBlockNumber,
            blockHash: outcome.transactionBlockHash }
          applyTerminalOrder(lifecycleOutcomeHistoryRow(outcome))
        }
      } catch (error) {
        if (isCancelled()) return
        if (error instanceof KeeperExecutionReorgedError) {
          const applied = fastExecutionProofRef.current?.candidate.transactionHash === candidate.transactionHash
          setKeeperExecution(undefined)
          fastExecutionProofRef.current = undefined
          if (applied) rewindHandledTerminalOrder(true)
          return
        }
        // A missing receipt or RPC outage cannot prove a reorg or failed order.
      }
      if (!isCancelled()) timer = window.setTimeout(() => { void verify() }, Date.now() - startedAt < 5_000 ? 500 : 2_000)
    }
    void verify()
    return () => { cancelled.current = true; if (timer !== undefined) window.clearTimeout(timer) }
  }, [address, applyTerminalOrder, enableLiveTrading, keeperExecution, lifecycleState, orderId,
    readOrderLifecycleOutcome, rewindHandledTerminalOrder])

  useEffect(() => {
    if (!enableLiveTrading || orderId === undefined) return

    const deferredSafeConfirmationError =
      deferredSafeConfirmationErrorRef.current
    if (
      deferredSafeConfirmationError?.orderId === orderId &&
      !orderHistory.some((row) =>
        orderMatchesCommittedIdentity(row, deferredSafeConfirmationError)
      )
    ) {
      deferredSafeConfirmationErrorRef.current = undefined
      includedCommitAttemptRef.current = undefined
      includedCommitIdentityRef.current = undefined
      handledTerminalOrderKeyRef.current = undefined
      handledTerminalBlockNumberRef.current = undefined
      handledTerminalBlockHashRef.current = undefined
      rejectedTerminalRef.current = undefined
      executionEvidencePollRef.current = undefined
      setOrderId(undefined)
      setCommitTxHash(undefined)
      setExecuteTxHash(undefined)
      setFinalExecutionPrice(undefined)
      setFinalExecutionOraclePrice(undefined)
      setFinalExecutionOracleFrozen(undefined)
      setFinalExecutionEconomicsVersion(undefined)
      setFinalPostPositionSize(undefined)
      setFinalVpiAssets(undefined)
      setFailedOrder(undefined)
      setFlowError(deferredSafeConfirmationError.message)
      setLifecycleState('failed')
      return
    }

    const includedIdentity = includedCommitIdentityRef.current
    const indexedOrder = orderHistory.find((row) =>
      row.orderId === orderId &&
      (
        includedIdentity === undefined ||
        orderMatchesCommittedIdentity(row, includedIdentity)
      )
    )
    if (indexedOrder && indexedOrder.status !== 'Committed') {
      applyTerminalOrder(indexedOrder, true)
      return
    }

    const handledTerminalBlockNumber = handledTerminalBlockNumberRef.current
    if (
      handledTerminalOrderKeyRef.current !== undefined
      && handledTerminalBlockNumber !== undefined
      && ordersIndexedThroughBlockRaw !== undefined
      && ordersIndexedThroughBlockRaw >= handledTerminalBlockNumber
      && indexedOrder?.status === 'Committed'
    ) {
      rewindHandledTerminalOrder()
    }
  }, [
    applyTerminalOrder,
    enableLiveTrading,
    orderHistory,
    orderId,
    ordersIndexedThroughBlockRaw,
    rewindHandledTerminalOrder,
  ])

  useEffect(() => {
    if (
      !enableLiveTrading ||
      orderId === undefined ||
      lifecycleState === 'executed' ||
      lifecycleState === 'selfExecuteFailed' ||
      lifecycleState === 'failed'
    ) {
      return undefined
    }

    let stopped = false
    const activeOrderId = orderId
    const pollLifecycleOutcome = async () => {
      try {
        const outcome = await readOrderLifecycleOutcome(activeOrderId)
        if (!stopped && outcome !== undefined) {
          applyTerminalOrder(lifecycleOutcomeHistoryRow(outcome))
        }
      } catch {
        // The indexed wait remains available if the direct RPC read fails.
      }
    }

    void pollLifecycleOutcome()
    const interval = window.setInterval(() => {
      void pollLifecycleOutcome()
    }, ORDER_TERMINAL_RETRY_DELAY_MS)

    return () => {
      stopped = true
      window.clearInterval(interval)
    }
  }, [
    applyTerminalOrder,
    enableLiveTrading,
    lifecycleState,
    orderId,
    readOrderLifecycleOutcome,
  ])

  const indexedOrderForWait = orderId === undefined
    ? undefined
    : orderHistory.find((row) => row.orderId === orderId)
  const indexedOrderStatusForWait = indexedOrderForWait?.status
  const indexedTerminalKeyForWait =
    indexedOrderForWait !== undefined && indexedOrderForWait.status !== 'Committed'
      ? terminalOrderKey(indexedOrderForWait)
      : undefined
  const hasCompleteIndexedOrderForWait =
    indexedOrderForWait !== undefined &&
    indexedTerminalKeyForWait !== undefined &&
    hasCompleteExecutionEvidence(indexedOrderForWait)
  const incompleteTerminalHistoryTrigger =
    indexedTerminalKeyForWait !== undefined && !hasCompleteIndexedOrderForWait
      ? orderHistory
      : undefined

  useEffect(() => {
    if (!enableLiveTrading || orderId === undefined) return undefined
    const handledTerminalKey = handledTerminalOrderKeyRef.current
    if (
      handledTerminalKey !== undefined
      && indexedTerminalKeyForWait === handledTerminalKey
      && hasCompleteIndexedOrderForWait
    ) {
      return undefined
    }
    const activeEvidencePoll = executionEvidencePollRef.current
    if (
      handledTerminalKey !== undefined
      && activeEvidencePoll?.terminalKey === handledTerminalKey
    ) {
      if (activeEvidencePoll.exhausted) return undefined
      if (Date.now() >= activeEvidencePoll.deadlineMs) {
        activeEvidencePoll.exhausted = true
        void onAccountRefreshRef.current?.()
        return undefined
      }
    }
    if (orderWaitStartedForRef.current === orderId) return undefined

    const activeOrderId = orderId
    orderWaitStartedForRef.current = orderId
    const indexedIdentity = orderHistoryRef.current.find(row => row.orderId === activeOrderId)
    const identity = includedCommitIdentityRef.current ?? indexedIdentity
    const expectedCommit = includedCommitIdentityRef.current?.hash ?? indexedIdentity?.commitTxHash ?? initialCommitTxHash
    const identityKey = [address?.toLowerCase(), activeOrderId.toString(), (identity?.clientOrderId ?? '').toLowerCase(),
      expectedCommit?.toLowerCase()].join(':')
    if (executionCursorRef.current?.identity !== identityKey) executionCursorRef.current = { identity: identityKey }
    const controller = new AbortController()
    const isCancelled = () => controller.signal.aborted

    function stopIfEvidencePollExpired(): boolean {
      const currentTerminalKey = handledTerminalOrderKeyRef.current
      const pollState = executionEvidencePollRef.current
      if (
        currentTerminalKey === undefined
        || pollState?.terminalKey !== currentTerminalKey
      ) {
        return false
      }
      if (pollState.exhausted) return true
      if (Date.now() < pollState.deadlineMs) return false
      pollState.exhausted = true
      void onAccountRefreshRef.current?.()
      return true
    }

    async function waitForTerminalOrderLoop() {
      while (!isCancelled()) {
        try {
          const result = await waitForPerpsOrderTerminal({
            accountAddress: address,
            orderId: activeOrderId,
            timeoutSeconds: ORDER_TERMINAL_WAIT_SECONDS,
            afterExecution: executionCursorRef.current?.version,
            signal: controller.signal,
          })

          if (isCancelled()) return
          const previousVersion = executionCursorRef.current?.version
          const progressChanged = result.executionVersion !== undefined && result.executionVersion !== previousVersion
          if (result.executionVersion !== undefined) executionCursorRef.current = { identity: identityKey, version: result.executionVersion }
          if (Object.hasOwn(result, 'execution')) {
            const execution = result.execution
            if (execution && identity?.account && identity.clientOrderId && expectedCommit
              && execution.orderId === activeOrderId && execution.account.toLowerCase() === address?.toLowerCase()
              && execution.account.toLowerCase() === identity.account.toLowerCase()
              && execution.orderRouter.toLowerCase() === PERPS_ARBITRUM_SEPOLIA.orderRouter.toLowerCase()
              && execution.clientOrderId.toLowerCase() === identity.clientOrderId.toLowerCase()
              && execution.commitTxHash.toLowerCase() === expectedCommit.toLowerCase()) {
              setKeeperExecution(current => current?.transactionHash === execution.transactionHash
                && current.state === execution.state && current.requiredConfirmations === execution.requiredConfirmations ? current : execution)
            } else {
              setKeeperExecution(undefined)
            }
          }
          if (result.order !== undefined && applyTerminalOrder(result.order)) {
            if (hasCompleteExecutionEvidence(result.order)) return
            if (stopIfEvidencePollExpired()) return
          } else {
            void onAccountRefreshRef.current?.()
          }
          if (progressChanged) continue
        } catch (error: unknown) {
          if (isCancelled() || (error instanceof DOMException && error.name === 'AbortError')) return
        }

        if (stopIfEvidencePollExpired()) return
        await new Promise<void>((resolve) => {
          window.setTimeout(resolve, ORDER_TERMINAL_RETRY_DELAY_MS)
        })
      }
    }

    void waitForTerminalOrderLoop().finally(() => {
      if (orderWaitStartedForRef.current === activeOrderId) {
        orderWaitStartedForRef.current = undefined
      }
    })

    return () => {
      controller.abort()
      if (orderWaitStartedForRef.current === orderId) {
        orderWaitStartedForRef.current = undefined
      }
    }
  }, [
    address,
    initialCommitTxHash,
    applyTerminalOrder,
    enableLiveTrading,
    hasCompleteIndexedOrderForWait,
    incompleteTerminalHistoryTrigger,
    indexedOrderStatusForWait,
    indexedTerminalKeyForWait,
    orderId,
  ])

  useEffect(() => {
    if (
      lifecycleState !== 'commitPending' ||
      commitExecutionStatus !== 'awaiting-signature' ||
      commitTxHash ||
      flowError
    ) {
      return undefined
    }

    const timeout = globalThis.setTimeout(() => {
      const warning = 'No wallet response yet. Open your wallet app or extension and check for a pending confirmation. If there is no pending request, reject any stuck request, reconnect the wallet, and retry.'
      debugPerpsCommit('ticket:wallet-request:still-pending', {
        seconds: 15,
        address,
        chainId,
      })
      setWalletRequestWarning(warning)
    }, 15_000)

    return () => {
      globalThis.clearTimeout(timeout)
      setWalletRequestWarning(undefined)
    }
  }, [
    address,
    chainId,
    commitExecutionStatus,
    commitTxHash,
    flowError,
    lifecycleState,
  ])

  const currentPositionSideValue = currentPosition?.exists ? currentPosition.direction : currentPositionSide
  const currentPositionRawNotional = currentPosition?.estimatedNotionalAssets
    ?? parsePerpsAssets(currentPositionAmount ?? (enableLiveTrading ? '0' : CURRENT_POSITION_AMOUNT))
  const currentPositionDxyExposureRaw = currentPosition?.dxyExposureAssets ?? currentPositionRawNotional
  const currentPositionDisplayAmount = currentPosition?.exists
    ? formatPerpsPositionSize(currentPosition.size, 0)
    : currentPositionAmount ?? (enableLiveTrading ? '0' : CURRENT_POSITION_AMOUNT)
  const unrealizedPnlRaw = currentPosition?.exists ? currentPosition.unrealizedPnlAssets : undefined
  const accountSummaryPnlTone = unrealizedPnlRaw === undefined || unrealizedPnlRaw === 0n
    ? 'default'
    : unrealizedPnlRaw > 0n ? 'positive' : 'negative'
  const availableToTradeDisplayAmount = availableToTradeAmount
    ?? (availableToTradeRaw !== undefined
      ? formatPerpsAssets(availableToTradeRaw)
      : enableLiveTrading ? '0' : AVAILABLE_TO_TRADE_AMOUNT)
  const canUseAvailableToTrade = availableToTradeRaw !== undefined
    ? availableToTradeRaw > 0n
    : parseAmount(availableToTradeDisplayAmount) > 0
  const hasCurrentPositionDisplayAmount = currentPosition?.exists
    ? currentPosition.size > 0n
    : parseAmount(currentPositionDisplayAmount) > 0
  const enteredOrderSizeRaw = parsePerpsPositionSize(orderQuantity)
  const hasCurrentPosition = Boolean(currentPosition?.exists && currentPositionDxyExposureRaw > 0n)
  const prevHasCurrentPositionRef = useRef(hasCurrentPosition)
  useEffect(() => {
    if ((prevHasCurrentPositionRef.current && !hasCurrentPosition) || isReduceOnlyDisabled) {
      setIsReduceOnlyState(false)
    }
    prevHasCurrentPositionRef.current = hasCurrentPosition
  }, [hasCurrentPosition, isReduceOnlyDisabled])
  const isOppositePositionDirection = hasCurrentPosition && currentPosition !== undefined && direction !== currentPosition.direction
  const isReducingCurrentPosition = isReviewOpen && reviewSnapshot ? reviewSnapshot.isClose : hasCurrentPosition && (isReduceOnly || isOppositePositionDirection)
  const isOracleFrozenClose = oracleFrozen && isReducingCurrentPosition
  const effectiveOrderDirection = isReviewOpen && reviewSnapshot ? reviewSnapshot.direction : isReducingCurrentPosition && currentPosition?.direction
    ? currentPosition.direction
    : direction
  const pendingCloseOrders = currentPosition?.exists
    ? pendingOrders.filter((order) => (
        order.isReduceOnly &&
        order.direction === currentPosition.direction &&
        order.sizeDelta > 0n
      ))
    : []
  const pendingCloseSizeRaw = pendingCloseOrders.reduce((total, order) => total + order.sizeDelta, 0n)
  const hasPendingOrderDependencies = pendingOrders.length > 0 || (pendingOrderCount ?? 0) > 0
  const reservedCloseSizeRaw = currentPosition?.size === undefined
    ? 0n
    : minBigInt(pendingCloseSizeRaw, currentPosition.size)
  const availableCloseSizeRaw = currentPosition?.size === undefined || currentPosition.size <= reservedCloseSizeRaw
    ? 0n
    : currentPosition.size - reservedCloseSizeRaw
  const firstPendingCloseOrder = pendingCloseOrders
    .filter((order) => order.expiryTime !== undefined)
    .sort((a, b) => {
      const aExpiry = a.expiryTime ?? 0n
      const bExpiry = b.expiryTime ?? 0n
      return aExpiry < bExpiry ? -1 : aExpiry > bExpiry ? 1 : 0
    })
    .at(0) ?? pendingCloseOrders.at(0)
  const firstPendingCloseSecondsToExpiry = firstPendingCloseOrder?.expiryTime === undefined
    ? undefined
    : Number(firstPendingCloseOrder.expiryTime) - nowSeconds
  const pendingCloseContext = firstPendingCloseOrder === undefined
    ? 'An existing close order'
    : `Order #${firstPendingCloseOrder.orderId.toString()}`
  const pendingCloseExpiryContext = firstPendingCloseSecondsToExpiry === undefined
    ? ''
    : firstPendingCloseSecondsToExpiry <= 0
      ? isSponsoredAccountConfigured
        ? ` It is expired and awaiting keeper cleanup.`
        : ` It is expired and can be cleaned up.`
      : ` It expires in ${formatDuration(firstPendingCloseSecondsToExpiry)}.`
  const selectedOpenCapacityAssets = direction === 'long' ? longOpenCapacityAssets : shortOpenCapacityAssets
  const maxProtectionRewardsAssets = isProtectionEnabled && !currentPosition?.exists
    ? protectionConfiguration?.triggerBountyAssets !== undefined && protectionConfiguration.executionBountyAssets !== undefined
      ? protectionConfiguration.triggerBountyAssets + protectionConfiguration.executionBountyAssets
      : undefined
    : 0n
  // Keep polled oracle price and carry-adjusted balance steady between periodic
  // refreshes so 2-second market/account polling does not abort in-flight
  // quotes or continuously reset the preview while the user is idle.
  const previewMarketResetKey = orderPreparationKey([
    address,
    chainId,
    effectiveOrderDirection,
    isReducingCurrentPosition,
    isReduceOnly,
    isMaxOpenIntent ? 'max' : isFullCloseIntent ? 'full-close' : enteredOrderSizeRaw,
    activeLeverage,
    maxProtectionRewardsAssets,
    isReviewOpen,
    oracleFrozen,
  ])
  const [initialPreviewSyncedAt] = useState(Date.now)
  const [settledPreviewMarket, setSettledPreviewMarket] = useState<{
    oraclePrice?: bigint
    availableToTrade?: bigint
    resetKey: string
    syncedAt: number
  }>(() => ({
    oraclePrice: oraclePriceRaw,
    availableToTrade: availableToTradeRaw,
    resetKey: previewMarketResetKey,
    syncedAt: initialPreviewSyncedAt,
  }))
  const resetKeyChanged = settledPreviewMarket.resetKey !== previewMarketResetKey
  const availableToTradeChanged = settledPreviewMarket.availableToTrade !== availableToTradeRaw
  const shouldSyncOraclePriceImmediately =
    resetKeyChanged ||
    (settledPreviewMarket.oraclePrice === undefined) !== (oraclePriceRaw === undefined)
  const shouldSyncAvailableImmediately =
    resetKeyChanged ||
    (availableToTradeChanged && (
      (settledPreviewMarket.availableToTrade === undefined) !== (availableToTradeRaw === undefined) ||
      !currentPosition?.exists
    ))
  const quoteOraclePriceRaw = shouldSyncOraclePriceImmediately
    ? oraclePriceRaw
    : settledPreviewMarket.oraclePrice
  const quoteAvailableToTradeRaw = shouldSyncAvailableImmediately
    ? availableToTradeRaw
    : settledPreviewMarket.availableToTrade
  const isCorrectChain = chainId === PERPS_ARBITRUM_SEPOLIA_CHAIN_ID
  const isConnectedOnActiveChain = isConnected && isCorrectChain
  const previewAccount = isConnectedOnActiveChain && address ? address : zeroAddress
  const maxOpenQuote = usePerpsMaxOpenQuote({
    enabled: enableLiveTrading && isConnectedOnActiveChain &&
      !isReducingCurrentPosition && !isReduceOnly && !oracleFrozen,
    account: address,
    side: directionToPerpsSide(effectiveOrderDirection),
    availableAssets: quoteAvailableToTradeRaw,
    oraclePrice: quoteOraclePriceRaw,
    publishTime: oraclePublishTime,
    protectionRewardsAssets: maxProtectionRewardsAssets,
    selectedMaxLeverageBps: Math.round(activeLeverage * 10_000),
  })
  const maxOpenSizeRaw = maxOpenQuote.quote?.preview.valid ? maxOpenQuote.quote.maxSizeDelta : 0n
  const maxOpenDisplayQuote = maxOpenQuote.displayQuote ?? maxOpenQuote.quote
  const maxOpenDisplaySizeRaw = maxOpenDisplayQuote?.preview.valid ? maxOpenDisplayQuote.maxSizeDelta : 0n
  const isMaxOpenRefreshing = !isReducingCurrentPosition && maxOpenQuote.isFetching && maxOpenDisplayQuote?.preview.valid === true
  const maxOpenQuoteMessage = maxOpenQuote.error
    ? 'Maximum size quote failed. Refresh market data or enter a quantity manually.'
    : maxOpenDisplayQuote?.maxSizeDelta === 0n
      ? maxOpenDisplayQuote.preview.valid
        ? 'Available margin cannot fund an opening order at the selected leverage.'
        : getPerpsOpenRevertMessage(maxOpenDisplayQuote.preview.invalidReason || maxOpenDisplayQuote.limitingReason)
      : undefined
  const maxOrderSizeRaw = isReducingCurrentPosition ? availableCloseSizeRaw : maxOpenSizeRaw
  const maxOrderDisplaySizeRaw = isReducingCurrentPosition ? availableCloseSizeRaw : maxOpenDisplaySizeRaw
  const maxOrderQuantityDisplayAmount = unformatQuantityInput(formatPerpsPositionSize(maxOrderDisplaySizeRaw, 0))
  const maxOrderQuantityInputAmount = unformatQuantityInput(formatPerpsPositionSize(maxOrderSizeRaw, 0))
  const canUseMaxOrderQuantity = maxOrderSizeRaw > 0n &&
    (isReducingCurrentPosition || (!maxOpenQuote.isPending && !maxOpenQuote.isFetching && !maxOpenQuote.error))
  const isMaxOrderQuantitySelected = isReducingCurrentPosition ? isFullCloseIntent : isMaxOpenIntent
  const orderQuantityShortcuts = ([25, 50, 75] as const).map((percentage) => ({
    percentage,
    sizeDelta: quantizePerpsPositionSize(maxOrderDisplaySizeRaw * BigInt(percentage) / 100n, 'down'),
  }))
  const fallbackCurrentPositionSizeRaw = quantizePerpsPositionSize(
    parsePerpsPositionSize(currentPositionDisplayAmount),
    'down'
  )
  const currentPositionFillSizeRaw = currentPosition?.exists
    ? isReducingCurrentPosition ? availableCloseSizeRaw : currentPosition.size
    : fallbackCurrentPositionSizeRaw
  const currentPositionFillQuantity = unformatQuantityInput(formatPerpsPositionSize(currentPositionFillSizeRaw, 0))
  const canUseCurrentPosition = isReducingCurrentPosition
    ? canUseMaxOrderQuantity
    : hasCurrentPositionDisplayAmount && currentPositionFillSizeRaw > 0n
  const availableToTradeFillSizeRaw = quantizePerpsPositionSize(
    dxyExposureToSizeDelta(parsePerpsAssets(availableToTradeDisplayAmount), oraclePriceRaw) ?? 0n,
    'down'
  )
  const availableToTradeFillQuantity = unformatQuantityInput(formatPerpsPositionSize(availableToTradeFillSizeRaw, 0))
  const effectiveOrderSizeRaw = isFullCloseIntent && isReducingCurrentPosition
    ? availableCloseSizeRaw
    : isMaxOpenIntent && !isReducingCurrentPosition && !isReviewOpen ? maxOpenSizeRaw : enteredOrderSizeRaw
  const orderQuantityInputValue = (isFullCloseIntent && isReducingCurrentPosition) || (isMaxOpenIntent && !isReducingCurrentPosition && !isReviewOpen)
    ? maxOrderQuantityDisplayAmount
    : orderQuantity
  const orderSizeDelta = isReviewOpen && reviewSnapshot && !reviewSnapshot.maxSize ? reviewSnapshot.sizeDelta : effectiveOrderSizeRaw
  const calculationOraclePriceRaw = (isReviewOpen && reviewSnapshot ? reviewSnapshot.oraclePrice : oraclePriceRaw) ?? (
    enableLiveTrading ? undefined : BigInt(Math.round(MOCK_PREVIEW_PRICE * 100_000_000))
  )
  const quoteCalculationOraclePriceRaw = (isReviewOpen && reviewSnapshot ? reviewSnapshot.oraclePrice : quoteOraclePriceRaw) ?? (
    enableLiveTrading ? undefined : BigInt(Math.round(MOCK_PREVIEW_PRICE * 100_000_000))
  )
  const orderDxyExposureAssets = orderSizeDelta > 0n
    ? sizeDeltaToNotionalAssets(
        orderSizeDelta,
        oraclePriceToDisplayDxyPrice(calculationOraclePriceRaw)
      ) ?? 0n
    : 0n
  const isFullCloseOrder = isReducingCurrentPosition &&
    !hasPendingOrderDependencies &&
    currentPosition?.size !== undefined &&
    currentPosition.size > 0n &&
    orderSizeDelta === currentPosition.size
  const isOrderQuantityAligned = isFullCloseOrder ||
    quantizePerpsPositionSize(orderSizeDelta, 'down') === orderSizeDelta
  const contractNotionalAssets = orderSizeDelta > 0n
    ? sizeDeltaToNotionalAssets(orderSizeDelta, calculationOraclePriceRaw) ?? 0n
    : 0n
  const quoteContractNotionalAssets = orderSizeDelta > 0n
    ? sizeDeltaToNotionalAssets(orderSizeDelta, quoteCalculationOraclePriceRaw) ?? 0n
    : 0n
  // Keeper rewards stay outside the engine margin. The canonical quote then
  // funds the position's reserves and selected leverage for every size.
  const estimatedKeeperBountyAssets = isReducingCurrentPosition ? 0n : estimateOpenBountyAssetsRaw(contractNotionalAssets)
  const quoteEstimatedKeeperBountyAssets = isReducingCurrentPosition ? 0n : estimateOpenBountyAssetsRaw(quoteContractNotionalAssets)
  const unconstrainedPreviewMarginBudget =
    (quoteContractNotionalAssets + (currentPosition?.estimatedNotionalAssets ?? 0n)) * 3n +
    UNCONSTRAINED_PREVIEW_BUDGET_FLOOR_ASSETS
  const accountOpenMarginBudget =
    isConnectedOnActiveChain &&
    quoteAvailableToTradeRaw !== undefined &&
    maxProtectionRewardsAssets !== undefined
      ? perpsMaxOpenMarginBudget(
          quoteAvailableToTradeRaw,
          quoteEstimatedKeeperBountyAssets,
          maxProtectionRewardsAssets
        )
      : undefined
  const simulateUnfundedPreview = !isConnectedOnActiveChain || quoteAvailableToTradeRaw === 0n
  const openMarginBudget = simulateUnfundedPreview
    ? unconstrainedPreviewMarginBudget
    : accountOpenMarginBudget
  const openMarginInputs = useMemo(() => ({
    account: previewAccount,
    side: directionToPerpsSide(effectiveOrderDirection),
    sizeDelta: orderSizeDelta,
    marginBudget: openMarginBudget,
    oraclePrice: quoteCalculationOraclePriceRaw,
    selectedMaxLeverageBps: Math.round(activeLeverage * 10_000),
    simulateFundedBalance: simulateUnfundedPreview,
  }), [previewAccount, effectiveOrderDirection, orderSizeDelta, openMarginBudget,
    quoteCalculationOraclePriceRaw, activeLeverage, simulateUnfundedPreview])
  const openMarginEditKey = orderPreparationKey([
    previewAccount,
    effectiveOrderDirection,
    orderSizeDelta,
    maxProtectionRewardsAssets,
    Math.round(activeLeverage * 10_000),
    simulateUnfundedPreview,
  ])
  const debouncedOpenMarginEditKey = useDebouncedValue(openMarginEditKey, TRADE_PREVIEW_DEBOUNCE_MS)
  const shouldQuoteOpenMargin = enableLiveTrading &&
    !isReducingCurrentPosition && !isReviewOpen && orderSizeDelta > 0n && isOrderQuantityAligned &&
    quoteCalculationOraclePriceRaw !== undefined && quoteCalculationOraclePriceRaw > 0n && (oraclePublishTime ?? 0) > 0
  const isOpenMarginDebouncing = shouldQuoteOpenMargin && debouncedOpenMarginEditKey !== openMarginEditKey
  const openMarginQuote = usePerpsOpenMargin({ ...openMarginInputs, enabled: shouldQuoteOpenMargin && !isOpenMarginDebouncing })
  const effectiveOpenMarginPreview = shouldQuoteOpenMargin && !isOpenMarginDebouncing
    ? (openMarginQuote.preview ?? openMarginQuote.displayPreview)
    : undefined
  const hasDirectOpenPreview = !isReducingCurrentPosition && effectiveOpenMarginPreview !== undefined
  const isOpenMarginBlocking = shouldQuoteOpenMargin && (
    isOpenMarginDebouncing ||
    (openMarginQuote.isPending && effectiveOpenMarginPreview === undefined)
  )
  const marginAssets = isReducingCurrentPosition ? 0n
    : isReviewOpen && reviewSnapshot ? reviewSnapshot.marginAssets
      : effectiveOpenMarginPreview?.marginDeltaAssets ?? (isMaxOpenIntent ? maxOpenQuote.marginDelta ?? 0n
        : activeLeverage > 0 ? quoteContractNotionalAssets / BigInt(activeLeverage) : 0n
      )
  const defaultMaxLeverageEquityAssets = contractNotionalAssets > 0n
    ? (contractNotionalAssets + BigInt(DEFAULT_MAX_LEVERAGE) - 1n) / BigInt(DEFAULT_MAX_LEVERAGE)
    : 0n
  const intradayEntryCapEquityAssets = contractNotionalAssets > 0n && intradayEntryMaxLeverage !== undefined
    ? (contractNotionalAssets + BigInt(intradayMaxLeverage) - 1n) / BigInt(intradayMaxLeverage)
    : 0n
  const estimatedMaintenanceMarginAssets = maintenanceMarginBps !== undefined && contractNotionalAssets > 0n
    ? (contractNotionalAssets * maintenanceMarginBps) / 10_000n
    : undefined
  const estimatedFadMaintenanceMarginAssets = fadMarginBps !== undefined && contractNotionalAssets > 0n
    ? (contractNotionalAssets * fadMarginBps) / 10_000n
    : undefined
  const executionFeeBpsRaw = executionFeeBps ?? BigInt(EXECUTION_FEE_BPS)
  const protocolExecutionFeeRaw = executionFeeAssetsRaw(contractNotionalAssets, executionFeeBpsRaw)
  const minOpenSlippagePercent = minOpenSlippageToleranceBps !== undefined
    ? Number(minOpenSlippageToleranceBps) / 100
    : MIN_OPEN_SLIPPAGE_PERCENT
  const openSlippageOptions = useMemo(
    () => getOpenSlippageOptions(minOpenSlippagePercent),
    [minOpenSlippagePercent]
  )
  const slippageOptions = isReducingCurrentPosition ? CLOSE_SLIPPAGE_OPTIONS : openSlippageOptions
  const effectiveSlippage = isReducingCurrentPosition
    ? Math.max(slippage, 0)
    : Math.max(slippage, minOpenSlippagePercent)
  const slippageNumber = isOracleFrozenClose
    ? DEFAULT_ORACLE_FROZEN_SLIPPAGE
    : isReviewOpen && reviewSnapshot ? reviewSnapshot.slippagePercent : effectiveSlippage
  const previewPrice = oraclePriceRaw
    ? displayDxyPriceNumber(oraclePriceRaw)
    : enableLiveTrading
      ? undefined
      : 2 - MOCK_PREVIEW_PRICE
  const rawExecutionLimit = oraclePriceRaw
    ? getPerpsTargetPrice({ direction: effectiveOrderDirection, isClose: isReducingCurrentPosition, oraclePrice: oraclePriceRaw, slippagePercent: slippageNumber })
    : undefined
  const committedSlippageNumber = committedSlippage ?? slippageNumber
  const liquidationPrice = previewPrice === undefined
    ? undefined
    : direction === 'long'
      ? previewPrice * 0.945
      : previewPrice * 1.055
  const summaryDxyExposureAssets = orderDxyExposureAssets
  const orderSummary = buildOrderSummary({
    currentPositionSide: currentPositionSideValue,
    currentPositionDxyExposureAssets: currentPositionDxyExposureRaw,
    direction,
    isReduceOnly,
    leverage: activeLeverage,
    dxyExposureAssets: summaryDxyExposureAssets,
  })
  const openFundingRequirementAssets = marginAssets + estimatedKeeperBountyAssets + (maxProtectionRewardsAssets ?? 0n)
  const marginShortfall = !isReducingCurrentPosition &&
    availableToTradeRaw !== undefined &&
    openFundingRequirementAssets > availableToTradeRaw
    ? openFundingRequirementAssets - availableToTradeRaw
    : 0n
  const isZeroSize = orderSizeDelta <= 0n
  const orderQuantityValidationError = !isZeroSize && !isOrderQuantityAligned
    ? 'Order quantity must be a multiple of 100 PLXY.'
    : undefined
  const previewPublishTime = BigInt(oraclePublishTime ?? 0)
  const hasTradePreviewInputs = enableLiveTrading &&
    (!isReducingCurrentPosition || isConnectedOnActiveChain) &&
    orderSizeDelta > 0n &&
    isOrderQuantityAligned &&
    oraclePriceRaw !== undefined &&
    oraclePriceRaw > 0n
  const shouldReadTradePreview = enableLiveTrading &&
    (!isReducingCurrentPosition || isConnectedOnActiveChain) &&
    orderSizeDelta > 0n &&
    isOrderQuantityAligned &&
    quoteOraclePriceRaw !== undefined &&
    quoteOraclePriceRaw > 0n &&
    (isReducingCurrentPosition || previewPublishTime > 0n)
  const previewRequestSide = isReducingCurrentPosition
    ? 0
    : directionToPerpsSide(effectiveOrderDirection)
  const previewRequestMargin = isReducingCurrentPosition ? 0n : marginAssets
  const tradePreviewRequest = useMemo<TradePreviewRequest | undefined>(() => {
    if (!shouldReadTradePreview) return undefined

    if (isReducingCurrentPosition) {
      return {
        kind: 'close',
        account: address ?? zeroAddress,
        sizeDelta: orderSizeDelta,
        oraclePrice: quoteOraclePriceRaw,
      }
    }

    return {
      kind: 'open',
      account: previewAccount,
      side: previewRequestSide,
      sizeDelta: orderSizeDelta,
      marginDelta: previewRequestMargin,
      oraclePrice: quoteOraclePriceRaw,
    }
  }, [
    address,
    isReducingCurrentPosition,
    orderSizeDelta,
    previewAccount,
    previewRequestMargin,
    previewRequestSide,
    quoteOraclePriceRaw,
    shouldReadTradePreview,
  ])
  // Debounce user edits (size, leverage, direction, TP/SL) without re-debouncing
  // background market/account polling updates.
  const tradePreviewEditKey = tradePreviewRequest === undefined
    ? undefined
    : tradePreviewRequest.kind === 'close'
      ? orderPreparationKey(['close', tradePreviewRequest.account, tradePreviewRequest.sizeDelta])
      : orderPreparationKey([
          'open',
          tradePreviewRequest.account,
          tradePreviewRequest.side,
          tradePreviewRequest.sizeDelta,
          Math.round(activeLeverage * 10_000),
          maxProtectionRewardsAssets,
        ])
  const debouncedTradePreviewEditKey = useDebouncedValue(
    tradePreviewEditKey,
    TRADE_PREVIEW_DEBOUNCE_MS
  )
  // Opening review is an explicit preflight boundary: read its exact current
  // inputs immediately, while free-form ticket edits remain debounced.
  const isTradePreviewDebouncing = !isReviewOpen && tradePreviewEditKey !== undefined &&
    debouncedTradePreviewEditKey !== tradePreviewEditKey
  const isTradePreviewQueryEnabled =
    tradePreviewRequest !== undefined &&
    !hasDirectOpenPreview &&
    !isTradePreviewDebouncing &&
    !isOpenMarginBlocking &&
    !openMarginQuote.error
  const {
    data: tradePreviewData,
    isLoading: isTradePreviewLoading,
    isFetching: isTradePreviewFetching,
  } = useReadContracts({
    contracts: isTradePreviewQueryEnabled
      ? [
          tradePreviewRequest.kind === 'close'
            ? {
                chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
                address: PERPS_ARBITRUM_SEPOLIA.cfdEngineLens,
                abi: PERPS_CFD_ENGINE_LENS_ABI,
                functionName: 'previewClose',
                args: [
                  tradePreviewRequest.account,
                  tradePreviewRequest.sizeDelta,
                  tradePreviewRequest.oraclePrice,
                ],
              } as const
            : {
                chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
                address: PERPS_ARBITRUM_SEPOLIA.cfdEngineLens,
                abi: PERPS_CFD_ENGINE_LENS_ABI,
                functionName: 'previewOpen',
                args: [
                  tradePreviewRequest.account,
                  tradePreviewRequest.side,
                  tradePreviewRequest.sizeDelta,
                  tradePreviewRequest.marginDelta,
                  tradePreviewRequest.oraclePrice,
                ],
              } as const,
        ]
      : [],
    query: {
      enabled: isTradePreviewQueryEnabled,
      refetchInterval: 15_000,
      meta: { tradePreviewDisplayKey: tradePreviewEditKey },
      placeholderData: (previous, previousQuery) =>
        isTradePreviewQueryEnabled &&
        tradePreviewEditKey !== undefined &&
        previousQuery?.meta?.tradePreviewDisplayKey === tradePreviewEditKey &&
        previousQuery.state.status === 'success'
          ? previous
          : undefined,
    },
  })
  const activeTradePreviewData = isTradePreviewQueryEnabled ? tradePreviewData : undefined
  const openPreview = !isReducingCurrentPosition
    ? (hasDirectOpenPreview
        ? parseOpenPreview(effectiveOpenMarginPreview)
        : parseOpenPreview(readResult(activeTradePreviewData, 0)))
      ?? (!enableLiveTrading ? openPreviewFixture : undefined)
    : undefined
  const closePreview = isReducingCurrentPosition
    ? parseClosePreview(readResult(activeTradePreviewData, 0))
      ?? (!enableLiveTrading ? closePreviewFixture : undefined)
    : undefined
  const tradePreviewFailure = hasDirectOpenPreview
    ? undefined
    : readFailure(activeTradePreviewData, 0)
  const currentTradePreview = isReducingCurrentPosition ? closePreview : openPreview
  const isTradePreviewPending = isOpenMarginBlocking || (
    shouldReadTradePreview && !hasDirectOpenPreview && (
      isTradePreviewDebouncing ||
      (isTradePreviewQueryEnabled && isTradePreviewLoading) ||
      (isTradePreviewQueryEnabled && isTradePreviewFetching && currentTradePreview === undefined)
    )
  )
  const isAnyPreviewQuoteInFlight =
    maxOpenQuote.isFetching ||
    openMarginQuote.isFetching ||
    (isTradePreviewQueryEnabled && isTradePreviewFetching)
  const availableNeedsImmediateSync =
    availableToTradeChanged && (
      shouldSyncAvailableImmediately ||
      marginShortfall > 0n ||
      (currentTradePreview !== undefined && !currentTradePreview.valid) ||
      (availableToTradeRaw !== undefined && availableToTradeRaw < openFundingRequirementAssets)
    )
  useEffect(() => {
    const marketChanged =
      settledPreviewMarket.oraclePrice !== oraclePriceRaw ||
      availableToTradeChanged ||
      resetKeyChanged
    if (!marketChanged) return undefined

    if (shouldSyncOraclePriceImmediately) {
      const timeout = globalThis.setTimeout(() => {
        setSettledPreviewMarket({
          oraclePrice: oraclePriceRaw,
          availableToTrade: availableToTradeRaw,
          resetKey: previewMarketResetKey,
          syncedAt: Date.now(),
        })
      }, 0)
      return () => {
        globalThis.clearTimeout(timeout)
      }
    }
    if (availableNeedsImmediateSync) {
      const timeout = globalThis.setTimeout(() => {
        setSettledPreviewMarket((current) => ({
          ...current,
          availableToTrade: availableToTradeRaw,
        }))
      }, 0)
      return () => {
        globalThis.clearTimeout(timeout)
      }
    }
    if (isAnyPreviewQuoteInFlight) return undefined

    const remainingMs = Math.max(0, PREVIEW_MARKET_REFRESH_INTERVAL_MS - (Date.now() - settledPreviewMarket.syncedAt))
    const timeout = globalThis.setTimeout(() => {
      setSettledPreviewMarket({
        oraclePrice: oraclePriceRaw,
        availableToTrade: availableToTradeRaw,
        resetKey: previewMarketResetKey,
        syncedAt: Date.now(),
      })
    }, remainingMs)
    return () => {
      globalThis.clearTimeout(timeout)
    }
  }, [
    availableNeedsImmediateSync,
    availableToTradeChanged,
    availableToTradeRaw,
    isAnyPreviewQuoteInFlight,
    oraclePriceRaw,
    previewMarketResetKey,
    resetKeyChanged,
    settledPreviewMarket.oraclePrice,
    settledPreviewMarket.syncedAt,
    shouldSyncOraclePriceImmediately,
  ])
  const minOpenDxyExposureAssets = minOpenNotionalAssets === undefined
    ? undefined
    : quantizedDxyExposureFromContractNotional(minOpenNotionalAssets, oraclePriceRaw, 'up') ?? minOpenNotionalAssets
  const minNewPositionDxyExposureAssets = minNewPositionNotionalAssets === undefined
    ? undefined
    : quantizedDxyExposureFromContractNotional(minNewPositionNotionalAssets, oraclePriceRaw, 'up') ?? minNewPositionNotionalAssets
  const minPartialCloseSizeRaw = minNewPositionNotionalAssets === undefined || oraclePriceRaw === undefined || oraclePriceRaw <= 0n
    ? undefined
    : quantizePerpsPositionSize(
        notionalAssetsToSizeDelta(minNewPositionNotionalAssets, oraclePriceRaw),
        'up'
      )
  const isOpeningFromZero = !currentPosition?.exists && !isReducingCurrentPosition
  const effectiveMinOpenContractNotionalAssets = isOpeningFromZero
    ? minOpenNotionalAssets === undefined && minNewPositionNotionalAssets === undefined
      ? undefined
      : maxBigInt(minOpenNotionalAssets ?? 0n, minNewPositionNotionalAssets ?? 0n)
    : minOpenNotionalAssets
  const effectiveMinOpenSizeRaw =
    effectiveMinOpenContractNotionalAssets !== undefined &&
    effectiveMinOpenContractNotionalAssets > 0n &&
    oraclePriceRaw !== undefined &&
    oraclePriceRaw > 0n
      ? notionalAssetsToQuantizedSizeDelta(effectiveMinOpenContractNotionalAssets, oraclePriceRaw, 'up')
      : undefined
  const effectiveMinOpenDxyExposureAssets = isOpeningFromZero
    ? maxBigInt(minOpenDxyExposureAssets ?? 0n, minNewPositionDxyExposureAssets ?? 0n)
    : minOpenDxyExposureAssets
  const disconnectedPresetSizes = useMemo(() => {
    const minSize = effectiveMinOpenSizeRaw !== undefined && effectiveMinOpenSizeRaw > 0n
      ? effectiveMinOpenSizeRaw
      : 0n
    const unique: bigint[] = []
    for (const candidate of DISCONNECTED_PRESET_SIZES) {
      if (candidate >= minSize && !unique.includes(candidate)) {
        unique.push(candidate)
      }
    }
    if (unique.length < 4 && minSize > 0n) {
      if (!unique.includes(minSize)) unique.unshift(minSize)
      for (const multiplier of [2n, 5n, 10n, 25n]) {
        if (unique.length >= 4) break
        const next = quantizePerpsPositionSize(minSize * multiplier, 'up')
        if (next > minSize && !unique.includes(next)) {
          unique.push(next)
        }
      }
    }
    return unique.slice(0, 4)
  }, [effectiveMinOpenSizeRaw])
  const selectedOpenDxyCapacityAssets = selectedOpenCapacityAssets === undefined
    ? undefined
    : quantizedDxyExposureFromContractNotional(selectedOpenCapacityAssets, oraclePriceRaw, 'down') ?? selectedOpenCapacityAssets
  const oldestPendingOrderSecondsToExpiry = firstPendingOrderExpiryTime === undefined
    ? undefined
    : Number(firstPendingOrderExpiryTime) - nowSeconds
  const canCleanupOldestPendingOrder = enableLiveTrading &&
    !isSponsoredAccountConfigured &&
    firstPendingOrderId !== undefined &&
    oldestPendingOrderSecondsToExpiry !== undefined &&
    oldestPendingOrderSecondsToExpiry <= 0
  const protectionCommitsEnabled = identity.manifest === null || identity.manifest.kernel.protectionCommitsEnabled
  const effectiveActivePositionProtectionId = activePositionProtection?.protectionId ?? activePositionProtectionId
  const hasArmedPositionProtection = activePositionProtection?.status === 2 && effectiveActivePositionProtectionId > 0n
  const canCancelProtectionOnFullClose = hasArmedPositionProtection && isFullCloseOrder
  const canAttachProtection = protectionCommitsEnabled && !isReduceOnly && !currentPosition?.exists && !isReducingCurrentPosition && effectiveActivePositionProtectionId === 0n
  const protectionPriceContext = {
    direction: effectiveOrderDirection,
    rawMark: oraclePriceRaw,
    cap: protectionCapPrice,
    position: openPreview?.valid && !isTradePreviewPending
      ? { entryPrice: openPreview.postEntryPrice, size: openPreview.postSize, marginAssets: openPreview.postMarginAssets }
      : !enableLiveTrading && oraclePriceRaw !== undefined
        ? { entryPrice: oraclePriceRaw, size: orderSizeDelta, marginAssets }
        : undefined,
    liquidationThreshold: openPreview?.valid && !isTradePreviewPending
      ? openPreview.hasLiquidationPrice ? { status: 'boundary' as const, price: openPreview.liquidationPrice } : { status: 'out-of-range' as const }
      : enableLiveTrading ? { status: 'unavailable' as const } : undefined,
    liquidationPrice: openPreview?.valid && !isTradePreviewPending && openPreview.hasLiquidationPrice ? openPreview.liquidationPrice : undefined,
  }
  const protectionInput = (() => {
    if (!canAttachProtection || !isProtectionEnabled) return {}
    try {
      if (!protectionConfiguration?.enabled) throw new Error('New TP/SL protections are currently disabled')
      if (oraclePriceRaw === undefined || protectionCapPrice === undefined) throw new Error('Waiting for the current market price')
      // Recheck the fixed review prices when market/account previews refresh.
      if (isReviewOpen && reviewSnapshot?.positionProtection) {
        validateProtectionParams(reviewSnapshot.positionProtection, effectiveOrderDirection, oraclePriceRaw, protectionCapPrice, protectionPriceContext.liquidationPrice, protectionPriceContext.liquidationThreshold)
        return { params: reviewSnapshot.positionProtection }
      }
      return { params: protectionParamsFromInputs({ ...protectionDraft, ...protectionPriceContext, rawMark: oraclePriceRaw, cap: protectionCapPrice }) }
    } catch (error) { return { error: error instanceof Error ? error.message : 'Invalid TP/SL triggers' } }
  })()
  const openCapacityAndMinValidation: PerpsValidationIssue | undefined = (() => {
    if (isReducingCurrentPosition || isReduceOnly) return undefined
    if (
      selectedOpenDxyCapacityAssets !== undefined &&
      effectiveMinOpenDxyExposureAssets !== undefined &&
      selectedOpenDxyCapacityAssets < effectiveMinOpenDxyExposureAssets
    ) {
      return {
        reason: 'size_or_capacity',
        message: getOpenCapacityUnavailableMessage({
          direction,
          isOpeningFromZero,
          minimumDxyExposureAssets: effectiveMinOpenDxyExposureAssets,
        }),
      }
    }
    if (
      effectiveMinOpenDxyExposureAssets !== undefined &&
      orderDxyExposureAssets < effectiveMinOpenDxyExposureAssets
    ) {
      const minimumLabel = isOpeningFromZero ? 'Minimum new position' : 'Minimum order size'
      const minimumText = effectiveMinOpenSizeRaw !== undefined && effectiveMinOpenSizeRaw > 0n
        ? `${formatPerpsPositionSize(effectiveMinOpenSizeRaw, 0)} PLXY (${formatPerpsAssets(effectiveMinOpenDxyExposureAssets)} ${PERPS_SETTLEMENT_TOKEN_LABEL})`
        : `${formatPerpsAssets(effectiveMinOpenDxyExposureAssets)} ${PERPS_SETTLEMENT_TOKEN_LABEL}`
      return {
        reason: 'size_or_capacity',
        message: `${minimumLabel} is ${minimumText}.`,
      }
    }
    if (selectedOpenDxyCapacityAssets !== undefined && orderDxyExposureAssets > selectedOpenDxyCapacityAssets) {
      return {
        reason: 'size_or_capacity',
        message: `Max ${directionLabel(direction)} PLXY Perp exposure is ${formatPerpsAssets(selectedOpenDxyCapacityAssets)} ${PERPS_SETTLEMENT_TOKEN_LABEL} before hitting the market skew cap.`,
      }
    }
    return undefined
  })()
  const disconnectedSizeValidation: PerpsValidationIssue | undefined = (() => {
    if (!enableLiveTrading || isConnectedOnActiveChain || isZeroSize) return undefined
    if (orderQuantityValidationError) {
      return { reason: 'invalid_size_quantum', message: orderQuantityValidationError }
    }
    if (openCapacityAndMinValidation) return openCapacityAndMinValidation
    if (
      !isReducingCurrentPosition &&
      !isReduceOnly &&
      !isTradePreviewPending &&
      openPreview !== undefined &&
      !openPreview.valid
    ) {
      return {
        reason: openRevertValidationReason(openPreview.invalidReason),
        message: getPerpsOpenRevertMessage(openPreview.invalidReason),
      }
    }
    return undefined
  })()
  const liveValidation: PerpsValidationIssue | undefined = (() => {
    if (!enableLiveTrading) return undefined
    if (!isConnected) return { reason: 'connect_wallet', message: 'Connect wallet to trade.' }
    if (isSponsoredAccountConfigured && identity.status !== 'ready') {
      return {
        reason: 'trading_account_not_ready',
        message: identity.error?.message ??
          'Confirm the Plether Trading Account before trading.',
      }
    }
    if (!isCorrectChain) return { reason: 'wrong_chain', message: `Switch to ${PERPS_NETWORK_NAME}.` }
    if (kernelOperationPending) {
      return {
        reason: 'trading_account_operation_pending',
        message: `${kernelPendingMessage} Check activity before reviewing a new order.`,
      }
    }
    if (sponsorshipPauseMessage) {
      return {
        reason: sponsorshipBlocker ? 'readiness_blocked' : 'gas_mode_unavailable',
        reasonCode: sponsorshipBlocker?.reason,
        message: sponsorshipPauseMessage,
      }
    }
    if (protectionInput.error) return { reason: 'invalid_protection_triggers', message: protectionInput.error }
    if (
      isReviewOpen &&
      reviewSnapshot?.cancelProtectionId !== undefined &&
      (!hasArmedPositionProtection || effectiveActivePositionProtectionId !== reviewSnapshot.cancelProtectionId)
    ) {
      return {
        reason: 'protection_changed_after_review',
        message: 'Active TP/SL changed after review. Close and review your order again.',
      }
    }
    if (effectiveActivePositionProtectionId > 0n && !canCancelProtectionOnFullClose) {
      if (activePositionProtection && [3, 8].includes(activePositionProtection.status)) {
        return {
          reason: 'active_position_protection',
          message: `Position protection #${effectiveActivePositionProtectionId.toString()} has already triggered a close. Open the TP/SL tab to monitor its progress.`,
        }
      }
      if (hasArmedPositionProtection) {
        return {
          reason: 'active_position_protection',
          message: isReducingCurrentPosition && !isZeroSize
            ? `Position protection #${effectiveActivePositionProtectionId.toString()} is active. Close the full position to remove TP/SL in one transaction, or remove TP/SL first for a partial reduction.`
            : `Position protection #${effectiveActivePositionProtectionId.toString()} is active. Close the full position to remove TP/SL in one transaction, or remove TP/SL first before placing another order.`,
        }
      }
      return {
        reason: 'active_position_protection',
        message: `Position protection #${effectiveActivePositionProtectionId.toString()} is active. Cancel or finalize it before placing a discretionary order.`,
      }
    }
    if (!oraclePriceRaw || oraclePriceRaw <= 0n) return { reason: 'oracle_unavailable', message: 'PLXY Perp price is not available.' }
    if (isZeroSize) return { reason: 'zero_size', message: 'Enter an order quantity.' }
    if (
      isReducingCurrentPosition &&
      currentPosition?.size !== undefined &&
      currentPosition.size > 0n &&
      availableCloseSizeRaw <= 0n &&
      pendingCloseSizeRaw >= currentPosition.size
    ) {
      return {
        reason: 'pending_close_covers_position',
        message: isSponsoredAccountConfigured
          ? `${pendingCloseContext} is already closing the full current position.${pendingCloseExpiryContext} Wait for keeper finalization or cleanup before submitting another reduce order.`
          : `${pendingCloseContext} is already closing the full current position.${pendingCloseExpiryContext} Execute it or clean it up before submitting another reduce order.`,
      }
    }
    if (orderQuantityValidationError) return { reason: 'invalid_size_quantum', message: orderQuantityValidationError }
    if (
      isOppositePositionDirection &&
      currentPosition.size > 0n &&
      orderSizeDelta > currentPosition.size
    ) {
      return {
        reason: 'one_step_flip',
        message: 'One-step flips are not supported yet. Reduce or close the current position first, then open the other side.',
      }
    }
    if (openCapacityAndMinValidation) return openCapacityAndMinValidation
    if (isReduceOnly && !currentPosition?.exists) return { reason: 'no_position', message: 'No current position to reduce.' }
    if (
      isReducingCurrentPosition &&
      availableCloseSizeRaw > 0n &&
      orderSizeDelta > availableCloseSizeRaw
    ) {
      return {
        reason: 'size_or_capacity',
        message: pendingCloseSizeRaw > 0n
          ? `Only ${formatPerpsPositionSize(availableCloseSizeRaw, 0)} PLXY is available to reduce because ${formatPerpsPositionSize(reservedCloseSizeRaw, 0)} PLXY is already reserved by pending close orders.`
          : `Only ${formatPerpsPositionSize(availableCloseSizeRaw, 0)} PLXY is available to reduce.`,
      }
    }
    if (
      isReducingCurrentPosition &&
      minPartialCloseSizeRaw !== undefined &&
      !isFullCloseOrder &&
      orderSizeDelta < minPartialCloseSizeRaw
    ) {
      const minimumLabel = `Minimum partial reduction is ${formatPerpsAssets(minNewPositionDxyExposureAssets)} ${PERPS_SETTLEMENT_TOKEN_LABEL}.`
      return {
        reason: 'size_or_capacity',
        message: hasPendingOrderDependencies
          ? `${minimumLabel} Finalize or clean up earlier pending orders before closing a smaller projected remainder.`
          : `${minimumLabel} Use Max to close the full position.`,
      }
    }
    if (
      pendingOrderCount !== undefined &&
      maxPendingOrders !== undefined &&
      BigInt(pendingOrderCount) >= maxPendingOrders
    ) {
      const expiryContext = oldestPendingOrderSecondsToExpiry === undefined
        ? 'Waiting for expiry data.'
        : oldestPendingOrderSecondsToExpiry <= 0
          ? Math.abs(oldestPendingOrderSecondsToExpiry) <= 1
            ? 'Oldest pending order expires now.'
            : `Oldest pending order expired ${formatDuration(Math.abs(oldestPendingOrderSecondsToExpiry))} ago.`
          : `Oldest pending order expires in ${formatDuration(oldestPendingOrderSecondsToExpiry)}.`

      return {
        reason: 'pending_order_limit',
        message: isSponsoredAccountConfigured
          ? `You already have ${pendingOrderCount.toString()} pending orders, which is the current account limit. ${expiryContext} Wait for the keeper to finalize or clean up an order before committing a new one.`
          : `You already have ${pendingOrderCount.toString()} pending orders, which is the current account limit. ${expiryContext} Execute or clean up an expired order before committing a new one.`,
      }
    }
    if (openMarginQuote.error) {
      return {
        reason: 'preview_unavailable',
        message: 'Margin quote failed. Refresh market data and retry before reviewing this order.',
      }
    }
    if (!isOpenMarginBlocking && effectiveOpenMarginPreview) {
      if (!effectiveOpenMarginPreview.valid) {
        return {
          reason: openRevertValidationReason(effectiveOpenMarginPreview.invalidReason),
          message: getPerpsOpenRevertMessage(effectiveOpenMarginPreview.invalidReason),
        }
      }
      const leverageBps = openPreviewLeverageBps(effectiveOpenMarginPreview, effectiveOpenMarginPreview.executionPrice)
      if (leverageBps === undefined || leverageBps > BigInt(Math.round(activeLeverage * 10_000))) {
        return {
          reason: 'margin_shortfall',
          message: 'Available margin cannot fund this order at the selected leverage. Reduce size or deposit more margin.',
        }
      }
    }
    if (marginShortfall > 0n && !isOpenMarginBlocking) {
      return {
        reason: 'margin_shortfall',
        message: `Deposit ${formatPerpsAssets(marginShortfall)} ${PERPS_SETTLEMENT_TOKEN_LABEL} more before committing this order.`,
      }
    }
    if (hasTradePreviewInputs && !isReducingCurrentPosition && previewPublishTime <= 0n) {
      return {
        reason: 'oracle_unavailable',
        message: 'Waiting for fresh oracle publish time before previewing this order.',
      }
    }
    // Every size must pass the exact funded preview before opening review.
    if (shouldReadTradePreview) {
      if (tradePreviewFailure) {
        return {
          reason: 'preview_unavailable',
          message: 'Trade preview failed. Refresh market data and retry before reviewing this order.',
        }
      }
      if (isTradePreviewPending) return undefined
      if (isReducingCurrentPosition) {
        if (closePreview === undefined) {
          return {
            reason: 'preview_unavailable',
            message: 'Trade preview is unavailable. Refresh market data and retry.',
          }
        }
        if (!closePreview.valid) {
          return {
            reason: closeInvalidValidationReason(closePreview.invalidReason),
            message: getPerpsCloseInvalidReasonMessage(closePreview.invalidReason),
          }
        }
      } else {
        if (openPreview === undefined) {
          return {
            reason: 'preview_unavailable',
            message: 'Trade preview is unavailable. Refresh market data and retry.',
          }
        }
        if (!openPreview.valid) {
          return {
            reason: openRevertValidationReason(openPreview.invalidReason),
            message: getPerpsOpenRevertMessage(openPreview.invalidReason),
          }
        }
      }
    }
    return undefined
  })()
  const liveValidationError = liveValidation?.message
  const preparationIdentityKey = orderPreparationKey([
    identity.ownerAddress?.toLowerCase(), address?.toLowerCase(), chainId, identity.manifest,
  ])
  const reviewIdentityRef = useRef(preparationIdentityKey)
  useEffect(() => {
    if (reviewIdentityRef.current === preparationIdentityKey) return
    reviewIdentityRef.current = preparationIdentityKey
    setReviewSnapshot(undefined)
    // eslint-disable-next-line react-hooks/set-state-in-effect -- close open preview review when signing identity or chain changes
    if (lifecycleState === 'preview') setIsReviewOpen(false)
  }, [preparationIdentityKey, lifecycleState])
  const draftSnapshot = useMemo<PerpsOrderReviewSnapshot>(() => ({
    direction: effectiveOrderDirection,
    notionalAssets: contractNotionalAssets,
    sizeDelta: orderSizeDelta,
    marginAssets,
    oraclePrice: oraclePriceRaw ?? 0n,
    slippagePercent: slippageNumber,
    isClose: isReducingCurrentPosition,
    selectedMaxLeverageBps: Math.round(activeLeverage * 10_000),
    positionProtection: protectionInput.params,
    cancelProtectionId: canCancelProtectionOnFullClose ? effectiveActivePositionProtectionId : undefined,
    maxSize: isMaxOpenIntent && !isReducingCurrentPosition
      ? true : undefined,
  }), [effectiveOrderDirection, contractNotionalAssets, orderSizeDelta, marginAssets, oraclePriceRaw,
    slippageNumber, isReducingCurrentPosition, activeLeverage, protectionInput.params,
    canCancelProtectionOnFullClose, effectiveActivePositionProtectionId, isMaxOpenIntent])
  const stableCurrentPositionKey = currentPosition && [
    currentPosition.exists,
    currentPosition.side,
    currentPosition.size,
    currentPosition.entryPrice,
    currentPosition.marginAssets,
    currentPosition.vpiAccrued,
  ]
  const preparationAccountContextKey = orderPreparationKey([
    oraclePriceRaw,
    availableToTradeRaw,
    stableCurrentPositionKey,
    pendingOrders.map(order => [order.orderId, order.sizeDelta, order.isReduceOnly, order.status]),
    pendingOrderCount, effectiveActivePositionProtectionId, activePositionProtection?.status, protectionConfiguration, oracleFrozen, marketPhase,
  ])
  const draftPreparationKey = orderPreparationKey([
    preparationIdentityKey, draftSnapshot, availableToTradeRaw,
    stableCurrentPositionKey, pendingOrders, pendingOrderCount, effectiveActivePositionProtectionId, activePositionProtection?.status,
    protectionConfiguration, marketPhase,
  ])
  // Market/position polling must invalidate stale terms without scheduling a
  // complete three-price review every two seconds. Warm only after a trade
  // edit; the full candidate/context keys still govern reuse on opening Review.
  const backgroundPreparationKey = orderPreparationKey([
    preparationIdentityKey, effectiveOrderDirection,
    isReducingCurrentPosition, isReduceOnly,
    isMaxOpenIntent ? 'max' : isFullCloseIntent ? 'full-close' : orderSizeDelta,
    activeLeverage, slippageNumber, isProtectionEnabled, protectionDraft,
  ])
  const quantityDraftKey = orderPreparationKey([
    preparationIdentityKey, orderQuantity, isFullCloseIntent, isMaxOpenIntent,
  ])
  const quantityDraftKeyRef = useRef(quantityDraftKey)
  useLayoutEffect(() => {
    quantityDraftKeyRef.current = quantityDraftKey
  }, [quantityDraftKey])
  const candidateSnapshot = useMemo(() => isReviewOpen && reviewSnapshot
    ? { ...reviewSnapshot, slippagePercent: slippageNumber } : draftSnapshot,
  [isReviewOpen, reviewSnapshot, slippageNumber, draftSnapshot])
  const frozenPreparationKey = isReviewOpen && reviewSnapshot?.preparationKey ? reviewSnapshot.preparationKey : draftPreparationKey
  const readOnlyPreparationKey = orderPreparationKey([frozenPreparationKey, slippageNumber, gasReview?.preference.revision])
  const candidateKey = gasReview ? orderPreparationKey([readOnlyPreparationKey, isReviewOpen]) : readOnlyPreparationKey
  const canPrepare = enableLiveTrading && (!isReviewOpen || !reviewSnapshot?.identityKey || reviewSnapshot.identityKey === preparationIdentityKey) && lifecycleState === 'preview' && isConnected && isCorrectChain &&
    (!isSponsoredAccountConfigured || identity.status === 'ready') && !kernelOperationPending && !sponsorshipPauseMessage &&
    typeof prepareOrder === 'function'
  const preparation = usePerpsOrderPreparation({
    candidate: { key: candidateKey, input: candidateSnapshot },
    identityKey: preparationIdentityKey,
    backgroundKey: backgroundPreparationKey,
    contextKey: preparationAccountContextKey,
    readOnlyKey: gasReview ? readOnlyPreparationKey : undefined,
    reviewValid: !liveValidationError,
    mode: !canPrepare ? 'inactive' : isReviewOpen ? 'review'
      : !liveValidationError && !isTradePreviewPending && currentTradePreview?.valid ? 'background' : 'inactive',
    prepare: (input, signal) => prepareOrder({ ...input, signal, ...(gasReview ? { reviewGas: false } : {}) }),
    prepareReview: gasReview
      ? (input, signal, existingPrepared) => prepareOrder({ ...input, signal, reviewGas: true, existingPrepared })
      : undefined,
  })
  // Initial-open stories and the account panel's close action also freeze inputs.
  useEffect(() => {
    if (canPrepare && isReviewOpen && !reviewSnapshot && !liveValidationError) {
      // eslint-disable-next-line react-hooks/set-state-in-effect -- freeze review inputs when review opens without an existing snapshot
      setReviewSnapshot({ ...candidateSnapshot, preparationKey: frozenPreparationKey, identityKey: preparationIdentityKey })
    }
  }, [canPrepare, isReviewOpen, reviewSnapshot, liveValidationError, candidateSnapshot, frozenPreparationKey, preparationIdentityKey])
  const preparedOrder = isReviewOpen && preparation.matches ? preparation.result : undefined
  useEffect(() => {
    if (reviewSnapshot?.maxSize && preparedOrder) {
      // eslint-disable-next-line react-hooks/set-state-in-effect -- sync quantity input to reviewed max-size request delta
      setOrderQuantity(unformatQuantityInput(formatPerpsPositionSize(preparedOrder.request.sizeDelta, 0)))
    }
  }, [reviewSnapshot?.maxSize, preparedOrder])
  const preparationError = isReviewOpen && preparation.matches ? preparation.error : undefined
  const orderReviewSummary = preparationError instanceof PerpsOrderFundingShortfallError
    ? preparationError.reviewedOrder.reviewSummary
    : preparationError instanceof PerpsOrderReviewError ? preparationError.reviewSummary : undefined
  const reviewFundingShortfallAssets = preparationError instanceof PerpsOrderFundingShortfallError ? preparationError.shortfallAssets : undefined
  const isExecutionProtectionsLoading = canPrepare && isReviewOpen && (preparation.status === 'pending' || !preparation.matches)
  const executionProtectionsError = preparationError
    ? `${getPerpsErrorMessage(preparationError, 'review').replace(/\s*Support reference: (?:tx-)?[0-9a-f-]{36}/gi, '')}${preparation.supportReference ? `\n\nSupport reference: ${preparation.supportReference}` : ''}`
    : undefined
  const reviewChanges = perpsReviewChanges(preparation.previous, preparedOrder)
  const reviewedExecutionLimit = preparedOrder?.request.targetPrice ?? rawExecutionLimit
  const executionLimit = reviewedExecutionLimit === 0n
    ? null
    : reviewedExecutionLimit ? displayDxyPriceNumber(reviewedExecutionLimit) : !enableLiveTrading && Number.isFinite(slippageNumber)
      ? (2 - MOCK_PREVIEW_PRICE) * (direction === 'long' ? 1 + slippageNumber / 100 : 1 - slippageNumber / 100)
      : undefined
  const committedExecutionLimit = committedTargetPrice === undefined
    ? executionLimit
    : committedTargetPrice
  const requiresCloseReview = enableLiveTrading && isReviewOpen && isReducingCurrentPosition
  const activeReviewSummary = orderReviewSummary ?? preparedOrder?.reviewSummary
  const previewExecutionBountyAssets = activeReviewSummary?.executionBountyAssets
    ?? preparedOrder?.executionBountyAssets
    ?? (requiresCloseReview ? undefined : estimatedKeeperBountyAssets)
  const closeReviewAssessment = requiresCloseReview ? activeReviewSummary?.currentAssessment : undefined
  const fundingShortfallMessage = reviewFundingShortfallAssets === undefined
    ? undefined
    : `Deposit ${formatPerpsAssets(reviewFundingShortfallAssets)} ${PERPS_SETTLEMENT_TOKEN_LABEL} more or reduce the order before committing.`
  const preparedGasQuote = preparation.ready && !preparationError ? preparedOrder?.kernelQuote : undefined
  const reviewedGasQuote = preparedGasQuote?.mode === gasReview?.preference.mode ? preparedGasQuote : undefined
  const gasQuoteExpired = reviewedGasQuote !== undefined && !kernelQuoteIsFresh(reviewedGasQuote)
  const canConfirmGasReview = !gasReview || (gasReview.available && reviewedGasQuote !== undefined && !gasQuoteExpired)
  const reviewFooterError = executionProtectionsError ?? sponsorshipPauseMessage ?? (gasQuoteExpired
    ? 'The network gas quote expired. Retry review before confirming.' : undefined)
  const reviewValidation: PerpsValidationIssue | undefined = enableLiveTrading
    ? fundingShortfallMessage
      ? { reason: 'margin_shortfall', message: fundingShortfallMessage }
      : executionProtectionsError
        ? { reason: preparationValidationReason(preparationError), message: executionProtectionsError }
        : liveValidation
    : orderQuantityValidationError
      ? { reason: 'invalid_size_quantum', message: orderQuantityValidationError }
      : undefined
  const reviewValidationError = reviewValidation?.message
  const reviewBodyValidationError = !isExecutionProtectionsLoading && reviewValidationError === reviewFooterError
    ? undefined : reviewValidationError
  const displayedValidation: PerpsValidationIssue | undefined = reviewValidation ?? (
    enableLiveTrading || !validationErrorFixture
      ? undefined
      : { reason: validationReasonCategory(validationErrorFixture), message: validationErrorFixture }
  )
  const displayedValidationError = displayedValidation?.message
  const displayedExecutionProtections = enableLiveTrading
    ? preparedOrder
    : executionProtectionsFixture
  const displayedCancelledProtection = displayedExecutionProtections?.cancelPositionProtection
    ?? (canCancelProtectionOnFullClose ? activePositionProtection : undefined)
  const shouldShowExecutionProtections = enableLiveTrading ||
    displayedExecutionProtections !== undefined
  const previewInitialMarginAssets = !isReducingCurrentPosition &&
    activeReviewSummary !== undefined
    ? activeReviewSummary.requiredMarginAssets
    : displayedExecutionProtections !== undefined
      ? displayedExecutionProtections.request.marginDelta
    : openPreview?.marginDeltaAssets ?? marginAssets
  const previewMaintenanceMarginAssets = openPreview?.maintenanceMarginAssets
  const previewExecutionFeeAssets = isReducingCurrentPosition
    ? requiresCloseReview ? closeReviewAssessment?.executionFeeAssets : closePreview?.executionFeeAssets ?? protocolExecutionFeeRaw
    : activeReviewSummary?.currentAssessment.executionFeeAssets ?? openPreview?.executionFeeAssets ?? protocolExecutionFeeRaw
  const previewVpiAssets = isReducingCurrentPosition
    ? requiresCloseReview ? closeReviewAssessment?.vpiAssets : closePreview?.vpiDeltaAssets
    : activeReviewSummary?.currentAssessment.vpiAssets ?? openPreview?.vpiAssets
  const previewLensFallbackValue = isTradePreviewPending
    ? PREVIEW_LOADING_VALUE
    : isZeroSize ? PREVIEW_EMPTY_VALUE : PREVIEW_UNAVAILABLE_VALUE
  const previewLensFallbackTone = isTradePreviewPending ? 'muted' : undefined
  const previewVpiAction = formatTradeVpi(
    previewVpiAssets,
    'estimate',
    previewLensFallbackValue,
    previewLensFallbackTone
  )
  const previewPositionVpiAccrued = isReducingCurrentPosition
    ? currentPosition?.vpiAccrued
    : openPreview?.postVpiAccrued
  const positionVpiBalanceRow = useMemo<PreviewRow>(() => {
    const fallback = isReducingCurrentPosition
      ? formatVpiBalance(undefined)
      : formatVpiBalance(undefined, previewLensFallbackValue, previewLensFallbackTone)

    return {
      label: 'Position VPI balance',
      ...formatVpiBalance(
        previewPositionVpiAccrued,
        fallback.value,
        fallback.tone
      ),
      tooltip: POSITION_VPI_BALANCE_TOOLTIP,
      tooltipDocsLink: DOCS_LINKS.virtualPriceImpact,
    }
  }, [
    isReducingCurrentPosition,
    previewPositionVpiAccrued,
    previewLensFallbackTone,
    previewLensFallbackValue,
  ])
  const previewFrozenCloseSpreadValue = requiresCloseReview
    ? formatAssetsRaw(closeReviewAssessment?.frozenSpreadAssets)
    : closePreview === undefined ? previewLensFallbackValue : formatAssetsRaw(closePreview.frozenSpreadAssets)
  const previewMaintenanceMarginValue = previewMaintenanceMarginAssets === undefined
    ? previewLensFallbackValue
    : formatAssetsRaw(previewMaintenanceMarginAssets)
  const previewVpiValue = previewVpiAction.value
  const previewLiquidationPrice = (() => {
    if (!enableLiveTrading) return formatOptionalPrice(liquidationPrice)
    if (isZeroSize) return PREVIEW_EMPTY_VALUE
    if (openPreview === undefined) return shouldReadTradePreview ? previewLensFallbackValue : PREVIEW_UNAVAILABLE_VALUE
    if (!openPreview.valid || protectionCapPrice === undefined) return PREVIEW_UNAVAILABLE_VALUE
    if (!openPreview.hasLiquidationPrice) return 'Not in range'
    return formatLiquidationPrice(openPreview.liquidationPrice, protectionCapPrice)
  })()
  const previewResultingLeverage = (() => {
    if (!enableLiveTrading) return isReducingCurrentPosition
      ? isFullCloseOrder ? 'Position closed' : PREVIEW_UNAVAILABLE_VALUE
      : formatLeverage(activeLeverage)
    if (requiresCloseReview && !activeReviewSummary) return isExecutionProtectionsLoading ? PREVIEW_LOADING_VALUE : PREVIEW_UNAVAILABLE_VALUE
    if (isReviewOpen && isExecutionProtectionsLoading && !preparedOrder) return PREVIEW_LOADING_VALUE
    if (isReviewOpen && activeReviewSummary !== undefined) {
      if (isReducingCurrentPosition && activeReviewSummary.currentAssessment.postPositionSize === 0n) return 'Position closed'
      return formatLeverageBps(activeReviewSummary.worstPostLeverageBps)
    }
    if (isReviewOpen && executionProtectionsError) return PREVIEW_UNAVAILABLE_VALUE
    if (isTradePreviewPending) return PREVIEW_LOADING_VALUE

    if (isReducingCurrentPosition) {
      if (closePreview === undefined) return PREVIEW_UNAVAILABLE_VALUE
      if (closePreview.remainingSize <= 0n) return 'Position closed'

      return formatLeverageRaw(
        sizeDeltaToNotionalAssets(closePreview.remainingSize, closePreview.executionPrice),
        closePreview.remainingMargin
      )
    }

    if (openPreview === undefined) return shouldReadTradePreview ? PREVIEW_UNAVAILABLE_VALUE : formatLeverage(activeLeverage)

    return formatLeverageRaw(
      sizeDeltaToNotionalAssets(openPreview.postSize, openPreview.executionPrice),
      openPreview.postMarginAssets
    )
  })()
  const adverseOracleConfidenceSpreadValue = useMemo(
    () => formatAdverseOracleConfidenceSpread(latestBasket, adverseConfidenceMultiplierBps) ?? PREVIEW_UNAVAILABLE_VALUE,
    [adverseConfidenceMultiplierBps, latestBasket]
  )
  const rawOracleConfidenceSpreadValue = useMemo(
    () => formatOracleConfidenceSpreadPercent(
      calculateRawBasketOracleConfidenceSpreadPercent(latestBasket)
    ) ?? PREVIEW_UNAVAILABLE_VALUE,
    [latestBasket]
  )
  const adverseOracleConfidenceMultiplierValue = useMemo(
    () => formatAdverseConfidenceMultiplier(adverseConfidenceMultiplierBps) ?? PREVIEW_UNAVAILABLE_VALUE,
    [adverseConfidenceMultiplierBps]
  )
  const adverseOracleConfidenceSpreadTooltip = useMemo(
    () => (
      <div className="space-y-2">
        <p>
          Oracle confidence spread is the uncertainty range around the latest basket price. The adverse spread is that range after the protocol applies its safety multiplier.
        </p>
        <p>
          It applies to opens and to close/reduce execution in live and FAD-only regimes. An oracle-frozen close/reduce replaces this row with the fixed frozen close spread.
        </p>
        <p>
          Calculation: <span className="font-semibold text-content-primary">{rawOracleConfidenceSpreadValue}</span> raw spread * <span className="font-semibold text-content-primary">{adverseOracleConfidenceMultiplierValue}</span> = <span className="font-semibold text-content-primary">{adverseOracleConfidenceSpreadValue}</span>.
        </p>
      </div>
    ),
    [
      adverseOracleConfidenceMultiplierValue,
      adverseOracleConfidenceSpreadValue,
      rawOracleConfidenceSpreadValue,
    ]
  )

  const previewRows = useMemo<PreviewRow[]>(
    () => [
      {
        label: 'PLXY Perp price',
        value: (
          <DxyPricePreviewValue
            value={oraclePriceDisplay ?? formatOptionalPrice(previewPrice)}
            publishTime={oraclePublishTime}
            freshness={oracleFreshness}
            freshnessTooltip={oracleFreshnessTooltip}
          />
        ),
      },
      ...orderDetailRows(orderDxyExposureAssets, orderSizeDelta),
      {
        label: enableLiveTrading && !isReviewOpen ? 'Estimated initial margin' : 'Required margin',
        value: enableLiveTrading && isReviewOpen && isExecutionProtectionsLoading && !preparedOrder
          ? PREVIEW_LOADING_VALUE
          : formatAssetsRaw(previewInitialMarginAssets),
        tooltip: enableLiveTrading && !isReviewOpen
          ? ESTIMATED_INITIAL_MARGIN_TOOLTIP
          : REQUIRED_MARGIN_TOOLTIP,
        tooltipDocsLink: DOCS_LINKS.positionLeverage,
      },
      {
        label: 'Maintenance margin',
        value: previewMaintenanceMarginValue,
        tone: previewMaintenanceMarginAssets === undefined ? previewLensFallbackTone : undefined,
        tooltip: MAINTENANCE_MARGIN_TOOLTIP,
        tooltipDocsLink: DOCS_LINKS.maintenanceMargin,
      },
      {
        label: isReducingCurrentPosition
          ? 'Estimated remaining leverage'
          : isReviewOpen ? 'Highest reviewed leverage' : 'Resulting leverage',
        value: previewResultingLeverage,
        tone: previewResultingLeverage === PREVIEW_LOADING_VALUE ? 'muted' : undefined,
        tooltip: isReviewOpen && activeReviewSummary !== undefined
          ? 'Highest leverage assessed across the reviewed price range using one block of market data. Final leverage depends on the execution price.'
          : undefined,
        tooltipDocsLink: DOCS_LINKS.positionLeverage,
      },
      { label: 'Max slippage', value: formatPercent(slippageNumber) },
      {
        label: 'Execution limit',
        value: formatOptionalPrice(executionLimit),
        tooltip: EXECUTION_LIMIT_TOOLTIP,
        tooltipDocsLink: DOCS_LINKS.executionLimit,
      },
      isOracleFrozenClose
        ? {
            label: 'Estimated frozen close spread',
            value: previewFrozenCloseSpreadValue,
            tone: previewFrozenCloseSpreadValue === PREVIEW_LOADING_VALUE ? 'muted' as const : undefined,
            tooltip: FROZEN_CLOSE_SPREAD_TOOLTIP,
            tooltipDocsLink: DOCS_LINKS.frozenCloseSpread,
          }
        : {
            label: 'Adverse oracle confidence spread',
            value: adverseOracleConfidenceSpreadValue,
            tooltip: adverseOracleConfidenceSpreadTooltip,
            tooltipDocsLink: DOCS_LINKS.oracleConfidence,
          },
      { label: 'Liquidation price', value: previewLiquidationPrice, tone: previewLiquidationPrice === PREVIEW_LOADING_VALUE ? 'muted' : undefined },
      { label: 'Estimated fee', value: formatAssetsRaw(previewExecutionFeeAssets) },
      ...(requiresCloseReview ? [
        {
          label: 'Commitment carry',
          value: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={activeReviewSummary?.commitmentCarryAssets === undefined ? '--' : formatUnits(activeReviewSummary.commitmentCarryAssets, 6)} />,
          tooltip: 'Carry paid when committing the close, from position margin first and then free USDG. Separate from execution costs.',
          tooltipDocsLink: DOCS_LINKS.marketCostOfCarry,
        },
        {
          label: 'USDG after execution',
          value: formatAssetsRaw(closeReviewAssessment?.postSettlementBalanceAssets),
          tooltip: `Total internal ${PERPS_SETTLEMENT_TOKEN_LABEL} after commitment and execution, including locked funds. This is not the amount available to withdraw.`,
          tooltipDocsLink: DOCS_LINKS.withdrawable,
        },
        {
          label: 'Trader claim after execution',
          value: formatAssetsRaw(closeReviewAssessment?.postTraderClaimAssets),
          tooltip: `Remaining or deferred trader claim. Claims are not immediately available ${PERPS_SETTLEMENT_TOKEN_LABEL}.`,
          tooltipDocsLink: DOCS_LINKS.withdrawable,
        },
      ] : []),
      ...(isOpeningFromZero ? [] : [positionVpiBalanceRow]),
      {
        label: 'VPI',
        value: previewVpiValue,
        tone: previewVpiAction.tone,
        tooltip: isReducingCurrentPosition ? CLOSE_VPI_TOOLTIP : VPI_PRICE_IMPACT_TOOLTIP,
        tooltipDocsLink: DOCS_LINKS.virtualPriceImpact,
      },
      {
        label: 'Estimated execution reward',
        value: formatAssetsRaw(previewExecutionBountyAssets),
        tooltip: EXECUTION_REWARD_TOOLTIP,
        tooltipDocsLink: DOCS_LINKS.executionReward,
      },
      {
        label: 'Contract side capacity',
        value: selectedOpenCapacityAssets === undefined
          ? 'Unavailable'
          : formatAssetsRaw(selectedOpenCapacityAssets),
        tone: selectedOpenCapacityAssets === undefined ? undefined : 'positive',
      },
    ],
    [
      requiresCloseReview,
      closeReviewAssessment,
      activeReviewSummary,
      enableLiveTrading,
      executionLimit,
      isExecutionProtectionsLoading,
      preparedOrder,
      isReviewOpen,
      previewExecutionBountyAssets,
      oraclePriceDisplay,
      oracleFreshness,
      oracleFreshnessTooltip,
      oraclePublishTime,
      previewPrice,
      previewExecutionFeeAssets,
      previewInitialMarginAssets,
      previewResultingLeverage,
      previewLiquidationPrice,
      previewMaintenanceMarginValue,
      previewVpiValue,
      previewVpiAction.tone,
      previewLensFallbackTone,
      previewMaintenanceMarginAssets,
      isOpeningFromZero,
      isReducingCurrentPosition,
      positionVpiBalanceRow,
      selectedOpenCapacityAssets,
      orderDxyExposureAssets,
      orderSizeDelta,
      slippageNumber,
      adverseOracleConfidenceSpreadValue,
      adverseOracleConfidenceSpreadTooltip,
      isOracleFrozenClose,
      previewFrozenCloseSpreadValue,
    ]
  )
  const sidePanelPreviewRows = useMemo(
    () => previewRows.filter((row) =>
      row.label !== 'Order quantity' &&
      row.label !== 'Resulting leverage' &&
      row.label !== 'Contract side capacity'
    ),
    [previewRows]
  )
  const visibleSidePanelPreviewRows = useMemo(
    () => isPreviewExpanded
      ? sidePanelPreviewRows
      : sidePanelPreviewRows.filter((row) => COMPACT_PREVIEW_ROW_LABELS.has(row.label)),
    [isPreviewExpanded, sidePanelPreviewRows]
  )
  const isSlippageDrawerOpen = isSlippageConfigOpen && !isOracleFrozenClose
  const activeSlippageIndex = slippageOptions.findIndex((option) => option === effectiveSlippage)
  const previewShellRef = useRef<HTMLDivElement>(null)
  const previewInnerRef = useRef<HTMLDivElement>(null)
  const measurePreviewHeight = useCallback(() => {
    const inner = previewInnerRef.current
    if (!inner) return null
    const targetHeight = inner.getBoundingClientRect().height
    if (targetHeight <= 0) return null
    return { targetHeight, suppressOverflow: true }
  }, [])
  useAnimatedHeight({
    containerRef: previewShellRef,
    observeRefs: [previewInnerRef],
    measure: measurePreviewHeight,
    triggerKey: `${String(isPreviewExpanded)}-${String(isSlippageDrawerOpen)}`,
    cleanupDelayMs: 300,
  })

  const currentLifecycleStep = lifecycleStep(lifecycleState)
  const displayOrderId = orderId === undefined ? (enableLiveTrading ? '--' : ORDER_ID) : orderId.toString()
  const executedOrderHistoryRow = orderId === undefined
    ? undefined
    : orderHistory.find((row) => row.orderId === orderId && row.status === 'Executed')
  const finalIsClose = committedIsClose
    ?? historyOrderIsClose(executedOrderHistoryRow)
    ?? isReducingCurrentPosition
  const lifecycleExecutionBountyAssets = committedExecutionBountyAssets
    ?? (finalIsClose ? 0n : estimatedKeeperBountyAssets)
  const finalDirection = committedDirection
    ?? historyOrderDirection(executedOrderHistoryRow)
    ?? (enableLiveTrading ? undefined : effectiveOrderDirection)
  const finalPositionLabel = finalDirection === undefined ? 'Position' : `${directionLabel(finalDirection)} position`
  const finalMarginPosted = committedMarginDelta ?? (enableLiveTrading ? undefined : marginAssets)
  const observedPostPositionSize = historyPostPositionSize(executedOrderHistoryRow)
    ?? finalPostPositionSize
  const finalIsFullClose = finalIsClose && (
    observedPostPositionSize === undefined
      ? committedIsFullClose === true
      : observedPostPositionSize === 0n
  )
  const displayCommitTx = commitTxHash ?? executedOrderHistoryRow?.commitTxHash ?? (enableLiveTrading ? undefined : COMMIT_TX)
  const displayExecuteTx = executeTxHash ?? executedOrderHistoryRow?.revealTxHash ?? (enableLiveTrading ? undefined : EXECUTE_TX)
  const displayCommitTxValue = displayCommitTx ? <TxHashActions hash={displayCommitTx} /> : '--'
  const displayExecuteTxValue = displayExecuteTx ? <TxHashActions hash={displayExecuteTx} /> : '--'
  const displayUserOperationHash =
    initialUserOperationHash ?? latestKernelOrderAttempt?.prepared.userOperationHash
  const displayUserOperationHashValue = displayUserOperationHash
    ? (
      <UserOperationHashActions
        hash={displayUserOperationHash}
        accountAddress={address}
        mode={latestKernelOrderAttempt?.prepared.mode ?? kernelPaymentMode}
      />
    )
    : '--'
  const failureContext = failedOrder === undefined ? undefined : getPerpsOrderFailureContext(failedOrder, {
    direction: committedDirection ?? historyOrderDirection(failedOrder) ?? effectiveOrderDirection,
    isClose: committedIsClose ?? historyOrderIsClose(failedOrder) ?? isReducingCurrentPosition,
    limit: committedTargetPrice,
  })
  const isTerminalRevealError = flowError !== undefined &&
    (isOrderNoLongerPendingMessage(flowError) || isTerminalOrderFailureMessage(flowError))
  const shouldShowFinalizationProgress = enableLiveTrading || showFinalizationProgress
  const isKeeperRevealGraceActive = shouldShowFinalizationProgress &&
    lifecycleState === 'revealPending' &&
    (
      isSponsoredAccountConfigured ||
      keeperRevealDeadlineMs === undefined ||
      keeperRevealNowMs < keeperRevealDeadlineMs
    )
  const keeperRevealRemainingSeconds = keeperRevealDeadlineMs === undefined
    ? Math.ceil(KEEPER_REVEAL_GRACE_MS / 1_000)
    : Math.max(0, Math.ceil((keeperRevealDeadlineMs - keeperRevealNowMs) / 1_000))
  const keeperRevealProgressPercent = keeperRevealDeadlineMs === undefined
    ? 0
    : Math.max(
      0,
      Math.min(
        100,
        ((KEEPER_REVEAL_GRACE_MS - Math.max(0, keeperRevealDeadlineMs - keeperRevealNowMs)) / KEEPER_REVEAL_GRACE_MS) * 100
      )
    )
  const finalizationLoadingDescription = finalizationLoadingMessage.subtitle
  const finalExecutedNotionalAssets = finalExecutionPrice
    ? sizeDeltaToNotionalAssets(committedSizeDelta, finalExecutionPrice)
    : undefined
  const finalExecutedDxyExposureAssets = finalExecutionPrice
    ? sizeDeltaToNotionalAssets(committedSizeDelta, oraclePriceToDisplayDxyPrice(finalExecutionPrice))
    : undefined
  const displayedCommittedSizeDelta = committedSizeDelta ?? (
    lifecycleState === 'preview' ? orderSizeDelta : undefined
  )
  const displayedCommittedDxyExposureAssets = displayedCommittedSizeDelta === undefined
    ? undefined
    : displayedCommittedSizeDelta > 0n
      ? sizeDeltaToNotionalAssets(
          displayedCommittedSizeDelta,
          oraclePriceToDisplayDxyPrice(oraclePriceRaw)
        ) ?? orderDxyExposureAssets
      : 0n
  const committedOrderDetailRows = orderDetailRows(
    displayedCommittedDxyExposureAssets,
    displayedCommittedSizeDelta
  )
  const finalProtocolExecutionFee = executionFeeAssetsRaw(finalExecutedNotionalAssets ?? contractNotionalAssets, executionFeeBpsRaw)
  const finalAccountAddress = executedOrderHistoryRow?.account ?? address
  const finalPositionLookupId = orderId !== undefined
    ? orderId.toString()
    : displayExecuteTx
  const closedPositionInsightsUrl = !finalIsClose
    ? undefined
    : finalAccountAddress && finalPositionLookupId
      ? getInsightsPositionUrl(finalAccountAddress, finalPositionLookupId)
      : finalAccountAddress
        ? getInsightsWalletUrl(finalAccountAddress, 'exposure')
        : displayExecuteTx
          ? getInsightsTxUrl(displayExecuteTx)
          : undefined
  const finalExecutionEconomicsComplete = finalExecutionEconomicsVersion !== undefined
  const finalVpiAction = !finalExecutionEconomicsComplete || finalVpiAssets === undefined
    ? { value: 'Unavailable' as ReactNode, tone: undefined }
    : formatTradeVpi(finalVpiAssets, 'final')
  const committedVpiAction = formatTradeVpi(committedVpiAssets, 'estimate')
  const committedPositionVpiBalance = formatVpiBalance(committedPositionVpiAccrued)
  const committedVpiRows: PreviewRow[] = [
    ...(committedShowsPositionVpiBalance
      ? [{
          label: 'Position VPI balance',
          ...committedPositionVpiBalance,
          tooltip: POSITION_VPI_BALANCE_TOOLTIP,
          tooltipDocsLink: DOCS_LINKS.virtualPriceImpact,
        }]
      : []),
    {
      label: 'VPI',
      ...committedVpiAction,
      tooltip: committedIsClose ? CLOSE_VPI_TOOLTIP : VPI_PRICE_IMPACT_TOOLTIP,
      tooltipDocsLink: DOCS_LINKS.virtualPriceImpact,
    },
  ]
  const finalOracleConfidenceSpreadRaw =
    finalExecutionEconomicsComplete
      && finalExecutionOracleFrozen === false
      && finalExecutionPrice !== undefined
      && finalExecutionOraclePrice !== undefined
      ? absBigInt(finalExecutionPrice - finalExecutionOraclePrice)
      : undefined
  const finalOracleConfidenceSpreadValue = formatConfidenceSpread(
    finalOracleConfidenceSpreadRaw,
    finalExecutionOraclePrice
  )
  const finalPriceDisplay = finalExecutionPrice
    ? formatDisplayDxyPrice(finalExecutionPrice)
    : enableLiveTrading
      ? '--'
      : formatDisplayDxyPrice(99_110_000n)
  const executedTitle = finalPriceDisplay === '--'
    ? finalIsFullClose ? 'Position closed' : finalIsClose ? 'Position reduced' : 'Trade executed'
    : finalIsFullClose
      ? `${finalPositionLabel} closed at ${finalPriceDisplay} ${PERPS_SETTLEMENT_TOKEN_LABEL}`
      : finalIsClose
        ? `${finalPositionLabel} reduced at ${finalPriceDisplay} ${PERPS_SETTLEMENT_TOKEN_LABEL}`
        : `Trade executed at ${finalPriceDisplay} ${PERPS_SETTLEMENT_TOKEN_LABEL}`
  const isReviewingFullClose = isFullCloseOrder
  const reviewCtaLabel = enableLiveTrading && !isConnected
    ? 'Connect Wallet'
    : enableLiveTrading && !isCorrectChain
      ? 'Switch Network'
      : isReducingCurrentPosition
        ? isReviewingFullClose ? 'Review Close' : 'Review Reduce'
      : direction === 'long' ? 'Review Long' : 'Review Short'
  const isConnectWalletCta = enableLiveTrading && !isConnected
  const isSwitchNetworkCta = enableLiveTrading && isConnected && !isCorrectChain
  const isReviewButtonDisabled = (isConnectWalletCta && (!walletReady || !walletConfigured)) || (
    enableLiveTrading &&
    isConnected &&
    isCorrectChain &&
    (Boolean(liveValidationError) || isTradePreviewPending)
  ) || (!enableLiveTrading && Boolean(displayedValidationError))
  const marginActionAmountRaw = parsePerpsAssets(marginActionAmount)
  const marginActionLabel = marginAction === 'withdraw' ? 'Withdraw' : 'Deposit'
  const ownerWalletBalance = ownerWalletAssetsRaw ?? walletAssetsRaw
  const supportsOwnerDepositAuthorization = isSponsoredAccountConfigured &&
    identity.manifest?.settlementTokenSupportsEip3009 === true &&
    Boolean(identity.manifest.settlementTokenEip712Name) &&
    Boolean(identity.manifest.settlementTokenEip712Version)
  const usesTradingAccountDepositBalance = isSponsoredAccountConfigured &&
    identity.manifest !== null &&
    !supportsOwnerDepositAuthorization
  const offersDirectDeposit = marginAction === 'deposit' && isSponsoredAccountConfigured && identity.manifest !== null && Boolean(payingFromWallet)
  const depositsFromOwnerWallet = offersDirectDeposit && marginDepositSource === 'owner'
  const effectiveOwnerWalletBalance = locallyConfirmedFundingBalances &&
      ownerWalletBalance !== undefined
    ? ownerWalletBalance < locallyConfirmedFundingBalances.ownerWallet
      ? ownerWalletBalance
      : locallyConfirmedFundingBalances.ownerWallet
    : ownerWalletBalance
  const effectiveTradingAccountBalance = locallyConfirmedFundingBalances &&
      tradingAccountAssetsRaw !== undefined
    ? tradingAccountAssetsRaw > locallyConfirmedFundingBalances.tradingAccount
      ? tradingAccountAssetsRaw
      : locallyConfirmedFundingBalances.tradingAccount
    : tradingAccountAssetsRaw
  const offersDepositSourceChoice = marginAction === 'deposit' &&
    (offersDirectDeposit || supportsOwnerDepositAuthorization) &&
    ((effectiveTradingAccountBalance ?? 0n) > 0n || marginDepositSource === 'account')
  const usesOwnerDepositAuthorization = supportsOwnerDepositAuthorization &&
    !offersDirectDeposit &&
    (!offersDepositSourceChoice || marginDepositSource === 'owner')
  const manualTransferDepositBalance = effectiveOwnerWalletBalance !== undefined &&
      effectiveTradingAccountBalance !== undefined
    ? effectiveOwnerWalletBalance + effectiveTradingAccountBalance
    : undefined
  const depositSourceBalance = offersDirectDeposit
    ? depositsFromOwnerWallet ? effectiveOwnerWalletBalance : effectiveTradingAccountBalance
    : offersDepositSourceChoice
      ? usesOwnerDepositAuthorization ? effectiveOwnerWalletBalance : effectiveTradingAccountBalance
      : usesTradingAccountDepositBalance ? manualTransferDepositBalance : ownerWalletBalance
  const marginActionLimit = marginAction === 'withdraw'
    ? withdrawableAssetsRaw
    : depositSourceBalance
  const marginActionLimitLabel = marginAction === 'withdraw'
    ? 'Withdrawable'
    : 'Available to deposit'
  const marginActionLimitDisplay = formatPerpsAssets(marginActionLimit)
  const canUseMarginActionMax = marginActionLimit !== undefined && marginActionLimit > 0n
  const isMarginActionInsufficient = marginActionLimit !== undefined && marginActionAmountRaw > marginActionLimit
  const isDepositBalanceUnavailable = marginAction === 'deposit' && marginActionLimit === undefined
  const isMarginActionInvalid = marginActionAmountRaw <= 0n ||
    isMarginActionInsufficient ||
    isDepositBalanceUnavailable
  const ownerWalletTransferAmountRaw = marginAction === 'deposit' &&
      usesTradingAccountDepositBalance &&
      !offersDirectDeposit &&
      effectiveTradingAccountBalance !== undefined &&
      marginActionAmountRaw > effectiveTradingAccountBalance
    ? marginActionAmountRaw - effectiveTradingAccountBalance
    : 0n
  const requiresOwnerWalletTransfer = ownerWalletTransferAmountRaw > 0n
  const isMarginActionPending = marginActionStatus === 'pending' ||
    marginActionStatus === 'funding' ||
    marginActionStatus === 'approving' ||
    marginActionStatus === 'depositing'
  const activePendingMarginSnapshot =
    isMarginActionPending && !accountError && pendingMarginDisplaySnapshot?.address === address
      ? pendingMarginDisplaySnapshot
      : null
  const renderedAvailableToTradeAmount =
    availableToTradeDisplayAmount !== '--'
      ? availableToTradeDisplayAmount
      : (activePendingMarginSnapshot?.availableToTrade ?? availableToTradeDisplayAmount)
  const renderedSettlementBalanceAssets =
    settlementBalanceAssetsRaw ?? activePendingMarginSnapshot?.settlementBalance
  const renderedWithdrawableAssets =
    withdrawableAssetsRaw ?? activePendingMarginSnapshot?.withdrawable
  const marginActionCtaLabel = enableLiveTrading && !isConnected
    ? 'Connect wallet'
    : enableLiveTrading && !isCorrectChain
      ? 'Switch network'
      : marginActionStatus === 'funding'
        ? `Transferring ${PERPS_SETTLEMENT_TOKEN_LABEL}`
        : marginActionStatus === 'approving'
          ? `Approving ${PERPS_SETTLEMENT_TOKEN_LABEL}`
          : marginActionStatus === 'depositing'
            ? 'Depositing'
            : requiresOwnerWalletTransfer ? 'Transfer & deposit' : marginActionLabel
  const marginActionCurrentCollateral = currentPosition?.exists
    ? currentPosition.marginAssets
    : undefined
  const shouldShowMarginActionPositionContext = currentPosition?.exists && marginActionCurrentCollateral !== undefined
  const areMarginActionsDisabled = enableLiveTrading && !isConnected
  const isMarginActionSubmitDisabled = isMarginActionPending || kernelOperationPending
    || (enableLiveTrading && !isConnected && (!walletReady || !walletConfigured))
    || Boolean(sponsorshipPauseMessage)
    || (enableLiveTrading && isConnected && isCorrectChain && isMarginActionInvalid)
  const orderDxyExposureNumber = assetsRawToNumber(orderDxyExposureAssets)
  const commonAnalyticsProperties = useMemo<PerpsAnalyticsProperties>(() => ({
    market_phase: marketPhase,
    lifecycle_state: lifecycleState,
    direction,
    reduce_only: isReduceOnly,
    connected_state: perpsConnectedState(isConnected),
    chain_state: perpsChainState(isConnected, isCorrectChain),
    size_bucket: perpsSizeBucket(orderDxyExposureNumber),
  }), [
    direction,
    isConnected,
    isCorrectChain,
    isReduceOnly,
    lifecycleState,
    marketPhase,
    orderDxyExposureNumber,
  ])

  const commonAnalyticsPropertiesRef = useRef(commonAnalyticsProperties)
  useLayoutEffect(() => {
    commonAnalyticsPropertiesRef.current = commonAnalyticsProperties
  }, [commonAnalyticsProperties])
  const lastTrackedValidationStateRef = useRef<string | undefined>(undefined)
  const liveValidationReason = liveValidation?.reason
  const liveValidationReasonCode = liveValidation?.reasonCode

  useEffect(() => {
    if (lifecycleState !== 'preview' || !liveValidationReason || isZeroSize) {
      lastTrackedValidationStateRef.current = undefined
      return
    }
    const stateKey = liveValidationReasonCode
      ? `${liveValidationReason}:${liveValidationReasonCode}`
      : liveValidationReason
    if (lastTrackedValidationStateRef.current === stateKey) return

    lastTrackedValidationStateRef.current = stateKey
    trackPerpsValidationState(liveValidationReason, {
      ...commonAnalyticsPropertiesRef.current,
      reason_code: liveValidationReasonCode,
    })
  }, [
    isZeroSize,
    lifecycleState,
    liveValidationReason,
    liveValidationReasonCode,
  ])

  useEffect(() => {
    if (lifecycleState === 'preview') {
      terminalLifecycleTrackedRef.current = undefined
      return
    }
    if (lifecycleState !== 'executed' || terminalLifecycleTrackedRef.current === 'executed') return

    terminalLifecycleTrackedRef.current = 'executed'
    trackPerpsOrderLifecycle('executed', commonAnalyticsProperties)
  }, [commonAnalyticsProperties, lifecycleState])

  const defaultDepositSource: 'owner' | 'account' =
    (ownerWalletBalance ?? 0n) === 0n && (tradingAccountAssetsRaw ?? 0n) > 0n ? 'account' : 'owner'
  const openMarginAction = useCallback((action: MarginAction, preferredTab?: 'direct' | 'bridge' | 'transfer') => {
    trackPerpsMarginLifecycle(`${action}_opened`, commonAnalyticsProperties)
    setMarginAction(action)
    setMarginActionAmount('')
    setMarginDepositSource(action === 'deposit' ? defaultDepositSource : 'owner')
    if (action === 'deposit' && isBridgeDepositAvailable) {
      const nextTab = selectDefaultDepositTab({
        preferredTab,
        isBridgeDepositAvailable,
        isDepositAddressAvailable,
        pendingBridge: pendingDeposits.bridgeDeposit,
        pendingDepositAddress: pendingDeposits.depositAddress,
        ownerWalletBalance: ownerWalletBalance ?? 0n,
        tradingAccountBalance: tradingAccountAssetsRaw ?? 0n,
        isEmbeddedOwnerWallet,
      })
      setDepositTab(nextTab)
      if (nextTab === 'bridge' || nextTab === 'transfer') {
        trackPerpsBridgeEvent('tab_opened', { ...commonAnalyticsProperties, tab: nextTab })
      }
    } else {
      setDepositTab('direct')
    }
    setMarginActionStatus('idle')
    setMarginActionError(undefined)
    setConfirmedDirectDeposit(null)
    setLocallyConfirmedFundingBalances(null)
  }, [
    commonAnalyticsProperties,
    defaultDepositSource,
    isBridgeDepositAvailable,
    isDepositAddressAvailable,
    isEmbeddedOwnerWallet,
    ownerWalletBalance,
    pendingDeposits.bridgeDeposit,
    pendingDeposits.depositAddress,
    tradingAccountAssetsRaw,
  ])

  const handleBridgeMarginHandoff = useCallback(async (amount: bigint) => {
    if (offersDirectDeposit) {
      await depositMarginFromOwnerWallet(amount)
      return
    }
    if (gasReview) {
      await depositMargin(amount, marginAllowanceAssets, 'owner', marginGasApproval.review)
    } else {
      await depositMargin(amount, marginAllowanceAssets, 'owner')
    }
  }, [depositMargin, depositMarginFromOwnerWallet, gasReview, marginAllowanceAssets, marginGasApproval.review, offersDirectDeposit])

  const openDeposit = useCallback(() => { openMarginAction('deposit') }, [openMarginAction])
  useDepositOnConnect({
    connected: enableLiveTrading && identity.status !== 'disconnected',
    identityKey: identity.chainId !== undefined && identity.ownerAddress && address
      ? `${String(identity.chainId)}:${identity.ownerAddress.toLowerCase()}:${address.toLowerCase()}` : undefined,
    enabled: autoDepositOnConnect,
    balance: settlementBalanceAssetsRaw,
    depositOpen: marginAction === 'deposit',
    // Let the automatic prompt choose from all available funding methods.
    canOpen: !bridgeConfig.isLoading && !walletModalOpen && marginAction === null && !isReviewOpen
      && !kernelOperationPending,
    onOpen: openDeposit,
  })

  useEffect(() => {
    if (!marginActionRequest) return
    if (handledMarginActionRequestRef.current === marginActionRequest.id) return

    handledMarginActionRequestRef.current = marginActionRequest.id
    openMarginAction(marginActionRequest.action)
    clearMarginActionRequest(marginActionRequest.id)
  }, [clearMarginActionRequest, marginActionRequest, openMarginAction])

  async function handleMarginActionSubmit() {
    if (!marginAction || isMarginActionPending) return
    if (kernelOperationPending) {
      trackPerpsValidationBlocked('trading_account_operation_pending', {
        ...commonAnalyticsProperties,
        action_kind: marginAction,
      })
      return
    }
    if (sponsorshipPauseMessage) {
      trackPerpsValidationBlocked(sponsorshipBlocker ? 'readiness_blocked' : 'gas_mode_unavailable', {
        ...commonAnalyticsProperties,
        action_kind: marginAction,
        reason_code: sponsorshipBlocker?.reason,
      })
      return
    }
    if (enableLiveTrading && !isConnected) {
      connect()
      return
    }
    if (enableLiveTrading && !isCorrectChain) {
      void switchToArbitrumSepolia()
      return
    }
    if (isMarginActionInvalid) {
      trackPerpsValidationBlocked('margin_amount_invalid', {
        ...commonAnalyticsProperties,
        action_kind: marginAction,
      })
      return
    }

    let ownerWalletTransferConfirmed = false
    setPendingMarginDisplaySnapshot({
      address,
      availableToTrade: availableToTradeDisplayAmount !== '--' ? availableToTradeDisplayAmount : undefined,
      settlementBalance: settlementBalanceAssetsRaw,
      withdrawable: withdrawableAssetsRaw,
    })
    try {
      trackPerpsMarginLifecycle(`${marginAction}_submitted`, commonAnalyticsProperties)
      setMarginActionError(undefined)
      let confirmedDepositTxHash: string | undefined
      if (depositsFromOwnerWallet) {
        setMarginActionStatus('pending')
        confirmedDepositTxHash = await depositMarginFromOwnerWallet(marginActionAmountRaw, setMarginActionStatus)
      } else if (marginAction === 'deposit') {
        if (requiresOwnerWalletTransfer) {
          if (
            effectiveOwnerWalletBalance === undefined ||
            effectiveTradingAccountBalance === undefined
          ) {
            throw new Error('Wallet balances are still loading. Refresh and retry.')
          }
          setMarginActionStatus('funding')
          await fundTradingAccount(ownerWalletTransferAmountRaw)
          ownerWalletTransferConfirmed = true
          setLocallyConfirmedFundingBalances({
            ownerWallet: effectiveOwnerWalletBalance - ownerWalletTransferAmountRaw,
            tradingAccount: effectiveTradingAccountBalance + ownerWalletTransferAmountRaw,
          })
          void onAccountRefresh?.()
        }
        setMarginActionStatus('depositing')
        const depositSource = usesOwnerDepositAuthorization ? 'owner' : 'account'
        confirmedDepositTxHash = gasReview
          ? await depositMargin(marginActionAmountRaw, marginAllowanceAssets, depositSource, marginGasApproval.review)
          : await depositMargin(marginActionAmountRaw, marginAllowanceAssets, depositSource)
      } else {
        setMarginActionStatus('pending')
        if (gasReview) await withdrawMargin(marginActionAmountRaw, marginGasApproval.review)
        else await withdrawMargin(marginActionAmountRaw)
      }
      setMarginActionStatus('idle')
      setMarginActionAmount('')
      setLocallyConfirmedFundingBalances(null)
      if (marginAction === 'deposit') {
        setConfirmedDirectDeposit({
          amountRaw: marginActionAmountRaw,
          txHash: typeof confirmedDepositTxHash === 'string' && confirmedDepositTxHash.length > 0
            ? confirmedDepositTxHash
            : undefined,
        })
      } else {
        setMarginAction(null)
      }
      trackPerpsMarginLifecycle(`${marginAction}_succeeded`, commonAnalyticsProperties)
      void onAccountRefresh?.()
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled) {
        setMarginActionStatus('idle')
        return
      }
      if (error instanceof KernelObservedPendingError) {
        setMarginActionStatus('idle')
        setMarginAction(null)
        setMarginActionAmount('')
        setLocallyConfirmedFundingBalances(null)
        void onAccountRefresh?.()
        gasReview?.openActivity()
        return
      }
      setMarginActionStatus('failed')
      const errorMessage = error instanceof Error
        ? error.message
        : `${marginActionLabel} failed. Check wallet and retry.`
      setMarginActionError({
        message: ownerWalletTransferConfirmed
          ? `The transfer succeeded, but the Margin Account deposit failed. The ${PERPS_SETTLEMENT_TOKEN_LABEL} remains in your Trading Account and will not be transferred again when you retry. ${errorMessage}`
          : errorMessage,
        cause: error,
      })
      trackPerpsMarginLifecycle(`${marginAction}_failed`, {
        ...commonAnalyticsProperties,
        ...perpsErrorProperties(error),
      })
    }
  }

  function resetOrderQuantity() {
    setOrderQuantity('0')
    setIsFullCloseIntent(false)
    setIsMaxOpenIntent(false)
  }

  async function handleConfirmCommit() {
    if (enableLiveTrading && (!preparation.ready || !preparedOrder ||
      document.visibilityState === 'hidden' || preparedOrder.account.toLowerCase() !== address?.toLowerCase() ||
      !canConfirmGasReview || (reviewedGasQuote && !kernelQuoteIsFresh(reviewedGasQuote)))) {
      trackPerpsValidationBlocked(
        reviewValidation?.reason ?? (gasQuoteExpired ? 'gas_quote_expired' : 'review_not_ready'),
        {
          ...commonAnalyticsProperties,
          action_kind: 'commit_order',
          reason_code: reviewValidation?.reasonCode,
        }
      )
      setFlowError('Wait for a fresh order review before confirming.')
      return
    }
    const commitAttemptId = commitAttemptIdRef.current + 1
    commitAttemptIdRef.current = commitAttemptId
    deferredSafeConfirmationErrorRef.current = undefined
    rejectedTerminalRef.current = undefined
    executionEvidencePollRef.current = undefined
    setFailedOrder(undefined)
    setFlowError(undefined)
    setWalletRequestWarning(undefined)
    setCommitExecutionStatus(undefined)
    setCommittedIsClose(isReducingCurrentPosition)
    setCommittedExecutionBountyAssets(preparedOrder?.executionBountyAssets ?? estimatedKeeperBountyAssets)
    setCommittedIsFullClose(isReviewingFullClose)
    setCommittedVpiAssets(previewVpiAssets)
    setCommittedPositionVpiAccrued(previewPositionVpiAccrued)
    setCommittedShowsPositionVpiBalance(!isOpeningFromZero)
    debugPerpsCommit('ticket:confirm-click', {
      enableLiveTrading,
      isConnected,
      isCorrectChain,
      chainId,
      address,
      lifecycleState,
      liveValidationError,
      reviewValidationError,
      direction,
      effectiveOrderDirection,
      isReducingCurrentPosition,
      orderQuantity: orderSizeDelta,
      dxyExposureAssets: orderDxyExposureAssets,
      contractNotionalAssets,
      marginAssets,
      oraclePriceRaw,
      slippageNumber,
    })
    if (reviewValidation) {
      debugPerpsCommit('ticket:blocked-by-validation', {
        reviewValidationError: reviewValidation.message,
      })
      trackPerpsValidationBlocked(reviewValidation.reason, {
        ...commonAnalyticsProperties,
        action_kind: 'commit_order',
        reason_code: reviewValidation.reasonCode,
      })
      setFlowError(reviewValidation.message)
      return
    }
    if (!enableLiveTrading) {
      debugPerpsCommit('ticket:mock-flow')
      trackPerpsOrderLifecycle('commit_started', commonAnalyticsProperties)
      setCommittedSizeDelta(orderSizeDelta)
      setCommittedDirection(effectiveOrderDirection)
      setCommittedMarginDelta(marginAssets)
      setCommittedSlippage(slippageNumber)
      setCommittedTargetPrice(executionLimit)
      setCommitExecutionStatus('awaiting-signature')
      setLifecycleState('commitPending')
      return
    }
    if (!preparedOrder) {
      setFlowError(
        executionProtectionsError ??
          'Wait for execution protections to finish before confirming.'
      )
      return
    }

    try {
      debugPerpsCommit('ticket:lifecycle:commitPreparing')
      trackPerpsOrderLifecycle('commit_started', commonAnalyticsProperties)
      setLifecycleState('commitPreparing')
      const sizeDelta = preparedOrder.request.sizeDelta
      setCommittedClientOrderId(preparedOrder.request.clientOrderId)
      setCommittedSizeDelta(sizeDelta)
      setCommittedDirection(perpsSideToDirection(preparedOrder.request.side))
      setCommittedMarginDelta(preparedOrder.request.marginDelta)
      setCommittedSlippage(slippageNumber)
      setCommittedTargetPrice(executionLimit)
      setFinalExecutionPrice(undefined)
      setFinalExecutionOraclePrice(undefined)
      setFinalExecutionOracleFrozen(undefined)
      setFinalExecutionEconomicsVersion(undefined)
      setFinalPostPositionSize(undefined)
      setFinalVpiAssets(undefined)
      let includedDraftHandled = false
      const applyIncludedCommit = (result: {
        account: string
        clientOrderId: string
        hash?: string
        orderId: bigint
      }) => {
        // Inclusion can arrive after the review is dismissed. Clear only the
        // submitted draft, once; preserve a new quantity or account selection.
        if (!includedDraftHandled) {
          includedDraftHandled = true
          if (readMutableRef(quantityDraftKeyRef) === quantityDraftKey) resetOrderQuantity()
        }
        if (commitAttemptIdRef.current !== commitAttemptId) return

        const previousIdentity = includedCommitIdentityRef.current
        const inclusionChanged = previousIdentity !== undefined &&
          (
            previousIdentity.orderId !== result.orderId ||
            previousIdentity.clientOrderId.toLowerCase() !==
              result.clientOrderId.toLowerCase() ||
            previousIdentity.account.toLowerCase() !== result.account.toLowerCase()
          )
        includedCommitIdentityRef.current = result
        deferredSafeConfirmationErrorRef.current = undefined
        if (result.hash) setCommitTxHash(result.hash)
        setOrderId(result.orderId)
        const isFirstInclusion =
          includedCommitAttemptRef.current !== commitAttemptId
        if (!isFirstInclusion) {
          if (inclusionChanged) {
            handledTerminalOrderKeyRef.current = undefined
            handledTerminalBlockNumberRef.current = undefined
            handledTerminalBlockHashRef.current = undefined
            rejectedTerminalRef.current = undefined
            executionEvidencePollRef.current = undefined
            setExecuteTxHash(undefined)
            setFinalExecutionPrice(undefined)
            setFinalExecutionOraclePrice(undefined)
            setFinalExecutionOracleFrozen(undefined)
            setFinalExecutionEconomicsVersion(undefined)
            setFinalPostPositionSize(undefined)
            setFinalVpiAssets(undefined)
            setKeeperRevealDeadlineMs(Date.now() + KEEPER_REVEAL_GRACE_MS)
            setKeeperRevealNowMs(Date.now())
            setLifecycleState('revealPending')
            void onAccountRefresh?.()
          }
          return
        }

        includedCommitAttemptRef.current = commitAttemptId
        setKeeperRevealDeadlineMs(Date.now() + KEEPER_REVEAL_GRACE_MS)
        setKeeperRevealNowMs(Date.now())
        setLifecycleState((currentState) => (
          currentState === 'commitPreparing' ||
          currentState === 'commitPending' ||
          currentState === 'commitConfirmed'
            ? 'revealPending'
            : currentState
        ))
        trackPerpsOrderLifecycle('commit_succeeded', commonAnalyticsProperties)
        void onAccountRefresh?.()
      }
      const result = await commitOrder({
        direction: effectiveOrderDirection,
        notionalAssets: contractNotionalAssets,
        sizeDelta,
        marginAssets,
        oraclePrice: oraclePriceRaw ?? 0n,
        slippagePercent: slippageNumber,
        isClose: isReducingCurrentPosition,
        selectedMaxLeverageBps: Math.round(activeLeverage * 10_000),
        preparedOrder,
        onIncluded: (includedResult) => {
          debugPerpsCommit('ticket:commit-included', {
            hash: includedResult.hash,
            orderId: includedResult.orderId,
          })
          applyIncludedCommit(includedResult)
        },
        onStatus: (status) => {
          if (commitAttemptIdRef.current !== commitAttemptId) return
          debugPerpsCommit(`ticket:execution:${status}`)
          setCommitExecutionStatus(status)
          if (status === 'awaiting-signature') {
            trackPerpsOrderLifecycle('commit_pending', commonAnalyticsProperties)
            setLifecycleState('commitPending')
          } else {
            setWalletRequestWarning(undefined)
          }
        },
      })
      debugPerpsCommit('ticket:commit-result', {
        hash: result.hash,
        orderId: result.orderId,
      })
      applyIncludedCommit(result)
    } catch (error) {
      const inclusionWasReported = () =>
        includedCommitAttemptRef.current === commitAttemptId
      if (commitAttemptIdRef.current !== commitAttemptId) {
        debugPerpsCommit('ticket:commit-error-after-inclusion', {
          message: error instanceof Error ? error.message : String(error),
        })
        return
      }
      if (error instanceof KernelObservedPendingError) {
        closeReviewModal()
        gasReview?.openActivity()
        return
      }
      const includedIdentity = readMutableRef(includedCommitIdentityRef)
      const currentOrderHistory = readMutableRef(orderHistoryRef)
      const bundlerError = findBundlerRequestError(error)
      const hasIndexedOrderEvidence =
        includedIdentity !== undefined &&
        currentOrderHistory.some((row) =>
          orderMatchesCommittedIdentity(row, includedIdentity)
        )
      if (
        inclusionWasReported() &&
        bundlerError?.terminalStatus === 'receipt-timeout' &&
        hasIndexedOrderEvidence
      ) {
        deferredSafeConfirmationErrorRef.current = {
          ...includedIdentity,
          message: bundlerError.message,
        }
        debugPerpsCommit('ticket:safe-confirmation-timeout-after-indexing', {
          orderId: includedIdentity.orderId,
          message: error instanceof Error ? error.message : String(error),
        })
        return
      }
      if (inclusionWasReported()) {
        includedCommitAttemptRef.current = undefined
        includedCommitIdentityRef.current = undefined
        deferredSafeConfirmationErrorRef.current = undefined
        handledTerminalOrderKeyRef.current = undefined
        handledTerminalBlockNumberRef.current = undefined
        handledTerminalBlockHashRef.current = undefined
        rejectedTerminalRef.current = undefined
        executionEvidencePollRef.current = undefined
        setOrderId(undefined)
        setCommitTxHash(undefined)
        setExecuteTxHash(undefined)
        setFinalExecutionPrice(undefined)
        setFinalExecutionOraclePrice(undefined)
        setFinalExecutionOracleFrozen(undefined)
        setFinalExecutionEconomicsVersion(undefined)
        setFinalPostPositionSize(undefined)
        setFinalVpiAssets(undefined)
      }
      debugPerpsCommit('ticket:commit-error', {
        message: error instanceof Error ? error.message : String(error),
      })
      setFlowError(error instanceof Error ? error.message : 'Commit transaction failed')
      setLifecycleState('failed')
      trackPerpsOrderLifecycle('commit_failed', {
        ...commonAnalyticsProperties,
        ...perpsErrorProperties(error),
      })
    }
  }

  async function handleCleanupOldestOrder() {
    if (firstPendingOrderId === undefined) {
      setCleanupError('Missing pending order ID. Refresh account state and retry.')
      setCleanupStatus('failed')
      return
    }

    try {
      setCleanupError(undefined)
      setCleanupStatus('pending')
      await cleanupExpiredOrder(firstPendingOrderId)
      setCleanupStatus('idle')
      void onAccountRefresh?.()
    } catch (error) {
      setCleanupStatus('failed')
      setCleanupError(error instanceof Error ? error.message : 'Expired-order cleanup failed')
      void onAccountRefresh?.()
    }
  }

  async function handleSelfExecute() {
    if (!enableLiveTrading) {
      trackPerpsOrderLifecycle('reveal_started', commonAnalyticsProperties)
      setLifecycleState('selfExecutePending')
      return
    }
    if (orderId === undefined) {
      setFlowError('Missing order ID from commit transaction.')
      setLifecycleState('selfExecuteFailed')
      trackPerpsOrderLifecycle('reveal_failed', {
        ...commonAnalyticsProperties,
        error_category: 'missing_order',
      })
      return
    }

    try {
      setFailedOrder(undefined)
      setFlowError(undefined)
      trackPerpsOrderLifecycle('reveal_started', commonAnalyticsProperties)
      setLifecycleState('selfExecutePending')
      const result = await executeOrder(orderId)
      setExecuteTxHash(result.hash)
      trackPerpsOrderLifecycle('reveal_succeeded', commonAnalyticsProperties)
    } catch (error) {
      const message = error instanceof Error ? error.message : 'Self-execute transaction failed'
      setFlowError(message)
      setLifecycleState(isRetryableSelfExecuteMessage(message) ? 'selfExecuteAvailable' : 'selfExecuteFailed')
      trackPerpsOrderLifecycle('reveal_failed', {
        ...commonAnalyticsProperties,
        ...perpsErrorProperties(error),
      })
      void onAccountRefresh?.()
    }
  }

  const resetReviewLifecycle = useCallback(() => {
    commitAttemptIdRef.current += 1
    includedCommitAttemptRef.current = undefined
    includedCommitIdentityRef.current = undefined
    deferredSafeConfirmationErrorRef.current = undefined
    handledTerminalOrderKeyRef.current = undefined
    handledTerminalBlockNumberRef.current = undefined
    handledTerminalBlockHashRef.current = undefined
    rejectedTerminalRef.current = undefined
    executionEvidencePollRef.current = undefined
    setLifecycleState('preview')
    setOrderId(undefined)
    setCommitTxHash(undefined)
    setExecuteTxHash(undefined)
    setFinalExecutionPrice(undefined)
    setFinalExecutionOraclePrice(undefined)
    setFinalExecutionOracleFrozen(undefined)
    setFinalExecutionEconomicsVersion(undefined)
    setFinalPostPositionSize(undefined)
    setFinalVpiAssets(undefined)
    setCommittedClientOrderId(undefined)
    setCommittedSizeDelta(undefined)
    setCommittedDirection(undefined)
    setCommittedMarginDelta(undefined)
    setCommittedExecutionBountyAssets(undefined)
    setCommittedSlippage(undefined)
    setCommittedTargetPrice(undefined)
    setCommittedIsClose(undefined)
    setCommittedIsFullClose(undefined)
    setCommittedVpiAssets(undefined)
    setCommittedPositionVpiAccrued(undefined)
    setCommittedShowsPositionVpiBalance(false)
    setReviewSnapshot(undefined)
    setFailedOrder(undefined)
    setFlowError(undefined)
    setCommitExecutionStatus(undefined)
    setWalletRequestWarning(undefined)
    setKeeperRevealDeadlineMs(undefined)
    setKeeperRevealNowMs(Date.now())
  }, [])

  function retryExecutionProtections() {
    preparation.retry()
    setFailedOrder(undefined)
    setFlowError(undefined)
  }

  function closeReviewModal() {
    const shouldResetSize = lifecycleState === 'executed'
    const shouldClearReduceOnly = shouldResetSize && finalIsFullClose
    resetReviewLifecycle()
    if (shouldResetSize) {
      resetOrderQuantity()
    }
    if (shouldClearReduceOnly) {
      setIsReduceOnlyState(false)
    }
    setIsReviewOpen(false)
  }

  useEffect(() => {
    if (
      closePositionRequestId === undefined ||
      closePositionRequestId <= 0 ||
      handledClosePositionRequestRef.current === closePositionRequestId
    ) {
      return
    }

    handledClosePositionRequestRef.current = closePositionRequestId
    resetReviewLifecycle()
    setDirection(currentPosition?.direction ?? currentPositionSide)
    setIsReduceOnlyState(true)
    setIsFullCloseIntent(true)
    setIsMaxOpenIntent(false)
    setOrderQuantity(unformatQuantityInput(formatPerpsPositionSize(availableCloseSizeRaw, 0)))
    setIsReviewOpen(true)
  }, [
    availableCloseSizeRaw,
    closePositionRequestId,
    currentPosition?.direction,
    currentPositionSide,
    resetReviewLifecycle,
  ])

  function commitLeverageInput() {
    const parsedLeverage = Number(leverageInputValue)
    const nextLeverage = Number.isFinite(parsedLeverage)
      ? Math.min(Math.max(Math.round(parsedLeverage), 1), maxLeverage)
      : activeLeverage

    setLeverage(nextLeverage)
    setLeverageInputDraft(undefined)
    trackPerpsButtonClicked('leverage_input_changed', commonAnalyticsProperties)
  }

  function fillOrderQuantity(percentage: number, sizeDelta: bigint) {
    if (!canUseMaxOrderQuantity || sizeDelta <= 0n) return
    const isMaximum = percentage === 100
    trackPerpsButtonClicked(isMaximum ? 'fill_max_quantity' : `fill_order_quantity_${percentage.toString()}`, commonAnalyticsProperties)
    setIsFullCloseIntent(isMaximum && isReducingCurrentPosition)
    setIsMaxOpenIntent(isMaximum && !isReducingCurrentPosition)
    setOrderQuantity(unformatQuantityInput(formatPerpsPositionSize(sizeDelta, 0)))
  }

  function fillPreviewQuantityPreset(sizeDelta: bigint) {
    if (sizeDelta <= 0n) return
    trackPerpsButtonClicked('fill_order_quantity_preset', commonAnalyticsProperties)
    setIsFullCloseIntent(false)
    setIsMaxOpenIntent(false)
    setOrderQuantity(unformatQuantityInput(formatPerpsPositionSize(sizeDelta, 0)))
  }

  const showDisconnectedQuantityPresets =
    enableLiveTrading && !isConnected && !isReduceOnly && !isReducingCurrentPosition
  const ticketValidationError = enableLiveTrading && !isConnectedOnActiveChain
    ? disconnectedSizeValidation?.message
    : displayedValidationError

  return (
    <section className="bg-surface-panel border border-brand-border/30 overflow-visible">
      <div className="space-y-4 panel-padding-x py-3 sm:space-y-5 sm:py-4">
        <div>
          <div className="mb-2 flex items-center gap-1.5 text-xs font-medium uppercase text-content-secondary">
            <span>Direction</span>
            <InfoTooltip
              title="Direction"
              ariaLabel="Direction info"
              content={DIRECTION_TOOLTIP}
              docsLink={DOCS_LINKS.direction}
            />
          </div>
          <div className="relative isolate grid grid-cols-2 overflow-hidden border border-brand-border/30 bg-app-bg">
            <span
              aria-hidden="true"
              data-perps-direction-indicator={direction}
              className={`perps-direction-indicator pointer-events-none absolute inset-y-0 left-0 z-10 w-1/2 motion-reduce:transition-none ${
                direction === 'short' ? 'perps-direction-indicator-short' : 'perps-direction-indicator-long'
              }`}
            />
            {(['long', 'short'] as Direction[]).map((item) => {
              const isSelected = direction === item
              return (
                <button
                  key={item}
                  type="button"
                  aria-pressed={isSelected}
                  className={`perps-direction-button group relative border border-transparent px-3 py-3 text-sm font-semibold focus-visible:outline-none motion-reduce:transition-none after:pointer-events-none after:absolute after:inset-0 after:z-20 focus-visible:after:ring-2 focus-visible:after:ring-inset focus-visible:after:ring-current ${
                    isSelected
                      ? 'text-app-bg'
                      : 'text-content-primary hover:bg-[#3B212D]'
                  }`}
                  onClick={() => {
                    trackPerpsButtonClicked(`direction_${item}`, commonAnalyticsProperties)
                    setIsFullCloseIntent(false)
                    setIsMaxOpenIntent(false)
                    setDirection(item)
                  }}
                >
                  <span className="button-underline-label relative z-20">
                    {directionLabel(item)}
                  </span>
                </button>
              )
            })}
          </div>
        </div>

        <div className="grid gap-2">
          <AccountContextRow
            label="Available to Trade"
            value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={renderedAvailableToTradeAmount} amountClassName="button-underline-label" />}
            disabled={!canUseAvailableToTrade}
            onClick={() => {
              if (canUseAvailableToTrade) {
                trackPerpsButtonClicked('fill_available_to_trade', commonAnalyticsProperties)
                setIsFullCloseIntent(false)
                setIsMaxOpenIntent(false)
                setOrderQuantity(availableToTradeFillQuantity)
              }
            }}
          />
          <AccountContextRow
            label="Current Position"
            value={<TokenAmount token="PLXY" amount={currentPositionDisplayAmount} amountClassName="button-underline-label" />}
            disabled={!canUseCurrentPosition}
            onClick={() => {
              if (canUseCurrentPosition) {
                trackPerpsButtonClicked('fill_current_position', commonAnalyticsProperties)
                setIsFullCloseIntent(isReducingCurrentPosition)
                setIsMaxOpenIntent(false)
                setOrderQuantity(currentPositionFillQuantity)
              }
            }}
          />
        </div>

        <div>
          <Input
            label="Order quantity"
            formatQuantity
            value={orderQuantityInputValue}
            onChange={(event) => {
              const nextValue = unformatQuantityInput(event.target.value)
              if (isNumericInput(nextValue)) {
                setIsFullCloseIntent(false)
                setIsMaxOpenIntent(false)
                setOrderQuantity(nextValue.replace(/^0+(?=\d)/, ''))
              }
            }}
            rightElement={<TokenLabel token="PLXY" />}
          />
          <div role="group" aria-label="Order quantity shortcuts" aria-busy={showDisconnectedQuantityPresets ? false : isMaxOpenRefreshing} className="mt-2 grid grid-cols-4 gap-1.5 whitespace-nowrap text-xs font-medium text-content-secondary">
            {showDisconnectedQuantityPresets ? (
              disconnectedPresetSizes.map((sizeDelta) => {
                const rawQuantity = unformatQuantityInput(formatPerpsPositionSize(sizeDelta, 0))
                const label = formatQuantityInput(rawQuantity)
                const selected = orderSizeDelta === sizeDelta
                return (
                  <button
                    key={rawQuantity}
                    type="button"
                    title={`Preview ${label} PLXY order`}
                    aria-pressed={selected}
                    className={`${PRESET_BUTTON_CLASS} cursor-pointer ${selected ? PRESET_BUTTON_SELECTED_CLASS : `border-brand-border/30 bg-transparent ${PRESET_BUTTON_UNSELECTED_CLASS}`}`}
                    onClick={() => { fillPreviewQuantityPreset(sizeDelta) }}
                  >
                    {label}
                  </button>
                )
              })
            ) : (
              <>
                {orderQuantityShortcuts.map(({ percentage, sizeDelta }) => (
                  <button
                    key={percentage}
                    type="button"
                    title={`Use ${percentage.toString()}% of maximum order quantity`}
                    disabled={!canUseMaxOrderQuantity || sizeDelta <= 0n}
                    className={`${PRESET_BUTTON_CLASS} border-brand-border/30 bg-transparent ${sizeDelta > 0n && (canUseMaxOrderQuantity || isMaxOpenRefreshing) ? `cursor-pointer ${PRESET_BUTTON_UNSELECTED_CLASS}` : 'disabled:cursor-not-allowed disabled:opacity-50'}`}
                    onClick={() => { fillOrderQuantity(percentage, sizeDelta) }}
                  >
                    {percentage}%
                  </button>
                ))}
                <button
                  type="button"
                  title="Use the maximum order quantity"
                  aria-pressed={isMaxOrderQuantitySelected}
                  className={`${PRESET_BUTTON_CLASS} cursor-pointer ${isMaxOrderQuantitySelected ? PRESET_BUTTON_SELECTED_CLASS : PRESET_BUTTON_UNSELECTED_CLASS} ${isMaxOpenRefreshing ? '' : 'disabled:cursor-not-allowed disabled:opacity-50'}`}
                  disabled={!canUseMaxOrderQuantity}
                  onClick={() => { fillOrderQuantity(100, maxOrderSizeRaw) }}
                >
                  Max
                </button>
              </>
            )}
          </div>
          {!isReducingCurrentPosition && maxOpenQuoteMessage ? (
            <p role="status" className="mt-1 text-xs text-content-secondary">{maxOpenQuoteMessage}</p>
          ) : showDisconnectedQuantityPresets ? (
            <p className="mt-1.5 text-xs text-content-secondary">
              {effectiveMinOpenSizeRaw !== undefined && effectiveMinOpenSizeRaw > 0n
                ? `Min ${formatPerpsPositionSize(effectiveMinOpenSizeRaw, 0)} PLXY · 100 PLXY increments`
                : '100 PLXY increments'}
            </p>
          ) : null}
        </div>

        <div className="space-y-2">
          <div className="flex items-center gap-3 py-0.5 text-content-primary">
            <input
              id="perps-reduce-only"
              type="checkbox"
              checked={isReduceOnly}
              disabled={isReduceOnlyDisabled}
              onChange={(event) => {
                if (isReduceOnlyDisabled) return
                trackPerpsButtonClicked('toggle_reduce_only', {
                  ...commonAnalyticsProperties,
                  reduce_only: event.target.checked,
                })
                setIsFullCloseIntent(false)
                setIsMaxOpenIntent(false)
                setIsReduceOnlyState(event.target.checked)
              }}
              className="h-4 w-4 accent-[#FFAB96] disabled:cursor-not-allowed disabled:opacity-50"
            />
            <span className="inline-flex items-center gap-1.5">
              <label
                className={isReduceOnlyDisabled
                  ? 'cursor-not-allowed text-sm font-semibold text-content-secondary opacity-50'
                  : 'cursor-pointer text-sm font-semibold transition-colors hover:text-[#FFAB96]'}
                htmlFor="perps-reduce-only"
              >
                Reduce only
              </label>
              <Tooltip
                title="Reduce only"
                content="Only reduces or closes your current position. It will not open a new position or increase exposure."
                position="top"
                className={INFO_TOOLTIP_PANEL_CLASS_NAME}
                docsLink={DOCS_LINKS.reduceOnly}
              >
                <span
                  role="img"
                  aria-label="Reduce only info"
                  className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}
                  tabIndex={0}
                >
                  i
                </span>
              </Tooltip>
            </span>
          </div>

          {!isReduceOnly && protectionConfiguration?.enabled ? <div>
            <div className="flex items-center gap-1.5">
            <label className={`flex items-center gap-3 py-0.5 text-sm font-semibold transition-colors ${canAttachProtection && !isReviewOpen ? 'cursor-pointer text-content-primary hover:text-[#FFAB96]' : 'cursor-not-allowed text-content-secondary opacity-50'}`}>
              <input type="checkbox" checked={canAttachProtection && isProtectionEnabled} disabled={!canAttachProtection || isReviewOpen} onChange={event => { setIsProtectionEnabled(event.target.checked) }} className="h-4 w-4 accent-[#FFAB96] disabled:cursor-not-allowed" />
              <span>Take profit / stop loss</span>
            </label>
            {!canAttachProtection ? <Tooltip
              title="Take profit / stop loss"
              content={protectionCommitsEnabled
                ? `Manage ${effectiveActivePositionProtectionId > 0n ? 'your active protection' : 'protection for your existing position'} in the TP/SL tab.`
                : 'New TP/SL protections are currently unavailable for this Trading Account.'}
              position="top"
              className={INFO_TOOLTIP_PANEL_CLASS_NAME}
            >
              <button type="button" aria-label="Take profit / stop loss unavailable info"
                className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}>
                i
              </button>
            </Tooltip> : null}
            </div>
            {canAttachProtection && isProtectionEnabled ? <div className="mt-4 space-y-3">
              <ProtectionInputs value={protectionDraft} onChange={setProtectionDraft} disabled={isReviewOpen} {...protectionPriceContext} />
              {protectionInput.error && (protectionDraft.takeProfit || protectionDraft.stopLoss) ? <p role="alert" className="text-xs text-brand-orange">{protectionInput.error}</p> : null}
              <p className="text-xs leading-5 text-content-secondary">Active after the opening order fills. Reserves an additional <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets((protectionConfiguration.triggerBountyAssets ?? 0n) + (protectionConfiguration.executionBountyAssets ?? 0n))} /> from free margin to trigger and execute the close.</p>
            </div> : null}
          </div> : null}

          {!isReduceOnly && !isReducingCurrentPosition ? <div className="flex items-center gap-3 py-0.5 text-content-primary">
            <input
              id="perps-intraday-leverage"
              type="checkbox"
              checked={effectiveIntradayLeverageEnabled}
              onChange={(event) => {
                trackPerpsButtonClicked('toggle_intraday_leverage', commonAnalyticsProperties)
                if (event.target.checked) {
                  setIsIntradayLeverageConfirmationOpen(true)
                } else {
                  setIsIntradayLeverageEnabled(false)
                  setIsIntradayLeverageConfirmationOpen(false)
                  setLeverage((currentLeverage) => Math.min(currentLeverage, DEFAULT_MAX_LEVERAGE))
                }
              }}
              className="h-4 w-4 accent-[#FFAB96]"
            />
            <span className="inline-flex items-center gap-1.5">
              <label
                className="cursor-pointer text-sm font-semibold transition-colors hover:text-[#FFAB96]"
                htmlFor="perps-intraday-leverage"
              >
                Intraday leverage
                {canEnableIntradayLeverage ? (
                  <>
                    {' '}
                    <span className="font-normal text-content-secondary">
                      (up to {formatLeverage(intradayMaxLeverage)})
                    </span>
                  </>
                ) : null}
              </label>
              <Tooltip
                title="Intraday leverage"
                content={`Live-session leverage above the normal ${formatLeverage(DEFAULT_MAX_LEVERAGE)} cap. Add margin or reduce before market close-only.`}
                position="top"
                className={INFO_TOOLTIP_PANEL_CLASS_NAME}
                docsLink={DOCS_LINKS.intradayLeverage}
              >
                <span
                  role="img"
                  aria-label="Intraday leverage info"
                  className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}
                  tabIndex={0}
                >
                  i
                </span>
              </Tooltip>
            </span>
          </div> : null}
        </div>

        {isReduceOnly || isReducingCurrentPosition ? (
          <div className="space-y-2 border border-brand-border/20 p-3">
            <AccountSummaryRow label="Current leverage" value={formatLeverageRaw(
              currentPosition?.estimatedNotionalAssets ?? sizeDeltaToNotionalAssets(currentPosition?.size, calculationOraclePriceRaw),
              currentPosition?.marginAssets
            )} />
            <AccountSummaryRow label="Estimated remaining leverage" value={previewResultingLeverage} />
            <p className="text-xs leading-5 text-content-secondary">
              Leverage after a reduction is calculated from the remaining position. Protocol safety checks still apply.
            </p>
          </div>
        ) : <div>
          <div className="mb-2 flex items-center justify-between gap-3">
            <label className="text-sm font-medium text-content-secondary" htmlFor="perps-leverage-input">
              Leverage
            </label>
            <div className="relative">
              <input
                id="perps-leverage-input"
                type="number"
                inputMode="numeric"
                min="1"
                max={maxLeverage}
                step="1"
                value={leverageInputValue}
                onChange={(event) => {
                  const nextValue = event.target.value
                  const nextLeverage = Number(nextValue)
                  if (Number.isInteger(nextLeverage) && nextLeverage >= 1 && nextLeverage <= maxLeverage) {
                    setLeverage(nextLeverage)
                    setLeverageInputDraft({ base: nextLeverage, text: nextValue })
                  } else {
                    setLeverageInputDraft({ base: activeLeverage, text: nextValue })
                  }
                }}
                onBlur={commitLeverageInput}
                onKeyDown={(event) => {
                  if (event.key === 'Enter') {
                    event.currentTarget.blur()
                  }
                }}
                className="w-20 border border-brand-border/30 bg-app-bg py-1 pl-2 pr-7 text-right text-lg font-semibold text-[#FFAB96] [appearance:textfield] outline-none transition-colors focus:border-[#FFAB96] [&::-webkit-inner-spin-button]:appearance-none [&::-webkit-outer-spin-button]:appearance-none"
              />
              <span
                aria-hidden="true"
                className="pointer-events-none absolute right-2 top-1/2 -translate-y-1/2 text-lg font-semibold text-[#FFAB96]"
              >
                x
              </span>
            </div>
          </div>
          <input
            id="perps-leverage-slider"
            aria-label="Leverage slider"
            type="range"
            min="1"
            max={maxLeverage}
            step="1"
            value={activeLeverage}
            onChange={(event) => {
              const nextLeverage = Math.min(Number(event.target.value), maxLeverage)
              setLeverage(nextLeverage)
              setLeverageInputDraft(undefined)
            }}
            onPointerUp={() => {
              trackPerpsButtonClicked('leverage_slider_changed', commonAnalyticsProperties)
            }}
            onKeyUp={() => {
              trackPerpsButtonClicked('leverage_slider_changed', commonAnalyticsProperties)
            }}
            className="perps-leverage-slider h-2 w-full cursor-pointer appearance-none accent-[#FFAB96]"
          />
          <div className="mt-2 flex items-center justify-between text-xs font-semibold text-content-secondary">
            <span>1x</span>
            <span>{formatLeverage(maxLeverage)}</span>
          </div>
        </div>}

        <div className="border border-brand-border/20 bg-app-bg p-3 sm:p-4">
          <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Preview</div>
          <div
            ref={previewShellRef}
            id="perps-preview-details"
            className="perps-preview-shell motion-reduce:transition-none"
          >
            <div ref={previewInnerRef}>
              <PreviewRows
                rows={visibleSidePanelPreviewRows}
                onSlippageClick={isOracleFrozenClose
                  ? undefined
                  : () => {
                      trackPerpsButtonClicked('toggle_slippage_config', commonAnalyticsProperties)
                      setIsSlippageConfigOpen((isOpen) => !isOpen)
                    }}
                slippageConfig={
                  isSlippageDrawerOpen ? (
                    <div className="perps-slippage-drawer-enter mt-2 motion-reduce:animate-none">
                      <div className="border border-brand-border/25 bg-[#1B0611]/70 p-1">
                        <div
                          role="group"
                          aria-label="Max slippage presets"
                          className="relative isolate grid overflow-hidden whitespace-nowrap"
                          style={{ gridTemplateColumns: `repeat(${String(slippageOptions.length)}, minmax(0, 1fr))` }}
                        >
                          {activeSlippageIndex >= 0 ? (
                            <span
                              aria-hidden="true"
                              data-slippage-preset-indicator={String(effectiveSlippage)}
                              className="segmented-tab-indicator pointer-events-none absolute inset-y-0 left-0 z-10 bg-brand-orange motion-reduce:transition-none"
                              style={{
                                width: `${String(100 / slippageOptions.length)}%`,
                                transform: `translate3d(${String(activeSlippageIndex * 100)}%, 0, 0)`,
                              }}
                            />
                          ) : null}
                          {slippageOptions.map((option) => {
                            const selected = effectiveSlippage === option
                            return (
                              <button
                                key={option.toString()}
                                type="button"
                                aria-pressed={selected}
                                className={`segmented-tab-button relative inline-flex min-h-7 cursor-pointer items-center justify-center px-1 text-xs font-semibold tabular-nums focus-visible:outline-none motion-reduce:transition-none after:pointer-events-none after:absolute after:inset-0 after:z-20 focus-visible:after:ring-2 focus-visible:after:ring-inset focus-visible:after:ring-current ${
                                  selected
                                    ? 'text-app-bg'
                                    : 'text-content-secondary hover:bg-[#3B212D]/70 hover:text-content-primary'
                                }`}
                                onClick={() => {
                                  trackPerpsButtonClicked('select_slippage_preset', commonAnalyticsProperties)
                                  setSlippage(option)
                                }}
                              >
                                <span className="relative z-20">{formatPercent(option)}</span>
                              </button>
                            )
                          })}
                        </div>
                      </div>
                    </div>
                  ) : null
                }
              />
            </div>
          </div>
          <button
            type="button"
            aria-expanded={isPreviewExpanded}
            aria-controls="perps-preview-details"
            className="group mx-auto mt-3 block cursor-pointer text-sm font-semibold text-[#FFAB96] transition-colors duration-[220ms] hover:text-content-primary"
            onClick={() => {
              trackPerpsButtonClicked(
                isPreviewExpanded ? 'hide_trade_preview_details' : 'show_trade_preview_details',
                commonAnalyticsProperties
              )
              setIsPreviewExpanded((isExpanded) => !isExpanded)
            }}
          >
            <span className="button-underline-label">
              {isPreviewExpanded ? 'Show less' : 'Show more...'}
            </span>
          </button>
        </div>

        {sponsorshipPauseMessage && (
          <div className="space-y-2 border border-brand-orange/30 bg-brand-orange/10 p-3 text-sm text-brand-peach">
            <p role="status">{sponsorshipPauseMessage}</p>
            {gasReview ? <PerpsGasReview gas={gasReview} showAvailabilityNotice={false} /> : null}
          </div>
        )}
        {enableLiveTrading && kernelOperationPending && !isMarginActionPending && lifecycleState === 'preview' && gasReview ? (
          <div className="space-y-2 border border-brand-border/25 p-3 text-sm text-content-secondary">
            <p role="status">{kernelPendingMessage}</p>
            <button type="button" className="font-semibold text-brand-peach underline underline-offset-4" onClick={gasReview.openActivity}>Check activity</button>
          </div>
        ) : ticketValidationError && ticketValidationError !== sponsorshipPauseMessage && !isZeroSize ? (
          <div className="border border-brand-orange/30 bg-brand-orange/10 p-3 text-sm text-brand-peach">
            {ticketValidationError}
          </div>
        ) : null}

        <Button
          className={`w-full ${isConnectWalletCta ? CONNECT_WALLET_ACTION_BUTTON_CLASS : ''}`}
          size="lg"
          variant={isConnectWalletCta ? 'secondary' : isSwitchNetworkCta ? 'accent' : direction === 'short' ? 'danger' : 'primary'}
          disabled={isReviewButtonDisabled}
          title={isReviewButtonDisabled ? displayedValidationError : undefined}
          analyticsId={isConnectWalletCta ? 'connect_wallet_cta' : isSwitchNetworkCta ? 'switch_network_cta' : 'review_trade'}
          analyticsProperties={commonAnalyticsProperties}
          onClick={() => {
            if (enableLiveTrading && !isConnected) {
              connect()
              return
            }
            if (enableLiveTrading && !isCorrectChain) {
              void switchToArbitrumSepolia()
              return
            }
            if (displayedValidation) {
              trackPerpsValidationBlocked(displayedValidation.reason, {
                ...commonAnalyticsProperties,
                action_kind: 'review_order',
                reason_code: displayedValidation.reasonCode,
              })
              setFlowError(displayedValidation.message)
              return
            }
            if (canPrepare) setReviewSnapshot({ ...draftSnapshot, preparationKey: draftPreparationKey, identityKey: preparationIdentityKey })
            if (isMaxOpenIntent && !isReducingCurrentPosition) setOrderQuantity(maxOrderQuantityInputAmount)
            setIsReviewOpen(true)
          }}
        >
          {isConnectWalletCta ? (
            <>
              <span className="material-symbols-outlined text-xl" aria-hidden="true">account_balance_wallet</span>
              <span className="button-underline-label">{reviewCtaLabel}</span>
            </>
          ) : (
            reviewCtaLabel
          )}
        </Button>
        {isConnectWalletCta && (!walletConfigured || !walletReady) ? (
          <p role="status" className="text-xs leading-4 text-content-secondary">
            {!walletConfigured ? 'Wallet connection is not configured for this deployment.' : walletConnectionError ?? 'Preparing wallet connection…'}
          </p>
        ) : null}
        {isSwitchNetworkCta && networkSwitchError ? (
          <div className="text-xs leading-4 text-[#FFAB96]">
            {networkSwitchError}
          </div>
        ) : null}

        <div className="border border-brand-border/20 bg-app-bg p-3 sm:p-4">
          <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Margin Account</div>
          {enableLiveTrading && isConnected && accountError && settlementBalanceAssetsRaw === undefined ? (
            <div role="status" className="mb-3 flex items-center justify-between gap-2 border border-brand-orange/30 bg-brand-orange/10 px-2.5 py-2 text-xs text-brand-orange">
              <span>Could not load account balances from the network.</span>
              {onAccountRefresh ? (
                <button
                  type="button"
                  className="shrink-0 font-semibold underline underline-offset-2 hover:text-[#FFF5F9]"
                  onClick={() => {
                    void onAccountRefresh()
                  }}
                >
                  Retry
                </button>
              ) : null}
            </div>
          ) : null}
          <div className="space-y-2">
            <AccountSummaryRow label="USDG balance" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(renderedSettlementBalanceAssets)} />} tooltipDocsLink={DOCS_LINKS.withdrawable} tooltip={`${PERPS_SETTLEMENT_TOKEN_LABEL} held in the clearinghouse, including locked margin and reserves. Excludes unrealized PnL and unsettled trader claims.`} />
            {currentPosition?.exists ? <AccountSummaryRow label="Position equity" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(positionEquityAssetsRaw)} />} tooltipDocsLink={DOCS_LINKS.liquidationPrice} tooltip="Position margin after carry plus same-account claims and exact price PnL. Free USDG and dedicated reserves do not increase this price buffer." /> : null}
            <AccountSummaryRow
              label="Unrealized PnL"
              value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatSignedPerpsAssets(unrealizedPnlRaw)} />}
              tone={accountSummaryPnlTone}
            />
            <AccountSummaryRow
              label="Maintenance margin"
              value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(currentPosition?.riskStatus === 'unavailable' ? undefined : currentPosition?.maintenanceMarginAssets)} />}
            />
            <AccountSummaryRow
              label="Withdrawable"
              value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(renderedWithdrawableAssets)} />}
              tooltip={
                <span>
                  Amount that can leave the protocol right now. It can be lower than available to trade because withdrawals
                  are blocked while orders are pending and must pass eligible mark, protocol state, carry-coverage, reserve-backing and position-equity checks.
                </span>
              }
              tooltipDocsLink={DOCS_LINKS.withdrawable}
            />
          </div>
        </div>

        <div className="grid grid-cols-1 gap-3 sm:grid-cols-2">
          <Button
            type="button"
            variant="accent"
            className="w-full"
            disabled={areMarginActionsDisabled}
            title={areMarginActionsDisabled ? 'Connect wallet to deposit margin' : undefined}
            analyticsId="open_deposit_margin"
            analyticsProperties={commonAnalyticsProperties}
            onClick={() => {
              if (areMarginActionsDisabled) return
              openMarginAction('deposit')
            }}
          >
            Deposit
          </Button>
          <Button
            type="button"
            variant="accent"
            className="w-full"
            disabled={areMarginActionsDisabled}
            title={areMarginActionsDisabled ? 'Connect wallet to withdraw margin' : undefined}
            analyticsId="open_withdraw_margin"
            analyticsProperties={commonAnalyticsProperties}
            onClick={() => {
              if (areMarginActionsDisabled) return
              openMarginAction('withdraw')
            }}
          >
            Withdraw
          </Button>
        </div>
        {isBridgeDepositAvailable && pendingDepositBanner ? (
          <div
            className={[
              'flex min-h-10 w-full items-stretch border text-xs font-semibold',
              pendingDepositBanner.tone === 'arrived'
                ? 'border-positive/40 bg-positive/10 text-positive'
                : pendingDepositBanner.tone === 'attention'
                  ? 'border-brand-orange/45 bg-brand-orange/10 text-brand-peach'
                  : 'border-brand-peach/35 bg-brand-peach/10 text-brand-peach',
            ].join(' ')}
          >
            <button
              type="button"
              onClick={() => { openMarginAction('deposit', pendingDepositBanner.tab) }}
              className={[
                'flex min-w-0 flex-1 cursor-pointer items-center justify-between gap-2 px-3 py-2 text-left transition-colors focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset',
                pendingDepositBanner.tone === 'arrived'
                  ? 'hover:bg-positive/15 focus-visible:ring-positive'
                  : pendingDepositBanner.tone === 'attention'
                    ? 'hover:bg-brand-orange/15 focus-visible:ring-brand-orange'
                    : 'hover:bg-brand-peach/15 focus-visible:ring-brand-peach',
              ].join(' ')}
            >
              <span className="inline-flex min-w-0 items-center gap-1.5">
                {pendingDepositBanner.tone === 'arrived' ? (
                  <span className="material-symbols-outlined shrink-0 text-base">check_circle</span>
                ) : null}
                <span className="truncate">{pendingDepositBanner.label}</span>
              </span>
              <span className="shrink-0 underline underline-offset-4">{pendingDepositBanner.ctaLabel}</span>
            </button>
            {pendingDepositBanner.dismissible ? (
              <button
                type="button"
                aria-label="Dismiss active deposit address"
                title="Dismiss"
                onClick={pendingDeposits.dismissWaitingDepositAddress}
                className="flex shrink-0 cursor-pointer items-center justify-center border-l border-brand-peach/25 px-2.5 text-brand-peach/80 transition-colors hover:bg-brand-peach/20 hover:text-brand-peach focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-brand-peach"
              >
                <span aria-hidden="true" className="material-symbols-outlined text-base leading-none">
                  close
                </span>
              </button>
            ) : null}
          </div>
        ) : null}
      </div>

      <Modal
        isOpen={isReviewOpen}
        onClose={closeReviewModal}
        ariaLabel={
          lifecycleState === 'preview'
            ? 'Review order'
            : lifecycleState === 'commitPreparing' || lifecycleState === 'commitPending'
              ? 'Confirm order'
              : lifecycleState === 'executed'
                ? 'Order summary'
                : lifecycleState === 'failed' || lifecycleState === 'selfExecuteFailed'
                  ? 'Order status'
                  : 'Finalize order'
        }
        headerContent={<OrderLifecycleSteps currentStep={currentLifecycleStep} />}
        size="lg"
        analyticsId="trade_review"
        analyticsProperties={commonAnalyticsProperties}
        initialFocus="dialog"
        footer={
          lifecycleState === 'preview' ? (
            <PerpsReviewFooter
              preparing={isExecutionProtectionsLoading}
              recoveringOracle={preparation.recoveringOracle}
              refreshing={preparation.refreshing}
              slow={preparation.slow}
              error={reviewFooterError}
              changes={reviewChanges}
              direction={direction}
              canConfirm={!reviewValidationError && (!enableLiveTrading || preparation.ready) &&
                canConfirmGasReview}
              gasReview={gasReview ? (
                <PerpsGasReview gas={gasReview} quote={reviewedGasQuote} error={preparationError} showAvailabilityNotice={!sponsorshipPauseMessage} onOpenSettings={() => {
                  closeReviewModal()
                  gasReview.openActivity()
                }} />
              ) : null}
              onCancel={closeReviewModal}
              onConfirm={() => { void handleConfirmCommit() }}
              onRetry={!sponsorshipPauseMessage && reviewFundingShortfallAssets === undefined ? retryExecutionProtections : undefined}
              analyticsProperties={commonAnalyticsProperties}
            />
          ) : lifecycleState === 'commitPending' ? (
            !enableLiveTrading ? (
              <ModalActions
                secondary={
                  <Button
                    variant="secondary"
                    analyticsId="mock_commit_failed"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      setLifecycleState('failed')
                    }}
                  >
                    Transaction failed
                  </Button>
                }
                primary={
                  <Button
                    variant="accent"
                    analyticsId="mock_commit_confirmed"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      resetOrderQuantity()
                      setLifecycleState('revealPending')
                    }}
                  >
                    Transaction confirmed
                  </Button>
                }
              />
            ) : null
          ) : lifecycleState === 'commitConfirmed' ? (
            <ModalActions
              primary={
                <Button
                  variant="accent"
                  analyticsId="continue_to_finalize"
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={() => {
                    setLifecycleState('revealPending')
                  }}
                >
                  Continue to finalize
                </Button>
              }
            />
          ) : lifecycleState === 'revealPending' ? (
            isKeeperRevealGraceActive ? null : !enableLiveTrading ? (
              <ModalActions
                secondary={
                  <Button
                    variant="secondary"
                    analyticsId="show_manual_finalize_option"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      setLifecycleState('selfExecuteAvailable')
                    }}
                  >
                    Show manual option
                  </Button>
                }
                primary={
                  <Button
                    variant="accent"
                    analyticsId="mock_auto_finalized"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      setLifecycleState('executed')
                    }}
                  >
                    Auto finalized
                  </Button>
                }
              />
            ) : (
              <ModalActions
                primary={
                  <Button
                    variant="accent"
                    analyticsId="finalize_trade"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      void handleSelfExecute()
                    }}
                  >
                    Finalize trade
                  </Button>
                }
              />
            )
          ) : lifecycleState === 'selfExecuteAvailable' ? (
            <ModalActions
              primary={
                <Button
                  variant="accent"
                  analyticsId={flowError && isRetryableSelfExecuteMessage(flowError) ? 'retry_finalize_trade' : 'finalize_trade'}
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={() => {
                    void handleSelfExecute()
                  }}
                >
                  {flowError && isRetryableSelfExecuteMessage(flowError) ? 'Retry finalizing' : 'Finalize trade'}
                </Button>
              }
            />
          ) : lifecycleState === 'selfExecutePending' ? (
            !enableLiveTrading ? (
              <ModalActions
                secondary={
                  <Button
                    variant="secondary"
                    analyticsId="mock_finalize_failed"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      setLifecycleState('selfExecuteFailed')
                    }}
                  >
                    Transaction failed
                  </Button>
                }
                primary={
                  <Button
                    variant="accent"
                    analyticsId="mock_finalize_confirmed"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      setLifecycleState('executed')
                    }}
                  >
                    Transaction confirmed
                  </Button>
                }
              />
            ) : null
          ) : lifecycleState === 'selfExecuteFailed' ? (
            isTerminalRevealError ? (
              <ModalActions
                primary={
                  <Button
                    variant="secondary"
                    analyticsId="back_to_preview"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={resetReviewLifecycle}
                  >
                    Back to preview
                  </Button>
                }
              />
            ) : (
              <ModalActions
                secondary={
                  <Button
                    variant="secondary"
                    analyticsId="back_to_finalize"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      setLifecycleState('selfExecuteAvailable')
                    }}
                  >
                    Back
                  </Button>
                }
                primary={
                  <Button
                    variant="accent"
                    analyticsId="retry_finalize_trade"
                    analyticsProperties={commonAnalyticsProperties}
                    onClick={() => {
                      void handleSelfExecute()
                    }}
                  >
                    Retry finalizing
                  </Button>
                }
              />
            )
          ) : lifecycleState === 'executed' ? (
            <ModalActions
              primary={
                <Button
                  variant="accent"
                  analyticsId="done_trade"
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={closeReviewModal}
                >
                  Done
                </Button>
              }
            />
          ) : lifecycleState === 'failed' ? (
            <ModalActions
              secondary={
                <Button
                  variant="secondary"
                  analyticsId="close_failed_commit"
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={closeReviewModal}
                >
                  Close
                </Button>
              }
              primary={
                <Button
                  variant="accent"
                  analyticsId="retry_commit"
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={resetReviewLifecycle}
                >
                  Review again
                </Button>
              }
            />
          ) : null
        }
      >
        <div className="space-y-5">
          {lifecycleState === 'preview' ? (
            <>
              <p className="px-1 py-2 text-xl font-semibold leading-7 text-content-primary">
                {orderSummary}
              </p>

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Commit Preview</div>
                <PreviewRows rows={previewRows} />
              </div>

              {displayedExecutionProtections?.positionProtection ? <section className="space-y-3 border border-brand-border/20 bg-app-bg p-4">
                <h3 className="text-sm font-semibold text-content-primary">Take profit & stop loss</h3>
                <ProtectionPriceSummary params={displayedExecutionProtections.positionProtection.params} cap={protectionCapPrice} />
                <p className="text-xs leading-5 text-content-secondary">Applies to 100% of your position after the opening order fills. The first trigger reached queues a close and cancels the other; the fill price may differ.</p>
                <p className="text-xs text-content-secondary">Additional execution reserve: <span className="text-content-primary">{formatPerpsAssets(displayedExecutionProtections.positionProtection.triggerBountyAssets + displayedExecutionProtections.positionProtection.executionBountyAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span></p>
              </section> : null}

              {displayedCancelledProtection ? <section className="space-y-3 border border-brand-border/20 bg-app-bg p-4">
                <h3 className="text-sm font-semibold text-content-primary">Active TP/SL will be removed</h3>
                <ProtectionPriceSummary params={displayedCancelledProtection} cap={protectionCapPrice} />
                <p className="text-xs leading-5 text-content-secondary">
                  Confirming cancels TP/SL #{displayedCancelledProtection.protectionId.toString()} and commits your full close in one transaction, releasing the unpaid <span className="text-content-primary">{formatPerpsAssets(displayedCancelledProtection.triggerBountyAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span> trigger reserve back to free margin.
                </p>
              </section> : null}

              {shouldShowExecutionProtections ? (
                <ModalDisclosure summary="Execution protections">
                  {enableLiveTrading && isExecutionProtectionsLoading ? (
                    <p className="text-sm text-content-secondary">
                      Deriving protections from one coherent block…
                    </p>
                  ) : displayedExecutionProtections ? (
                    <div>
                      <PreviewRows rows={[
                        {
                          label: 'Client order ID',
                          value: `${displayedExecutionProtections.request.clientOrderId.slice(0, 10)}…${displayedExecutionProtections.request.clientOrderId.slice(-8)}`,
                        },
                        {
                          label: 'Deadline',
                          value: 'Set when you confirm',
                        },
                        {
                          label: 'Execution window',
                          value: `${String(displayedExecutionProtections.protection.executionWindowSeconds)} seconds after commitment`,
                        },
                        {
                          label: 'Pinned regime',
                          value: PERPS_EXECUTION_MODE_LABELS[
                            displayedExecutionProtections.protection.executionMode
                          ],
                        },
                        {
                          label: 'Economic bounds',
                          value: 'Relaxed for web trading',
                        },
                        {
                          label: 'Maximum execution reward',
                          value: `${formatPerpsAssets(displayedExecutionProtections.request.bounds.maxExecutionBountyAssets, 6)} ${PERPS_SETTLEMENT_TOKEN_LABEL}`,
                        },
                      ]} />
                      <p className="mt-3 border-t border-brand-border/20 pt-3 text-sm leading-5 text-content-secondary">
                        The execution reward maximum includes 1% tolerance (at least 0.000010 {PERPS_SETTLEMENT_TOKEN_LABEL}); only the required reward is charged. The web ticket uses wide accounting bounds. Your execution limit, submission deadline, execution window, pinned regime, reward maximum, and reviewed protocol configuration still apply.
                      </p>
                    </div>
                  ) : (
                    <p className="text-sm text-content-secondary">
                      Protections will appear after the final review is ready.
                    </p>
                  )}
                </ModalDisclosure>
              ) : null}

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="text-sm font-semibold text-content-primary">Delayed execution</div>
                <div className="mt-2 text-sm text-content-secondary">
                  This submits your order. Final execution settles shortly after with your accepted price constraints.
                </div>
              </div>

              {reviewSnapshot?.maxSize && preparedOrder && preparedOrder.request.sizeDelta !== reviewSnapshot.sizeDelta ? (
                <p role="status" className="text-sm text-content-secondary">
                  Max adjusted from {formatPerpsPositionSize(reviewSnapshot.sizeDelta, 0)} to {formatPerpsPositionSize(preparedOrder.request.sizeDelta, 0)} PLXY after refreshing the maximum size quote.
                </p>
              ) : null}

              {reviewValidationError && (reviewBodyValidationError || !isCorrectChain || canCleanupOldestPendingOrder || cleanupError) ? (
                <Alert variant="error" hideIcon>
                  {reviewBodyValidationError}
                  {!isCorrectChain ? (
                    <>
                      <Button
                        className="mt-3 w-full"
                        size="sm"
                        variant="secondary"
                        analyticsId="review_switch_network"
                        analyticsProperties={commonAnalyticsProperties}
                        onClick={() => {
                          void switchToArbitrumSepolia()
                        }}
                      >
                        Switch network
                      </Button>
                      {networkSwitchError ? (
                        <div className="mt-3 text-xs leading-4 text-content-primary">
                          {networkSwitchError}
                        </div>
                      ) : null}
                    </>
                  ) : null}
                  {canCleanupOldestPendingOrder ? (
                    <Button
                      className="mt-3 w-full"
                      size="sm"
                      variant="secondary"
                      disabled={cleanupStatus === 'pending'}
                      analyticsId="cleanup_oldest_order"
                      analyticsProperties={commonAnalyticsProperties}
                      onClick={() => {
                        void handleCleanupOldestOrder()
                      }}
                    >
                      {cleanupStatus === 'pending' ? 'Cleaning up…' : 'Clean up oldest order'}
                    </Button>
                  ) : null}
                  {cleanupError ? (
                    <div className="mt-3 text-xs text-content-primary">
                      {cleanupError}
                    </div>
                  ) : null}
                </Alert>
              ) : null}
              {flowError ? (
                <Alert variant="error" hideIcon>
                  {flowError}
                </Alert>
              ) : null}

            </>
          ) : null}

          {lifecycleState === 'commitPreparing' ? (
            <>
              <PendingStateCard
                title={isSponsoredAccountConfigured && !gasReview ? 'Preparing sponsored transaction' : 'Preparing wallet request'}
                description={
                  gasReview ? 'Checking the reviewed gas terms and order before opening your wallet.' : isSponsoredAccountConfigured
                    ? 'Plether is requesting sponsorship and estimating the final UserOperation before asking for your signature.'
                    : `Checking gas and wallet network before opening your wallet. If this takes more than a few seconds, switch to ${PERPS_NETWORK_NAME} manually and try again.`
                }
              />

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Commit Transaction</div>
                <PreviewRows
                  rows={[
                    { label: 'Direction', value: directionLabel(direction) },
                    ...committedOrderDetailRows,
                    { label: 'Max slippage', value: formatPercent(committedSlippageNumber) },
                    { label: 'Execution limit', value: formatOptionalPrice(committedExecutionLimit) },
                    { label: 'Estimated protocol execution fee', value: formatAssetsRaw(protocolExecutionFeeRaw) },
                    ...committedVpiRows,
                    { label: 'Estimated execution reward', value: formatAssetsRaw(lifecycleExecutionBountyAssets) },
                  ]}
                />
              </div>
            </>
          ) : null}

          {lifecycleState === 'commitPending' ? (
            <>
              <PendingStateCard
                title={commitPendingTitle}
                description={commitPendingDescription}
              />

              {walletRequestWarning ? (
                <Alert variant="warning" hideIcon>
                  {walletRequestWarning}
                </Alert>
              ) : null}

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Commit Transaction</div>
                <PreviewRows
                  rows={[
                    { label: 'Direction', value: directionLabel(direction) },
                    ...committedOrderDetailRows,
                    { label: 'Max slippage', value: formatPercent(committedSlippageNumber) },
                    { label: 'Execution limit', value: formatOptionalPrice(committedExecutionLimit) },
                    { label: 'Estimated protocol execution fee', value: formatAssetsRaw(protocolExecutionFeeRaw) },
                    ...committedVpiRows,
                    { label: 'Estimated execution reward', value: formatAssetsRaw(lifecycleExecutionBountyAssets) },
                    ...(isSponsoredAccountConfigured
                      ? [{ label: 'UserOperation', value: displayUserOperationHashValue }]
                      : []),
                  ]}
                />
              </div>

            </>
          ) : null}

          {lifecycleState === 'commitConfirmed' ? (
            <>
              <SuccessStateCard title="Commit confirmed" description="The order is waiting for final price confirmation." />
              <PreviewRows
                rows={[
                  { label: 'Order ID', value: <CopyableValue ariaLabel="Copy order ID" value={displayOrderId} /> },
                  { label: 'Commit tx', value: displayCommitTxValue },
                ]}
              />
            </>
          ) : null}

          {lifecycleState === 'revealPending' ? (
            <>
              <PendingStateCard
                title={keeperExecution ? (keeperExecution.state === 'submitted' ? 'Execution submitted' : 'Submitting execution')
                  : shouldShowFinalizationProgress ? finalizationLoadingMessage.title : 'Finalizing execution price'}
                progressPercent={shouldShowFinalizationProgress ? keeperRevealProgressPercent : undefined}
                showAnimatedDots={shouldShowFinalizationProgress}
                description={
                  keeperExecution
                    ? 'Waiting for confirmation. Your order is still pending.'
                    : shouldShowFinalizationProgress
                    ? finalizationLoadingDescription
                    : 'Your order is committed. The next step settles it onchain with the market price for the order window.'
                }
              />

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Settlement Details</div>
                <PreviewRows
                  rows={[
                    { label: 'Order ID', value: <CopyableValue ariaLabel="Copy order ID" value={displayOrderId} /> },
                    { label: 'Commit tx', value: displayCommitTxValue },
                    ...(keeperExecution ? [{ label: 'Execution tx', value: <TxHashActions hash={keeperExecution.transactionHash} /> }] : []),
                    ...(isSponsoredAccountConfigured
                      ? [{ label: 'UserOperation', value: displayUserOperationHashValue }]
                      : []),
                    { label: 'Acceptable price', value: formatOptionalPrice(committedExecutionLimit) },
                    { label: 'Estimated execution reward', value: formatAssetsRaw(lifecycleExecutionBountyAssets) },
                    {
                      label: isSponsoredAccountConfigured ? 'Keeper processing' : 'Manual finalization',
                      value: isSponsoredAccountConfigured
                        ? 'In progress'
                        : shouldShowFinalizationProgress
                          ? `Available in ${keeperRevealRemainingSeconds.toString()}s`
                          : 'Available after 04:38',
                      tone: shouldShowFinalizationProgress ? 'muted' : undefined,
                      tooltip: MANUAL_FINALIZATION_TOOLTIP,
                      tooltipDocsLink: DOCS_LINKS.manualFinalization,
                    },
                  ]}
                />
              </div>

            </>
          ) : null}

          {lifecycleState === 'selfExecuteAvailable' ? (
            <>
              <PendingStateCard
                title={
                  flowError && isHermesRateLimitMessage(flowError)
                    ? 'Price data rate limited'
                    : flowError && isHistoricalPythRejectedMessage(flowError)
                      ? 'Historical price data rejected'
                    : flowError && isRevealNotReadyMessage(flowError)
                      ? 'Final price not ready yet'
                    : flowError && isPythExpiryMessage(flowError)
                      ? 'Historical price data required'
                      : 'Ready to finalize manually'
                }
                description={
                  flowError && isPythExpiryMessage(flowError)
                    ? flowError
                    : 'Automatic finalization has not completed yet. You can submit the finalization transaction now; the order status check will confirm the result.'
                }
              />

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Settlement Details</div>
                <PreviewRows
                  rows={[
                    { label: 'Order ID', value: <CopyableValue ariaLabel="Copy order ID" value={displayOrderId} /> },
                    { label: 'Commit tx', value: displayCommitTxValue },
                    { label: 'Acceptable price', value: formatOptionalPrice(committedExecutionLimit) },
                    { label: 'Estimated execution reward', value: formatAssetsRaw(lifecycleExecutionBountyAssets) },
                    {
                      label: 'Manual finalization',
                      value: flowError && isRevealNotReadyMessage(flowError)
                        ? 'Retry shortly'
                        : flowError && isPythExpiryMessage(flowError)
                          ? 'Retry with price data'
                          : 'Available now',
                      tone: flowError && isRetryableSelfExecuteMessage(flowError) ? 'warning' : 'positive',
                      tooltip: MANUAL_FINALIZATION_TOOLTIP,
                      tooltipDocsLink: DOCS_LINKS.manualFinalization,
                    },
                  ]}
                />
              </div>

            </>
          ) : null}

          {lifecycleState === 'selfExecutePending' ? (
            <>
              <PendingStateCard
                title="Finalizing trade"
                description="Confirm the transaction in your wallet. We will show the result after the final price is confirmed onchain."
              />

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Finalization Transaction</div>
                <PreviewRows
                  rows={[
                    { label: 'Order ID', value: <CopyableValue ariaLabel="Copy order ID" value={displayOrderId} /> },
                    { label: 'Commit tx', value: displayCommitTxValue },
                    { label: 'Acceptable price', value: formatOptionalPrice(committedExecutionLimit) },
                    { label: 'Estimated execution reward', value: formatAssetsRaw(lifecycleExecutionBountyAssets) },
                    { label: 'Transaction', value: 'Awaiting confirmation' },
                  ]}
                />
              </div>

            </>
          ) : null}

          {lifecycleState === 'selfExecuteFailed' ? (
            <>
              <FailedStateCard
                title={
                  flowError && isOrderNoLongerPendingMessage(flowError)
                    ? 'Order no longer pending'
                    : flowError && isTerminalOrderFailureMessage(flowError)
                      ? 'Order failed'
                    : flowError && isHistoricalPythRejectedMessage(flowError)
                      ? 'Historical price data rejected'
                      : 'Finalization transaction failed'
                }
                referenceSource={flowError}
                description={failureContext?.explanation ?? flowError ?? 'The wallet rejected the transaction or the finalization transaction did not settle the order.'}
              />

              {failureContext ? (
                <div className="space-y-3 border border-brand-border/20 bg-app-bg p-4 text-sm leading-6 text-content-secondary">
                  <p>{failureContext.outcome}</p>
                  <p>{failureContext.rewardExplanation}</p>
                  <p>{failureContext.nextStep}</p>
                </div>
              ) : null}

              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Settlement Details</div>
                <PreviewRows
                  rows={[
                    { label: 'Order ID', value: <CopyableValue ariaLabel="Copy order ID" value={displayOrderId} /> },
                    { label: 'Commit tx', value: displayCommitTxValue },
                    ...(failureContext ? [
                      { label: failureContext.limitLabel, value: failureContext.limit },
                      { label: failureContext.priceLabel, value: failureContext.attemptedPrice },
                      ...(failedOrder?.failedConstraint ? [{ label: 'Failed check', value: failedOrder.failedConstraint }] : []),
                      { label: 'Execution reward charged', value: failureContext.reward },
                      { label: 'Trading execution fee charged', value: failureContext.executionFee },
                      {
                        label: 'Finalization tx',
                        value: failedOrder?.revealTxHash ? <TxHashActions hash={failedOrder.revealTxHash} /> : 'Not yet available',
                      },
                    ] : [{ label: 'Acceptable price', value: formatOptionalPrice(committedExecutionLimit) }]),
                    {
                      label: 'Manual finalization',
                      value: isTerminalRevealError ? 'Unavailable' : 'Retry available',
                      tone: 'warning',
                      tooltip: MANUAL_FINALIZATION_TOOLTIP,
                      tooltipDocsLink: DOCS_LINKS.manualFinalization,
                    },
                  ]}
                />
              </div>

            </>
          ) : null}

          {lifecycleState === 'executed' ? (
            <>
              <SuccessStateCard
                title={executedTitle}
                description="Execution settled onchain and the final price is confirmed."
                celebrate
              />
              <div className="border border-brand-border/20 bg-app-bg p-4">
                <div className="mb-3 text-xs font-medium uppercase text-content-secondary">Final Result</div>
                <PreviewRows
                  rows={[
                    { label: 'Order ID', value: <CopyableValue ariaLabel="Copy order ID" value={displayOrderId} /> },
                    {
                      label: finalIsClose ? 'Position side' : 'Direction',
                      value: finalDirection === undefined ? 'Unavailable' : directionLabel(finalDirection),
                    },
                    { label: 'Final price', value: finalPriceDisplay },
                    {
                      label: 'Order quantity',
                      value: <TokenAmount amount={formatPerpsPositionSize(displayedCommittedSizeDelta, 0)} token="PLXY" />,
                    },
                    {
                      label: finalIsFullClose
                        ? 'Closed position value'
                        : finalIsClose
                          ? 'Reduced position value'
                          : 'Execution PLXY Perp exposure',
                      value: finalExecutedDxyExposureAssets === undefined
                        ? <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(displayedCommittedDxyExposureAssets)} />
                        : formatAssetsRaw(finalExecutedDxyExposureAssets),
                    },
                    ...(!finalIsClose ? [
                      { label: 'Margin posted', value: formatAssetsRaw(finalMarginPosted) },
                      { label: 'Protocol execution fee', value: formatAssetsRaw(finalProtocolExecutionFee) },
                      {
                        label: 'Oracle confidence spread',
                        value: finalOracleConfidenceSpreadValue,
                        tooltip: ORACLE_CONFIDENCE_SPREAD_TOOLTIP,
                        tooltipDocsLink: DOCS_LINKS.oracleConfidence,
                      },
                      {
                        label: 'VPI',
                        value: finalVpiAction.value,
                        tone: finalVpiAction.tone,
                        tooltip: VPI_PRICE_IMPACT_TOOLTIP,
                        tooltipDocsLink: DOCS_LINKS.virtualPriceImpact,
                      },
                      { label: 'Execution reward', value: formatAssetsRaw(lifecycleExecutionBountyAssets) },
                    ] satisfies PreviewRow[] : []),
                    { label: 'Commit tx', value: displayCommitTxValue },
                    { label: 'Reveal tx', value: displayExecuteTxValue },
                  ]}
                />
                {!finalIsClose ? (
                  <p className="mt-4 border-t border-brand-border/20 pt-3 text-sm leading-5 text-content-secondary">
                    Execution PLXY Perp exposure is the committed Order quantity valued at the final displayed price.
                  </p>
                ) : null}
                {finalIsClose && closedPositionInsightsUrl ? (
                  <div className="mt-4 border-t border-brand-border/20 pt-4">
                    <InsightsLinkButton
                      href={closedPositionInsightsUrl}
                      size="md"
                      className="w-full"
                      ariaLabel={
                        finalIsFullClose
                          ? 'View closed position details on Plether Insights'
                          : 'View position details on Plether Insights'
                      }
                    >
                      {finalIsFullClose
                        ? 'View closed position on Insights'
                        : 'View position details on Insights'}
                    </InsightsLinkButton>
                  </div>
                ) : null}
              </div>
            </>
          ) : null}

          {lifecycleState === 'failed' ? (
            <>
              <FailedStateCard
                title="Commit transaction failed"
                description={flowError ?? 'The wallet rejected the transaction or the commit failed before the order could wait for finalization.'}
              />
            </>
          ) : null}
        </div>
      </Modal>

      <Modal
        isOpen={isIntradayLeverageConfirmationOpen}
        onClose={() => {
          setIsIntradayLeverageConfirmationOpen(false)
        }}
        title="Enable intraday leverage?"
        size="lg"
        analyticsId="intraday_leverage"
        analyticsProperties={commonAnalyticsProperties}
        footer={
          <ModalActions
            secondary={
              <Button
                type="button"
                variant="secondary"
                analyticsId="cancel_intraday_leverage"
                analyticsProperties={commonAnalyticsProperties}
                onClick={() => {
                  setIsIntradayLeverageConfirmationOpen(false)
                }}
              >
                Cancel
              </Button>
            }
            primary={
              <Button
                type="button"
                variant="accent"
                disabled={!canEnableIntradayLeverage}
                analyticsId="enable_intraday_leverage"
                analyticsProperties={commonAnalyticsProperties}
                onClick={() => {
                  setIsIntradayLeverageEnabled(true)
                  setIsIntradayLeverageConfirmationOpen(false)
                }}
              >
                Enable intraday leverage
              </Button>
            }
          />
        }
      >
        <div className="space-y-4 sm:space-y-5">
          <div className="grid grid-cols-1 gap-3 sm:grid-cols-2">
            <ModalSection as="div">
              <div className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-secondary">
                Max leverage
              </div>
              <div className="mt-1.5 flex items-baseline gap-2 font-mono text-2xl font-semibold tabular-nums">
                <span className="text-content-secondary">{formatLeverage(DEFAULT_MAX_LEVERAGE)}</span>
                <span className="text-base text-content-secondary/60" aria-hidden="true">→</span>
                <span className="text-brand-peach">
                  {intradayEntryMaxLeverage === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatLeverage(intradayEntryMaxLeverage)}
                </span>
              </div>
              <p className="mt-1.5 text-xs leading-5 text-content-secondary">
                Live-session entry cap. Order preview remains authoritative.
              </p>
            </ModalSection>

            <ModalSection as="div" className="border-brand-peach/35">
              <div className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-secondary">
                Maintenance at close-only
              </div>
              <div className="mt-1.5 flex items-baseline gap-2 font-mono text-2xl font-semibold tabular-nums">
                <span className="text-content-primary">{formatBpsPercent(maintenanceMarginBps)}</span>
                {fadMarginBps !== undefined ? (
                  <>
                    <span className="text-base text-content-secondary/60" aria-hidden="true">→</span>
                    <span className="text-brand-peach">{formatBpsPercent(fadMarginBps)}</span>
                  </>
                ) : null}
              </div>
              <p className="mt-1.5 text-xs leading-5 text-content-secondary">
                {marketPhase === 'open' && marketCurrentDuration ? (
                  <>Market open for <span className="font-semibold text-content-primary">{marketCurrentDuration}</span>.</>
                ) : fadBoundaryLeverage !== undefined ? (
                  <>Close-only boundary: <span className="font-semibold text-content-primary">{formatLeverage(fadBoundaryLeverage)}</span>.</>
                ) : (
                  <>Applies when scheduled close-only (FAD) starts.</>
                )}
              </p>
            </ModalSection>
          </div>

          <Alert variant="info" hideIcon>
            <p className="leading-6">
              When scheduled close-only (FAD) begins, maintenance margin increases
              {maintenanceMarginBps !== undefined && fadMarginBps !== undefined ? (
                <> from <span className="font-semibold text-content-primary">{formatBpsPercent(maintenanceMarginBps)}</span> to <span className="font-semibold text-content-primary">{formatBpsPercent(fadMarginBps)}</span>{fadBoundaryLeverage !== undefined ? ` (${formatLeverage(fadBoundaryLeverage)} boundary)` : ''}</>
              ) : null}
              . Liquidation is immediate and full with no grace period — add margin or reduce before close-only.
            </p>
          </Alert>

          {orderSizeDelta > 0n ? (
            <ModalSection title="Current order impact" headerRight={formatOrderQuantity(orderSizeDelta)}>
              <div className="space-y-2.5">
                <AccountSummaryRow label="Contract notional" value={formatAssetsRaw(contractNotionalAssets)} />
                <AccountSummaryRow
                  label={`Base equity (${formatLeverage(DEFAULT_MAX_LEVERAGE)} → ${intradayEntryMaxLeverage === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatLeverage(intradayEntryMaxLeverage)})`}
                  value={
                    <span className="inline-flex items-center gap-1.5 whitespace-nowrap">
                      <span className="text-content-secondary">{formatAssetsRaw(defaultMaxLeverageEquityAssets)}</span>
                      <span className="text-content-secondary/60" aria-hidden="true">→</span>
                      <span>{intradayEntryMaxLeverage === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatAssetsRaw(intradayEntryCapEquityAssets)}</span>
                    </span>
                  }
                />
                <AccountSummaryRow
                  label={fadMarginBps !== undefined ? 'Maintenance (live → close-only)' : 'Maintenance (live)'}
                  value={
                    fadMarginBps !== undefined ? (
                      <span className="inline-flex items-center gap-1.5 whitespace-nowrap">
                        <span className="text-content-secondary">
                          {estimatedMaintenanceMarginAssets === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatAssetsRaw(estimatedMaintenanceMarginAssets)}
                        </span>
                        <span className="text-content-secondary/60" aria-hidden="true">→</span>
                        <span className="text-brand-peach">
                          {estimatedFadMaintenanceMarginAssets === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatAssetsRaw(estimatedFadMaintenanceMarginAssets)}
                        </span>
                      </span>
                    ) : (
                      estimatedMaintenanceMarginAssets === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatAssetsRaw(estimatedMaintenanceMarginAssets)
                    )
                  }
                />
              </div>
              <p className="mt-3 border-t border-brand-border/15 pt-2.5 text-xs leading-5 text-content-secondary">
                Quoted margin at {formatLeverage(activeLeverage)}:{' '}
                <span className="font-medium text-content-primary">{formatAssetsRaw(marginAssets)}</span>
                {' '}(includes execution fee &amp; VPI). Base equity excludes fee &amp; VPI.
              </p>
            </ModalSection>
          ) : null}

          <ModalDisclosure summary="Formula & parameters" contentClassName="space-y-3">
            <p className="text-xs leading-5 text-content-secondary">
              The entry cap uses the stricter of active maintenance margin and initial margin for post-trade equity leverage;
              it does not treat the maintenance boundary as openable leverage. Execution fees, VPI, liquidation reserves,
              carry, opening execution rewards, and rounding are funded separately on top of base equity.
            </p>
            <div className="space-y-2">
              <AccountSummaryRow label="Normal max leverage" value={formatLeverage(DEFAULT_MAX_LEVERAGE)} />
              <AccountSummaryRow
                label="Maintenance boundary (not an entry cap)"
                value={maintenanceBoundaryLeverage === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatLeverage(maintenanceBoundaryLeverage)}
              />
              <AccountSummaryRow
                label="Initial-margin boundary"
                value={initialMarginBoundaryLeverage === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatLeverage(initialMarginBoundaryLeverage)}
              />
              <AccountSummaryRow
                label="Estimated intraday entry cap"
                value={intradayEntryMaxLeverage === undefined ? PREVIEW_UNAVAILABLE_VALUE : formatLeverage(intradayEntryMaxLeverage)}
              />
              <AccountSummaryRow label="Maintenance margin (live)" value={formatBpsPercent(maintenanceMarginBps)} />
              {fadMarginBps !== undefined ? (
                <AccountSummaryRow label="Maintenance margin (close-only)" value={formatBpsPercent(fadMarginBps)} />
              ) : null}
              <AccountSummaryRow label="Initial margin" value={formatBpsPercent(initialMarginBps)} />
              <AccountSummaryRow label="Execution fee" value={formatBpsPercent(executionFeeBps)} />
              <AccountSummaryRow
                label="Estimated entry-cap formula"
                value={
                  maintenanceMarginBps === undefined ||
                  initialMarginBps === undefined
                    ? PREVIEW_UNAVAILABLE_VALUE
                    : `floor(10 000 / max(${maintenanceMarginBps.toString()}, ${initialMarginBps.toString()}))`
                }
              />
              {orderSizeDelta > 0n ? (
                <>
                  <AccountSummaryRow label="Order exposure" value={formatAssetsRaw(orderDxyExposureAssets)} />
                  <AccountSummaryRow label="Quoted margin at selected leverage" value={formatAssetsRaw(marginAssets)} />
                </>
              ) : null}
            </div>
          </ModalDisclosure>

          {!canEnableIntradayLeverage ? (
            <Alert variant="error" hideIcon>
              Intraday leverage cannot unlock additional leverage because its maintenance-margin or initial-margin
              setting is unavailable, or the estimated entry cap is at or below {formatLeverage(DEFAULT_MAX_LEVERAGE)}.
            </Alert>
          ) : null}

        </div>
      </Modal>

      <Modal
        isOpen={marginAction !== null}
        onClose={() => {
          const externalTabLocked =
            marginAction === 'deposit' &&
            ((isBridgeDepositAvailable && depositTab === 'bridge') ||
              (isDepositAddressAvailable && depositTab === 'transfer')) &&
            isBridgeSigningBusy
          if (!isMarginActionPending && !externalTabLocked) {
            setMarginAction(null)
            setConfirmedDirectDeposit(null)
            setLocallyConfirmedFundingBalances(null)
          }
        }}
        title={`${marginActionLabel} margin`}
        size="md"
        busy={
          isMarginActionPending ||
          (marginAction === 'deposit' &&
            ((isBridgeDepositAvailable && depositTab === 'bridge') ||
              (isDepositAddressAvailable && depositTab === 'transfer')) &&
            isBridgeSigningBusy)
        }
        analyticsId={marginAction === 'withdraw' ? 'withdraw_margin' : 'deposit_margin'}
        analyticsProperties={commonAnalyticsProperties}
        scrollResetKey={displayedMarginView}
        footerClassName={marginModalTransition.footerClassName}
        footer={
          marginAction === 'deposit' &&
          (displayedMarginView === 'bridge' ||
            displayedMarginView === 'transfer' ||
            (displayedMarginView === 'direct-confirmed' && confirmedDirectDeposit !== null))
            ? undefined
            : (
            <ModalActions
              secondary={
                <Button
                  type="button"
                  variant="secondary"
                  disabled={isMarginActionPending}
                  analyticsId="cancel_margin_action"
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={() => {
                    setMarginAction(null)
                    setConfirmedDirectDeposit(null)
                    setLocallyConfirmedFundingBalances(null)
                  }}
                >
                  Cancel
                </Button>
              }
              primary={
                <Button
                  type="button"
                  variant="accent"
                  isLoading={isMarginActionPending}
                  disabled={isMarginActionSubmitDisabled}
                  analyticsId={marginAction === 'withdraw' ? 'submit_withdraw_margin' : 'submit_deposit_margin'}
                  analyticsProperties={commonAnalyticsProperties}
                  onClick={() => {
                    void handleMarginActionSubmit()
                  }}
                >
                  {marginActionCtaLabel}
                </Button>
              }
              below={
                enableLiveTrading && isConnected && !isCorrectChain && networkSwitchError ? (
                  <div className="text-xs leading-4 text-brand-peach">
                    {networkSwitchError}
                  </div>
                ) : undefined
              }
            />
          )
        }
      >
        <div className="space-y-4 sm:space-y-5">
          {marginAction === 'deposit' && isBridgeDepositAvailable ? (
            <SegmentedTabs
              ariaLabel="Deposit funding method"
              value={activeDepositTab}
              disabled={isMarginActionPending || isBridgeSigningBusy}
              tabs={[
                { id: 'direct', label: `Arbitrum ${PERPS_SETTLEMENT_TOKEN_LABEL}` },
                { id: 'bridge', label: 'Bridge / Swap' },
                ...(isDepositAddressAvailable ? [{ id: 'transfer' as const, label: 'Transfer / CEX' }] : []),
              ]}
              onChange={(nextTab) => {
                setDepositTab(nextTab)
                if (nextTab === 'direct') {
                  setConfirmedDirectDeposit(null)
                }
                if (nextTab === 'bridge' || nextTab === 'transfer') {
                  trackPerpsBridgeEvent('tab_opened', { ...commonAnalyticsProperties, tab: nextTab })
                }
              }}
            />
          ) : null}

          <div
            data-modal-content-transition={marginModalTransition.phase}
            className={`space-y-4 sm:space-y-5 ${marginModalTransition.className}`}
          >
          {marginAction === 'deposit' && ExternalDepositTab ? (
            <Suspense fallback={<p role="status" className="py-6 text-center text-sm text-content-secondary">Loading deposit options…</p>}>
              <ExternalDepositTab
                ownerAddress={identity.ownerAddress}
                tradingAccountAddress={identity.accountAddress}
                connectedChainId={chainId}
                isConnected={isConnected}
                ownerArbUsdgBalance={effectiveOwnerWalletBalance}
                bridgeConfig={bridgeConfig.config}
                usesGaslessMarginDeposit={supportsOwnerDepositAuthorization && !offersDirectDeposit}
                onBalanceRefresh={() => {
                  void onAccountRefresh?.()
                }}
                onDepositToMargin={handleBridgeMarginHandoff}
                onConnect={connect}
                onClose={() => {
                  if (!isBridgeSigningBusy) {
                    setMarginAction(null)
                    setConfirmedDirectDeposit(null)
                    setLocallyConfirmedFundingBalances(null)
                  }
                }}
                onSigningBusyChange={setIsBridgeSigningBusy}
                onPendingChange={pendingDeposits.refresh}
              />
            </Suspense>
          ) : marginAction === 'deposit' && displayedMarginView === 'direct-confirmed' && confirmedDirectDeposit !== null ? (
            <div className="space-y-4">
              <ModalStatusCard
                tone="success"
                title="Margin Account funded"
                description={`${formatPerpsAssets(confirmedDirectDeposit.amountRaw)} ${PERPS_SETTLEMENT_TOKEN_LABEL} has been deposited into your Plether Margin Account and is available to trade.`}
              />
              {confirmedDirectDeposit.txHash ? (
                <div className="flex items-center justify-between border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
                  <span className="text-content-secondary">Arbitrum transaction</span>
                  <TransactionHashLink
                    hash={confirmedDirectDeposit.txHash}
                    href={getExplorerTxUrl(PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, confirmedDirectDeposit.txHash)}
                    ariaLabel="Open Arbitrum transaction on explorer"
                  />
                </div>
              ) : null}
              <ModalActions
                primary={
                  <Button
                    type="button"
                    variant="accent"
                    onClick={() => {
                      setMarginAction(null)
                      setConfirmedDirectDeposit(null)
                      setLocallyConfirmedFundingBalances(null)
                    }}
                  >
                    Start trading
                  </Button>
                }
              />
            </div>
          ) : (
          <>
          {marginAction === 'deposit' && isSepoliaDeployment() ? (
            <aside aria-label="Sepolia test funds" className="space-y-3 border border-brand-yellow bg-brand-yellow p-4 text-sm text-app-bg">
              <p>You are on Arbitrum Sepolia. Get mock {PERPS_SETTLEMENT_TOKEN_LABEL} to try trading. Test funds have no real value.</p>
              <button
                type="button"
                disabled={isMarginActionPending}
                className="mx-auto block min-h-11 border border-app-bg px-4 py-2 font-semibold text-app-bg transition-colors enabled:hover:bg-app-bg enabled:hover:text-brand-yellow disabled:cursor-not-allowed disabled:opacity-50"
                onClick={() => {
                  trackPerpsButtonClicked('get_mock_usdg', commonAnalyticsProperties)
                  setMarginAction(null)
                  setLocallyConfirmedFundingBalances(null)
                  openSepoliaWelcome()
                }}
              >
                Get mock {PERPS_SETTLEMENT_TOKEN_LABEL}
              </button>
            </aside>
          ) : null}
          {sponsorshipPauseMessage ? (
            <Alert variant="error" hideIcon role="status">
              {sponsorshipPauseMessage}
            </Alert>
          ) : null}
          {kernelOperationPending && !isMarginActionPending ? (
            <Alert variant="error" hideIcon role="status">
              {kernelPendingMessage} Check Trading Account activity before submitting another action.
            </Alert>
          ) : null}
          <p className="text-sm leading-6 text-content-secondary">
            {marginAction === 'withdraw'
              ? isSponsoredAccountConfigured
                ? `Withdraw free ${PERPS_SETTLEMENT_TOKEN_LABEL} from the Margin Account. Separate Trading Accounts return the exact withdrawal to the connected owner wallet in one action.`
                : `Withdraw free ${PERPS_SETTLEMENT_TOKEN_LABEL} from your margin account. Locked margin, pending orders, and maintenance requirements remain reserved.`
              : depositsFromOwnerWallet
                ? `Deposit ${PERPS_SETTLEMENT_TOKEN_LABEL} directly from your Owner Wallet into margin. Your wallet may ask you to approve ${PERPS_SETTLEMENT_TOKEN_LABEL} first.`
              : offersDirectDeposit || (offersDepositSourceChoice && marginDepositSource === 'account')
                ? `Deposit ${PERPS_SETTLEMENT_TOKEN_LABEL} held in your Trading Account into margin.`
              : isSponsoredAccountConfigured
                ? usesOwnerDepositAuthorization
                  ? `Authorize ${PERPS_SETTLEMENT_TOKEN_LABEL} from the Owner Wallet, then deposit it atomically into the Plether Trading Account Margin Account.${gasReview ? '' : ` Plether sponsors network gas; ${PERPS_SETTLEMENT_TOKEN_LABEL} protocol costs still apply.`}`
                  : `Deposit ${PERPS_SETTLEMENT_TOKEN_LABEL} into the Plether Trading Account Margin Account. If the Trading Account needs funds, Plether first transfers the exact shortfall from the Owner Wallet.`
                : `Deposit ${PERPS_SETTLEMENT_TOKEN_LABEL} into your margin account. Deposited margin increases available buying power and can be used for committed orders.`}
          </p>

          {marginAction === 'deposit' && requiresOwnerWalletTransfer ? (
            <div className="border border-brand-orange/30 bg-brand-orange/10 p-3 text-sm leading-5 text-content-primary">
              <p className="font-semibold">
                Transfer <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(ownerWalletTransferAmountRaw)} /> from Owner Wallet
              </p>
              <p className="mt-1 text-content-secondary">
                This first confirmation is a regular {PERPS_NETWORK_NAME} {PERPS_SETTLEMENT_TOKEN_LABEL} transfer to your Trading Account and requires ETH for network gas. {gasReview && kernelPaymentMode === 'eth' ? 'The following Margin Account deposit uses your selected ETH gas payment.' : 'The following Margin Account deposit is gas-sponsored.'}
              </p>
            </div>
          ) : null}

          {offersDepositSourceChoice && (
            <fieldset disabled={isMarginActionPending} className="flex flex-wrap gap-x-5 gap-y-2 text-sm text-content-secondary">
              <legend className="mb-2 text-content-primary">Deposit from</legend>
              {(['owner', 'account'] as const).map(source => (
                <label key={source} className="flex items-center gap-2">
                  <input type="radio" name={marginDepositSourceName} className="accent-brand-orange" checked={marginDepositSource === source} onChange={() => {
                    setMarginDepositSource(source)
                    setMarginActionStatus('idle')
                    setMarginActionError(undefined)
                  }} />
                  {source === 'owner' ? 'Owner Wallet' : 'Trading Account'}
                </label>
              ))}
            </fieldset>
          )}

          <div className="space-y-2">
            <Input
              label="Amount"
              formatQuantity
              value={marginActionAmount}
              disabled={isMarginActionPending}
              onChange={(event) => {
                const nextValue = unformatQuantityInput(event.target.value)
                if (isNumericInput(nextValue)) {
                  setMarginActionAmount(nextValue)
                  setMarginActionStatus('idle')
                  setMarginActionError(undefined)
                }
              }}
              rightElement={<TokenLabel token={PERPS_SETTLEMENT_TOKEN_LABEL} />}
              autoFocus
            />
            <div className="flex justify-end">
              <button
                type="button"
                disabled={!canUseMarginActionMax || isMarginActionPending}
                className="group cursor-pointer inline-flex items-center gap-1 text-xs font-semibold text-content-secondary transition-colors enabled:hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-50"
                onClick={() => {
                  if (!canUseMarginActionMax) return
                  trackPerpsButtonClicked(`${marginAction ?? 'margin'}_max`, commonAnalyticsProperties)
                  setMarginActionAmount(formatUnits(marginActionLimit, PERPS_DECIMALS.ASSETS))
                  setMarginActionStatus('idle')
                  setMarginActionError(undefined)
                }}
              >
                <span className="button-underline-label">Max: </span>
                <TokenAmount
                  token={PERPS_SETTLEMENT_TOKEN_LABEL}
                  amount={marginActionLimitDisplay}
                  amountClassName="button-underline-label"
                />
              </button>
            </div>
          </div>

          {marginAction !== 'deposit' || (usesTradingAccountDepositBalance && !offersDirectDeposit) || isSponsoredAccountConfigured || shouldShowMarginActionPositionContext ? (
          <div className="border border-brand-border/20 bg-app-bg p-4">
            <div className="space-y-2">
              {marginAction === 'deposit' ? (
                usesTradingAccountDepositBalance && !offersDirectDeposit ? (
                  <AccountSummaryRow
                    label={marginActionLimitLabel}
                    value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={marginActionLimitDisplay} />}
                    tooltip={`Combined Trading Account and Owner Wallet ${PERPS_SETTLEMENT_TOKEN_LABEL} available for this flow. Any required Owner Wallet transfer confirms before the deposit.`}
                    tooltipDocsLink={DOCS_LINKS.withdrawable}
                  />
                ) : null
              ) : (
                <AccountSummaryRow
                  label={marginActionLimitLabel}
                  value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={marginActionLimitDisplay} />}
                />
              )}
              {isSponsoredAccountConfigured ? (
                <>
                  {marginAction === 'deposit' ? (
                    <AccountSummaryRow
                      label="Available to trade"
                      value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={renderedAvailableToTradeAmount} />}
                      tooltip="Free margin already deposited in the Margin Account and available for orders."
                      tooltipDocsLink={DOCS_LINKS.withdrawable}
                    />
                  ) : null}
                  {marginAction !== 'deposit' || usesTradingAccountDepositBalance || offersDepositSourceChoice ? (
                    <AccountSummaryRow
                      label={`Owner Wallet ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
                      value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(effectiveOwnerWalletBalance)} />}
                    />
                  ) : null}
                  {marginAction === 'deposit' && (usesTradingAccountDepositBalance || offersDepositSourceChoice) ? (
                    <AccountSummaryRow
                      label={`Trading Account ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
                      value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(effectiveTradingAccountBalance)} />}
                    />
                  ) : null}
                  {marginAction !== 'deposit' ? (
                    <AccountSummaryRow
                      label={`Trading Account ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
                      value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(tradingAccountAssetsRaw)} />}
                    />
                  ) : null}
                </>
              ) : null}
              {shouldShowMarginActionPositionContext ? (
                <>
                  <AccountSummaryRow label="Position margin" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(marginActionCurrentCollateral)} />} />
                  <p className="pt-2 text-xs leading-5 text-content-secondary">
                    Deposit and withdraw change free margin only. Position leverage changes when you open, increase, reduce, close, or add isolated position margin.
                  </p>
                </>
              ) : null}
            </div>
          </div>
          ) : null}

          <PerpsGasReview gas={gasReview} error={marginActionError?.cause} showSettings={!isMarginActionPending} showAvailabilityNotice={!sponsorshipPauseMessage} onOpenSettings={() => {
            setMarginAction(null)
            gasReview?.openActivity()
          }} />

          {marginAction === 'withdraw' && hasPendingOrderDependencies && withdrawableAssetsRaw === 0n ? (
            <Alert variant="error" hideIcon>
              Withdrawals are unavailable while orders are pending. Wait for pending orders to execute or expire.
            </Alert>
          ) : null}

          {isMarginActionInsufficient ? (
            <Alert variant="error" hideIcon>
              Amount exceeds {marginActionLimitLabel.toLowerCase()}.
            </Alert>
          ) : null}

          {marginActionError ? (
            <Alert variant="error" hideIcon>
              <p className="whitespace-pre-line">{marginActionError.message}</p>
              {marginAction === 'deposit' && usesOwnerDepositAuthorization ? (
                <button
                  type="button"
                  className="mt-2 inline-flex items-center text-sm font-semibold text-brand-peach underline underline-offset-4 transition-colors hover:text-content-primary"
                  onClick={() => {
                    abandonDepositAuthorization()
                    setMarginActionStatus('idle')
                    setMarginActionError(undefined)
                  }}
                >
                  Start with a new {PERPS_SETTLEMENT_TOKEN_LABEL} authorization
                </button>
              ) : null}
            </Alert>
          ) : null}
          </>
          )}
          </div>

        </div>
      </Modal>
    </section>
  )
}
