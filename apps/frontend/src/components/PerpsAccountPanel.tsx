import { type ReactNode, useCallback, useEffect, useMemo, useRef, useState } from 'react'
import type { PerpsOrderHistoryRow, PerpsPendingOrder, PerpsPosition, PerpsTradeHistoryRow } from '../hooks'
import { usePerpsTrading } from '../hooks'
import { useLiveNowSeconds } from '../hooks/useLiveNowSeconds'
import { useAnimatedHeight } from '../hooks/useAnimatedHeight'
import { useSlidingIndicator } from '../hooks/useSlidingIndicator'
import { KernelGasApprovalButtons, PerpsGasReview } from './PerpsGasReview'
import { AnimatedCarryAmount } from './AnimatedCarryAmount'
import { KernelGasReviewCancelled, useKernelGasApproval, usePerpsGasReview } from '../hooks/usePerpsGasReview'
import { KernelObservedPendingError } from '../perps-aa/errors'
import { usePerpsIdentity } from '../perps-aa'
import { PERPS_SETTLEMENT_TOKEN_LABEL, PERPS_ARBITRUM_SEPOLIA_CHAIN_ID } from '../contracts/perpsAddresses'
import { getExplorerTxUrl } from '../utils/explorer'
import { getInsightsPositionUrl, getInsightsWalletUrl } from '../utils/insights'
import { formatDisplayDxyPrice, formatPerpsNumber, formatPerpsPositionSize, formatPerpsSummaryAssets, formatPerpsAssets, formatSignedPerpsSummaryAssets, parsePerpsAssets, perpsSideLabel } from '../utils/perps'
import { formatPercent } from '../utils/formatters'
import { DOCS_LINKS } from '../config/docs'
import { Alert, Button, FilterTabs, INFO_TOOLTIP_PANEL_CLASS_NAME, InsightsLinkButton, Input, Modal, ModalActions, ModalSection, TokenAmount, TokenLabel, Tooltip, TransactionHashLink, type TooltipDocsLink } from './ui'
import type { PositionProtection } from '../contracts/positionProtection'
import { assessPositionFadRisk, formatLiquidationPrice, projectCarry, liquidationDisplayPrice, type PositionFadRisk } from '../utils/perpsRisk'
import type { PerpsMarketPhase } from '../utils/perpsMarketSchedule'
import { protectionPrice, protectionStatusLabel } from '../utils/positionProtection'

export type PerpsAccountTab = 'position' | 'openOrders' | 'history' | 'protections'
export type PerpsHistoryFilter = 'all' | 'trades' | 'failed' | 'transfers'

interface AccountTab {
  id: PerpsAccountTab
  label: string
}

interface PositionRow {
  market: string
  side: string
  size: ReactNode
  orderQuantity: ReactNode
  entry: string
  leverage: string
  liquidationPrice: ReactNode
  pnl: ReactNode
  costOfCarryAssets: ReactNode
  tone?: 'positive' | 'negative'
}

interface OrderRow {
  orderId?: bigint
  side: string
  type: string
  price: string
  size: ReactNode
  expiryTime?: bigint
}

interface UnifiedHistoryRow {
  key: string
  category: Exclude<PerpsHistoryFilter, 'all'>
  orderId?: bigint
  time: string
  timestampSeconds?: number
  actionLabel: string
  direction?: 'long' | 'short'
  price?: string
  size?: string
  result?: string
  status: string
  statusTone: 'positive' | 'negative' | 'warning' | 'neutral'
  txHash?: string
}

interface PerpsAccountPanelProps {
  protectionContent?: ReactNode
  positionProtection?: PositionProtection
  protectionCapPrice?: bigint
  onOpenProtectionEdit?: () => void
  initialTab?: PerpsAccountTab
  initialHistoryFilter?: PerpsHistoryFilter
  initialPositionMarginModalOpen?: boolean
  position?: PerpsPosition
  pendingOrders?: PerpsPendingOrder[]
  orderHistory?: PerpsOrderHistoryRow[]
  tradeHistory?: PerpsTradeHistoryRow[]
  equityAssets?: bigint
  freeBuyingPowerAssets?: bigint
  traderClaimBalanceAssets?: bigint
  fadMarginBps?: bigint
  marketPhase?: PerpsMarketPhase
  marketCurrentDuration?: string
  isConnected?: boolean
  isLoading?: boolean
  accountError?: Error | null
  accountStatus?: 'ready' | 'unavailable'
  isHistoryLoading?: boolean
  isOrderHistoryLoading?: boolean
  isTradeHistoryLoading?: boolean
  historyError?: Error
  orderHistoryError?: Error
  tradeHistoryError?: Error
  onAccountRefresh?: () => void
  onClosePosition?: () => void
  onActiveTabChange?: (activeTab: PerpsAccountTab) => void
}

const ACCOUNT_TABS: AccountTab[] = [
  { id: 'position', label: 'Position' },
  { id: 'protections', label: 'TP/SL' },
  { id: 'openOrders', label: 'Open Orders' },
  { id: 'history', label: 'History' },
]

const HISTORY_FILTERS: { id: PerpsHistoryFilter; label: string }[] = [
  { id: 'all', label: 'All' },
  { id: 'trades', label: 'Trades' },
  { id: 'failed', label: 'Failed' },
  { id: 'transfers', label: 'Transfers' },
]

const OPEN_ORDERS: OrderRow[] = [
  { side: 'Long', type: 'Open', price: '0.9880', size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="1 500" /> },
  { side: 'Short', type: 'Reduce', price: '1.0040', size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="3 000" /> },
]

const MOCK_HISTORY: UnifiedHistoryRow[] = [
  {
    key: 'mock-close-102',
    category: 'trades',
    orderId: 102n,
    time: '12:42',
    actionLabel: 'Close',
    direction: 'long',
    price: '0.9931',
    size: '650',
    result: '+12.20',
    status: 'Executed',
    statusTone: 'positive',
    txHash: '0x0000000000000000000000000000000000000000000000000000000000000302',
  },
  {
    key: 'mock-open-101',
    category: 'trades',
    orderId: 101n,
    time: '12:15',
    actionLabel: 'Open',
    direction: 'long',
    price: '0.9850',
    size: '2 500',
    status: 'Executed',
    statusTone: 'positive',
    txHash: '0x0000000000000000000000000000000000000000000000000000000000000201',
  },
  {
    key: 'mock-expired-100',
    category: 'failed',
    orderId: 100n,
    time: '11:08',
    actionLabel: 'Close',
    direction: 'short',
    size: '1 200',
    status: 'Expired',
    statusTone: 'warning',
    txHash: '0x0000000000000000000000000000000000000000000000000000000000000100',
  },
  {
    key: 'mock-deposit-1',
    category: 'transfers',
    time: '10:30',
    actionLabel: 'Deposit',
    size: '1 000',
    status: 'Confirmed',
    statusTone: 'neutral',
    txHash: '0x0000000000000000000000000000000000000000000000000000000000000301',
  },
]

function pnlToneClass(tone: PositionRow['tone']): string {
  if (tone === 'positive') return 'text-positive'
  if (tone === 'negative') return 'text-brand-orange'
  return 'text-content-primary'
}

function formatBpsRate(bps: bigint): string {
  return formatPercent(Number(bps) / 100, bps % 100n === 0n ? 0 : 2)
}

function positionSideBadgeClass(direction: PerpsPosition['direction']): string {
  return direction === 'long'
    ? 'border-positive/40 text-positive'
    : 'border-brand-orange/40 text-brand-orange'
}

function formatLiquidationDistance(currentPrice: bigint | undefined, liquidationPrice: bigint | undefined, capPrice: bigint): string | undefined {
  const displayLiquidationPrice = liquidationDisplayPrice(liquidationPrice, capPrice)
  if (
    currentPrice === undefined ||
    displayLiquidationPrice === undefined ||
    currentPrice <= 0n
  ) {
    return undefined
  }

  const distance = currentPrice > displayLiquidationPrice
    ? currentPrice - displayLiquidationPrice
    : displayLiquidationPrice - currentPrice
  const sign = displayLiquidationPrice >= currentPrice ? '+' : '-'
  const distanceBps = (distance * 10_000n) / currentPrice
  const whole = distanceBps / 100n
  const decimals = distanceBps % 100n

  return `${sign}${whole.toString()}.${decimals.toString().padStart(2, '0')}% away`
}

function formatPositionLeverage(position: PerpsPosition): string {
  return formatPositionLeverageForMargin(position, position.marginAssets)
}

function formatPositionLeverageForMargin(position: PerpsPosition, marginAssets: bigint): string {
  if (marginAssets <= 0n) return '--'

  const notionalAssets = position.estimatedNotionalAssets ?? position.entryNotionalAssets
  if (notionalAssets === undefined) return '--'

  return `${formatPerpsNumber(Number(notionalAssets) / Number(marginAssets), 2)}x`
}

function formatEquityLeverage(position: PerpsPosition, equityAssets?: bigint): string {
  if (equityAssets === undefined || equityAssets <= 0n) return 'Unavailable'

  const notionalAssets = position.estimatedNotionalAssets ?? position.entryNotionalAssets
  if (notionalAssets === undefined) return '--'

  return `${formatPerpsNumber(Number(notionalAssets) / Number(equityAssets), 2)}x`
}

function EmptyState({ label }: { label: string }) {
  return (
    <div className="flex min-h-[150px] items-center justify-center border border-brand-border/20 bg-app-bg">
      <span className="text-sm text-content-secondary">No {label.toLowerCase()}</span>
    </div>
  )
}

function LoadingState({ label }: { label: string }) {
  return (
    <div className="flex min-h-[150px] items-center justify-center border border-brand-border/20 bg-app-bg">
      <span className="text-sm text-content-secondary">Loading {label.toLowerCase()}...</span>
    </div>
  )
}

function ErrorState({ message, onRetry }: { message: string; onRetry?: () => void }) {
  return (
    <div className="flex min-h-[150px] flex-col items-center justify-center gap-3 border border-brand-orange/30 bg-brand-orange/10 p-4 text-center">
      <span className="text-sm text-brand-orange">{message}</span>
      {onRetry ? (
        <Button type="button" size="sm" variant="secondary" onClick={onRetry}>
          Retry
        </Button>
      ) : null}
    </div>
  )
}

function isPositionMarginInput(value: string): boolean {
  return /^\d*(?:[.,]\d{0,6})?$/.test(value.replaceAll(' ', ''))
}

function AccountSummaryRow({ label, value }: { label: string; value: ReactNode }) {
  return (
    <div className="flex min-w-0 flex-wrap items-start justify-between gap-x-4 gap-y-1 text-sm">
      <dt className="min-w-0 flex-1 text-content-secondary">{label}</dt>
      <dd className="ml-auto max-w-full min-w-0 break-words text-right font-semibold text-content-primary">{value}</dd>
    </div>
  )
}

interface AccountMetricBaseProps {
  label: string
  value: ReactNode
  subvalue?: ReactNode
  tone?: PositionRow['tone']
  action?: ReactNode
  variant?: 'hero' | 'detail'
}

type AccountMetricProps = AccountMetricBaseProps & (
  | {
      tooltip?: undefined
      tooltipDocsLink?: never
    }
  | {
      tooltip: ReactNode
      tooltipDocsLink: TooltipDocsLink
    }
)

function AccountMetric({
  label,
  value,
  subvalue,
  tone,
  tooltip,
  tooltipDocsLink,
  action,
  variant = 'detail',
}: AccountMetricProps) {
  const isHero = variant === 'hero'
  return (
    <div
      className={
        isHero
          ? 'min-w-0 border border-brand-border/15 bg-[#250917]/45 px-3.5 py-3 sm:px-4 sm:py-3.5'
          : 'min-w-0'
      }
    >
      <div className="flex min-h-4 min-w-0 items-center gap-1.5 text-[11px] font-medium uppercase tracking-wider text-content-secondary">
        <span className="min-w-0 break-words">{label}</span>
        {tooltip ? (
          <Tooltip
            content={tooltip}
            position="left"
            className={INFO_TOOLTIP_PANEL_CLASS_NAME}
            docsLink={tooltipDocsLink}
          >
            <span
              className="inline-flex h-3.5 w-3.5 shrink-0 items-center justify-center rounded-full border border-current text-[9px] font-semibold leading-none text-content-secondary/80 transition-colors hover:text-[#FFAB96]"
              aria-label={`${label} details`}
              tabIndex={0}
            >
              i
            </span>
          </Tooltip>
        ) : null}
      </div>
      <div className="mt-1.5 flex min-w-0 flex-wrap items-center gap-2">
        <div
          className={`min-w-0 break-words font-semibold tabular-nums [overflow-wrap:anywhere] ${
            isHero ? 'text-xl sm:text-2xl' : 'text-base sm:text-lg'
          } ${pnlToneClass(tone)}`}
        >
          {value}
        </div>
        {action}
      </div>
      {subvalue ? (
        <div className="mt-1 text-xs font-medium tabular-nums text-content-secondary">{subvalue}</div>
      ) : null}
    </div>
  )
}

function formatDuration(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds <= 0) return 'now'

  const minutes = Math.floor(seconds / 60)
  const remainingSeconds = seconds % 60
  if (minutes <= 0) return `${remainingSeconds.toString()}s`

  const hours = Math.floor(minutes / 60)
  const remainingMinutes = minutes % 60
  if (hours <= 0) return `${minutes.toString()}m ${remainingSeconds.toString()}s`

  return `${hours.toString()}h ${remainingMinutes.toString()}m`
}

export function OpenOrderStatus({ secondsToExpiry }: { secondsToExpiry?: number }) {
  const { isAaManifestConfigured } = usePerpsIdentity()
  if (secondsToExpiry === undefined) {
    return (
      <div>
        <div className="font-semibold text-content-primary">Pending</div>
        <div className="mt-1 text-xs text-content-secondary">Waiting for reveal</div>
      </div>
    )
  }

  if (secondsToExpiry <= 0) {
    return (
      <div>
        <div className="font-semibold text-brand-orange">Expired</div>
        <div className="mt-1 text-xs text-content-secondary">
          {isAaManifestConfigured
            ? 'Keeper cleanup in progress'
            : 'Clean up to release reserved margin'}
        </div>
      </div>
    )
  }

  return (
    <div>
      <div className="font-semibold text-content-primary">Pending reveal</div>
      <div className="mt-1 text-xs text-content-secondary">
        {`Expires in ${formatDuration(secondsToExpiry)}`}
      </div>
    </div>
  )
}

function TxLink({ hash }: { hash?: string }) {
  if (!hash) return <span className="text-content-secondary">--</span>

  return (
    <TransactionHashLink
      hash={hash}
      href={getExplorerTxUrl(PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, hash)}
      size="xs"
      tone="secondary"
      className="justify-end"
    />
  )
}

function findActivePositionOrderId(
  position: PerpsPosition,
  orderHistory?: PerpsOrderHistoryRow[],
): string | undefined {
  if (!position.exists || !orderHistory?.length) return undefined

  const expectedSide = perpsSideLabel(position.side)
  const executedOrders = orderHistory
    .filter((row) => row.status === 'Executed')
    .sort((a, b) => (a.orderId === b.orderId ? 0 : a.orderId > b.orderId ? -1 : 1))

  for (const row of executedOrders) {
    if (row.type === 'Liquidated' || row.receiptEconomics?.postPositionSize === '0') {
      return undefined
    }
    if (row.side !== expectedSide) {
      return undefined
    }
    if (row.type === 'Open') {
      return row.orderId.toString()
    }
    if (row.receiptEconomics?.postPositionSize !== undefined && row.receiptEconomics.postPositionSize !== '0') {
      return row.orderId.toString()
    }
    if (row.type === 'Close') {
      return undefined
    }
  }

  return undefined
}

interface PositionViewProps {
  position?: PerpsPosition
  positionProtection?: PositionProtection
  protectionCapPrice?: bigint
  onManageProtection?: () => void
  equityAssets?: bigint
  freeBuyingPowerAssets?: bigint
  fadRisk?: PositionFadRisk
  marketCurrentDuration?: string
  orderHistory?: PerpsOrderHistoryRow[]
  isConnected?: boolean
  isLoading?: boolean
  accountError?: Error | null
  accountStatus?: 'ready' | 'unavailable'
  initialPositionMarginModalOpen?: boolean
  onAccountRefresh?: () => void
  onClosePosition?: () => void
}

function PositionView({
  position,
  isConnected,
  isLoading,
  accountError,
  accountStatus,
  onAccountRefresh,
  ...props
}: PositionViewProps) {
  if (isConnected === false) return <EmptyState label="connected wallet" />
  if (isLoading) return <LoadingState label="position data" />
  if (position?.exists) return <OpenPositionView {...props} position={position} onAccountRefresh={onAccountRefresh} />
  if (accountError || (isConnected && position === undefined && accountStatus === 'unavailable')) {
    return (
      <ErrorState
        message="Could not load position data from the network."
        onRetry={onAccountRefresh}
      />
    )
  }
  return <EmptyState label="current position" />
}

function OpenPositionView({
  position,
  positionProtection,
  protectionCapPrice,
  onManageProtection,
  equityAssets,
  freeBuyingPowerAssets,
  fadRisk,
  marketCurrentDuration,
  orderHistory,
  initialPositionMarginModalOpen,
  onAccountRefresh,
  onClosePosition,
}: Omit<PositionViewProps, 'position' | 'isConnected' | 'isLoading'> & { position: PerpsPosition }) {
  const { addPositionMargin } = usePerpsTrading()
  const { accountAddress } = usePerpsIdentity()
  const gasReview = usePerpsGasReview()
  const activePositionOrderId = useMemo(
    () => findActivePositionOrderId(position, orderHistory),
    [position, orderHistory]
  )
  const positionInsightsUrl = accountAddress
    ? activePositionOrderId !== undefined
      ? getInsightsPositionUrl(accountAddress, activePositionOrderId)
      : getInsightsWalletUrl(accountAddress, 'exposure')
    : undefined
  const gasApproval = useKernelGasApproval(gasReview, { autoConfirm: gasReview?.preference.mode === 'sponsored' })
  const [isPositionMarginModalOpen, setIsPositionMarginModalOpen] = useState(
    initialPositionMarginModalOpen ?? false
  )
  const [positionMarginAmount, setPositionMarginAmount] = useState('')
  const [positionMarginStatus, setPositionMarginStatus] = useState<'idle' | 'pending' | 'failed'>('idle')
  const [positionMarginError, setPositionMarginError] = useState<Error>()

  const positionMarginAmountRaw = parsePerpsAssets(positionMarginAmount)
  const riskUnavailable = position.riskStatus === 'unavailable'
  const carryProjection = !riskUnavailable && freeBuyingPowerAssets !== undefined && position.pendingCarryAssets !== undefined
    ? projectCarry(position.marginAssets, freeBuyingPowerAssets, position.pendingCarryAssets)
    : undefined
  const positionMarginLimitRaw = carryProjection?.freeSettlementAssets ?? 0n
  const isPositionMarginTooHigh = positionMarginAmountRaw > positionMarginLimitRaw
  const resultingPositionMargin = (carryProjection?.positionMarginAssets ?? position.marginAssets) + positionMarginAmountRaw
  const canSubmitPositionMargin =
    positionMarginAmountRaw > 0n &&
    !isPositionMarginTooHigh &&
    gasReview?.available !== false &&
    positionMarginStatus !== 'pending'

  function handleClosePositionMarginModal() {
    if (positionMarginStatus === 'pending') return
    setIsPositionMarginModalOpen(false)
    setPositionMarginAmount('')
    setPositionMarginError(undefined)
    setPositionMarginStatus('idle')
  }

  async function handleAddPositionMargin() {
    if (!canSubmitPositionMargin) return

    setPositionMarginStatus('pending')
    setPositionMarginError(undefined)
    try {
      if (gasReview) await addPositionMargin(positionMarginAmountRaw, gasApproval.review)
      else await addPositionMargin(positionMarginAmountRaw)
      onAccountRefresh?.()
      setIsPositionMarginModalOpen(false)
      setPositionMarginAmount('')
      setPositionMarginStatus('idle')
    } catch (error) {
      if (error instanceof KernelGasReviewCancelled) {
        setPositionMarginStatus('idle')
        return
      }
      if (error instanceof KernelObservedPendingError) {
        setPositionMarginStatus('idle')
        setIsPositionMarginModalOpen(false)
        setPositionMarginAmount('')
        gasReview?.openActivity()
        return
      }
      setPositionMarginStatus('failed')
      setPositionMarginError(error instanceof Error ? error : new Error('Add position margin failed'))
    }
  }

  const currentPnl = position.unrealizedPnlAssets
  const pendingCarryTooltip = (
    <span>
      Pending carry is paid from active position margin first, then eligible free USDG.
      This reduces the margin backing price losses. If both sources cannot cover carry, the account can become liquidatable.
      Claims and other reserved funds do not cover carry.
    </span>
  )
  const liquidationTooltip = (
    <span>
      Price liquidation occurs when position margin after carry plus same-account claims and price PnL reach maintenance margin. Free USDG does not increase this price buffer.
      <br />
      <br />
      <strong>Not in range</strong> means there is no liquidation threshold inside the protocol&apos;s
      bounded oracle price range from price risk alone. Uncovered carry or insufficient VPI reserve can still make the account liquidatable.
    </span>
  )
  const effectiveAccountLeverage = formatEquityLeverage(position, equityAssets)
  const leverageTooltip = (
    <span>
      Position leverage is the position&apos;s current protocol accounting value divided by its assigned margin.
      <br />
      <br />
      Equity leverage divides contract notional by position equity (margin, claims and price PnL): <strong>{effectiveAccountLeverage}</strong>.
    </span>
  )
  const orderQuantityTooltip = (
    <span>
      Order quantity is the number of PLXY Perp contracts held by this position. It changes only when the position is
      increased or reduced.
    </span>
  )
  const unrealizedPnlTooltip = (
    <span>
      Price PnL from entry to current mark. It is before execution fees, VPI / price impact, and pending carry.
    </span>
  )
  const liquidationDistance = position.liquidationThreshold?.status === 'out-of-range' ||
    position.liquidationThreshold?.status === 'unavailable' ||
    position.liquidationPrice === undefined
    ? undefined
    : formatLiquidationDistance(position.displayDxyPrice, position.liquidationPrice, position.capPrice ?? 200_000_000n)

  const liquidationPriceValue = position.liquidationThreshold?.status === 'out-of-range'
    ? <span className="text-base font-medium text-content-secondary">Not in range</span>
    : position.liquidationThreshold?.status === 'unavailable' || position.liquidationPrice === undefined
      ? <span className="text-base font-medium text-content-secondary">Unavailable</span>
      : (
        <span title={`Exact liquidation threshold: ${formatLiquidationPrice(position.liquidationPrice, position.capPrice ?? 200_000_000n, 8)}`}>
          {formatLiquidationPrice(position.liquidationPrice, position.capPrice ?? 200_000_000n)}
        </span>
      )

  const currentPosition: PositionRow = {
    market: 'PLXY Perp',
    side: perpsSideLabel(position.side),
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsSummaryAssets(position.dxyExposureAssets ?? position.estimatedNotionalAssets)} wrap />,
    orderQuantity: <TokenAmount amount={formatPerpsPositionSize(position.size)} token="PLXY" wrap />,
    entry: formatDisplayDxyPrice(position.entryPrice),
    leverage: riskUnavailable ? 'Unavailable' : formatPositionLeverage(position),
    liquidationPrice: liquidationPriceValue,
    pnl: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatSignedPerpsSummaryAssets(currentPnl)} wrap />,
    costOfCarryAssets: (
      <TokenAmount
        token={PERPS_SETTLEMENT_TOKEN_LABEL}
        amount={
          <AnimatedCarryAmount
            pendingCarryAssets={position.pendingCarryAssets}
            carryAccrual={position.carryAccrual}
          />
        }
        wrap
      />
    ),
    tone: currentPnl < 0n ? 'negative' : currentPnl > 0n ? 'positive' : undefined,
  }
  const positionMarginDisplay = (
    <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsSummaryAssets(position.marginAssets)} wrap />
  )
  function openPositionMarginModal() {
    setPositionMarginError(undefined)
    setPositionMarginStatus('idle')
    setIsPositionMarginModalOpen(true)
  }

  const editPositionMarginAction = (
    <button
      type="button"
      aria-label="Edit position margin"
      title="Edit position margin"
      className="inline-flex h-7 w-7 shrink-0 cursor-pointer items-center justify-center border border-brand-border/30 bg-app-bg text-content-secondary transition-colors hover:border-[#FFAB96] hover:text-[#FFAB96]"
      onClick={openPositionMarginModal}
    >
      <span className="material-symbols-outlined !text-[16px] !leading-none">edit</span>
    </button>
  )

  return (
    <div className={`border bg-app-bg p-3 sm:p-4 ${
      fadRisk?.status === 'intraday'
        ? 'border-brand-orange/50'
        : fadRisk?.status === 'approaching'
          ? 'border-[#FFAB96]/35'
          : 'border-brand-border/20'
    }`}>
      <div className="mb-4 border-b border-brand-border/15 pb-3.5">
        <div className="flex flex-wrap items-center justify-between gap-3">
          <div className="flex flex-wrap items-center gap-2.5">
            <span className={`border px-2.5 py-1 text-xs font-semibold uppercase tracking-wide ${positionSideBadgeClass(position.direction)}`}>
              {currentPosition.side}
            </span>
            <div className="text-lg font-semibold leading-none text-content-primary">{currentPosition.market}</div>
            {fadRisk?.status === 'intraday' ? (
              <span className="inline-flex items-center gap-1.5 border border-brand-orange/60 bg-brand-orange/15 px-2.5 py-1 text-xs font-semibold leading-none text-brand-orange">
                <span className="h-1.5 w-1.5 rounded-full bg-brand-orange" aria-hidden="true" />
                Intraday leverage
              </span>
            ) : fadRisk?.status === 'approaching' ? (
              <span className="inline-flex items-center gap-1.5 border border-[#FFAB96]/40 bg-[#FFAB96]/10 px-2.5 py-1 text-xs font-medium leading-none text-[#FFAB96]">
                <span className="h-1.5 w-1.5 rounded-full bg-[#FFAB96]" aria-hidden="true" />
                Near close-only limit
              </span>
            ) : null}
          </div>
          {positionInsightsUrl || onClosePosition ? (
            <div className="flex flex-wrap items-center gap-2">
              {positionInsightsUrl ? (
                <InsightsLinkButton
                  href={positionInsightsUrl}
                  size="md"
                  ariaLabel="Inspect position on Plether Insights"
                  title="Inspect position details on Plether Insights"
                  className="h-[34px] px-3"
                />
              ) : null}
              {onClosePosition ? (
                <Button
                  type="button"
                  size="sm"
                  variant="danger"
                  analyticsId="close_position_from_panel"
                  analyticsProperties={{ direction: position.direction }}
                  onClick={onClosePosition}
                  disabled={positionProtection !== undefined && positionProtection.status !== 2}
                >
                  Close position
                </Button>
              ) : null}
            </div>
          ) : null}
        </div>
      </div>
      {riskUnavailable ? <p role="status" className="mb-3 text-sm text-content-secondary">Account risk unavailable. Waiting for a current account snapshot.</p> : null}
      {position.liquidatable ? <div role="alert" className="mb-3 border border-brand-orange/40 p-3 text-sm text-brand-orange">
        <strong>Liquidatable</strong> — {riskUnavailable ? 'Last known contract status; current risk data is unavailable.' : 'The contract reports this position is eligible for liquidation.'}
        {!riskUnavailable && (position.uncoveredCarryAssets ?? 0n) > 0n ? <p>Position margin plus free USDG does not cover accrued carry.</p> : null}
        {!riskUnavailable && position.vpiReserveUnderfunded ? <p>The dedicated VPI reserve is insufficient.</p> : null}
      </div> : null}
      {fadRisk?.status === 'intraday' ? (
        <div role="alert" className="mb-4 border border-brand-orange/60 border-l-2 border-l-brand-orange bg-brand-orange/10 p-3.5 sm:p-4">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <div className="flex items-center gap-2 text-sm font-semibold text-brand-orange">
              <span className="h-2 w-2 shrink-0 rounded-full bg-brand-orange" aria-hidden="true" />
              <span>Intraday leverage active — liquidatable at close-only</span>
            </div>
            {marketCurrentDuration ? (
              <span className="inline-flex items-center gap-1.5 border border-brand-orange/50 bg-[#250917] px-2.5 py-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                <span className="text-brand-orange">Close-only (FAD) in</span>
                <span>{marketCurrentDuration}</span>
              </span>
            ) : null}
          </div>
          <p className="mt-2 text-xs leading-5 text-content-secondary">
            Position equity (<span className="font-semibold text-content-primary">{formatPerpsSummaryAssets(equityAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span>) is at or below the{' '}
            <span className="font-semibold text-content-primary">{formatBpsRate(fadRisk.fadMarginBps)}</span> close-only maintenance requirement (<span className="font-semibold text-content-primary">{formatPerpsSummaryAssets(fadRisk.fadMaintenanceMarginAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span>). Add at least{' '}
            <span className="font-semibold text-content-primary">{formatPerpsSummaryAssets(fadRisk.marginShortfallAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span> margin or reduce size before close-only to avoid immediate full liquidation.
          </p>
          <div className="mt-3 flex flex-wrap items-center gap-2">
            <Button
              type="button"
              size="sm"
              variant="accent"
              onClick={openPositionMarginModal}
            >
              Add margin
            </Button>
          </div>
        </div>
      ) : fadRisk?.status === 'approaching' ? (
        <div role="status" className="mb-4 border border-[#FFAB96]/35 bg-[#250917]/80 px-3.5 py-3 sm:px-4">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <div className="flex items-center gap-2 text-sm font-semibold text-[#FFAB96]">
              <span className="h-1.5 w-1.5 shrink-0 rounded-full bg-[#FFAB96]" aria-hidden="true" />
              <span>Approaching close-only (FAD) margin limit</span>
            </div>
            {marketCurrentDuration ? (
              <span className="inline-flex items-center gap-1.5 border border-[#FFAB96]/30 bg-app-bg px-2.5 py-0.5 font-mono text-xs font-medium tabular-nums text-content-primary">
                <span className="text-content-secondary">Close-only in</span>
                <span>{marketCurrentDuration}</span>
              </span>
            ) : null}
          </div>
          <div className="mt-1.5 flex flex-wrap items-center justify-between gap-x-4 gap-y-2 text-xs leading-5 text-content-secondary">
            <p className="min-w-0 flex-1">
              Position equity (<span className="font-medium text-content-primary">{formatPerpsSummaryAssets(equityAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span>) is{' '}
              <span className="font-medium text-content-primary">{formatPerpsSummaryAssets(fadRisk.bufferAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span> ({formatBpsRate(fadRisk.bufferBps)} of notional) above the{' '}
              <span className="font-medium text-content-primary">{formatBpsRate(fadRisk.fadMarginBps)}</span> close-only floor (<span className="font-medium text-content-primary">{formatPerpsSummaryAssets(fadRisk.fadMaintenanceMarginAssets)} {PERPS_SETTLEMENT_TOKEN_LABEL}</span>). A small adverse move or accrued carry could trigger liquidation at close-only.
            </p>
            <button
              type="button"
              className="group shrink-0 cursor-pointer text-xs font-semibold text-[#FFAB96] transition-colors hover:text-content-primary"
              onClick={openPositionMarginModal}
            >
              <span className="button-underline-label">Add margin</span>
            </button>
          </div>
        </div>
      ) : null}
      <div className="grid grid-cols-1 gap-3 sm:grid-cols-3">
        <AccountMetric
          variant="hero"
          label="Unrealized PnL"
          value={currentPosition.pnl}
          tone={currentPosition.tone}
          tooltip={unrealizedPnlTooltip}
          tooltipDocsLink={DOCS_LINKS.unrealizedPnl}
        />
        <AccountMetric
          variant="hero"
          label="PLXY Perp exposure"
          value={currentPosition.size}
          subvalue={
            <span className="inline-flex items-center gap-1.5">
              <span>{currentPosition.orderQuantity}</span>
              <Tooltip
                content={orderQuantityTooltip}
                position="left"
                className={INFO_TOOLTIP_PANEL_CLASS_NAME}
                docsLink={DOCS_LINKS.orderQuantity}
              >
                <span
                  className="inline-flex h-3.5 w-3.5 shrink-0 items-center justify-center rounded-full border border-current text-[9px] font-semibold leading-none text-content-secondary/80 transition-colors hover:text-[#FFAB96]"
                  aria-label="Order quantity details"
                  tabIndex={0}
                >
                  i
                </span>
              </Tooltip>
            </span>
          }
        />
        <AccountMetric
          variant="hero"
          label="Liquidation price"
          value={currentPosition.liquidationPrice}
          subvalue={liquidationDistance}
          tooltip={liquidationTooltip}
          tooltipDocsLink={DOCS_LINKS.liquidationPrice}
        />
      </div>
      <div className="mt-4 grid grid-cols-2 gap-x-4 gap-y-3 border-t border-brand-border/15 pt-4 sm:grid-cols-4">
        <AccountMetric label="Entry price" value={currentPosition.entry} />
        <AccountMetric label="Position margin" value={positionMarginDisplay} />
        <AccountMetric
          label="Leverage"
          value={currentPosition.leverage}
          tooltip={leverageTooltip}
          tooltipDocsLink={DOCS_LINKS.positionLeverage}
          action={editPositionMarginAction}
        />
        <AccountMetric
          label="Cost of carry"
          value={currentPosition.costOfCarryAssets}
          tooltip={pendingCarryTooltip}
          tooltipDocsLink={DOCS_LINKS.positionCostOfCarry}
        />
      </div>
      {onManageProtection ? <div className="mt-4 space-y-2 border-t border-brand-border/20 pt-3">
        <div className="flex flex-wrap items-center justify-between gap-3">
          <div>
            <p className="text-xs font-medium text-content-primary">TP/SL <span className="ml-2 font-normal text-content-secondary">{protectionStatusLabel(positionProtection?.status)}</span></p>
            <p className="mt-1 text-xs text-content-secondary">{positionProtection ? `Take profit ${positionProtection.takeProfitTriggerPrice ? protectionPrice(positionProtection.takeProfitTriggerPrice, protectionCapPrice) : 'not set'} · Stop loss ${positionProtection.stopLossTriggerPrice ? protectionPrice(positionProtection.stopLossTriggerPrice, protectionCapPrice) : 'not set'} · ${PERPS_SETTLEMENT_TOKEN_LABEL}` : 'No automatic exit triggers on this position.'}</p>
          </div>
          <Button size="sm" variant="secondary" onClick={onManageProtection}>{positionProtection ? 'Manage TP/SL' : 'Add TP/SL'}</Button>
        </div>
        {positionProtection ? <p className="text-xs leading-5 text-content-secondary">{[3, 8].includes(positionProtection.status) ? 'A TP/SL close has triggered. Open TP/SL to see its progress.' : positionProtection.status === 2 ? 'Closing the full position removes active TP/SL automatically.' : 'To close manually, remove TP/SL first.'}</p> : null}
      </div> : null}
      <Modal
        isOpen={isPositionMarginModalOpen}
        onClose={handleClosePositionMarginModal}
        title="Edit position margin"
        size="md"
        busy={positionMarginStatus === 'pending'}
        footer={gasApproval.quote ? <KernelGasApprovalButtons confirm={gasApproval.confirm} cancel={gasApproval.cancel}
          disabled={!gasApproval.canConfirm || positionMarginAmountRaw <= 0n || isPositionMarginTooHigh} /> : (
          <ModalActions
            secondary={
              <Button
                type="button"
                variant="secondary"
                disabled={positionMarginStatus === 'pending'}
                onClick={handleClosePositionMarginModal}
              >
                Cancel
              </Button>
            }
            primary={
              <Button
                type="button"
                variant="accent"
                isLoading={positionMarginStatus === 'pending'}
                disabled={!canSubmitPositionMargin}
                onClick={() => {
                  void handleAddPositionMargin()
                }}
              >
                {gasApproval.requiresConfirmation ? 'Review network gas' : 'Add margin'}
              </Button>
            }
          />
        )}
      >
        <div className="space-y-4 sm:space-y-5">
          <p className="text-sm leading-6 text-content-secondary">
            This moves free {PERPS_SETTLEMENT_TOKEN_LABEL} into position margin, increasing the price-loss buffer without changing position size. The maximum accounts for accrued carry consuming existing position margin first, then free USDG. Future carry can reduce the new margin too.
          </p>

          <ModalSection className="text-sm leading-5 text-content-secondary" as="div">
            Direct margin removal is not supported. Reducing or closing the position
            releases position margin proportionally.
          </ModalSection>

          <div className="space-y-2">
            <Input
              label="Add margin"
              inputMode="decimal"
              value={positionMarginAmount}
              disabled={positionMarginStatus === 'pending'}
              placeholder="0"
              rightElement={<TokenLabel token={PERPS_SETTLEMENT_TOKEN_LABEL} />}
              error={isPositionMarginTooHigh ? 'Amount exceeds free USDG after accrued carry.' : undefined}
              onChange={(event) => {
                const nextValue = event.target.value
                if (!isPositionMarginInput(nextValue)) return
                setPositionMarginAmount(nextValue)
                setPositionMarginError(undefined)
                if (positionMarginStatus === 'failed') setPositionMarginStatus('idle')
              }}
            />

            <div className="flex flex-wrap items-center justify-end gap-3">
              {fadRisk?.status === 'intraday' && fadRisk.marginShortfallAssets > 0n ? (
                <button
                  type="button"
                  className="group cursor-pointer text-xs font-semibold text-brand-peach transition-colors enabled:hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-50"
                  disabled={fadRisk.marginShortfallAssets > positionMarginLimitRaw || positionMarginStatus === 'pending'}
                  onClick={() => {
                    setPositionMarginAmount(formatPerpsAssets(fadRisk.marginShortfallAssets, 6))
                    setPositionMarginError(undefined)
                  }}
                >
                  <span className="button-underline-label">
                    Cover close-only: {formatPerpsAssets(fadRisk.marginShortfallAssets, 2)} {PERPS_SETTLEMENT_TOKEN_LABEL}
                  </span>
                </button>
              ) : null}
              <button
                type="button"
                className="group cursor-pointer text-xs font-semibold text-content-secondary transition-colors enabled:hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-50"
                disabled={positionMarginLimitRaw <= 0n || positionMarginStatus === 'pending'}
                onClick={() => {
                  setPositionMarginAmount(formatPerpsAssets(positionMarginLimitRaw, 6))
                  setPositionMarginError(undefined)
                }}
              >
                <span className="button-underline-label">
                  Max: {formatPerpsAssets(positionMarginLimitRaw, 2)} {PERPS_SETTLEMENT_TOKEN_LABEL}
                </span>
              </button>
            </div>
          </div>

          <ModalSection>
            <dl className="space-y-2">
              <AccountSummaryRow label="Free USDG after carry" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(positionMarginLimitRaw)} />} />
              <AccountSummaryRow label="Current position margin" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(position.marginAssets)} />} />
              <AccountSummaryRow label="Resulting position margin" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(resultingPositionMargin)} />} />
              <AccountSummaryRow label="Current leverage" value={riskUnavailable ? 'Unavailable' : formatPositionLeverageForMargin(position, position.marginAssets)} />
              <AccountSummaryRow label="Resulting leverage" value={riskUnavailable ? 'Unavailable' : formatPositionLeverageForMargin(position, resultingPositionMargin)} />
            </dl>
          </ModalSection>

          <PerpsGasReview gas={gasReview} quote={gasApproval.quote} error={positionMarginError} showSettings={positionMarginStatus !== 'pending'} onOpenSettings={() => {
            handleClosePositionMarginModal()
            gasReview?.openActivity()
          }} />

          {positionMarginError ? (
            <Alert variant="error" hideIcon>
              <p className="whitespace-pre-line">{positionMarginError.message}</p>
            </Alert>
          ) : null}

        </div>
      </Modal>
    </div>
  )
}

function parseHistoryDirection(label: string | undefined): 'long' | 'short' | undefined {
  if (!label) return undefined
  const lower = label.toLowerCase()
  if (lower.includes('long')) return 'long'
  if (lower.includes('short')) return 'short'
  return undefined
}

function cleanDisplayValue(value: string | undefined): string | undefined {
  if (!value || value === '--' || value === 'Not executed') return undefined
  return value
}

function isFailedOrExpiredStatus(status: string): boolean {
  return status.startsWith('Failed') || status.startsWith('Expired')
}

function historyStatusTone(status: string): UnifiedHistoryRow['statusTone'] {
  if (status === 'Executed') return 'positive'
  if (status.startsWith('Failed') || status === 'Liquidated') return 'negative'
  if (status.startsWith('Expired')) return 'warning'
  return 'neutral'
}

function historyStatusBadgeClass(tone: UnifiedHistoryRow['statusTone']): string {
  switch (tone) {
    case 'positive':
      return 'border-positive/35 bg-positive/10 text-positive'
    case 'negative':
      return 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange'
    case 'warning':
      return 'border-brand-peach/40 bg-brand-peach/10 text-brand-peach'
    case 'neutral':
      return 'border-brand-border/25 bg-app-bg/40 text-content-secondary'
  }
}

function formatExactHistoryTimestamp(timestampSeconds: number): string {
  return new Intl.DateTimeFormat('en-US', {
    day: '2-digit',
    month: 'short',
    year: 'numeric',
    hour: '2-digit',
    minute: '2-digit',
    second: '2-digit',
  }).format(new Date(timestampSeconds * 1000))
}

function formatRelativeHistoryTime(timestampSeconds: number, nowSeconds: number): string {
  const delta = nowSeconds - timestampSeconds
  if (delta < 60) return 'Just now'
  if (delta < 3_600) return `${Math.floor(delta / 60).toString()}m ago`
  if (delta < 86_400) return `${Math.floor(delta / 3_600).toString()}h ago`
  if (delta < 30 * 86_400) return `${Math.floor(delta / 86_400).toString()}d ago`
  return new Intl.DateTimeFormat('en-US', {
    day: '2-digit',
    month: 'short',
  }).format(new Date(timestampSeconds * 1000))
}

function parseTradeActionLabel(trade: PerpsTradeHistoryRow): string {
  if (trade.activityType === 'Open' || trade.activityType === 'Close') {
    return trade.activityType
  }
  if (trade.activityType === 'Liquidated' || trade.side.startsWith('Liquidated ')) {
    return 'Close'
  }
  if (trade.activityType === 'Cleaned up expired order' || trade.side === 'Cleaned up expired order') {
    return 'Expired order'
  }
  if (trade.side.startsWith('Open ')) return 'Open'
  if (trade.side.startsWith('Close ')) return 'Close'
  return trade.side
}

function orderActionLabel(order: PerpsOrderHistoryRow): string {
  if (order.type === 'Open' || order.type === 'Close') {
    return order.type
  }
  if (order.type === 'Liquidated') return 'Close'
  return 'Order'
}

function buildUnifiedHistoryRows(
  orderHistory: PerpsOrderHistoryRow[],
  tradeHistory: PerpsTradeHistoryRow[],
): UnifiedHistoryRow[] {
  const matchedTradeIndices = new Set<number>()
  const tradeIndexByOrderId = new Map<string, number>()
  const tradeIndexByTxHash = new Map<string, number>()

  tradeHistory.forEach((trade, index) => {
    if (trade.orderId !== undefined) {
      const idKey = trade.orderId.toString()
      if (!tradeIndexByOrderId.has(idKey)) tradeIndexByOrderId.set(idKey, index)
    }
    const txKey = trade.txHash.toLowerCase()
    if (!tradeIndexByTxHash.has(txKey)) tradeIndexByTxHash.set(txKey, index)
  })

  const entries: { row: UnifiedHistoryRow; sourceOrder: number }[] = []

  orderHistory.forEach((order, index) => {
    const idKey = order.orderId.toString()
    const revealKey = order.revealTxHash?.toLowerCase()
    let matchedIndex = tradeIndexByOrderId.get(idKey)
    if (matchedIndex === undefined && revealKey) {
      matchedIndex = tradeIndexByTxHash.get(revealKey)
    }
    const matchedTrade = matchedIndex !== undefined && !matchedTradeIndices.has(matchedIndex)
      ? tradeHistory[matchedIndex]
      : undefined
    if (matchedTrade && matchedIndex !== undefined) {
      matchedTradeIndices.add(matchedIndex)
    }

    const failed = isFailedOrExpiredStatus(order.status)
    const timestampSeconds = matchedTrade?.timestampSeconds
      ?? order.timestampSeconds
      ?? order.terminalTimestampSeconds
    const status = order.type === 'Liquidated' || matchedTrade?.activityType === 'Liquidated'
      ? 'Liquidated'
      : order.status
    const actionLabel = matchedTrade
      ? parseTradeActionLabel(matchedTrade)
      : orderActionLabel(order)
    const direction = parseHistoryDirection(order.side) ?? parseHistoryDirection(matchedTrade?.side)
    const price = cleanDisplayValue(matchedTrade?.price) ?? cleanDisplayValue(order.price)
    const size = cleanDisplayValue(matchedTrade?.size) ?? cleanDisplayValue(order.size)

    entries.push({
      sourceOrder: index,
      row: {
        key: `order-${idKey}-${order.commitTxHash ?? order.revealTxHash ?? index.toString()}`,
        category: failed ? 'failed' : 'trades',
        orderId: order.orderId,
        time: matchedTrade?.time ?? order.time,
        timestampSeconds,
        actionLabel,
        direction,
        price,
        size,
        result: matchedTrade?.pnl,
        status,
        statusTone: historyStatusTone(status),
        txHash: matchedTrade?.txHash ?? order.revealTxHash ?? order.commitTxHash,
      },
    })
  })

  tradeHistory.forEach((trade, index) => {
    if (matchedTradeIndices.has(index)) return
    const isCleanup = trade.activityType === 'Cleaned up expired order' || trade.side === 'Cleaned up expired order'
    const isTransfer =
      trade.activityType === 'Deposit' ||
      trade.activityType === 'Withdraw' ||
      trade.activityType === 'Add margin' ||
      trade.side === 'Deposit' ||
      trade.side === 'Withdraw' ||
      trade.side === 'Add margin'
    const isLiquidation = trade.activityType === 'Liquidated' || trade.side.startsWith('Liquidated')

    const category: UnifiedHistoryRow['category'] = isCleanup
      ? 'failed'
      : isTransfer
        ? 'transfers'
        : 'trades'
    const status = isCleanup
      ? 'Expired'
      : isLiquidation
        ? 'Liquidated'
        : isTransfer
          ? 'Confirmed'
          : 'Executed'

    entries.push({
      sourceOrder: orderHistory.length + index,
      row: {
        key: `activity-${trade.txHash}-${trade.side}-${index.toString()}`,
        category,
        orderId: trade.orderId,
        time: trade.time,
        timestampSeconds: trade.timestampSeconds,
        actionLabel: parseTradeActionLabel(trade),
        direction: parseHistoryDirection(trade.side),
        price: cleanDisplayValue(trade.price),
        size: cleanDisplayValue(trade.size),
        result: isCleanup ? undefined : trade.pnl,
        status,
        statusTone: historyStatusTone(status),
        txHash: trade.txHash,
      },
    })
  })

  entries.sort((a, b) => {
    if (a.row.timestampSeconds !== undefined && b.row.timestampSeconds !== undefined) {
      if (b.row.timestampSeconds !== a.row.timestampSeconds) {
        return b.row.timestampSeconds - a.row.timestampSeconds
      }
    } else if (a.row.timestampSeconds !== undefined) {
      return -1
    } else if (b.row.timestampSeconds !== undefined) {
      return 1
    }
    return a.sourceOrder - b.sourceOrder
  })

  return entries.map((entry) => entry.row)
}

function OrdersView({
  rows,
  nowSeconds,
  cleanupOrderId,
  cleanupError,
  onCleanupExpiredOrder,
}: {
  rows: OrderRow[]
  nowSeconds?: number
  cleanupOrderId?: bigint
  cleanupError?: string
  onCleanupExpiredOrder?: (orderId: bigint) => void
}) {
  const { isAaManifestConfigured } = usePerpsIdentity()
  if (rows.length === 0) return <EmptyState label="open orders" />

  return (
    <div className="space-y-3">
      <p className="text-xs text-content-secondary sm:hidden">Swipe horizontally to view all columns.</p>
      <div
        className="max-w-full overflow-x-auto overscroll-x-contain pb-2 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96] [scrollbar-gutter:stable]"
        role="region"
        aria-label="Open orders table"
        tabIndex={0}
      >
        <table className="w-full min-w-[540px] text-left">
          <thead className="text-xs uppercase text-content-secondary">
            <tr className="border-b border-brand-border/20">
              <th className="py-3 pr-2 font-medium whitespace-nowrap">Action</th>
              <th className="px-2 py-3 text-right font-medium whitespace-nowrap">Price</th>
              <th className="px-2 py-3 text-right font-medium whitespace-nowrap" title="Contract notional value in USDG">Size</th>
              <th className="px-2 py-3 font-medium whitespace-nowrap">Status</th>
              <th className="py-3 pl-2 text-right font-medium whitespace-nowrap">Action</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/10 text-sm text-content-primary">
            {rows.map((row) => {
              const secondsToExpiry = row.expiryTime === undefined || nowSeconds === undefined
                ? undefined
                : Number(row.expiryTime) - nowSeconds
              const isExpired = secondsToExpiry !== undefined && secondsToExpiry <= 0
              const canCleanup = Boolean(
                !isAaManifestConfigured &&
                row.orderId &&
                isExpired &&
                onCleanupExpiredOrder
              )
              const direction = parseHistoryDirection(row.side)

              return (
                <tr key={`${row.side}-${row.type}-${row.price}-${row.orderId?.toString() ?? 'mock'}`}>
                  <td className="py-3.5 pr-2 whitespace-nowrap">
                    <span className="inline-flex items-baseline gap-1.5">
                      <span className="font-medium text-content-primary">{row.type}</span>
                      <span className={direction === 'long' ? 'font-semibold text-positive' : direction === 'short' ? 'font-semibold text-brand-orange' : 'font-medium text-content-primary'}>
                        {row.side}
                      </span>
                      {row.orderId !== undefined ? (
                        <span className="font-mono text-[11px] text-content-secondary">#{row.orderId.toString()}</span>
                      ) : null}
                    </span>
                  </td>
                  <td className="px-2 py-3.5 text-right tabular-nums whitespace-nowrap">{row.price}</td>
                  <td className="px-2 py-3.5 text-right tabular-nums whitespace-nowrap">{row.size}</td>
                  <td className="px-2 py-3.5 whitespace-nowrap">
                    <OpenOrderStatus secondsToExpiry={secondsToExpiry} />
                  </td>
                  <td className="py-3 pl-2 text-right whitespace-nowrap">
                    {canCleanup ? (
                      <Button
                        size="sm"
                        variant="secondary"
                        isLoading={cleanupOrderId === row.orderId}
                        onClick={() => {
                          if (row.orderId) onCleanupExpiredOrder?.(row.orderId)
                        }}
                      >
                        Clean Up
                      </Button>
                    ) : (
                      <span className="text-xs text-content-secondary">
                        {isAaManifestConfigured && isExpired
                          ? 'Keeper processing'
                          : 'Cancel unavailable'}
                      </span>
                    )}
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>
      {cleanupError ? (
        <div className="border border-brand-orange/30 bg-brand-orange/10 p-3 text-sm text-brand-orange">
          {cleanupError}
        </div>
      ) : null}
    </div>
  )
}

function HistoryResultCell({ result }: { result?: string }) {
  if (!result) return <span className="text-content-secondary">--</span>
  if (result.startsWith('+')) {
    return (
      <TokenAmount
        token={PERPS_SETTLEMENT_TOKEN_LABEL}
        amount={result}
        amountClassName="font-medium text-positive"
      />
    )
  }
  if (result.startsWith('-')) {
    return (
      <TokenAmount
        token={PERPS_SETTLEMENT_TOKEN_LABEL}
        amount={result}
        amountClassName="font-medium text-brand-orange"
      />
    )
  }
  return (
    <TokenAmount
      token={PERPS_SETTLEMENT_TOKEN_LABEL}
      amount={result}
      amountClassName="text-xs font-medium text-brand-peach"
    />
  )
}

function HistoryView({
  rows,
  filter,
  onFilterChange,
  nowSeconds,
  insightsUrl,
  partialError,
}: {
  rows: UnifiedHistoryRow[]
  filter: PerpsHistoryFilter
  onFilterChange: (nextFilter: PerpsHistoryFilter) => void
  nowSeconds: number
  insightsUrl?: string
  partialError?: string
}) {
  const visibleRows = filter === 'all' ? rows : rows.filter((row) => row.category === filter)
  const emptyFilterLabel =
    filter === 'trades'
      ? 'trades'
      : filter === 'failed'
        ? 'failed orders'
        : filter === 'transfers'
          ? 'transfers'
          : 'history'

  return (
    <div className="space-y-3">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <FilterTabs
          options={HISTORY_FILTERS}
          value={filter}
          onChange={onFilterChange}
          ariaLabel="Filter history"
          size="sm"
          indicatorDataAttribute="data-history-filter-indicator"
        />
        {insightsUrl ? (
          <InsightsLinkButton
            href={insightsUrl}
            size="sm"
            ariaLabel="Open full history on Plether Insights"
          >
            Full history in Insights
          </InsightsLinkButton>
        ) : null}
      </div>

      {partialError ? (
        <div className="border border-brand-peach/30 bg-brand-peach/10 px-3 py-2 text-xs text-brand-peach">
          {partialError}
        </div>
      ) : null}

      {visibleRows.length === 0 ? (
        <EmptyState label={emptyFilterLabel} />
      ) : (
        <>
          <p className="text-xs text-content-secondary sm:hidden">Swipe horizontally to view all columns.</p>
          <div
            className="max-w-full overflow-x-auto overscroll-x-contain pb-2 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96] [scrollbar-gutter:stable]"
            role="region"
            aria-label="History table"
            tabIndex={0}
          >
            <table className="w-full min-w-[540px] text-left">
              <thead className="text-[11px] uppercase text-content-secondary">
                <tr className="border-b border-brand-border/20">
                  <th className="py-2.5 pr-1.5 font-medium whitespace-nowrap">Time</th>
                  <th className="px-1.5 py-2.5 font-medium whitespace-nowrap">Action</th>
                  <th className="px-1 py-2.5 text-right font-medium whitespace-nowrap">Price</th>
                  <th className="px-1 py-2.5 text-right font-medium whitespace-nowrap" title="Contract notional value in USDG">Size</th>
                  <th className="px-1 py-2.5 text-right font-medium whitespace-nowrap">Result</th>
                  <th className="py-2.5 pr-1.5 pl-3 font-medium whitespace-nowrap">Status</th>
                  <th className="py-2.5 pl-1.5 text-right font-medium whitespace-nowrap">Tx</th>
                </tr>
              </thead>
              <tbody className="divide-y divide-brand-border/10 text-[13px] text-content-primary">
                {visibleRows.map((row) => {
                  const exactTimestamp = row.timestampSeconds !== undefined
                    ? formatExactHistoryTimestamp(row.timestampSeconds)
                    : row.time
                  const displayTime = row.timestampSeconds !== undefined
                    ? formatRelativeHistoryTime(row.timestampSeconds, nowSeconds)
                    : row.time
                  const isLiquidation = row.actionLabel === 'Liquidated'

                  return (
                    <tr key={row.key}>
                      <td className="py-3 pr-1.5 text-xs tabular-nums text-content-secondary whitespace-nowrap">
                        {row.timestampSeconds !== undefined ? (
                          <time
                            dateTime={new Date(row.timestampSeconds * 1000).toISOString()}
                            title={exactTimestamp}
                          >
                            {displayTime}
                          </time>
                        ) : (
                          <span title={exactTimestamp}>{displayTime}</span>
                        )}
                      </td>
                      <td className="px-1.5 py-3 whitespace-nowrap">
                        <span className="inline-flex items-baseline gap-1.5">
                          <span className={isLiquidation ? 'font-semibold text-brand-orange' : 'font-medium text-content-primary'}>
                            {row.actionLabel}
                          </span>
                          {row.direction ? (
                            <span className={row.direction === 'long' ? 'font-semibold text-positive' : 'font-semibold text-brand-orange'}>
                              {row.direction === 'long' ? 'Long' : 'Short'}
                            </span>
                          ) : null}
                          {row.orderId !== undefined ? (
                            <span className="font-mono text-[11px] text-content-secondary">#{row.orderId.toString()}</span>
                          ) : null}
                        </span>
                      </td>
                      <td className="px-1 py-3 text-right tabular-nums whitespace-nowrap">
                        {row.price ?? <span className="text-content-secondary">--</span>}
                      </td>
                      <td className="px-1 py-3 text-right tabular-nums whitespace-nowrap">
                        {row.size ? (
                          <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={row.size} />
                        ) : (
                          <span className="text-content-secondary">--</span>
                        )}
                      </td>
                      <td className="px-1 py-3 text-right tabular-nums whitespace-nowrap">
                        <HistoryResultCell result={row.result} />
                      </td>
                      <td className="py-3 pr-1.5 pl-3 whitespace-nowrap">
                        {row.category === 'transfers' ? (
                          <span className="text-xs text-content-secondary">{row.status}</span>
                        ) : (
                          <span className={`inline-flex items-center border px-2 py-0.5 text-xs font-medium leading-4 ${historyStatusBadgeClass(row.statusTone)}`}>
                            {row.status}
                          </span>
                        )}
                      </td>
                      <td className="py-3 pl-1.5 text-right whitespace-nowrap">
                        <TxLink hash={row.txHash} />
                      </td>
                    </tr>
                  )
                })}
              </tbody>
            </table>
          </div>
        </>
      )}
    </div>
  )
}

interface TraderClaimCardProps {
  amount?: bigint
  hasPosition?: boolean
  hasPendingOrders?: boolean
  isConnected?: boolean
  onAccountRefresh?: () => void
}

function TraderClaimCard({ amount, isConnected, ...props }: TraderClaimCardProps) {
  if (isConnected === false || amount === undefined || amount <= 0n) return null
  return <ClaimSettlementCard {...props} amount={amount} />
}

function ClaimSettlementCard({
  amount, hasPosition, hasPendingOrders, onAccountRefresh,
}: Omit<TraderClaimCardProps, 'amount' | 'isConnected'> & { amount: bigint }) {
  const { settleTraderClaim } = usePerpsTrading()
  const gasReview = usePerpsGasReview()
  const gasApproval = useKernelGasApproval(gasReview, { autoConfirm: gasReview?.preference.mode === 'sponsored' })
  const [status, setStatus] = useState<'idle' | 'pending' | 'failed'>('idle')
  const [error, setError] = useState<Error>()

  async function handleSettleClaim() {
    if (hasPendingOrders || status === 'pending' || gasReview?.available === false) return
    setStatus('pending')
    setError(undefined)
    try {
      if (gasReview) await settleTraderClaim(gasApproval.review)
      else await settleTraderClaim()
      setStatus('idle')
      onAccountRefresh?.()
    } catch (cause) {
      if (cause instanceof KernelGasReviewCancelled) {
        setStatus('idle')
        return
      }
      if (cause instanceof KernelObservedPendingError) {
        setStatus('idle')
        gasReview?.openActivity()
        return
      }
      setStatus('failed')
      setError(cause instanceof Error ? cause : new Error('Claim settlement failed'))
    }
  }

  return (
    <div className="border border-positive/30 bg-positive/10 p-4">
      <div className="flex flex-wrap items-center justify-between gap-4">
        <div>
          <div className="text-xs font-medium uppercase text-content-secondary">Trader claim</div>
          <div className="mt-1 text-lg font-semibold text-content-primary">
            <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(amount)} />
          </div>
          <p className="mt-1 text-xs text-content-secondary">
            {hasPendingOrders
              ? 'Wait for pending orders to finish before settling your claim.'
              : hasPosition
                ? 'This claim supports position equity. Settlement converts it to position margin while the position is open.'
                : 'Settle the claim into account funds before withdrawing it.'}
          </p>
        </div>
        {!gasApproval.quote ? <Button
          size="sm"
          variant="accent"
          isLoading={status === 'pending'}
          disabled={Boolean(hasPendingOrders) || gasReview?.available === false}
          onClick={() => {
            void handleSettleClaim()
          }}
        >
          {gasApproval.requiresConfirmation ? 'Review Claim Settlement' : 'Settle Claim'}
        </Button> : null}
      </div>
      {gasReview ? (
        <div className="mt-3 space-y-3">
          <PerpsGasReview gas={gasReview} quote={gasApproval.quote} error={error} showSettings={status !== 'pending'} />
          {gasApproval.quote ? <KernelGasApprovalButtons confirm={gasApproval.confirm} cancel={gasApproval.cancel}
            disabled={!gasApproval.canConfirm} /> : null}
        </div>
      ) : null}
      {error ? (
        <p className="mt-3 whitespace-pre-line [overflow-wrap:anywhere] text-sm text-brand-orange">{error.message}</p>
      ) : null}
    </div>
  )
}

function AccountTabContent({
  activeTab,
  position,
  positionProtection,
  protectionCapPrice,
  onManageProtection,
  equityAssets,
  freeBuyingPowerAssets,
  traderClaimBalanceAssets,
  fadRisk,
  marketCurrentDuration,
  pendingOrders,
  orderHistory,
  tradeHistory,
  isConnected,
  isLoading,
  accountError,
  accountStatus,
  isHistoryLoading,
  isOrderHistoryLoading,
  isTradeHistoryLoading,
  historyError,
  orderHistoryError,
  tradeHistoryError,
  initialPositionMarginModalOpen,
  onAccountRefresh,
  onClosePosition,
  nowSeconds,
  historyFilter,
  onHistoryFilterChange,
  cleanupOrderId,
  cleanupError,
  onCleanupExpiredOrder,
}: PerpsAccountPanelProps & {
  activeTab: PerpsAccountTab
  fadRisk?: PositionFadRisk
  onManageProtection?: () => void
  nowSeconds: number
  historyFilter: PerpsHistoryFilter
  onHistoryFilterChange: (nextFilter: PerpsHistoryFilter) => void
  cleanupOrderId?: bigint
  cleanupError?: string
  onCleanupExpiredOrder?: (orderId: bigint) => void
}) {
  const { accountAddress } = usePerpsIdentity()
  const mockPosition: PerpsPosition = {
    exists: true,
    side: 0,
    direction: 'long',
    size: 0n,
    entryPrice: 98740000n,
    marginAssets: 0n,
    unrealizedPnlAssets: 284120000n,
    maintenanceMarginAssets: 0n,
    liquidatable: false,
    estimatedNotionalAssets: 8200000000n,
    liquidationPrice: 110000000n,
    pendingCarryAssets: 0n,
  }
  if (activeTab === 'position') {
    return (
      <div className="space-y-4">
        <TraderClaimCard
          amount={traderClaimBalanceAssets}
          hasPosition={position?.exists}
          hasPendingOrders={(pendingOrders?.length ?? 0) > 0}
          isConnected={isConnected}
          onAccountRefresh={onAccountRefresh}
        />
        <PositionView
          position={position ?? (isConnected === undefined ? mockPosition : undefined)}
          positionProtection={positionProtection}
          protectionCapPrice={protectionCapPrice}
          onManageProtection={onManageProtection}
          equityAssets={equityAssets}
          freeBuyingPowerAssets={freeBuyingPowerAssets}
          fadRisk={fadRisk}
          marketCurrentDuration={marketCurrentDuration}
          orderHistory={orderHistory}
          isConnected={isConnected}
          isLoading={isLoading}
          accountError={accountError}
          accountStatus={accountStatus}
          initialPositionMarginModalOpen={initialPositionMarginModalOpen}
          onAccountRefresh={onAccountRefresh}
          onClosePosition={onClosePosition}
        />
      </div>
    )
  }
  if (activeTab === 'openOrders') {
    if (accountError && !pendingOrders?.length) {
      return (
        <ErrorState
          message="Could not load open orders from the network."
          onRetry={onAccountRefresh}
        />
      )
    }
    const liveOpenOrders = pendingOrders?.map((order) => ({
      orderId: order.orderId,
      side: perpsSideLabel(order.side),
      type: order.isReduceOnly ? 'Reduce' : 'Open',
      price: order.acceptablePrice === 0n ? 'Market' : formatDisplayDxyPrice(order.acceptablePrice),
      size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(order.estimatedNotionalAssets)} />,
      expiryTime: order.expiryTime,
    }))
    return (
      <OrdersView
        rows={liveOpenOrders ?? OPEN_ORDERS}
        nowSeconds={nowSeconds}
        cleanupOrderId={cleanupOrderId}
        cleanupError={cleanupError}
        onCleanupExpiredOrder={onCleanupExpiredOrder}
      />
    )
  }
  const hasLiveHistoryProps = orderHistory !== undefined || tradeHistory !== undefined
  const unifiedHistory = hasLiveHistoryProps
    ? buildUnifiedHistoryRows(orderHistory ?? [], tradeHistory ?? [])
    : MOCK_HISTORY
  const historyInsightsAddress = accountAddress ?? orderHistory?.[0]?.account
  const historyInsightsUrl = historyInsightsAddress
    ? getInsightsWalletUrl(historyInsightsAddress, historyFilter === 'transfers' ? 'events' : 'trades')
    : undefined
  const anyHistoryError = historyError ?? orderHistoryError ?? tradeHistoryError
  const allHistoryFailed = Boolean(historyError) || (Boolean(orderHistoryError) && Boolean(tradeHistoryError))
  const isAnyHistoryLoading =
    (isHistoryLoading ?? false) ||
    ((isOrderHistoryLoading ?? isTradeHistoryLoading ?? false) && unifiedHistory.length === 0)
  if ((allHistoryFailed || (anyHistoryError && unifiedHistory.length === 0))) {
    return <ErrorState message="Could not load history. Check the backend history API and perps indexer." />
  }
  if (isAnyHistoryLoading) return <LoadingState label="history" />
  const partialError = orderHistoryError
    ? 'Could not load recent order outcomes; showing account transfers and fills.'
    : tradeHistoryError
      ? 'Could not load deposits, withdrawals, or PnL details; showing recent orders.'
      : undefined
  return (
    <HistoryView
      rows={unifiedHistory}
      filter={historyFilter}
      onFilterChange={onHistoryFilterChange}
      nowSeconds={nowSeconds}
      insightsUrl={historyInsightsUrl}
      partialError={partialError}
    />
  )
}

export function PerpsAccountPanel(props: PerpsAccountPanelProps) {
  const { isAaManifestConfigured } = usePerpsIdentity()
  const { onActiveTabChange } = props
  const [activeTab, setActiveTab] = useState<PerpsAccountTab>(props.initialTab ?? 'position')
  const [tabSlideDirection, setTabSlideDirection] = useState<'none' | 'forward' | 'backward'>('none')
  const [historyFilter, setHistoryFilter] = useState<PerpsHistoryFilter>(props.initialHistoryFilter ?? 'all')
  const onActiveTabChangeRef = useRef(onActiveTabChange)
  const tabListRef = useRef<HTMLDivElement>(null)
  const indicatorRef = useRef<HTMLSpanElement>(null)
  const bodyShellRef = useRef<HTMLDivElement>(null)
  const bodyInnerRef = useRef<HTMLDivElement>(null)
  const visibleTabs = useMemo(
    () => ACCOUNT_TABS.filter((tab) => tab.id !== 'protections' || props.protectionContent !== undefined),
    [props.protectionContent],
  )
  const visibleTabIds = useMemo(() => visibleTabs.map((tab) => tab.id), [visibleTabs])
  const selectTab = useCallback((nextTab: PerpsAccountTab) => {
    if (nextTab === activeTab) return
    const prevIndex = visibleTabs.findIndex((tab) => tab.id === activeTab)
    const nextIndex = visibleTabs.findIndex((tab) => tab.id === nextTab)
    setTabSlideDirection(nextIndex >= prevIndex ? 'forward' : 'backward')
    setActiveTab(nextTab)
  }, [activeTab, visibleTabs])
  const nowSeconds = useLiveNowSeconds(
    activeTab === 'openOrders' ? 1_000 : 30_000,
    (activeTab === 'openOrders' && Boolean(props.pendingOrders?.length)) || activeTab === 'history',
  )
  const [cleanupOrderId, setCleanupOrderId] = useState<bigint | undefined>()
  const [cleanupError, setCleanupError] = useState<string | undefined>()
  const { cleanupExpiredOrder } = usePerpsTrading()

  useEffect(() => {
    onActiveTabChangeRef.current = onActiveTabChange
  }, [onActiveTabChange])

  useEffect(() => {
    onActiveTabChangeRef.current?.(activeTab)
  }, [activeTab])

  async function handleCleanupExpiredOrder(orderId: bigint) {
    setCleanupOrderId(orderId)
    setCleanupError(undefined)
    try {
      await cleanupExpiredOrder(orderId)
      props.onAccountRefresh?.()
    } catch (error) {
      setCleanupError(error instanceof Error ? error.message : 'Expired-order cleanup failed')
    } finally {
      setCleanupOrderId(undefined)
    }
  }

  const fadRisk = props.position?.exists &&
    !props.position.liquidatable &&
    props.position.riskStatus !== 'unavailable' &&
    props.marketPhase === 'open'
    ? assessPositionFadRisk({
        notionalAssets: props.position.estimatedNotionalAssets ?? props.position.entryNotionalAssets,
        equityAssets: props.equityAssets,
        fadMarginBps: props.fadMarginBps,
      })
    : undefined

  const { setItemRef: setTabButtonRef } = useSlidingIndicator({
    containerRef: tabListRef,
    indicatorRef,
    activeId: activeTab,
    itemIds: visibleTabIds,
    axis: 'x',
    remeasureKey: fadRisk?.status,
  })

  const measureBodyHeight = useCallback(() => {
    const inner = bodyInnerRef.current
    if (!inner) return null
    const targetHeight = inner.getBoundingClientRect().height
    if (targetHeight <= 0) return null
    return { targetHeight, suppressOverflow: true }
  }, [])

  useAnimatedHeight({
    containerRef: bodyShellRef,
    observeRefs: [bodyInnerRef],
    measure: measureBodyHeight,
    triggerKey: activeTab,
    cleanupDelayMs: 300,
  })

  const tabContentAnimClass =
    tabSlideDirection === 'forward'
      ? 'account-tab-content-enter-forward motion-reduce:animate-none'
      : tabSlideDirection === 'backward'
        ? 'account-tab-content-enter-backward motion-reduce:animate-none'
        : ''

  return (
    <section className="bg-surface-panel border border-brand-border/30 overflow-visible">
      <div className="border-b border-brand-border/20 px-2 pt-2 sm:px-4 sm:pt-4">
        <div
          ref={tabListRef}
          className="relative flex gap-x-1 overflow-x-auto [scrollbar-width:none] [&::-webkit-scrollbar]:hidden"
        >
          <span
            ref={indicatorRef}
            aria-hidden="true"
            data-account-tab-indicator={activeTab}
            className="account-tab-indicator pointer-events-none absolute bottom-0 left-0 h-0.5 bg-[#FFAB96] motion-reduce:transition-none"
          />
          {visibleTabs.map((tab) => (
            <button
              key={tab.id}
              ref={(element) => {
                setTabButtonRef(tab.id, element)
              }}
              type="button"
              aria-pressed={activeTab === tab.id}
              className={`account-tab-button min-w-0 shrink-0 whitespace-nowrap border-b-2 border-transparent px-3 py-2.5 text-xs font-semibold leading-5 focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-[#FFAB96]/70 motion-reduce:transition-none sm:px-4 sm:py-3 sm:text-sm ${
                activeTab === tab.id
                  ? 'text-[#FFAB96]'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
              onClick={() => {
                selectTab(tab.id)
              }}
            >
              <span className="inline-flex items-center gap-1.5">
                {tab.label}
                {tab.id === 'position' && fadRisk?.status === 'intraday' ? (
                  <span className="h-1.5 w-1.5 rounded-full bg-brand-orange" aria-hidden="true" />
                ) : tab.id === 'position' && fadRisk?.status === 'approaching' ? (
                  <span className="h-1.5 w-1.5 rounded-full bg-[#FFAB96]" aria-hidden="true" />
                ) : null}
              </span>
            </button>
          ))}
        </div>
      </div>

      <div ref={bodyShellRef} className="account-tab-panel-shell motion-reduce:transition-none">
        <div ref={bodyInnerRef} className="panel-padding-x py-3 sm:py-4">
          <div
            key={activeTab}
            data-account-tab-content={activeTab}
            className={tabContentAnimClass}
          >
            {activeTab === 'protections' ? props.protectionContent : <AccountTabContent
              activeTab={activeTab}
              fadRisk={fadRisk}
              nowSeconds={nowSeconds}
              historyFilter={historyFilter}
              onHistoryFilterChange={setHistoryFilter}
              cleanupOrderId={cleanupOrderId}
              cleanupError={cleanupError}
              onCleanupExpiredOrder={isAaManifestConfigured
                ? undefined
                : (orderId) => {
                    void handleCleanupExpiredOrder(orderId)
                  }}
              {...props}
              onManageProtection={props.protectionContent !== undefined ? () => {
                if (!props.positionProtection) props.onOpenProtectionEdit?.()
                selectTab('protections')
              } : undefined}
            />}
          </div>
        </div>
      </div>
    </section>
  )
}
