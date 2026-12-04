import { type ReactNode, useEffect, useRef, useState } from 'react'
import type { PerpsOrderHistoryRow, PerpsPendingOrder, PerpsPosition, PerpsTradeHistoryRow } from '../hooks'
import { usePerpsTrading } from '../hooks'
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
import { Button, INFO_TOOLTIP_PANEL_CLASS_NAME, InsightsLinkButton, Input, Modal, TokenAmount, TokenLabel, Tooltip, type TooltipDocsLink } from './ui'
import type { PositionProtection } from '../contracts/positionProtection'
import { assessPositionFadRisk, formatLiquidationPrice, projectCarry, liquidationDisplayPrice, type PositionFadRisk } from '../utils/perpsRisk'
import type { PerpsMarketPhase } from '../utils/perpsMarketSchedule'
import { protectionPrice, protectionStatusLabel } from '../utils/positionProtection'

export type PerpsAccountTab = 'position' | 'openOrders' | 'orderHistory' | 'tradeHistory' | 'protections'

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
  time?: string
  market: string
  side: string
  type: string
  price: string
  size: ReactNode
  status?: string
  expiryTime?: bigint
  commitTxHash?: string
  revealTxHash?: string
}

interface TradeRow {
  time: string
  market: string
  side: string
  price: string
  size: ReactNode
  pnl?: ReactNode
  txHash?: string
}

interface PerpsAccountPanelProps {
  protectionContent?: ReactNode
  positionProtection?: PositionProtection
  protectionCapPrice?: bigint
  onOpenProtectionEdit?: () => void
  initialTab?: PerpsAccountTab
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
  { id: 'orderHistory', label: 'Order History' },
  { id: 'tradeHistory', label: 'Transaction History' },
]

const LIGHT_ORANGE_ACTION_BUTTON_CLASS = '!border-[#FFAB96] !bg-[#FFAB96] !text-[#250917] enabled:hover:!border-[#FF572D] enabled:hover:!bg-[#FF572D] enabled:hover:!text-[#FFF5F9] enabled:hover:underline enabled:hover:underline-offset-4'
const DARK_CANCEL_BUTTON_CLASS = '!border-[#FFAB96]/40 !bg-[#250917] !text-[#FFF5F9] enabled:hover:!border-[#FFAB96] enabled:hover:!bg-[#3B212D] enabled:hover:underline enabled:hover:underline-offset-4'

const OPEN_ORDERS: OrderRow[] = [
  { market: 'plDXY Perp', side: 'Buy', type: 'Limit', price: '0.9880', size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="1 500" /> },
  { market: 'plDXY Perp', side: 'Sell', type: 'Take profit', price: '1.0040', size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="3 000" /> },
]

const ORDER_HISTORY: OrderRow[] = [
  {
    orderId: 101n,
    time: '12:42',
    market: 'plDXY Perp',
    side: 'Long',
    type: 'Open',
    price: '0.9850',
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="2 500" />,
    status: 'Executed',
    commitTxHash: '0x0000000000000000000000000000000000000000000000000000000000000101',
    revealTxHash: '0x0000000000000000000000000000000000000000000000000000000000000201',
  },
  {
    orderId: 100n,
    time: '11:08',
    market: 'plDXY Perp',
    side: 'Short',
    type: 'Close',
    price: '0.9790',
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="1 200" />,
    status: 'Expired',
    commitTxHash: '0x0000000000000000000000000000000000000000000000000000000000000100',
  },
]

const TRADE_HISTORY: TradeRow[] = [
  {
    time: '12:42',
    market: 'plDXY Perp',
    side: 'Open Long',
    price: '0.9912',
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="1 000" />,
    txHash: '0x0000000000000000000000000000000000000000000000000000000000000301',
  },
  {
    time: '11:08',
    market: 'plDXY Perp',
    side: 'Close Long',
    price: '0.9931',
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="650" />,
    pnl: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="+12.2" />,
    txHash: '0x0000000000000000000000000000000000000000000000000000000000000302',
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
    <InsightsLinkButton
      href={getExplorerTxUrl(PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, hash)}
      size="sm"
      ariaLabel="Open transaction on Plether Insights"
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
  const activePositionOrderId = findActivePositionOrderId(position, orderHistory)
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
      Order quantity is the number of plDXY Perp contracts held by this position. It changes only when the position is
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
    market: 'plDXY Perp',
    side: perpsSideLabel(position.side),
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsSummaryAssets(position.dxyExposureAssets ?? position.estimatedNotionalAssets)} wrap />,
    orderQuantity: <TokenAmount amount={formatPerpsPositionSize(position.size)} token="plDXY" wrap />,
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
              className={LIGHT_ORANGE_ACTION_BUTTON_CLASS}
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
              className="shrink-0 cursor-pointer text-xs font-semibold text-[#FFAB96] transition-colors hover:text-content-primary hover:underline hover:underline-offset-4"
              onClick={openPositionMarginModal}
            >
              Add margin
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
          label="plDXY Perp exposure"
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
        title="Edit Position Margin"
        size="md"
        footer={gasApproval.quote ? <KernelGasApprovalButtons confirm={gasApproval.confirm} cancel={gasApproval.cancel}
          disabled={!gasApproval.canConfirm || positionMarginAmountRaw <= 0n || isPositionMarginTooHigh} /> : (
          <div className="grid grid-cols-1 gap-3 sm:grid-cols-2">
            <Button
              type="button"
              variant="secondary"
              className={DARK_CANCEL_BUTTON_CLASS}
              disabled={positionMarginStatus === 'pending'}
              onClick={handleClosePositionMarginModal}
            >
              Cancel
            </Button>
            <Button
              type="button"
              className={LIGHT_ORANGE_ACTION_BUTTON_CLASS}
              isLoading={positionMarginStatus === 'pending'}
              disabled={!canSubmitPositionMargin}
              onClick={() => {
                void handleAddPositionMargin()
              }}
            >
              {gasApproval.requiresConfirmation ? 'Review network gas' : 'Add Margin'}
            </Button>
          </div>
        )}
      >
        <div className="space-y-5">
          <p className="text-sm leading-5 text-content-secondary">
            This moves free {PERPS_SETTLEMENT_TOKEN_LABEL} into position margin, increasing the price-loss buffer without changing position size. The maximum accounts for accrued carry consuming existing position margin first, then free USDG. Future carry can reduce the new margin too.
          </p>

          <div className="border border-brand-border/20 bg-app-bg p-4 text-sm leading-5 text-content-secondary">
            Direct margin removal is not supported. Reducing or closing the position
            releases position margin proportionally.
          </div>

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
                  className="cursor-pointer text-xs font-semibold text-[#FFAB96] transition-colors hover:text-content-primary hover:underline hover:underline-offset-4 disabled:cursor-not-allowed disabled:opacity-50 disabled:hover:no-underline"
                  disabled={fadRisk.marginShortfallAssets > positionMarginLimitRaw || positionMarginStatus === 'pending'}
                  onClick={() => {
                    setPositionMarginAmount(formatPerpsAssets(fadRisk.marginShortfallAssets, 6))
                    setPositionMarginError(undefined)
                  }}
                >
                  Cover close-only: {formatPerpsAssets(fadRisk.marginShortfallAssets, 2)} {PERPS_SETTLEMENT_TOKEN_LABEL}
                </button>
              ) : null}
              <button
                type="button"
                className="cursor-pointer text-xs font-semibold text-content-secondary transition-colors hover:text-[#FFAB96] hover:underline hover:underline-offset-4 disabled:cursor-not-allowed disabled:opacity-50 disabled:hover:no-underline"
                disabled={positionMarginLimitRaw <= 0n || positionMarginStatus === 'pending'}
                onClick={() => {
                  setPositionMarginAmount(formatPerpsAssets(positionMarginLimitRaw, 6))
                  setPositionMarginError(undefined)
                }}
              >
                Max: {formatPerpsAssets(positionMarginLimitRaw, 2)} {PERPS_SETTLEMENT_TOKEN_LABEL}
              </button>
            </div>
          </div>

          <dl className="space-y-2 border border-brand-border/20 bg-app-bg p-4">
            <AccountSummaryRow label="Free USDG after carry" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(positionMarginLimitRaw)} />} />
            <AccountSummaryRow label="Current position margin" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(position.marginAssets)} />} />
            <AccountSummaryRow label="Resulting position margin" value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(resultingPositionMargin)} />} />
            <AccountSummaryRow label="Current leverage" value={riskUnavailable ? 'Unavailable' : formatPositionLeverageForMargin(position, position.marginAssets)} />
            <AccountSummaryRow label="Resulting leverage" value={riskUnavailable ? 'Unavailable' : formatPositionLeverageForMargin(position, resultingPositionMargin)} />
          </dl>

          <PerpsGasReview gas={gasReview} quote={gasApproval.quote} error={positionMarginError} showSettings={positionMarginStatus !== 'pending'} onOpenSettings={() => {
            handleClosePositionMarginModal()
            gasReview?.openActivity()
          }} />

          {positionMarginError ? (
            <div className="whitespace-pre-line [overflow-wrap:anywhere] border border-[#FF572D]/40 bg-[#FF572D]/10 p-3 text-sm text-[#FFAB96]">
              {positionMarginError.message}
            </div>
          ) : null}

        </div>
      </Modal>
    </div>
  )
}

function OrdersView({
  rows,
  includeStatus,
  nowSeconds,
  cleanupOrderId,
  cleanupError,
  onCleanupExpiredOrder,
}: {
  rows: OrderRow[]
  includeStatus?: boolean
  nowSeconds?: number
  cleanupOrderId?: bigint
  cleanupError?: string
  onCleanupExpiredOrder?: (orderId: bigint) => void
}) {
  const { isAaManifestConfigured } = usePerpsIdentity()
  if (rows.length === 0) return <EmptyState label={includeStatus ? 'order history' : 'open orders'} />

  return (
    <div className="space-y-3">
      <p className="text-xs text-content-secondary sm:hidden">Swipe horizontally to view all columns.</p>
      <div
        className="max-w-full overflow-x-auto overscroll-x-contain pb-2 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96] [scrollbar-gutter:stable]"
        role="region"
        aria-label={includeStatus ? 'Order history table' : 'Open orders table'}
        tabIndex={0}
      >
        <table className="w-full min-w-[680px] text-left sm:min-w-[760px]">
          <thead className="text-xs uppercase text-content-secondary">
            <tr className="border-b border-brand-border/20">
              {includeStatus ? <th className="py-3 font-medium">Order ID</th> : null}
              {includeStatus ? <th className="py-3 font-medium">Time</th> : null}
              <th className="py-3 font-medium">Market</th>
              <th className="py-3 font-medium">Side</th>
              <th className="py-3 font-medium">Type</th>
              <th className="px-2 py-3 font-medium">Price</th>
              <th className="px-2 py-3 font-medium" title="Contract notional value in USDG">Size</th>
              {includeStatus ? <th className="py-3 font-medium">Status</th> : null}
              {includeStatus ? <th className="py-3 text-right font-medium">Commit</th> : null}
              {includeStatus ? <th className="py-3 text-right font-medium">Reveal</th> : null}
              {!includeStatus ? <th className="py-3 font-medium">Status</th> : null}
              {!includeStatus ? <th className="py-3 text-right font-medium">Action</th> : null}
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

              return (
                <tr key={`${row.market}-${row.side}-${row.type}-${row.price}-${row.orderId?.toString() ?? 'mock'}`}>
                  {includeStatus ? <td className="py-4 font-mono text-xs text-content-secondary">{row.orderId?.toString() ?? '--'}</td> : null}
                  {includeStatus ? <td className="py-4">{row.time ?? '--'}</td> : null}
                  <td className="py-4 font-semibold">{row.market}</td>
                  <td className="py-4">{row.side}</td>
                  <td className="py-4">{row.type}</td>
                  <td className="px-2 py-4 whitespace-nowrap">{row.price}</td>
                  <td className="px-2 py-4 whitespace-nowrap">{row.size}</td>
                  {includeStatus ? <td className="py-4">{row.status}</td> : null}
                  {includeStatus ? <td className="py-3 text-right"><TxLink hash={row.commitTxHash} /></td> : null}
                  {includeStatus ? <td className="py-3 text-right"><TxLink hash={row.revealTxHash} /></td> : null}
                  {!includeStatus ? (
                    <td className="py-4">
                      <OpenOrderStatus secondsToExpiry={secondsToExpiry} />
                    </td>
                  ) : null}
                  {!includeStatus ? (
                    <td className="py-3 text-right">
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
                  ) : null}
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

function TradeHistoryView({ rows }: { rows: TradeRow[] }) {
  if (rows.length === 0) return <EmptyState label="transaction history" />

  return (
    <div className="space-y-3">
      <p className="text-xs text-content-secondary sm:hidden">Swipe horizontally to view all columns.</p>
      <div
        className="max-w-full overflow-x-auto overscroll-x-contain pb-2 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96] [scrollbar-gutter:stable]"
        role="region"
        aria-label="Transaction history table"
        tabIndex={0}
      >
        <table className="w-full min-w-[680px] text-left sm:min-w-[740px]">
          <thead className="text-xs uppercase text-content-secondary">
            <tr className="border-b border-brand-border/20">
              <th className="py-3 pr-2 font-medium whitespace-nowrap">Time</th>
              <th className="px-2 py-3 font-medium whitespace-nowrap">Market</th>
              <th className="px-2 py-3 font-medium whitespace-nowrap">Action</th>
              <th className="px-2 py-3 font-medium whitespace-nowrap">Price</th>
              <th className="px-2 py-3 font-medium whitespace-nowrap" title="Contract notional value in USDG">Size</th>
              <th className="px-2 py-3 font-medium whitespace-nowrap">Result</th>
              <th className="min-w-[2.5rem] py-3 pl-2 text-right font-medium whitespace-nowrap">Tx</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/10 text-sm text-content-primary">
            {rows.map((row) => (
              <tr key={`${row.time}-${row.side}-${row.txHash ?? 'no-tx'}`}>
                <td className="py-4 pr-2 whitespace-nowrap">{row.time}</td>
                <td className="px-2 py-4 font-semibold whitespace-nowrap">{row.market}</td>
                <td className="px-2 py-4 whitespace-nowrap">{row.side}</td>
                <td className="px-2 py-4 whitespace-nowrap">{row.price}</td>
                <td className="px-2 py-4 whitespace-nowrap">{row.size}</td>
                <td className="px-2 py-4 whitespace-nowrap">{row.pnl ?? '--'}</td>
                <td className="py-3 pl-2 text-right whitespace-nowrap"><TxLink hash={row.txHash} /></td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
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
          className={LIGHT_ORANGE_ACTION_BUTTON_CLASS}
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
  cleanupOrderId,
  cleanupError,
  onCleanupExpiredOrder,
}: PerpsAccountPanelProps & {
  activeTab: PerpsAccountTab
  fadRisk?: PositionFadRisk
  onManageProtection?: () => void
  nowSeconds: number
  cleanupOrderId?: bigint
  cleanupError?: string
  onCleanupExpiredOrder?: (orderId: bigint) => void
}) {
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
  const liveOpenOrders = pendingOrders?.map((order) => ({
    orderId: order.orderId,
    market: 'plDXY Perp',
    side: perpsSideLabel(order.side),
    type: order.isReduceOnly ? 'Reduce' : 'Open',
    price: order.acceptablePrice === 0n ? 'Market' : formatDisplayDxyPrice(order.acceptablePrice),
    size: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(order.estimatedNotionalAssets)} />,
    status: `Status ${order.status.toString()}`,
    expiryTime: order.expiryTime,
  }))
  const liveOrderHistory = orderHistory?.map((order) => ({
    orderId: order.orderId,
    time: order.time,
    market: order.market,
    side: order.side,
    type: order.type,
    price: order.price,
    size: order.size === '--' || order.size === 'Not executed' ? order.size : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={order.size} />,
    status: order.status,
    commitTxHash: order.commitTxHash,
    revealTxHash: order.revealTxHash,
  }))
  const liveTradeHistory = tradeHistory?.map((trade) => ({
    time: trade.time,
    market: trade.market,
    side: trade.side,
    price: trade.price,
    size: trade.size === '--' ? '--' : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={trade.size} />,
    pnl: trade.pnl === undefined ? undefined : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={trade.pnl} />,
    txHash: trade.txHash,
  }))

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
  if (activeTab === 'orderHistory') {
    if (orderHistoryError ?? historyError) return <ErrorState message="Could not load order history. Check the backend history API and perps indexer." />
    if (isOrderHistoryLoading ?? isHistoryLoading) return <LoadingState label="order history" />
    return <OrdersView rows={liveOrderHistory ?? ORDER_HISTORY} includeStatus />
  }
  if (tradeHistoryError ?? historyError) return <ErrorState message="Could not load transaction history. Check the backend history API and perps indexer." />
  if (isTradeHistoryLoading ?? isHistoryLoading) return <LoadingState label="transaction history" />
  return <TradeHistoryView rows={liveTradeHistory ?? TRADE_HISTORY} />
}

export function PerpsAccountPanel(props: PerpsAccountPanelProps) {
  const { isAaManifestConfigured } = usePerpsIdentity()
  const { onActiveTabChange } = props
  const [activeTab, setActiveTab] = useState<PerpsAccountTab>(props.initialTab ?? 'position')
  const onActiveTabChangeRef = useRef(onActiveTabChange)
  const [nowSeconds, setNowSeconds] = useState(() => Math.floor(Date.now() / 1000))
  const [cleanupOrderId, setCleanupOrderId] = useState<bigint | undefined>()
  const [cleanupError, setCleanupError] = useState<string | undefined>()
  const { cleanupExpiredOrder } = usePerpsTrading()

  useEffect(() => {
    onActiveTabChangeRef.current = onActiveTabChange
  }, [onActiveTabChange])

  useEffect(() => {
    onActiveTabChangeRef.current?.(activeTab)
  }, [activeTab])

  useEffect(() => {
    if (!props.pendingOrders?.length) return undefined
    const interval = window.setInterval(() => {
      setNowSeconds(Math.floor(Date.now() / 1000))
    }, 1_000)

    return () => {
      window.clearInterval(interval)
    }
  }, [props.pendingOrders?.length])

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

  return (
    <section className="bg-surface-panel border border-brand-border/30 overflow-visible">
      <div className="border-b border-brand-border/20 px-2 pt-2 sm:px-4 sm:pt-4">
        <div className={props.protectionContent !== undefined ? 'flex gap-x-1 overflow-x-auto [scrollbar-width:none] [&::-webkit-scrollbar]:hidden' : 'grid grid-cols-2 gap-x-1 sm:flex sm:overflow-x-auto'}>
          {ACCOUNT_TABS.filter(tab => tab.id !== 'protections' || props.protectionContent !== undefined).map((tab) => (
            <button
              key={tab.id}
              type="button"
              aria-pressed={activeTab === tab.id}
              className={`min-w-0 shrink-0 whitespace-nowrap px-3 py-2.5 text-xs font-semibold leading-5 transition-colors hover:underline hover:underline-offset-4 focus-visible:underline focus-visible:underline-offset-4 sm:px-4 sm:py-3 sm:text-sm ${
                activeTab === tab.id
                  ? 'border-b-2 border-[#FFAB96] text-[#FFAB96]'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
              onClick={() => {
                setActiveTab(tab.id)
              }}
            >
              <span className="inline-flex items-center gap-1.5">
                <span>{tab.label}</span>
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

      <div className="panel-padding-x py-3 sm:py-4">
        {activeTab === 'protections' ? props.protectionContent : <AccountTabContent
          activeTab={activeTab}
          fadRisk={fadRisk}
          nowSeconds={nowSeconds}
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
            setActiveTab('protections')
          } : undefined}
        />}
      </div>
    </section>
  )
}
