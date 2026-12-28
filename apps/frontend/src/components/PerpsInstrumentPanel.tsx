import { PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import {
  useEffect,
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type FocusEventHandler,
  type MouseEventHandler,
  type ReactNode,
  type RefObject,
} from 'react'
import { DOCS_LINKS } from '../config/docs'
import type { PerpsOracleFreshness } from '../utils/perps'
import type { PerpsDirectionalLimitSide } from '../utils/perpsDirectionalLimit'
import { DocsLink, INFO_TOOLTIP_PANEL_CLASS_NAME, INFO_TOOLTIP_TRIGGER_CLASS_NAME, TokenAmount, Tooltip, type TooltipDocsLink } from './ui'

export interface PerpsDirectionalLimitDetails {
  usagePercent?: number
  side?: PerpsDirectionalLimitSide
  totalExposure?: ReactNode
  netExposure?: ReactNode
  limit?: ReactNode
  isLoading?: boolean
}

interface PerpsInstrumentStatBase {
  label: string
  value?: ReactNode
  values?: {
    label: string
    value: ReactNode
    tone?: 'default' | 'positive' | 'negative'
  }[]
  tone?: 'default' | 'positive' | 'negative'
  freshness?: PerpsOracleFreshness
  freshnessTooltip?: string
  hoverDetails?: ReactNode
  hoverDetailsLabel?: string
  hoverDetailsType?: 'price' | 'pool-liquidity'
  directionalLimit?: PerpsDirectionalLimitDetails
}

export type PerpsInstrumentStat = PerpsInstrumentStatBase & (
  | {
      tooltip?: undefined
      tooltipDocsLink?: never
      tooltipClassName?: never
      tooltipPosition?: never
    }
  | {
      tooltip: ReactNode
      tooltipDocsLink: TooltipDocsLink
      tooltipClassName?: string
      tooltipPosition?: 'top' | 'bottom' | 'left' | 'right'
    }
)

export interface PerpsInstrumentPanelProps {
  name?: string
  description?: string
  stats?: PerpsInstrumentStat[]
  priceDetailsExpanded?: boolean
  poolLiquidityDetailsExpanded?: boolean
  directionalLimitDetailsExpanded?: boolean
  poolCapacity?: {
    long?: string
    short?: string
    isLoading?: boolean
  }
}

const DEFAULT_STATS: PerpsInstrumentStat[] = [
  { label: 'PLXY Perp price', value: '1.0091', freshness: 'fresh' },
  { label: '24h change', value: '-0.16%', tone: 'negative' },
  { label: '24h volume', value: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="2.4M" /> },
  {
    label: 'Directional limit used',
    directionalLimit: {
      usagePercent: 87,
      side: 'long',
      totalExposure: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="8.36M" />,
      netExposure: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="3.07M" />,
      limit: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="3.53M" />,
    },
  },
  { label: 'Free pool liquidity', value: <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount="6.3M" /> },
  { label: 'Cost of carry', value: '5.24%' },
]

function statToneClass(tone: PerpsInstrumentStat['tone']): string {
  if (tone === 'positive') return 'text-positive'
  if (tone === 'negative') return 'text-brand-orange'
  return 'text-content-primary'
}

function freshnessToneClass(freshness: NonNullable<PerpsInstrumentStat['freshness']>): string {
  if (freshness === 'fresh') return 'text-positive'
  if (freshness === 'market-closed') return 'text-warning'
  if (freshness === 'stale') return 'text-brand-orange'
  return 'text-[#FFAB96]'
}

function FreshnessIndicator({ stat }: { stat: PerpsInstrumentStat }) {
  if (!stat.freshness) return null

  return (
    <Tooltip title={`Oracle ${stat.freshness}`} content={stat.freshnessTooltip ?? `Oracle ${stat.freshness}`} position="bottom">
      <span
        className={`h-2 w-2 shrink-0 rounded-full bg-current ${freshnessToneClass(stat.freshness)}`}
        role="img"
        aria-label={`Oracle ${stat.freshness}`}
        tabIndex={0}
      />
    </Tooltip>
  )
}

function StatValueContent({ stat }: { stat: PerpsInstrumentStat }) {
  return (
    <>
      <FreshnessIndicator stat={stat} />
      <span className="min-w-0 max-w-full">{stat.value}</span>
    </>
  )
}

function StatValue({ stat }: { stat: PerpsInstrumentStat }) {
  if (stat.values) {
    return (
      <dd className="mt-1.5 flex flex-wrap gap-x-3 gap-y-1 sm:mt-2 sm:gap-x-4">
        {stat.values.map((item) => (
          <span key={item.label} className="min-w-0">
            <span className={`text-lg font-semibold sm:text-xl ${statToneClass(item.tone)}`}>{item.value}</span>
          </span>
        ))}
      </dd>
    )
  }

  return (
    <dd className={`mt-1.5 flex min-w-0 items-center gap-1.5 text-lg font-semibold sm:mt-2 sm:gap-2 sm:text-xl 2xl:text-2xl ${statToneClass(stat.tone)}`}>
      <StatValueContent stat={stat} />
    </dd>
  )
}

function InstrumentStatLabel({ stat }: { stat: PerpsInstrumentStat }) {
  return (
    <dt className="flex min-w-0 items-center gap-1 text-[10px] font-medium leading-4 text-content-secondary min-[400px]:text-[11px] sm:gap-1.5 sm:text-xs">
      <span className="min-w-0 break-words sm:truncate" title={stat.label}>{stat.label}</span>
      {stat.tooltip ? (
        <Tooltip
          title={stat.label}
          content={stat.tooltip}
          position={stat.tooltipPosition ?? 'bottom'}
          className={stat.tooltipClassName ?? INFO_TOOLTIP_PANEL_CLASS_NAME}
          docsLink={stat.tooltipDocsLink}
        >
          <span
            className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}
            role="img"
            aria-label={`${stat.label} details`}
            tabIndex={0}
          >
            i
          </span>
        </Tooltip>
      ) : null}
    </dt>
  )
}

function InstrumentStat({ stat }: { stat: PerpsInstrumentStat }) {
  return (
    <div className="min-w-0" data-perps-instrument-stat>
      <InstrumentStatLabel stat={stat} />
      <StatValue stat={stat} />
    </div>
  )
}

interface InstrumentDetailsOverlayProps {
  id: string
  label: string
  isExpanded: boolean
  interactive?: boolean
  compact?: boolean
  anchorRef?: RefObject<HTMLDivElement | null>
  overlayRef?: RefObject<HTMLDivElement | null>
  onMouseEnter?: MouseEventHandler<HTMLDivElement>
  onMouseLeave?: MouseEventHandler<HTMLDivElement>
  onFocusCapture?: FocusEventHandler<HTMLDivElement>
  onBlurCapture?: FocusEventHandler<HTMLDivElement>
  children: ReactNode
}

function InstrumentDetailsOverlay({
  id,
  label,
  isExpanded,
  interactive = false,
  compact = false,
  anchorRef,
  overlayRef,
  onMouseEnter,
  onMouseLeave,
  onFocusCapture,
  onBlurCapture,
  children,
}: InstrumentDetailsOverlayProps) {
  const localOverlayRef = useRef<HTMLDivElement>(null)
  const resolvedOverlayRef = overlayRef ?? localOverlayRef
  const [anchorLeft, setAnchorLeft] = useState<number>()

  useLayoutEffect(() => {
    if (!compact || !isExpanded || !anchorRef?.current || !resolvedOverlayRef.current) return
    const anchor = anchorRef.current
    const overlay = resolvedOverlayRef.current
    const parent = overlay.offsetParent
    if (!(parent instanceof HTMLElement)) return

    const updatePosition = () => {
      const anchorBounds = anchor.getBoundingClientRect()
      const parentBounds = parent.getBoundingClientRect()
      const overlayWidth = overlay.getBoundingClientRect().width
      const viewportWidth = document.documentElement.clientWidth || window.innerWidth
      const centeredLeft = anchorBounds.left + anchorBounds.width / 2 - overlayWidth / 2
      const viewportLeft = Math.max(12, Math.min(centeredLeft, viewportWidth - overlayWidth - 12))
      const left = viewportLeft - parentBounds.left - parent.clientLeft + parent.scrollLeft
      setAnchorLeft((previous) => previous !== undefined && Math.abs(previous - left) < 0.5 ? previous : left)
    }

    updatePosition()
    const observer = new ResizeObserver(updatePosition)
    observer.observe(anchor)
    observer.observe(overlay)
    observer.observe(parent)
    window.addEventListener('resize', updatePosition)
    window.addEventListener('scroll', updatePosition, true)
    return () => {
      observer.disconnect()
      window.removeEventListener('resize', updatePosition)
      window.removeEventListener('scroll', updatePosition, true)
    }
  }, [anchorRef, compact, isExpanded, resolvedOverlayRef])

  return (
    <div
      ref={resolvedOverlayRef}
      style={anchorRef && anchorLeft !== undefined ? { left: anchorLeft } : undefined}
      className={`${interactive && isExpanded ? 'pointer-events-auto' : 'pointer-events-none'} absolute ${compact ? `w-[calc(100%+2px)] max-w-[min(42rem,calc(100vw-1.5rem))] border ${anchorRef ? 'left-0' : 'left-1/2 -translate-x-1/2'}` : '-inset-x-px border-x border-b'} top-full z-20 grid min-w-0 overflow-hidden bg-surface-panel panel-padding-x transition-[grid-template-rows,opacity,transform,box-shadow,border-color,padding-bottom] duration-200 ease-out motion-reduce:transform-none motion-reduce:transition-none ${
        isExpanded
          ? 'grid-rows-[1fr] translate-y-0 border-brand-border/30 pb-3 opacity-100 shadow-[0_20px_32px_-16px_rgba(0,0,0,0.8)] sm:pb-4'
          : 'grid-rows-[0fr] -translate-y-1 border-transparent pb-0 opacity-0 shadow-none'
      }`}
      onMouseEnter={onMouseEnter}
      onMouseLeave={onMouseLeave}
      onFocusCapture={onFocusCapture}
      onBlurCapture={onBlurCapture}
    >
      <dt className="sr-only">{label}</dt>
      <dd
        id={id}
        aria-hidden={!isExpanded}
        inert={!isExpanded}
        className="min-h-0 overflow-hidden"
      >
        <div className="pt-3">{children}</div>
      </dd>
    </div>
  )
}

const HOVER_DETAILS_CLOSE_DELAY_MS = 250

function HoverDetailsStat({
  stat,
  forceExpanded = false,
  isSuppressed = false,
  onActivate,
}: {
  stat: PerpsInstrumentStat
  forceExpanded?: boolean
  isSuppressed?: boolean
  onActivate: () => void
}) {
  const detailsId = useId()
  const metricRef = useRef<HTMLDivElement>(null)
  const overlayRef = useRef<HTMLDivElement>(null)
  const closeTimerRef = useRef<number | undefined>(undefined)
  const isPointerInsideRef = useRef(false)
  const isFocusInsideRef = useRef(false)
  const [isInteracting, setIsInteracting] = useState(false)
  const [isPinned, setIsPinned] = useState(false)

  const clearCloseTimer = () => {
    if (closeTimerRef.current === undefined) return
    window.clearTimeout(closeTimerRef.current)
    closeTimerRef.current = undefined
  }

  const openFromPointer = () => {
    onActivate()
    isPointerInsideRef.current = true
    clearCloseTimer()
    setIsInteracting(true)
  }

  const openFromFocus = () => {
    onActivate()
    isFocusInsideRef.current = true
    clearCloseTimer()
    setIsInteracting(true)
  }

  const scheduleClose = () => {
    clearCloseTimer()
    closeTimerRef.current = window.setTimeout(() => {
      if (!isPointerInsideRef.current && !isFocusInsideRef.current) {
        setIsInteracting(false)
      }
    }, HOVER_DETAILS_CLOSE_DELAY_MS)
  }

  const leaveFromPointer = () => {
    isPointerInsideRef.current = false
    scheduleClose()
  }

  const leaveFromFocus = () => {
    isFocusInsideRef.current = false
    scheduleClose()
  }

  useEffect(() => () => {
    clearCloseTimer()
  }, [])

  useEffect(() => {
    if (!isPinned) return undefined

    const closeOnOutsideInteraction = (event: PointerEvent | FocusEvent) => {
      const target = event.target
      if (!(target instanceof Node)) return
      if (metricRef.current?.contains(target) || overlayRef.current?.contains(target)) return

      isPointerInsideRef.current = false
      isFocusInsideRef.current = false
      clearCloseTimer()
      setIsInteracting(false)
      setIsPinned(false)
    }

    document.addEventListener('pointerdown', closeOnOutsideInteraction)
    document.addEventListener('focusin', closeOnOutsideInteraction)
    return () => {
      document.removeEventListener('pointerdown', closeOnOutsideInteraction)
      document.removeEventListener('focusin', closeOnOutsideInteraction)
    }
  }, [isPinned])

  if (!stat.hoverDetails) return <InstrumentStat stat={stat} />

  const isExpanded = !isSuppressed && (forceExpanded || isPinned || isInteracting)
  const detailsLabel = stat.hoverDetailsLabel ?? `${stat.label} basket components`

  return (
    <>
      <div ref={metricRef} className="min-w-0" data-perps-instrument-stat>
        <InstrumentStatLabel stat={stat} />
        <dd className={`mt-1.5 flex min-w-0 items-center gap-1.5 text-lg font-semibold sm:mt-2 sm:gap-2 sm:text-xl 2xl:text-2xl ${statToneClass(stat.tone)}`}>
          <FreshnessIndicator stat={stat} />
          <button
            type="button"
            className="min-w-0 max-w-full text-left"
            aria-label={detailsLabel}
            aria-controls={detailsId}
            aria-expanded={isExpanded}
            onMouseEnter={openFromPointer}
            onMouseLeave={leaveFromPointer}
            onFocus={openFromFocus}
            onBlur={leaveFromFocus}
            onClick={() => { setIsPinned((value) => !value) }}
          >
            <span className="min-w-0 max-w-full">{stat.value}</span>
          </button>
        </dd>
      </div>

      <InstrumentDetailsOverlay
        id={detailsId}
        label={detailsLabel}
        isExpanded={isExpanded}
        interactive
        compact={stat.hoverDetailsType === 'pool-liquidity'}
        anchorRef={stat.hoverDetailsType === 'pool-liquidity' ? metricRef : undefined}
        overlayRef={overlayRef}
        onMouseEnter={openFromPointer}
        onMouseLeave={leaveFromPointer}
        onFocusCapture={openFromFocus}
        onBlurCapture={leaveFromFocus}
      >
        {stat.hoverDetails}
      </InstrumentDetailsOverlay>
    </>
  )
}

function directionalBadgeClass(side: PerpsDirectionalLimitSide | undefined): string {
  if (side === 'long') return 'border-positive/40 bg-positive/10 text-positive'
  if (side === 'short') return 'border-brand-orange/40 bg-brand-orange/10 text-brand-peach'
  return 'border-brand-border/30 bg-app-bg/30 text-content-secondary'
}

function directionalBadgeLabel(
  side: PerpsDirectionalLimitSide | undefined,
  isLoading: boolean
): string {
  if (isLoading) return 'CHECKING'
  if (side === 'long') return 'LONG-HEAVY'
  if (side === 'short') return 'SHORT-HEAVY'
  if (side === 'balanced') return 'BALANCED'
  return 'UNAVAILABLE'
}

function directionalBarClass(usagePercent: number | undefined): string {
  if (usagePercent !== undefined && usagePercent >= 100) return 'bg-brand-orange'
  if (usagePercent !== undefined && usagePercent >= 70) return 'bg-warning'
  return 'bg-positive'
}

function totalExposureLabel(side: PerpsDirectionalLimitSide | undefined): string {
  if (side === 'long') return 'Total LONG exposure'
  if (side === 'short') return 'Total SHORT exposure'
  if (side === 'balanced') return 'Exposure per side'
  return 'Total exposure'
}

function directionalConstraintText(
  details: PerpsDirectionalLimitDetails,
  displayUsagePercent: number | undefined
): string | undefined {
  if (
    details.isLoading ||
    displayUsagePercent === undefined ||
    displayUsagePercent < 100 ||
    details.side === undefined ||
    details.side === 'balanced'
  ) return undefined

  const heavySide = details.side.toUpperCase()
  const rebalancingSide = details.side === 'long' ? 'SHORT' : 'LONG'
  return `New ${heavySide}s are unavailable. ${rebalancingSide}s reduce imbalance but still require payout backing.`
}

function DirectionalLimitStat({
  stat,
  poolCapacity,
  forceExpanded = false,
  isSuppressed = false,
  onActivate,
}: {
  stat: PerpsInstrumentStat
  poolCapacity?: PerpsInstrumentPanelProps['poolCapacity']
  forceExpanded?: boolean
  isSuppressed?: boolean
  onActivate: () => void
}) {
  const details = stat.directionalLimit
  const detailsId = useId()
  const metricRef = useRef<HTMLDivElement>(null)
  const closeTimerRef = useRef<number | undefined>(undefined)
  const isPointerInsideRef = useRef(false)
  const isFocusInsideRef = useRef(false)
  const [isInteracting, setIsInteracting] = useState(false)

  const clearCloseTimer = () => {
    if (closeTimerRef.current === undefined) return
    window.clearTimeout(closeTimerRef.current)
    closeTimerRef.current = undefined
  }

  const openFromPointer = () => {
    onActivate()
    isPointerInsideRef.current = true
    clearCloseTimer()
    setIsInteracting(true)
  }

  const openFromFocus = () => {
    onActivate()
    isFocusInsideRef.current = true
    clearCloseTimer()
    setIsInteracting(true)
  }

  const scheduleClose = () => {
    clearCloseTimer()
    closeTimerRef.current = window.setTimeout(() => {
      if (!isPointerInsideRef.current && !isFocusInsideRef.current) {
        setIsInteracting(false)
      }
    }, HOVER_DETAILS_CLOSE_DELAY_MS)
  }

  const leaveFromPointer = () => {
    isPointerInsideRef.current = false
    scheduleClose()
  }

  const leaveFromFocus = () => {
    isFocusInsideRef.current = false
    scheduleClose()
  }

  useEffect(() => () => {
    clearCloseTimer()
  }, [])

  if (!details) return null

  const hasUsage = details.usagePercent !== undefined && Number.isFinite(details.usagePercent)
  const displayUsagePercent = hasUsage ? Math.max(0, Math.round(details.usagePercent ?? 0)) : undefined
  const progressPercent = hasUsage ? Math.min(100, Math.max(0, details.usagePercent ?? 0)) : 0
  const isExpanded = !isSuppressed && (forceExpanded || isInteracting)
  const totalSideLabel = totalExposureLabel(details.side)
  const sideLabel = details.side === 'balanced' ? 'Net exposure' : `Net ${details.side?.toUpperCase() ?? ''} exposure`
  const valueLabel = details.isLoading
    ? '...'
    : displayUsagePercent === undefined
      ? '--'
      : `${displayUsagePercent.toString()}%`
  const usedLabel = `${valueLabel} used`
  const remainingLabel = displayUsagePercent === undefined
    ? 'Remaining unavailable'
    : `${Math.max(0, 100 - displayUsagePercent).toString()}% remaining`
  const constraintText = directionalConstraintText(details, displayUsagePercent)

  return (
    <>
      <div
        ref={metricRef}
        className="min-w-0"
        data-perps-instrument-stat
        onMouseEnter={openFromPointer}
        onMouseLeave={leaveFromPointer}
      >
        <dt className="text-[10px] font-medium leading-4 text-content-secondary min-[400px]:text-[11px] sm:text-xs">{stat.label}</dt>
        <dd>
          <button
            type="button"
            className="mt-1.5 flex min-w-0 max-w-full flex-wrap items-center gap-1 text-left sm:mt-2 sm:gap-2"
            aria-label={`${stat.label} details`}
            aria-controls={detailsId}
            aria-expanded={isExpanded}
            onFocus={openFromFocus}
            onBlur={leaveFromFocus}
          >
            <span className={`text-lg font-semibold sm:text-xl 2xl:text-2xl ${
              displayUsagePercent !== undefined && displayUsagePercent >= 100
                ? 'text-brand-orange'
                : 'text-content-primary'
            }`}>
              {valueLabel}
            </span>
            <span
              className={`inline-flex shrink-0 items-center justify-center whitespace-nowrap border px-1 py-0.5 font-mono text-[10px] font-semibold leading-none sm:px-1.5 sm:text-xs ${directionalBadgeClass(details.side)}`}
            >
              {directionalBadgeLabel(details.side, details.isLoading ?? false)}
            </span>
          </button>
        </dd>
      </div>

      <InstrumentDetailsOverlay
        id={detailsId}
        label={`${stat.label} details`}
        isExpanded={isExpanded}
        interactive
        compact
        anchorRef={metricRef}
        onMouseEnter={openFromPointer}
        onMouseLeave={leaveFromPointer}
        onFocusCapture={openFromFocus}
        onBlurCapture={leaveFromFocus}
      >
        <div className="@container" data-perps-directional-details>
          <div className="flex items-center justify-between gap-3 text-[11px] leading-4">
            <span className="font-medium text-content-primary">{usedLabel}</span>
            <span className="text-content-secondary">{remainingLabel}</span>
          </div>
          <div
            className="mt-2 h-1.5 overflow-hidden bg-app-bg/70"
            role="img"
            aria-label={displayUsagePercent === undefined
              ? 'Directional limit usage unavailable'
              : `${usedLabel}; ${remainingLabel}`}
          >
            <div
              className={`h-full transition-[width] duration-200 motion-reduce:transition-none ${directionalBarClass(details.usagePercent)}`}
              style={{ width: `${progressPercent.toString()}%` }}
            />
          </div>

          <div className={`mt-4 grid min-w-0 gap-4 ${poolCapacity ? '@min-[30rem]:grid-cols-2 @min-[30rem]:gap-6' : ''}`}>
            <div className="min-w-0">
              <h3 className="text-[11px] font-medium text-content-secondary">Directional exposure</h3>
              <dl className="mt-2 space-y-2 text-xs">
                <div className="flex min-w-0 items-baseline justify-between gap-3">
                  <dt className="text-content-secondary">{totalSideLabel}</dt>
                  <dd className="shrink-0 font-medium tabular-nums text-content-primary">{details.totalExposure ?? '--'}</dd>
                </div>
                <div className="flex min-w-0 items-baseline justify-between gap-3">
                  <dt className="text-content-secondary">{sideLabel}</dt>
                  <dd className="shrink-0 font-medium tabular-nums text-content-primary">{details.netExposure ?? '--'}</dd>
                </div>
                <div className="flex min-w-0 items-baseline justify-between gap-3">
                  <dt className="text-content-secondary">Directional limit</dt>
                  <dd className="shrink-0 font-medium tabular-nums text-content-primary">{details.limit ?? '--'}</dd>
                </div>
              </dl>
            </div>

            {poolCapacity ? <PoolCapacityDetails capacity={poolCapacity} /> : null}
          </div>

          {constraintText ? (
            <p className="mt-3 text-xs leading-5 text-content-secondary">{constraintText}</p>
          ) : null}

          <div className="mt-4 flex flex-wrap items-start justify-between gap-2 border-t border-brand-border/20 pt-3 text-[11px] leading-4 text-content-secondary">
            <p className="min-w-0 grow basis-48">
              {poolCapacity
                ? 'Capacity at the latest mark, before VPI and fees. Your Max may be lower.'
                : 'Position imbalance affects VPI. Payout backing also limits new positions.'}
            </p>
            <DocsLink
              href={DOCS_LINKS.virtualPriceImpact.href}
              title={DOCS_LINKS.virtualPriceImpact.title}
              className="shrink-0"
            >
              {DOCS_LINKS.virtualPriceImpact.title}
            </DocsLink>
          </div>
        </div>
      </InstrumentDetailsOverlay>
    </>
  )
}

function DxyInstrumentMark() {
  return (
    <div
      className="flex h-10 w-10 shrink-0 items-center justify-center border border-brand-border/50 bg-app-bg sm:h-12 sm:w-12"
      aria-hidden="true"
    >
      <div className="relative flex h-3.5 w-3.5 items-center justify-center bg-[#FFAB96] sm:h-4 sm:w-4">
        <div className="h-2.5 w-2.5 rounded-full bg-app-bg sm:h-3 sm:w-3" />
      </div>
    </div>
  )
}

function PoolCapacityDetails({ capacity }: { capacity: NonNullable<PerpsInstrumentPanelProps['poolCapacity']> }) {
  const headingId = useId()

  return (
    <div
      role="group"
      aria-labelledby={headingId}
      className="min-w-0 border-t border-brand-border/20 pt-3 @min-[30rem]:border-l @min-[30rem]:border-t-0 @min-[30rem]:pl-6 @min-[30rem]:pt-0"
      data-perps-pool-capacity
    >
      <h3 id={headingId} className="text-[11px] font-medium text-content-secondary">Estimated pool capacity</h3>
      <dl className="mt-2 space-y-2 text-xs">
        {(['long', 'short'] as const).map((side) => {
          const label = side === 'long' ? 'Long capacity' : 'Short capacity'
          const amount = capacity[side]
          return (
            <div key={side} className="flex min-w-0 items-baseline justify-between gap-3" data-perps-pool-capacity-side={side}>
              <dt className="inline-flex items-center gap-2 text-content-secondary">
                <span className={`h-1.5 w-1.5 shrink-0 ${side === 'long' ? 'bg-positive' : 'bg-brand-orange'}`} aria-hidden="true" />
                {label}
              </dt>
              <dd className="min-w-0 text-right font-medium tabular-nums text-content-primary">
                {amount !== undefined ? <TokenAmount token="PLXY" amount={amount} wrap /> : (
                  <span aria-label={capacity.isLoading ? `Loading ${label.toLowerCase()}` : `${label} unavailable`}>
                    {capacity.isLoading ? '...' : '--'}
                  </span>
                )}
              </dd>
            </div>
          )
        })}
      </dl>
    </div>
  )
}

export function PerpsInstrumentPanel({
  name = 'PLXY Perp',
  description = 'Dollar Index Perpetual',
  stats = DEFAULT_STATS,
  priceDetailsExpanded = false,
  poolLiquidityDetailsExpanded = false,
  directionalLimitDetailsExpanded = false,
  poolCapacity,
}: PerpsInstrumentPanelProps) {
  const [activeDetails, setActiveDetails] = useState<'price' | 'pool-liquidity' | 'directional' | undefined>(undefined)
  const hasDirectionalLimit = stats.some((stat) => stat.directionalLimit !== undefined)

  return (
    <section className="relative z-10 overflow-visible border border-brand-border/30 bg-surface-panel">
      <div className={`flex flex-col gap-3 panel-padding-x py-3 sm:gap-4 sm:py-4 lg:flex-row ${
        hasDirectionalLimit ? 'lg:items-start' : 'lg:items-center'
      }`}>
        <div className="flex min-w-0 shrink-0 items-center gap-2.5 sm:min-w-[200px] sm:gap-3">
          <DxyInstrumentMark />
          <div className="min-w-0">
            <h2 className="text-lg font-semibold text-content-primary sm:text-2xl">{name}</h2>
            <p className="mt-0.5 text-xs text-content-secondary sm:mt-1 sm:text-sm">{description}</p>
          </div>
        </div>

        <div className="hidden h-14 w-px shrink-0 bg-brand-border/25 lg:block" />

        <div className="@container min-w-0 flex-1">
          <dl className="grid grid-cols-2 gap-x-3 gap-y-3 @min-[22rem]:grid-cols-3 @min-[52rem]:grid-cols-[repeat(3,minmax(0,1fr))_minmax(11rem,1.5fr)_repeat(2,minmax(0,1fr))] sm:gap-4" data-perps-instrument-metrics>
            {stats.map((stat) => {
              if (stat.directionalLimit) {
                return (
                  <DirectionalLimitStat
                    key={stat.label}
                    stat={stat}
                    poolCapacity={poolCapacity}
                    forceExpanded={directionalLimitDetailsExpanded}
                    isSuppressed={activeDetails !== undefined && activeDetails !== 'directional'}
                    onActivate={() => { setActiveDetails('directional') }}
                  />
                )
              }

              if (stat.hoverDetails) {
                const detailsType = stat.hoverDetailsType ?? 'price'
                return (
                  <HoverDetailsStat
                    key={stat.label}
                    stat={stat}
                    forceExpanded={detailsType === 'pool-liquidity'
                      ? poolLiquidityDetailsExpanded
                      : priceDetailsExpanded}
                    isSuppressed={activeDetails !== undefined && activeDetails !== detailsType}
                    onActivate={() => { setActiveDetails(detailsType) }}
                  />
                )
              }

              return <InstrumentStat key={stat.label} stat={stat} />
            })}
          </dl>
        </div>
      </div>
    </section>
  )
}
