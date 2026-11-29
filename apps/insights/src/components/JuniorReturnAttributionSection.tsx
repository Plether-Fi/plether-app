import { useId, useLayoutEffect, useRef, useState } from 'react'
import { InsightsApiError } from '../api/client'
import type { LiquidityAttributionResponse } from '../api/liquidity'
import {
  buildJuniorReturnBreakdown,
  juniorReturnPeriod,
} from '../utils/juniorReturnAttribution'
import { StatusPill } from './StatusPill'
import { ErrorState, LoadingState, Panel } from './ui'

export interface JuniorReturnAttributionSectionProps {
  data: LiquidityAttributionResponse | undefined
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

function formatSigned(value: number, digits = 3): string {
  return new Intl.NumberFormat('en-US', {
    minimumFractionDigits: digits,
    maximumFractionDigits: digits,
    signDisplay: 'exceptZero',
  }).format(value)
}

function formatSignedUsdg(raw: string | null): string {
  if (raw === null) return 'Unavailable'
  const num = Number(raw) / 1e6
  if (!Number.isFinite(num)) return 'Unavailable'
  return `${new Intl.NumberFormat('en-US', {
    minimumFractionDigits: 2,
    maximumFractionDigits: 2,
    signDisplay: 'exceptZero',
  }).format(num)} USDG`
}

export function JuniorReturnAttributionSection({
  data,
  isLoading,
  isError,
  error,
  onRetry,
}: JuniorReturnAttributionSectionProps) {
  const headingId = useId()
  const tooltipId = useId()
  const [activeId, setActiveId] = useState<string | null>(null)
  const viewportRef = useRef<HTMLDivElement>(null)
  const [availableWidth, setAvailableWidth] = useState(0)

  const awaitingDeploy = error instanceof InsightsApiError && error.status === 404

  const period = juniorReturnPeriod(data)
  const breakdown = buildJuniorReturnBreakdown(period, data?.junior.returnAttribution)
  const bars = breakdown?.bars ?? null
  const hasBars = Boolean(bars)
  const selected = bars?.find((bar) => bar.id === activeId) ?? null
  const width = Math.max(760, (bars?.length ?? 9) * 78 + 68, Math.floor(availableWidth))

  useLayoutEffect(() => {
    const viewport = viewportRef.current
    if (!hasBars || !viewport) return
    const measure = () => {
      setAvailableWidth(viewport.getBoundingClientRect().width)
    }
    measure()
    const observer =
      typeof ResizeObserver === 'undefined' ? undefined : new ResizeObserver(measure)
    observer?.observe(viewport)
    window.addEventListener('resize', measure)
    return () => {
      observer?.disconnect()
      window.removeEventListener('resize', measure)
    }
  }, [hasBars])

  if (awaitingDeploy || (!isLoading && !isError && !data)) return null

  const left = 72
  const right = width - 20
  const top = 44
  const bottom = 276
  const low = Math.min(0, ...(bars?.flatMap((bar) => [bar.start, bar.end]) ?? []))
  const high = Math.max(0, ...(bars?.flatMap((bar) => [bar.start, bar.end]) ?? []))
  const span = Math.max(high - low, 0.01)
  const minimum = low < 0 ? low - span * 0.08 : 0
  const maximum = high + span * 0.18
  const y = (value: number) => bottom - ((value - minimum) / (maximum - minimum)) * (bottom - top)
  const step = (right - left) / (bars?.length ?? 9)
  const barWidth = step * 0.62

  return (
    <section aria-labelledby={headingId} className="space-y-4">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.16em] text-brand-peach">
            Junior Vault NAV Accounting · 7d Return Attribution
          </p>
          <h2 id={headingId} className="mt-1 text-xl font-semibold">
            Seven-Day Junior Return Breakdown
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            Flow-adjusted percentage-point contributions decomposing Junior diluted share-price
            return into fees, settled PnL, Terminal NAV open-position valuation, Senior coupon, and
            maintenance dilution.
          </p>
        </div>

        {breakdown ? (
          <div className="flex flex-wrap items-center gap-2 font-mono text-xs tabular-nums">
            <StatusPill
              tone={breakdown.returnPp >= 0 ? 'live' : 'blocked'}
              label={`7d ${formatSigned(breakdown.returnPp, 3)}%`}
            />
            {breakdown.apyPercent != null ? (
              <span className="border border-brand-border/30 bg-surface-panel px-2.5 py-0.5 text-content-secondary">
                {formatSigned(breakdown.apyPercent, 2)}% APY
              </span>
            ) : null}
          </div>
        ) : null}
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError && !breakdown ? (
        <ErrorState
          title="Junior return attribution unavailable"
          message={error?.message ?? '7-day vault attribution history could not be loaded.'}
          onRetry={onRetry}
        />
      ) : (
        <Panel className="overflow-hidden">
          {bars && breakdown ? (
            <>
              <div className="p-4 sm:p-5">
                <div
                  ref={viewportRef}
                  className="overflow-x-auto overflow-y-hidden"
                  tabIndex={0}
                  role="region"
                  aria-label="Junior return attribution waterfall; scroll horizontally to see all components"
                >
                  <svg
                    viewBox={`0 0 ${String(width)} 348`}
                    width={width}
                    height={348}
                    className="block"
                    role="group"
                    aria-label="Junior share-price return waterfall"
                  >
                    <title>Junior return contributions in percentage points</title>
                    <text x={left} y={16} className="fill-content-tertiary" fontSize={11}>
                      Return contribution (percentage points · after maintenance dilution)
                    </text>
                    {Array.from(
                      { length: 6 },
                      (_, index) => minimum + ((maximum - minimum) * index) / 5,
                    ).map((value) => (
                      <g key={value}>
                        <line
                          x1={left}
                          x2={right}
                          y1={y(value)}
                          y2={y(value)}
                          className="stroke-brand-border/15"
                        />
                        <text
                          x={left - 10}
                          y={y(value) + 4}
                          textAnchor="end"
                          className="fill-content-tertiary"
                          fontSize={11}
                          fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                        >
                          {formatSigned(value, 2)}%
                        </text>
                      </g>
                    ))}
                    <line
                      x1={left}
                      x2={right}
                      y1={y(0)}
                      y2={y(0)}
                      className="stroke-brand-border/35"
                    />
                    {bars.map((bar, index) => {
                      const x = left + index * step + (step - barWidth) / 2
                      const barTop = y(Math.max(bar.start, bar.end))
                      const barHeight = Math.max(2, Math.abs(y(bar.start) - y(bar.end)))
                      return (
                        <g
                          key={bar.id}
                          tabIndex={0}
                          role="button"
                          aria-label={`${bar.label}: ${formatSigned(bar.contributionPp, 6)} percentage points; ${formatSignedUsdg(bar.amountUsdg)}. ${bar.description}`}
                          aria-describedby={activeId === bar.id ? tooltipId : undefined}
                          aria-pressed={activeId === bar.id}
                          className="cursor-pointer outline-none"
                          onPointerEnter={(event) => {
                            if (event.pointerType === 'mouse') setActiveId(bar.id)
                          }}
                          onPointerLeave={(event) => {
                            if (event.pointerType === 'mouse') setActiveId(null)
                          }}
                          onFocus={() => {
                            setActiveId(bar.id)
                          }}
                          onBlur={() => {
                            setActiveId(null)
                          }}
                          onClick={() => {
                            setActiveId(bar.id)
                          }}
                          onKeyDown={(event) => {
                            if (event.key === 'Escape') setActiveId(null)
                            if (event.key === 'Enter' || event.key === ' ') {
                              event.preventDefault()
                              setActiveId(bar.id)
                            }
                            const target =
                              event.key === 'ArrowRight'
                                ? event.currentTarget.nextElementSibling
                                : event.key === 'ArrowLeft'
                                  ? event.currentTarget.previousElementSibling
                                  : null
                            if (
                              target instanceof SVGElement &&
                              target.getAttribute('role') === 'button'
                            ) {
                              event.preventDefault()
                              target.focus()
                            }
                          }}
                        >
                          <rect
                            x={x - 8}
                            y={top - 10}
                            width={barWidth + 16}
                            height={286}
                            className={
                              activeId === bar.id
                                ? 'fill-brand-peach/5 stroke-brand-border/40'
                                : 'fill-transparent stroke-none'
                            }
                          />
                          {index < bars.length - 2 ? (
                            <line
                              x1={x + barWidth}
                              x2={x + step}
                              y1={y(bar.end)}
                              y2={y(bar.end)}
                              className="stroke-brand-border/30"
                              strokeDasharray="3 3"
                            />
                          ) : null}
                          <rect
                            data-bar={bar.id}
                            data-start={bar.start}
                            data-end={bar.end}
                            x={x}
                            y={barTop}
                            width={barWidth}
                            height={barHeight}
                            fill={bar.id === 'unexplained' ? 'transparent' : bar.color}
                            stroke={bar.color}
                            strokeDasharray={bar.id === 'unexplained' ? '4 3' : undefined}
                          />
                          <text
                            x={x + barWidth / 2}
                            y={barTop - 8}
                            textAnchor="middle"
                            className="fill-content-primary"
                            fontSize={11}
                            fontWeight={600}
                            fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                          >
                            {formatSigned(bar.contributionPp)}%
                          </text>
                          <text
                            x={x + barWidth / 2}
                            y={302}
                            textAnchor="middle"
                            className="fill-content-secondary"
                            fontSize={11}
                          >
                            {bar.lines.map((line, lineIndex) => (
                              <tspan
                                key={line}
                                x={x + barWidth / 2}
                                dy={lineIndex === 0 ? 0 : 15}
                              >
                                {line}
                              </tspan>
                            ))}
                          </text>
                        </g>
                      )
                    })}
                  </svg>
                </div>
              </div>

              {/* Detail readout drawer */}
              <div
                id={tooltipId}
                role="status"
                aria-live="polite"
                className="grid min-h-20 border-t border-brand-border/20 bg-app-bg/50 px-5 py-3.5"
              >
                {bars.map((bar) => (
                  <div
                    key={bar.id}
                    aria-hidden={selected?.id !== bar.id}
                    className={`col-start-1 row-start-1 ${selected?.id === bar.id ? '' : 'invisible'}`}
                  >
                    <div className="flex flex-wrap items-baseline justify-between gap-2">
                      <p className="text-sm font-semibold" style={{ color: bar.color }}>
                        {bar.label}
                      </p>
                      <p className="font-mono text-xs font-semibold tabular-nums text-content-primary">
                        {formatSigned(bar.contributionPp, 6)} pp{' '}
                        <span className="mx-1.5 text-content-tertiary">·</span>{' '}
                        {formatSignedUsdg(bar.amountUsdg)}
                      </p>
                    </div>
                    <p className="mt-1.5 text-xs leading-relaxed text-content-secondary">
                      {bar.description}
                    </p>
                  </div>
                ))}
                <p
                  aria-hidden={Boolean(selected)}
                  className={`col-start-1 row-start-1 self-center text-xs leading-relaxed text-content-secondary ${
                    selected ? 'invisible' : ''
                  }`}
                >
                  Hover, tap, or focus any waterfall bar to inspect its exact percentage-point
                  contribution and USDG amount.
                </p>
              </div>

              {breakdown.residualPp !== null ? (
                <p
                  role="alert"
                  className="border-t border-brand-border/20 bg-brand-orange/[0.05] px-5 py-3 text-xs text-brand-orange"
                >
                  Unexplained reconciliation difference: {formatSigned(breakdown.residualPp, 8)} pp.
                  Shown separately as an outlined bar — never absorbed into trader PnL or
                  open-position valuation.
                </p>
              ) : null}

              {breakdown.notes.length > 0 ? (
                <ul className="list-disc space-y-1 border-t border-brand-border/20 px-5 py-3 text-xs leading-relaxed text-content-tertiary">
                  {breakdown.notes.map((note) => (
                    <li key={note} className="ml-4">
                      {note}
                    </li>
                  ))}
                </ul>
              ) : null}
            </>
          ) : (
            <div className="p-5 text-sm leading-relaxed text-content-secondary" role="status">
              {breakdown?.reason ??
                'Complete, fresh 7-day diluted share-price history is not yet available for Junior return attribution.'}
            </div>
          )}
        </Panel>
      )}
    </section>
  )
}
