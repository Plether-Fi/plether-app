import { useId, useLayoutEffect, useRef, useState } from 'react'
import { InsightsApiError } from '../api/client'
import type {
  LiquidityAttributionRange,
  LiquidityAttributionResponse,
} from '../api/liquidity'
import {
  buildJuniorReturnBreakdown,
  juniorReturnPeriod,
} from '../utils/juniorReturnAttribution'
import { StatusPill } from './StatusPill'
import { ErrorState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

export interface JuniorReturnAttributionSectionProps {
  data: LiquidityAttributionResponse | undefined
  range?: LiquidityAttributionRange
  onRangeChange?: (next: LiquidityAttributionRange) => void
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

const RANGE_OPTIONS: readonly {
  id: LiquidityAttributionRange
  label: string
  days: number
  expectedHours: number
}[] = [
  { id: '7d', label: '7d', days: 7, expectedHours: 169 },
  { id: '30d', label: '30d', days: 30, expectedHours: 721 },
  { id: '90d', label: '90d', days: 90, expectedHours: 2161 },
]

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
  const digits = num !== 0 && Math.abs(num) < 0.01 ? 6 : 2
  return `${new Intl.NumberFormat('en-US', {
    minimumFractionDigits: digits,
    maximumFractionDigits: digits,
    signDisplay: 'exceptZero',
  }).format(num)} USDG`
}

function formatSharePriceWad(raw: string): string {
  const num = Number(raw) / 1e18
  if (!Number.isFinite(num)) return '—'
  return num.toFixed(6)
}

function formatBlockNum(raw: string | null | undefined): string {
  if (!raw || !/^\d+$/.test(raw)) return '—'
  return `#${Number(raw).toLocaleString('en-US')}`
}

function annualizeContributionPp(pp: number, elapsedSeconds: number): number | null {
  if (!Number.isFinite(pp) || elapsedSeconds <= 0) return null
  const annualized = pp * ((365 * 86400) / elapsedSeconds)
  return Number.isFinite(annualized) ? annualized : null
}

export function JuniorReturnAttributionSection({
  data,
  range = '7d',
  onRangeChange,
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
  const activeRange = data?.range ?? range
  const rangeMeta = RANGE_OPTIONS.find((opt) => opt.id === activeRange) ?? RANGE_OPTIONS[0]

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

  if (awaitingDeploy || (!isLoading && !isError && !data && !onRangeChange)) return null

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

  const windowMeta = data?.window
  const observedHours = windowMeta?.observedHours ?? data?.junior.points.length ?? 0
  const expectedHours = windowMeta?.expectedHours ?? rangeMeta.expectedHours
  const freshHours =
    windowMeta?.freshHours ??
    data?.junior.points.filter((pt) => pt.markFresh).length ??
    0
  const coveragePct =
    expectedHours > 0 ? Math.min(100, (observedHours / expectedHours) * 100) : 0
  const observedDays = observedHours > 0 ? Math.max(0, (observedHours - 1) / 24) : 0
  const startBlock = windowMeta?.startBlockNumber ?? data?.junior.points.at(0)?.blockNumber ?? null
  const endBlock = windowMeta?.endBlockNumber ?? data?.junior.points.at(-1)?.blockNumber ?? null

  const componentBars = bars ? bars.filter((bar) => bar.id !== 'total') : []
  const maxAbsPp = Math.max(
    0.0001,
    ...componentBars.map((bar) => Math.abs(bar.contributionPp)),
  )

  return (
    <section aria-labelledby={headingId} className="space-y-4">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.16em] text-brand-peach">
            Junior Vault NAV Accounting · {activeRange.toUpperCase()} Return Attribution
          </p>
          <h2 id={headingId} className="mt-1 text-xl font-semibold">
            Junior Vault Return Breakdown
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            Flow-adjusted percentage-point accounting decomposing Junior diluted share-price return
            into protocol fees, settled PnL, Terminal NAV open-position valuation, Senior coupon,
            and maintenance dilution.
          </p>
        </div>

        <div className="flex flex-wrap items-center gap-2 font-mono text-xs tabular-nums">
          {onRangeChange ? (
            <SlidingGroup
              indicatorClassName="bg-brand-peach/20"
              className="inline-flex border border-brand-border/30 bg-surface-panel p-0.5"
              role="group"
              aria-label="Junior return attribution window"
            >
              {RANGE_OPTIONS.map((opt) => (
                <button
                  key={opt.id}
                  type="button"
                  onClick={() => {
                    setActiveId(null)
                    onRangeChange(opt.id)
                  }}
                  aria-pressed={activeRange === opt.id}
                  className={`px-2.5 py-1 transition-colors ${
                    activeRange === opt.id
                      ? 'font-semibold text-brand-peach'
                      : 'text-content-secondary hover:text-content-primary'
                  }`}
                >
                  {opt.label}
                </button>
              ))}
            </SlidingGroup>
          ) : null}

          {breakdown ? (
            <>
              <StatusPill
                tone={breakdown.returnPp >= 0 ? 'live' : 'blocked'}
                label={`${activeRange} ${formatSigned(breakdown.returnPp, 3)}%`}
              />
              {breakdown.apyPercent != null ? (
                <span className="border border-brand-border/30 bg-surface-panel px-2.5 py-0.5 text-content-secondary">
                  {formatSigned(breakdown.apyPercent, 2)}% APY
                </span>
              ) : null}
            </>
          ) : null}
        </div>
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError && !breakdown ? (
        <ErrorState
          title="Junior return attribution unavailable"
          message={error?.message ?? 'Vault attribution history could not be loaded.'}
          onRetry={onRetry}
        />
      ) : (
        <Panel className="overflow-hidden">
          {bars && breakdown ? (
            <>
              {/* Audit Provenance & Yield Summary Strip */}
              <div className="grid gap-4 border-b border-brand-border/20 bg-app-bg/45 px-5 py-4 sm:grid-cols-2 lg:grid-cols-4 font-mono text-xs tabular-nums">
                <div>
                  <p className="text-[10px] uppercase tracking-wider text-content-tertiary">
                    Diluted Share Price ({activeRange})
                  </p>
                  <p className="mt-1 font-semibold text-content-primary">
                    {formatSharePriceWad(breakdown.startDilutedSharePrice)}{' '}
                    <span className="text-content-tertiary">→</span>{' '}
                    {formatSharePriceWad(breakdown.endDilutedSharePrice)}
                  </p>
                  <p className="mt-0.5 text-[11px] text-content-tertiary">USDG / share</p>
                </div>

                <div>
                  <p className="text-[10px] uppercase tracking-wider text-content-tertiary">
                    Gross Yield (Pre-Deductions)
                  </p>
                  <p
                    className={`mt-1 text-sm font-bold ${
                      (breakdown.grossPreDeductionPp ?? 0) >= 0
                        ? 'text-positive'
                        : 'text-brand-orange'
                    }`}
                  >
                    {breakdown.grossPreDeductionPp != null
                      ? `${formatSigned(breakdown.grossPreDeductionPp, 3)} pp`
                      : '—'}
                  </p>
                  <p className="mt-0.5 text-[11px] text-content-secondary">
                    {formatSignedUsdg(breakdown.grossPreDeductionUsdg)}
                  </p>
                </div>

                <div>
                  <p className="text-[10px] uppercase tracking-wider text-content-tertiary">
                    Coupon &amp; Dilution Deductions
                  </p>
                  <p className="mt-1 text-sm font-bold text-brand-orange">
                    {breakdown.totalDeductionsPp != null
                      ? `${formatSigned(breakdown.totalDeductionsPp, 3)} pp`
                      : '—'}
                  </p>
                  <p className="mt-0.5 text-[11px] text-content-secondary">
                    {formatSignedUsdg(breakdown.totalDeductionsUsdg)}
                  </p>
                </div>

                <div>
                  <p className="text-[10px] uppercase tracking-wider text-content-tertiary">
                    Audit Window &amp; Provenance
                  </p>
                  <p className="mt-1 font-semibold text-content-primary">
                    {formatBlockNum(startBlock)} → {formatBlockNum(endBlock)}
                  </p>
                  <p className="mt-0.5 text-[11px] text-content-tertiary">
                    {String(freshHours)}/{String(expectedHours)} fresh hrs
                    {breakdown.sourceBlockCount != null
                      ? ` · ${breakdown.sourceBlockCount.toLocaleString('en-US')} traced blocks`
                      : ''}
                    {breakdown.sourceCommit ? ` · ${breakdown.sourceCommit.slice(0, 7)}` : ''}
                  </p>
                </div>
              </div>

              {/* Interactive Waterfall Chart */}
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
                  Hover, tap, or focus any waterfall bar or ledger row below to inspect its full
                  accounting description and exact reconciliation impact.
                </p>
              </div>

              {/* Full Component Accounting Ledger Table */}
              <div className="border-t border-brand-border/20 px-5 py-4">
                <div className="mb-3 flex flex-wrap items-center justify-between gap-2">
                  <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
                    Component Accounting Ledger
                  </p>
                  <span className="font-mono text-[11px] text-content-tertiary">
                    Schema v4 · Residual{' '}
                    <strong
                      className={
                        breakdown.residualPp !== null ? 'text-brand-orange' : 'text-positive'
                      }
                    >
                      {breakdown.residualPp !== null
                        ? `${formatSigned(breakdown.residualPp, 6)} pp`
                        : '0.000000 pp'}
                    </strong>
                  </span>
                </div>

                <div className="overflow-x-auto">
                  <table className="w-full text-left font-mono text-xs tabular-nums">
                    <thead>
                      <tr className="border-b border-brand-border/20 text-[10px] uppercase tracking-wider text-content-tertiary">
                        <th className="pb-2 pr-4 font-medium">Component</th>
                        <th className="pb-2 pr-4 font-medium">Category</th>
                        <th className="pb-2 pr-4 text-right font-medium">Contribution</th>
                        <th className="pb-2 pr-4 text-right font-medium">Ann. Impact</th>
                        <th className="pb-2 pr-4 text-right font-medium">Pool USDG</th>
                        <th className="hidden pb-2 text-right font-medium sm:table-cell">
                          Magnitude
                        </th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-brand-border/15">
                      {bars.map((bar) => {
                        const isTotal = bar.id === 'total'
                        const isHighlighted = activeId === bar.id
                        const annImpact = isTotal
                          ? breakdown.apyPercent
                          : annualizeContributionPp(bar.contributionPp, breakdown.elapsedSeconds)
                        const magPct = isTotal
                          ? 100
                          : Math.min(100, (Math.abs(bar.contributionPp) / maxAbsPp) * 100)
                        return (
                          <tr
                            key={`ledger-${bar.id}`}
                            onMouseEnter={() => {
                              setActiveId(bar.id)
                            }}
                            onMouseLeave={() => {
                              setActiveId(null)
                            }}
                            onClick={() => {
                              setActiveId(bar.id)
                            }}
                            className={`cursor-pointer transition-colors ${
                              isTotal
                                ? 'border-t-2 border-brand-border/30 bg-app-bg/55 font-semibold'
                                : isHighlighted
                                  ? 'bg-brand-peach/[0.06]'
                                  : 'hover:bg-app-bg/35'
                            }`}
                          >
                            <td className="py-2 pr-4 text-content-primary">
                              <span className="inline-flex items-center gap-2">
                                <span
                                  className="inline-block h-2.5 w-2.5 shrink-0"
                                  style={{
                                    backgroundColor:
                                      bar.id === 'unexplained' ? 'transparent' : bar.color,
                                    border: `1px solid ${bar.color}`,
                                  }}
                                  aria-hidden="true"
                                />
                                {bar.label}
                              </span>
                            </td>
                            <td className="py-2 pr-4 text-[11px] text-content-tertiary">
                              {isTotal
                                ? 'Net Result'
                                : bar.category ?? 'Reconciliation'}
                            </td>
                            <td
                              className={`py-2 pr-4 text-right font-semibold ${
                                bar.contributionPp > 0
                                  ? 'text-positive'
                                  : bar.contributionPp < 0
                                    ? 'text-brand-orange'
                                    : 'text-content-secondary'
                              }`}
                            >
                              {formatSigned(bar.contributionPp, 4)} pp
                            </td>
                            <td className="py-2 pr-4 text-right text-content-secondary">
                              {annImpact != null ? `${formatSigned(annImpact, 2)}%` : '—'}
                            </td>
                            <td className="py-2 pr-4 text-right text-content-primary">
                              {formatSignedUsdg(bar.amountUsdg)}
                            </td>
                            <td className="hidden py-2 text-right sm:table-cell">
                              {isTotal ? (
                                <span className="text-[11px] text-content-tertiary">Total</span>
                              ) : (
                                <div className="ml-auto h-1.5 w-24 bg-brand-border/15">
                                  <div
                                    className="h-full"
                                    style={{
                                      width: `${Math.max(magPct, 3).toFixed(1)}%`,
                                      backgroundColor: bar.color,
                                    }}
                                  />
                                </div>
                              )}
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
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
            <div className="space-y-3 p-5 text-sm leading-relaxed text-content-secondary" role="status">
              <p>
                {breakdown?.reason ??
                  `Complete ${activeRange} diluted share-price history (${String(expectedHours)} consecutive hourly checkpoints) is not yet available for this deployment.`}
              </p>
              {expectedHours > 0 && observedHours > 0 && observedHours < expectedHours ? (
                <div className="max-w-md space-y-1.5 font-mono text-xs">
                  <div className="flex items-center justify-between text-content-tertiary tabular-nums">
                    <span>
                      {observedDays.toFixed(1)} / {String(rangeMeta.days)} days indexed
                    </span>
                    <span>
                      {String(observedHours)} / {String(expectedHours)} hrs ({coveragePct.toFixed(0)}%)
                    </span>
                  </div>
                  <div className="h-2 w-full overflow-hidden bg-app-bg">
                    <div
                      className="h-full bg-brand-peach"
                      style={{ width: `${coveragePct.toFixed(1)}%` }}
                    />
                  </div>
                </div>
              ) : null}
            </div>
          )}
        </Panel>
      )}
    </section>
  )
}
