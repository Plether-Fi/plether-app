import { Link } from 'react-router-dom'
import { Panel } from '../components/ui'
import { formatSignedPct, formatUnsignedPct } from './math.ts'
import type {
  MacroCohortComparison,
  MacroPolicyAction,
  MacroScenarioRow,
  MacroSurpriseDirection,
} from './types.ts'

export interface ScenarioMatrixProps {
  cohort: MacroCohortComparison
  selectedDirection: Exclude<MacroSurpriseDirection, 'unclassified'> | null
  highlightedDirection?: Exclude<MacroSurpriseDirection, 'unclassified'> | null
  onSelectDirection: (direction: Exclude<MacroSurpriseDirection, 'unclassified'> | null) => void
  definitionNote?: string
  overlapCount?: number
  excludeOverlaps?: boolean
  onToggleExcludeOverlaps?: (next: boolean) => void
  showPolicyActionFilter?: boolean
  policyActionFilter?: MacroPolicyAction | null
  onSelectPolicyAction?: (action: MacroPolicyAction | null) => void
}

function topAccentClass(direction: MacroScenarioRow['direction']): string {
  if (direction === 'positive') return 'bg-positive'
  if (direction === 'negative') return 'bg-brand-orange'
  return 'bg-brand-yellow'
}

function signedColorClass(val: number | null): string {
  if (val == null || val === 0) return 'text-brand-yellow'
  return val > 0 ? 'text-positive' : 'text-brand-orange'
}

function dotFillHex(val: number): string {
  if (val > 0) return '#00ff99'
  if (val < 0) return '#ff572d'
  return '#f7d977'
}

function ScenarioDotStrip({
  row,
  maxAbsScale,
}: {
  row: MacroScenarioRow
  maxAbsScale: number
}) {
  if (row.individual15mReturns.length === 0) return null

  const width = 260
  const padX = 14
  const plotW = width - padX * 2
  const midX = padX + plotW / 2
  const toX = (val: number): number => {
    const clamped = Math.max(-maxAbsScale, Math.min(maxAbsScale, val))
    return midX + (clamped / maxAbsScale) * (plotW / 2)
  }

  return (
    <div className="space-y-1">
      <svg
        viewBox={`0 0 ${String(width)} 34`}
        className="h-8 w-full overflow-visible"
        role="img"
        aria-label={`${row.label} +15m return distribution from minus ${maxAbsScale.toFixed(2)}% to plus ${maxAbsScale.toFixed(2)}%`}
      >
        {/* Baseline track */}
        <line
          x1={padX}
          y1={17}
          x2={width - padX}
          y2={17}
          stroke="#ffab96"
          strokeOpacity={0.2}
          strokeWidth={1.5}
        />
        {/* Centered zero axis */}
        <line
          x1={midX}
          y1={5}
          x2={midX}
          y2={29}
          stroke="#f7d977"
          strokeOpacity={0.55}
          strokeWidth={1}
          strokeDasharray="2 2"
        />
        {/* Per-release first-5m excursion whiskers (subtle) */}
        {row.individual15mReturns.map((item, idx) => {
          const y =
            row.individual15mReturns.length === 1
              ? 17
              : 10 + ((idx % 3) / 2) * 14
          const leftVal = item.downsideLongUsdPct != null ? -item.downsideLongUsdPct : item.return15mPct
          const rightVal = item.upsideShortUsdPct ?? item.return15mPct
          const x1 = toX(Math.min(leftVal, item.return15mPct))
          const x2 = toX(Math.max(rightVal, item.return15mPct))
          return (
            <line
              key={`whisker-${item.slug}`}
              x1={x1}
              y1={y}
              x2={x2}
              y2={y}
              stroke="#ffab96"
              strokeOpacity={0.28}
              strokeWidth={1.5}
              strokeLinecap="round"
            />
          )
        })}
        {/* Median marker when n >= 5 */}
        {!row.smallSample && row.median15mPct != null ? (
          <line
            x1={toX(row.median15mPct)}
            y1={6}
            x2={toX(row.median15mPct)}
            y2={28}
            stroke="#fff5f9"
            strokeWidth={2}
          />
        ) : null}
        {/* Per-release +15m return dots */}
        {row.individual15mReturns.map((item, idx) => {
          const cx = toX(item.return15mPct)
          const cy =
            row.individual15mReturns.length === 1
              ? 17
              : 10 + ((idx % 3) / 2) * 14
          const fill = dotFillHex(item.return15mPct)
          return (
            <g key={item.slug}>
              <title>
                {`${item.effectiveAt?.slice(0, 10) ?? item.slug}: +15m ${formatSignedPct(item.return15mPct)}`}
              </title>
              <circle cx={cx} cy={cy} r={6} fill={fill} fillOpacity={0.2} />
              <circle cx={cx} cy={cy} r={3.5} fill={fill} stroke="#19040f" strokeWidth={1} />
            </g>
          )
        })}
      </svg>
      <div className="flex items-center justify-between font-mono text-[10px] text-content-tertiary">
        <span>−{maxAbsScale.toFixed(2)}%</span>
        <span className="text-brand-yellow/80">0%</span>
        <span>+{maxAbsScale.toFixed(2)}%</span>
      </div>
    </div>
  )
}

function DirectionHitBar({ row }: { row: MacroScenarioRow }) {
  const total = row.eligibleReturnCount
  if (total === 0) return null

  const segments: ('up' | 'flat' | 'down')[] = [
    ...Array.from({ length: row.usdUpCount }, (): 'up' => 'up'),
    ...Array.from({ length: row.usdFlatCount }, (): 'flat' => 'flat'),
    ...Array.from({ length: row.usdDownCount }, (): 'down' => 'down'),
  ]

  return (
    <div className="space-y-1.5">
      <div className="flex items-baseline justify-between gap-2 text-xs">
        <span className="text-content-secondary">{row.summaryText}</span>
        <span className="shrink-0 font-mono text-[11px] tabular-nums text-content-tertiary">
          <span className="text-positive">{String(row.usdUpCount)}↑</span>
          {' · '}
          <span className="text-brand-orange">{String(row.usdDownCount)}↓</span>
          {row.usdFlatCount > 0 ? (
            <>
              {' · '}
              <span className="text-brand-yellow">{String(row.usdFlatCount)}→</span>
            </>
          ) : null}
        </span>
      </div>
      <div className="flex h-1.5 w-full gap-1" aria-hidden="true">
        {segments.map((kind, i) => (
          <span
            key={`${kind}-${String(i)}`}
            className={`flex-1 ${
              kind === 'up'
                ? 'bg-positive'
                : kind === 'down'
                  ? 'bg-brand-orange'
                  : 'bg-brand-yellow'
            }`}
          />
        ))}
      </div>
    </div>
  )
}

export function ScenarioMatrix({
  cohort,
  selectedDirection,
  highlightedDirection = null,
  onSelectDirection,
  definitionNote,
  overlapCount = cohort.overlapCount ?? 0,
  excludeOverlaps = false,
  onToggleExcludeOverlaps,
  showPolicyActionFilter = false,
  policyActionFilter = null,
  onSelectPolicyAction,
}: ScenarioMatrixProps) {
  const dateRangeLabel = cohort.dateRange
    ? `${cohort.dateRange.start.slice(0, 10)} → ${cohort.dateRange.end.slice(0, 10)}`
    : 'No eligible dates yet'

  // Shared symmetric axis scale across all 3 cards so positions are directly comparable
  const allMagnitudes: number[] = []
  for (const row of cohort.scenarios) {
    for (const item of row.individual15mReturns) {
      allMagnitudes.push(Math.abs(item.return15mPct))
      if (item.downsideLongUsdPct != null) allMagnitudes.push(item.downsideLongUsdPct)
      if (item.upsideShortUsdPct != null) allMagnitudes.push(item.upsideShortUsdPct)
    }
  }
  const maxAbsScale = Math.max(0.25, ...allMagnitudes) * 1.12
  const hasSecondaryFilters =
    (showPolicyActionFilter && onSelectPolicyAction != null) ||
    (overlapCount > 0 && onToggleExcludeOverlaps != null)

  return (
    <Panel className="overflow-hidden">
      <div className="flex flex-wrap items-start justify-between gap-3 border-b border-brand-border/20 px-5 py-4">
        <div>
          <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
            Historical Scenario Matrix
          </p>
          <h2 className="mt-0.5 text-lg font-semibold text-content-primary">
            When the release surprised, how did PLXY react?
          </h2>
          {definitionNote ? (
            <p className="mt-1 text-xs text-content-secondary">{definitionNote}</p>
          ) : null}
        </div>
        <div className="flex flex-wrap items-center gap-2 font-mono text-[11px] text-content-tertiary">
          <span>
            Eligible: <strong className="text-content-primary">{String(cohort.eligibleSurpriseCount)}</strong>/{String(cohort.totalPriors)} classified
          </span>
          <span aria-hidden="true">·</span>
          <span>
            Price paths: <strong className="text-content-primary">{String(cohort.eligiblePriceCount)}</strong>
          </span>
          {selectedDirection ? (
            <button
              type="button"
              onClick={() => {
                onSelectDirection(null)
              }}
              className="ml-1 border border-brand-peach/50 bg-app-bg px-2 py-0.5 font-mono text-[11px] font-semibold text-brand-peach hover:bg-brand-peach hover:text-app-bg"
            >
              Reset filter
            </button>
          ) : null}
        </div>
      </div>

      {hasSecondaryFilters ? (
        <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/20 bg-app-bg/35 px-5 py-2.5 text-xs">
          {showPolicyActionFilter && onSelectPolicyAction ? (
            <div className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]">
              <span className="text-content-tertiary">Decision:</span>
              {(
                [
                  { value: null, label: 'All' },
                  { value: 'hike', label: 'Hike' },
                  { value: 'hold', label: 'Hold' },
                  { value: 'cut', label: 'Cut' },
                ] as const
              ).map((opt) => {
                const active = policyActionFilter === opt.value
                return (
                  <button
                    key={opt.label}
                    type="button"
                    aria-pressed={active}
                    data-policy-filter={opt.value ?? 'all'}
                    onClick={() => {
                      onSelectPolicyAction(opt.value)
                    }}
                    className={`border px-2.5 py-0.5 font-semibold transition-colors ${
                      active
                        ? 'border-brand-peach bg-brand-peach text-app-bg'
                        : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
                    }`}
                  >
                    {opt.label}
                  </button>
                )
              })}
            </div>
          ) : (
            <span />
          )}

          {overlapCount > 0 && onToggleExcludeOverlaps ? (
            <button
              type="button"
              role="switch"
              aria-checked={excludeOverlaps}
              data-testid="toggle-exclude-overlaps"
              onClick={() => {
                onToggleExcludeOverlaps(!excludeOverlaps)
              }}
              className={`inline-flex items-center gap-2 border px-2.5 py-1 font-mono text-[11px] font-semibold transition-colors ${
                excludeOverlaps
                  ? 'border-brand-yellow bg-brand-yellow/15 text-brand-yellow'
                  : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
              }`}
            >
              <span
                aria-hidden="true"
                className={`inline-block h-2 w-2 rounded-full ${
                  excludeOverlaps ? 'bg-brand-yellow' : 'bg-content-tertiary/50'
                }`}
              />
              <span>
                Exclude overlaps ({String(overlapCount)})
              </span>
            </button>
          ) : null}
        </div>
      ) : null}

      {/* 3 Side-by-Side Scenario Cards on Desktop, Stacked on Mobile */}
      <div className="grid grid-cols-1 divide-y divide-brand-border/25 lg:grid-cols-3 lg:divide-x lg:divide-y-0">
        {cohort.scenarios.map((row) => {
          const isSelected = selectedDirection === row.direction
          const isVerifiedMatch = highlightedDirection === row.direction
          return (
            <div
              key={row.direction}
              data-scenario-direction={row.direction}
              data-verified-match={isVerifiedMatch ? 'true' : undefined}
              className={`flex flex-col justify-between transition-colors ${
                isVerifiedMatch
                  ? 'bg-brand-orange/12'
                  : isSelected
                    ? 'bg-surface-raised/75'
                    : 'bg-surface-panel'
              }`}
            >
              <div>
                <div className={`h-1 w-full ${topAccentClass(row.direction)}`} aria-hidden="true" />
                <div className="space-y-4 p-4 sm:p-5">
                  {/* Card Header + Filter Trigger */}
                  <div className="flex items-start justify-between gap-2">
                    <div className="min-w-0">
                      <button
                        type="button"
                        aria-pressed={isSelected}
                        onClick={() => {
                          onSelectDirection(isSelected ? null : row.direction)
                        }}
                        className="text-left text-base font-semibold text-content-primary underline-offset-4 hover:text-brand-peach hover:underline focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-brand-peach"
                      >
                        {row.label}
                      </button>
                      {isVerifiedMatch ? (
                        <span className="ml-2 inline-block border border-positive/50 bg-positive/15 px-1.5 py-0.5 font-mono text-[10px] font-semibold text-positive">
                          Matched release
                        </span>
                      ) : null}
                    </div>
                    <div className="flex shrink-0 items-center gap-1.5 font-mono text-[11px]">
                      <span className="border border-brand-border/25 bg-app-bg px-2 py-0.5 text-content-secondary">
                        n = {String(row.eligibleReturnCount)}
                      </span>
                      {row.smallSample ? (
                        <span className="text-[10px] font-semibold text-brand-yellow">
                          Small sample
                        </span>
                      ) : null}
                    </div>
                  </div>

                  {row.eligibleReturnCount === 0 ? (
                    <div className="border border-brand-border/15 bg-app-bg/45 px-3.5 py-6 text-center font-mono text-xs text-content-tertiary">
                      No matching history
                    </div>
                  ) : (
                    <>
                      <DirectionHitBar row={row} />

                      <div className="border border-brand-border/15 bg-app-bg/45 px-3 py-2">
                        <ScenarioDotStrip row={row} maxAbsScale={maxAbsScale} />
                      </div>

                      {row.smallSample ? (
                        /* n = 1..4: Clean inline per-release table (zero "See individual rows", zero duplication) */
                        <div className="overflow-x-auto">
                          <table className="w-full text-left font-mono text-xs">
                            <thead className="border-b border-brand-border/20 text-[10px] uppercase tracking-[0.08em] text-content-tertiary">
                              <tr>
                                <th scope="col" className="pb-1.5 pr-2 font-medium">Date</th>
                                <th scope="col" className="pb-1.5 pr-2 text-right font-medium">+15m</th>
                                <th scope="col" className="pb-1.5 text-right font-medium">5m adverse</th>
                              </tr>
                            </thead>
                            <tbody className="divide-y divide-brand-border/15">
                              {row.individual15mReturns.map((item) => (
                                <tr key={item.slug} className="hover:bg-app-bg/35">
                                  <td className="py-1.5 pr-2">
                                    <Link
                                      to={`/macro/${item.slug}`}
                                      className="text-content-secondary underline-offset-2 hover:text-brand-peach hover:underline"
                                    >
                                      {item.effectiveAt ? item.effectiveAt.slice(0, 10) : item.slug}
                                    </Link>
                                  </td>
                                  <td
                                    className={`py-1.5 pr-2 text-right font-semibold tabular-nums ${signedColorClass(item.return15mPct)}`}
                                  >
                                    {formatSignedPct(item.return15mPct)}
                                  </td>
                                  <td className="py-1.5 text-right tabular-nums text-[11px] text-content-tertiary">
                                    {item.downsideLongUsdPct != null && item.upsideShortUsdPct != null
                                      ? `↓${formatUnsignedPct(item.downsideLongUsdPct)} / ↑${formatUnsignedPct(item.upsideShortUsdPct)}`
                                      : '—'}
                                  </td>
                                </tr>
                              ))}
                            </tbody>
                          </table>
                        </div>
                      ) : (
                        /* n >= 5: Headline median + range + median 5m adverse + date links */
                        <div className="space-y-3">
                          <div className="border border-brand-border/20 bg-app-bg/55 px-3.5 py-2.5">
                            <p className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
                              Median +15m PLXY
                            </p>
                            <div className="mt-0.5 flex flex-wrap items-baseline justify-between gap-2 font-mono">
                              <span className={`text-xl font-bold tabular-nums ${signedColorClass(row.median15mPct)}`}>
                                {formatSignedPct(row.median15mPct)}
                              </span>
                              {row.min15mPct != null && row.max15mPct != null ? (
                                <span className="text-[11px] tabular-nums text-content-tertiary">
                                  {formatSignedPct(row.min15mPct)} to {formatSignedPct(row.max15mPct)}
                                </span>
                              ) : null}
                            </div>
                          </div>

                          <div className="grid grid-cols-2 gap-px border border-brand-border/20 bg-brand-border/20 font-mono text-xs">
                            <div className="bg-app-bg/55 px-3 py-2">
                              <p className="text-[10px] uppercase tracking-[0.08em] text-content-tertiary">
                                5m Long Adverse
                              </p>
                              <p className="mt-0.5 font-semibold tabular-nums text-content-primary">
                                {row.medianDownsideLongPct != null
                                  ? `↓${formatUnsignedPct(row.medianDownsideLongPct)}`
                                  : '—'}
                              </p>
                            </div>
                            <div className="bg-app-bg/55 px-3 py-2">
                              <p className="text-[10px] uppercase tracking-[0.08em] text-content-tertiary">
                                5m Short Adverse
                              </p>
                              <p className="mt-0.5 font-semibold tabular-nums text-content-primary">
                                {row.medianUpsideShortPct != null
                                  ? `↑${formatUnsignedPct(row.medianUpsideShortPct)}`
                                  : '—'}
                              </p>
                            </div>
                          </div>

                          <div className="flex flex-wrap items-center gap-1.5">
                            {row.individual15mReturns.map((item) => (
                              <Link
                                key={item.slug}
                                to={`/macro/${item.slug}`}
                                className="border border-brand-border/20 bg-app-bg/55 px-2 py-0.5 font-mono text-[11px] text-content-secondary hover:border-brand-peach hover:text-brand-peach"
                              >
                                {item.effectiveAt ? item.effectiveAt.slice(0, 10) : item.slug}
                              </Link>
                            ))}
                          </div>
                        </div>
                      )}
                    </>
                  )}
                </div>
              </div>

              {/* Subtle filter affordance footer */}
              {row.eligibleReturnCount > 0 ? (
                <button
                  type="button"
                  onClick={() => {
                    onSelectDirection(isSelected ? null : row.direction)
                  }}
                  className={`w-full border-t border-brand-border/15 px-4 py-2 text-left font-mono text-[11px] transition-colors sm:px-5 ${
                    isSelected
                      ? 'bg-brand-peach/15 font-semibold text-brand-peach'
                      : 'bg-app-bg/25 text-content-tertiary hover:bg-app-bg/50 hover:text-brand-peach'
                  }`}
                >
                  {isSelected ? '✓ Filtering chart & table · Click to reset' : 'Filter chart & table →'}
                </button>
              ) : null}
            </div>
          )
        })}
      </div>

      <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/20 bg-app-bg/40 px-5 py-3 text-[11px] text-content-tertiary">
        <span className="font-mono">
          Cohort: {dateRangeLabel} · 5m basis: <strong className="text-content-secondary">{cohort.rangeBasisLabel}</strong> · ↓ Long adverse / ↑ Short adverse
        </span>
        {cohort.excludedCount > 0 ? (
          <span className="font-mono">
            Excluded from surprise classification: {String(cohort.totalPriors - cohort.eligibleSurpriseCount)} of {String(cohort.totalPriors)} (missing price window or pre-release consensus proof)
          </span>
        ) : null}
      </div>
    </Panel>
  )
}
