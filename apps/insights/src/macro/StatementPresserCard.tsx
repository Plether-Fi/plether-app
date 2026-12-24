import { Panel } from '../components/ui'
import {
  formatSignedPct,
  formatStatementPresserOutcomeLabel,
} from './math.ts'
import type {
  MacroStatementPresserOutcome,
  MacroStatementPresserReversal,
  MacroStatementPresserStats,
} from './types.ts'

function outcomePillClass(outcome: MacroStatementPresserOutcome): string {
  if (outcome === 'full_reversal') {
    return 'border-brand-orange/60 bg-brand-orange/15 text-brand-peach'
  }
  if (outcome === 'fade') {
    return 'border-brand-yellow/55 bg-brand-yellow/15 text-brand-yellow'
  }
  if (outcome === 'continuation') {
    return 'border-positive/55 bg-positive/15 text-positive'
  }
  if (outcome === 'pre_presser_reversal') {
    return 'border-brand-border/45 bg-surface-raised text-content-secondary'
  }
  return 'border-brand-border/30 bg-app-bg text-content-tertiary'
}

function signedColor(val: number | null): string {
  if (val == null || val === 0) return 'text-content-primary'
  return val > 0 ? 'text-positive' : 'text-brand-orange'
}

export interface StatementPresserRecapCalloutProps {
  reversal: MacroStatementPresserReversal
  stats?: MacroStatementPresserStats | null
  catalystShortTitle: string
}

export function StatementPresserRecapCallout({
  reversal,
  stats = null,
  catalystShortTitle,
}: StatementPresserRecapCalloutProps) {
  const outcomeLabel = formatStatementPresserOutcomeLabel(reversal.outcome)
  const noiseFloorLabel = `${reversal.noiseFloorPct.toFixed(2)}%`

  let historicalContext: string | null = null
  if (stats && stats.directionalStatementCount > 0) {
    if (stats.fullReversalPct != null && stats.anyOppositePresserPct != null) {
      historicalContext = `${catalystShortTitle} cohort: full reversal in ${String(stats.fullReversalCount)} of ${String(stats.directionalStatementCount)} directional statements (${stats.fullReversalPct.toFixed(0)}%); opposite press-conference move in ${String(stats.fullReversalCount + stats.fadeCount)} of ${String(stats.directionalStatementCount)} (${stats.anyOppositePresserPct.toFixed(0)}%).`
    } else {
      historicalContext = `${catalystShortTitle} cohort (Small sample): full reversal in ${String(stats.fullReversalCount)} of ${String(stats.directionalStatementCount)} directional statements; opposite presser move in ${String(stats.fullReversalCount + stats.fadeCount)} of ${String(stats.directionalStatementCount)}.`
    }
  }

  return (
    <Panel className="overflow-hidden border-brand-peach/30">
      <div data-testid="statement-presser-recap">
        <div className="flex flex-wrap items-start justify-between gap-3 border-b border-brand-border/20 px-5 py-4">
        <div>
          <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
            Statement vs. Press Conference
          </p>
          <h2 className="mt-0.5 text-base font-semibold text-content-primary">
            Did the press conference reverse the initial statement reaction?
          </h2>
        </div>
        <span
          data-reversal-outcome={reversal.outcome}
          className={`inline-flex items-center border px-2.5 py-1 font-mono text-xs font-semibold ${outcomePillClass(reversal.outcome)}`}
        >
          {outcomeLabel}
        </span>
      </div>

      <dl className="grid grid-cols-1 divide-y divide-brand-border/20 bg-app-bg/55 sm:grid-cols-3 sm:divide-x sm:divide-y-0">
        <div className="px-5 py-3.5">
          <dt className="font-mono text-[10px] uppercase tracking-[0.12em] text-content-tertiary">
            Statement (+15m)
          </dt>
          <dd
            className={`mt-1 font-mono text-xl font-bold tabular-nums ${signedColor(reversal.statementReturn15mPct)}`}
          >
            {formatSignedPct(reversal.statementReturn15mPct)}
          </dd>
          <p className="mt-0.5 text-[11px] text-content-tertiary">
            Reference 0m → +15m close
          </p>
        </div>

        <div className="px-5 py-3.5">
          <dt className="font-mono text-[10px] uppercase tracking-[0.12em] text-content-tertiary">
            Press Conference (+30m → +90m)
          </dt>
          <dd
            className={`mt-1 font-mono text-xl font-bold tabular-nums ${signedColor(reversal.presserReturnPct)}`}
          >
            {formatSignedPct(reversal.presserReturnPct)}
          </dd>
          <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
            {reversal.prePresserDriftPct != null
              ? `Pre-presser (+15m → +30m): ${formatSignedPct(reversal.prePresserDriftPct)}`
              : 'Measured strictly from +30m presser start'}
          </p>
        </div>

        <div className="px-5 py-3.5">
          <dt className="font-mono text-[10px] uppercase tracking-[0.12em] text-content-tertiary">
            Net 90m Move (+90m)
          </dt>
          <dd
            className={`mt-1 font-mono text-xl font-bold tabular-nums ${signedColor(reversal.totalReturn90mPct)}`}
          >
            {formatSignedPct(reversal.totalReturn90mPct)}
          </dd>
          <p className="mt-0.5 text-[11px] text-content-tertiary">
            {reversal.hasInteriorGap
              ? 'Includes interior minute gap (excluded from aggregates)'
              : reversal.complete
                ? 'Complete 90-minute window'
                : 'Awaiting +90m close'}
          </p>
        </div>
      </dl>

      <div className="space-y-1.5 border-t border-brand-border/20 bg-app-bg/35 px-5 py-3 text-xs">
        {reversal.summaryText ? (
          <p className="text-content-primary">{reversal.summaryText}</p>
        ) : null}
        {historicalContext ? (
          <p className="font-mono text-[11px] text-brand-peach">{historicalContext}</p>
        ) : null}
        <p className="text-[11px] text-content-tertiary">
          Deterministic {noiseFloorLabel} (5 bps) noise dead-zone. Reversal attribution requires the
          press-conference leg (+30m → +90m) to oppose the initial +15m statement direction.
        </p>
      </div>
      </div>
    </Panel>
  )
}

export interface StatementPresserSeriesPanelProps {
  stats: MacroStatementPresserStats
  catalystShortTitle: string
}

export function StatementPresserSeriesPanel({
  stats,
  catalystShortTitle,
}: StatementPresserSeriesPanelProps) {
  const noiseFloorLabel = `${stats.noiseFloorPct.toFixed(2)}%`
  const breakdown: {
    key: MacroStatementPresserOutcome
    label: string
    count: number
    barClass: string
  }[] = [
    {
      key: 'full_reversal',
      label: 'Full reversal',
      count: stats.fullReversalCount,
      barClass: 'bg-brand-orange',
    },
    {
      key: 'fade',
      label: 'Partial fade',
      count: stats.fadeCount,
      barClass: 'bg-brand-yellow',
    },
    {
      key: 'continuation',
      label: 'Continuation',
      count: stats.continuationCount,
      barClass: 'bg-positive',
    },
    {
      key: 'pre_presser_reversal',
      label: 'Pre-presser',
      count: stats.prePresserReversalCount,
      barClass: 'bg-brand-peach/70',
    },
    {
      key: 'flat_presser',
      label: 'Flat presser',
      count: stats.flatPresserCount,
      barClass: 'bg-content-tertiary/55',
    },
    {
      key: 'flat_statement',
      label: 'Flat stmt',
      count: stats.flatStatementCount,
      barClass: 'bg-content-tertiary/30',
    },
  ]

  const oppositeCount = stats.fullReversalCount + stats.fadeCount

  return (
    <Panel className="overflow-hidden">
      <div data-testid="statement-presser-series-stats">
        <div className="flex flex-wrap items-start justify-between gap-3 border-b border-brand-border/20 px-5 py-4">
        <div>
          <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
            Statement vs. Press Conference History
          </p>
          <h2 className="mt-0.5 text-base font-semibold text-content-primary">
            How often does the {catalystShortTitle} press conference reverse the statement?
          </h2>
        </div>
        <div className="flex items-center gap-2 font-mono text-[11px]">
          <span className="border border-brand-border/25 bg-app-bg px-2 py-0.5 text-content-secondary">
            n = {String(stats.eligibleCount)} complete 90m
          </span>
          {stats.smallSample ? (
            <span className="font-semibold text-brand-yellow">Small sample</span>
          ) : null}
        </div>
      </div>

      {stats.eligibleCount === 0 ? (
        <div className="px-5 py-6 text-center font-mono text-xs text-content-tertiary">
          No complete 90-minute statement + press conference windows in this cohort yet.
        </div>
      ) : (
        <div className="space-y-4 p-5">
          <dl className="grid grid-cols-1 gap-px border border-brand-border/20 bg-brand-border/20 sm:grid-cols-2">
            <div className="bg-app-bg/65 px-4 py-3">
              <dt className="font-mono text-[10px] uppercase tracking-[0.12em] text-content-tertiary">
                Full Reversal Rate (Directional Statements)
              </dt>
              <dd className="mt-1 flex flex-wrap items-baseline gap-2 font-mono">
                <span className="text-2xl font-bold tabular-nums text-brand-peach">
                  {stats.fullReversalPct != null
                    ? `${stats.fullReversalPct.toFixed(0)}%`
                    : `${String(stats.fullReversalCount)} of ${String(stats.directionalStatementCount)}`}
                </span>
                <span className="text-xs text-content-tertiary">
                  {stats.fullReversalPct != null
                    ? `(${String(stats.fullReversalCount)} of ${String(stats.directionalStatementCount)} directional)`
                    : stats.directionalStatementCount === 0
                      ? 'No directional statements'
                      : 'Small sample — raw counts only'}
                </span>
              </dd>
            </div>

            <div className="bg-app-bg/65 px-4 py-3">
              <dt className="font-mono text-[10px] uppercase tracking-[0.12em] text-content-tertiary">
                Opposite Presser Move (Full Reversal + Fade)
              </dt>
              <dd className="mt-1 flex flex-wrap items-baseline gap-2 font-mono">
                <span className="text-2xl font-bold tabular-nums text-brand-yellow">
                  {stats.anyOppositePresserPct != null
                    ? `${stats.anyOppositePresserPct.toFixed(0)}%`
                    : `${String(oppositeCount)} of ${String(stats.directionalStatementCount)}`}
                </span>
                <span className="text-xs text-content-tertiary">
                  {stats.anyOppositePresserPct != null
                    ? `(${String(oppositeCount)} of ${String(stats.directionalStatementCount)} directional)`
                    : 'Requires ≥ 5 directional statements for %'}
                </span>
              </dd>
            </div>
          </dl>

          {/* Proportional outcome bar */}
          <div className="space-y-2">
            <div className="flex h-2 w-full gap-0.5 overflow-hidden bg-app-bg" aria-hidden="true">
              {breakdown
                .filter((item) => item.count > 0)
                .map((item) => (
                  <span
                    key={item.key}
                    className={item.barClass}
                    style={{ width: `${String((100 * item.count) / stats.eligibleCount)}%` }}
                  />
                ))}
            </div>
            <div className="flex flex-wrap items-center gap-x-4 gap-y-1.5 font-mono text-[11px]">
              {breakdown.map((item) => (
                <span key={item.key} className="inline-flex items-center gap-1.5 text-content-secondary">
                  <span className={`inline-block h-2 w-2 ${item.barClass}`} aria-hidden="true" />
                  <span>
                    {item.label}: <strong className="text-content-primary">{String(item.count)}</strong>
                  </span>
                </span>
              ))}
            </div>
          </div>

          <p className="text-[11px] text-content-tertiary">
            Moves below {noiseFloorLabel} (5 bps) are treated as flat. Full reversal and partial fade
            require the +30m → +90m press-conference leg itself to move opposite to the initial +15m
            statement reaction.
          </p>
        </div>
      )}
      </div>
    </Panel>
  )
}
