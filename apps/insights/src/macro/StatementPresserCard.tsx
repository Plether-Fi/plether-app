import { Panel } from '../components/ui'
import { tone } from './desk/format'
import {
  formatSignedPct,
  formatStatementPresserOutcomeLabel,
} from './math.ts'
import type {
  MacroStatementPresserOutcome,
  MacroStatementPresserReversal,
  MacroStatementPresserStats,
} from './types.ts'

export function StatementPresserRecapCallout({ reversal, stats }: {
  reversal: MacroStatementPresserReversal
  stats?: MacroStatementPresserStats | null
}) {
  const legs = [
    ['Statement · 0–15m', reversal.statementReturn15mPct],
    ['Before press · 15–30m', reversal.prePresserDriftPct],
    ['Press · 30–90m', reversal.presserReturnPct],
    ['Net · 90m', reversal.totalReturn90mPct],
  ] as const
  return (
    <section className="md-presser" data-testid="statement-presser-recap">
      <div className="md-between">
        <h2>Statement and press conference</h2>
        <strong className="md-accent" data-reversal-outcome={reversal.outcome}>
          {formatStatementPresserOutcomeLabel(reversal.outcome)}
        </strong>
      </div>
      <dl>
        {legs.map(([label, change]) => (
          <div key={label}>
            <dt className="md-label">{label}</dt>
            <dd className={change == null ? 'md-muted' : tone(change)}>{formatSignedPct(change)}</dd>
          </div>
        ))}
      </dl>
      <p className="md-note">
        {reversal.hasInteriorGap ? 'Missing minutes exclude this release from reversal statistics. ' :
          !reversal.complete ? 'Awaiting the +90m close. ' : ''}
        {stats && stats.directionalStatementCount > 0 && (
          <>Prior directional statements · {stats.directionalStatementCount} total, {stats.fullReversalCount} full
            {' '}{stats.fullReversalCount === 1 ? 'reversal' : 'reversals'}, {stats.fadeCount} partial
            {' '}{stats.fadeCount === 1 ? 'fade' : 'fades'}. {stats.smallSample && 'Small sample. '}</>
        )}
        Reversals require an opposing press conference move. The noise floor is {reversal.noiseFloorPct.toFixed(2)}%
        {' '}({Math.round(reversal.noiseFloorPct * 100)} bps).
      </p>
    </section>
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
