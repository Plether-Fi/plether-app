import { useMessages } from '../i18n/macro'
import { Panel } from '../components/ui'
import { tone } from './desk/format'
import type {
  MacroStatementPresserOutcome,
  MacroStatementPresserReversal,
  MacroStatementPresserStats,
} from './types.ts'

export function StatementPresserRecapCallout({ reversal, stats }: {
  reversal: MacroStatementPresserReversal
  stats?: MacroStatementPresserStats | null
}) {
  const i18n = useMessages()
  const legs = [
    [i18n.t('macro.statement015m'), reversal.statementReturn15mPct],
    [i18n.t('macro.beforePress1530m'), reversal.prePresserDriftPct],
    [i18n.t('macro.press3090m'), reversal.presserReturnPct],
    [i18n.t('macro.net90m'), reversal.totalReturn90mPct],
  ] as const
  return (
    <section className="md-presser" data-testid="statement-presser-recap">
      <div className="md-between">
        <h2>{i18n.t('macro.statementAndPressConference')}</h2>
        <strong className="md-accent" data-reversal-outcome={reversal.outcome}>
          {i18n.outcome(reversal.outcome)}
        </strong>
      </div>
      <dl>
        {legs.map(([label, change]) => (
          <div key={label}>
            <dt className="md-label">{label}</dt>
            <dd className={change == null ? 'md-muted' : tone(change)}>{change == null ? '—' : i18n.percent(change, 3, true)}</dd>
          </div>
        ))}
      </dl>
      <p className="md-note">
        {i18n.rich('macro.reversalsRequireAnOpposingPressConference', {
          state: reversal.hasInteriorGap ? i18n.t('macro.missingMinutesExcludeThisReleaseFrom') :
          !reversal.complete ? i18n.t('macro.awaitingThe90mClose') : '',
          stats: stats && stats.directionalStatementCount > 0 && (
          <>{i18n.t('macro.priorDirectionalStatementsTotalFullreversalcountPlural', {
            directionalStatementCount: stats.directionalStatementCount,
            fullReversalCount: stats.fullReversalCount,
            fadeCount: stats.fadeCount,
            smallSample: stats.smallSample && i18n.t('macro.smallSample'),
          })}</>
        ),
          pct: i18n.pct(reversal.noiseFloorPct, 2),
          noiseFloorPct: Math.round(reversal.noiseFloorPct * 100),
        })}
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
  const i18n = useMessages()
  const noiseFloorLabel = i18n.pct(stats.noiseFloorPct, 2)
  const breakdown: {
    key: MacroStatementPresserOutcome
    label: string
    count: number
    barClass: string
  }[] = [
    {
      key: 'full_reversal',
      label: i18n.t('macro.fullReversal'),
      count: stats.fullReversalCount,
      barClass: 'bg-brand-orange',
    },
    {
      key: 'fade',
      label: i18n.t('macro.partialFade'),
      count: stats.fadeCount,
      barClass: 'bg-brand-yellow',
    },
    {
      key: 'continuation',
      label: i18n.t('macro.continuation'),
      count: stats.continuationCount,
      barClass: 'bg-positive',
    },
    {
      key: 'pre_presser_reversal',
      label: i18n.t('macro.prePresser'),
      count: stats.prePresserReversalCount,
      barClass: 'bg-brand-peach/70',
    },
    {
      key: 'flat_presser',
      label: i18n.t('macro.flatPresser'),
      count: stats.flatPresserCount,
      barClass: 'bg-content-tertiary/55',
    },
    {
      key: 'flat_statement',
      label: i18n.t('macro.flatStmt'),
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
          <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-interactive">
            {i18n.t('macro.statementVsPressConferenceHistory')}
          </p>
          <h2 className="mt-0.5 text-base font-semibold text-content-primary">
            {i18n.t('macro.howOftenDoesThePressConference', { catalystShortTitle })}
          </h2>
        </div>
        <div className="flex items-center gap-2 font-mono text-xs">
          <span className="border border-brand-border/25 bg-app-bg px-2 py-0.5 text-content-secondary">
            {i18n.t('macro.nComplete90m', { eligibleCount: i18n.number(stats.eligibleCount) })}
          </span>
          {stats.smallSample ? (
            <span className="font-semibold text-warning">{i18n.t('macro.smallSample2')}</span>
          ) : null}
        </div>
      </div>

      {stats.eligibleCount === 0 ? (
        <div className="px-5 py-6 text-center font-mono text-xs text-content-tertiary">
          {i18n.t('macro.noComplete90MinuteStatementPress')}
        </div>
      ) : (
        <div className="space-y-4 p-5">
          <dl className="grid grid-cols-1 gap-px border border-brand-border/20 bg-brand-border/20 sm:grid-cols-2">
            <div className="bg-app-bg/65 px-4 py-3">
              <dt className="font-mono text-2xs uppercase tracking-kicker text-content-tertiary">
                {i18n.t('macro.fullReversalRateDirectionalStatements')}
              </dt>
              <dd className="mt-1 flex flex-wrap items-baseline gap-2 font-mono">
                <span className="text-2xl font-bold tabular-nums text-interactive">
                  {stats.fullReversalPct != null
                    ? i18n.pct(stats.fullReversalPct, 0)
                    : i18n.t('macro.fullreversalcountOfDirectionalstatementcount', {
                      fullReversalCount: i18n.number(stats.fullReversalCount),
                      directionalStatementCount: i18n.number(stats.directionalStatementCount),
                    })}
                </span>
                <span className="text-xs text-content-tertiary">
                  {stats.fullReversalPct != null
                    ? i18n.t('macro.ofDirectional', {
                      fullReversalCount: i18n.number(stats.fullReversalCount),
                      directionalStatementCount: i18n.number(stats.directionalStatementCount),
                    })
                    : stats.directionalStatementCount === 0
                      ? i18n.t('macro.noDirectionalStatements')
                      : i18n.t('macro.smallSampleRawCountsOnly')}
                </span>
              </dd>
            </div>

            <div className="bg-app-bg/65 px-4 py-3">
              <dt className="font-mono text-2xs uppercase tracking-kicker text-content-tertiary">
                {i18n.t('macro.oppositePresserMoveFullReversalFade')}
              </dt>
              <dd className="mt-1 flex flex-wrap items-baseline gap-2 font-mono">
                <span className="text-2xl font-bold tabular-nums text-warning">
                  {stats.anyOppositePresserPct != null
                    ? i18n.pct(stats.anyOppositePresserPct, 0)
                    : i18n.t('macro.oppositecountOfDirectionalstatementcount', {
                      oppositeCount: i18n.number(oppositeCount),
                      directionalStatementCount: i18n.number(stats.directionalStatementCount),
                    })}
                </span>
                <span className="text-xs text-content-tertiary">
                  {stats.anyOppositePresserPct != null
                    ? i18n.t('macro.oppositecountOfDirectionalstatementcountDirectional', {
                      oppositeCount: i18n.number(oppositeCount),
                      directionalStatementCount: i18n.number(stats.directionalStatementCount),
                    })
                    : i18n.t('macro.requires5DirectionalStatementsFor')}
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
            <div className="flex flex-wrap items-center gap-x-4 gap-y-1.5 font-mono text-xs">
              {breakdown.map((item) => (
                <span key={item.key} className="inline-flex items-center gap-1.5 text-content-secondary">
                  <span className={`inline-block h-2 w-2 ${item.barClass}`} aria-hidden="true" />
                  <span>
                    {item.label}: <strong className="text-content-primary">{i18n.number(item.count)}</strong>
                  </span>
                </span>
              ))}
            </div>
          </div>

          <p className="text-xs text-content-tertiary">
            {i18n.t('macro.movesBelow5BpsAreTreated', { noiseFloorLabel })}
          </p>
        </div>
      )}
      </div>
    </Panel>
  )
}
