import { SourceLanguage } from '../SourceLanguage'
import { useMessages } from '../../i18n/macro'
import { useState } from 'react'
import { Link } from 'react-router-dom'
import { nearbyRelease, type EcbReport } from '../ecb'
import { LeverageScaleStrip } from '../LeverageScaleStrip'
import { computeAbs15mRank } from '../math'
import { ReactionChart } from '../ReactionChart'
import { StatementPresserRecapCallout } from '../StatementPresserCard'
import type {
  MacroCohortComparison, MacroEventSnapshot, MacroHorizonReturn, MacroSeriesReleaseRow, MacroWindowMetrics,
} from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { Move } from './Controls'
import { symbol } from './format'
import { Source } from './StatementComparison'

function NearbyData({ report }: { report: EcbReport }) {
  const i18n = useMessages()
  const other = nearbyRelease(report)
  if (!other) return null
  return (
    <div className="md-note ecb-timing">
      <p>{i18n.t('macro.utcMinutesTheDecision', {
        label: i18n.t(other.kind === 'ppi' ? 'macro.usPpi' : 'macro.usGdpAndIncome'),
        timeLabel: i18n.timeLabel(other.publishedAt),
        offset: Math.abs(other.offset),
        state: other.offset < 0 ? i18n.t('macro.before') : i18n.t('macro.after'),
        offset2: other.offset === 15 && i18n.t('macro.the15mClosePrecedesTheFirst'),
      })}</p>
      {other.kind === 'ppi' ? <>
        <Link className="md-link" to={'/macro/ppi-' + other.publishedAt.slice(0, 10)}>{i18n.t('macro.usPpiReport')}</Link>
        <Source url={other.sourceUrl}>{i18n.t('macro.blsRelease2')}</Source>
      </> : <>
        <Link className="md-link" to={'/macro/gdp-' + other.publishedAt.slice(0, 10)}>{i18n.t('macro.bea.gdpReport')} →</Link>
        <Link className="md-link" to={'/macro/pce-' + other.publishedAt.slice(0, 10)}>{i18n.t('macro.bea.pceReport')} →</Link>
        <Source url={other.sourceUrl}>{i18n.t('macro.gdpEstimate')}</Source>
        <Source url={other.incomeUrl}>{i18n.t('macro.personalIncomeAndOutlays')}</Source>
      </>}
    </div>
  )
}

function Checkpoint({ value }: { value: MacroHorizonReturn }) {
  const i18n = useMessages()
  return (
    <div>
      <dt>{i18n.minute(parseInt(value.horizon, 10))}<span className="sr-only">{i18n.t('macro.plxyReturn')}</span></dt>
      <dd>
        {value.returnPct == null ? <small>{i18n.t('macro.pending')}</small> : <Move value={value.returnPct} />}
        {value.hasInteriorGap && <span className="md-warning"> *</span>}
      </dd>
    </div>
  )
}

export function ReleaseReaction({
  snapshot,
  vm,
  metrics,
  peers = [],
  cohort,
  isolated,
  onClear,
  conference = false,
}: {
  snapshot: MacroEventSnapshot
  vm: MacroEventViewModel
  metrics: MacroWindowMetrics | null
  peers?: MacroSeriesReleaseRow[]
  cohort?: MacroCohortComparison
  isolated?: string
  onClear?: () => void
  conference?: boolean
}) {
  const i18n = useMessages()
  const [hideHistory, setHideHistory] = useState(false)
  const { event, catalyst } = snapshot
  const session =
    !conference &&
    ((event.timingPrecision === 'day_only' && !event.effectiveAt) || (!!metrics && snapshot.archivedSessionMetrics === metrics))
  const at = session && event.effectiveAt ? Date.parse(event.effectiveAt) / 1000 : null
  const releaseOffset = at == null ? undefined : metrics?.points.find(p => p.endTimestamp === at)?.offsetMinutes
  const raw = session || metrics?.mode === 'raw_plxy' || vm.phase === 'live_waiting' || !metrics?.referenceValid
  const end = conference ? 60 : (catalyst.windowPostMinutes ?? 60)
  const windowKey = session ? 'tokyo' : conference ? 'press_conference' : vm.phase
  const title = session
    ? i18n.t('macro.plxyTokyoSession')
    : conference
      ? i18n.t('macro.plxyPressConference')
      : vm.phase === 'live_waiting'
        ? i18n.t('macro.preReleasePlxy')
        : vm.phase === 'live_reaction'
          ? i18n.t('macro.livePlxy')
          : i18n.t('macro.plxyReplay')
  const canCompare = !raw && peers.length > 0
  // The paths may be narrowed by estimate, surprise or overlapping releases.
  // Use that same sample and the usual minimum count for the visible rank.
  const rank = !isolated && !conference && !session && metrics?.return15m.eligibleForAggregate
    ? computeAbs15mRank(metrics.return15m.returnPct, peers.flatMap(p =>
        p.eligibleForPrice && p.return15mPct != null ? [p.return15mPct] : []))
    : null
  const withHistory = canCompare && (!hideHistory || !!isolated)
  const showBand = withHistory && !isolated && !!cohort?.pointwiseBand?.length
  const checkpoints =
    metrics && !raw
      ? [metrics.return15m, metrics.return60m, metrics.return90m].filter((value): value is MacroHorizonReturn => !!value)
      : []
  const latest = vm.isLiveWindow && !conference ? metrics?.points.at(-1) : null
  const date = event.effectiveAt ?? event.sessionWindow?.startAt ?? event.originalScheduledAt
  return (
    <div className="md-reaction">
      <div className="md-between">
        <h2>{snapshot.companion && i18n.t('macro.bea.pair') + ' · '}{title}</h2>
        {canCompare && !isolated && (
          <button
            type="button"
            className="md-btn"
            aria-pressed={withHistory}
            onClick={() => {
              setHideHistory(!hideHistory)
            }}
          >
            {i18n.t('macro.stateHistoryCount', {
              state: withHistory ? i18n.t('macro.hide') : i18n.t('macro.show'),
              count: peers.length,
            })}
          </button>
        )}
      </div>
      {(latest != null || checkpoints.length > 0) && (
        <dl className="md-checkpoint-strip" aria-label={i18n.t('macro.plxyCheckpoints')}>
          {latest && (
            <div className="md-latest">
              <dt>
                {latest.provisional ? i18n.t('macro.inProgress') : i18n.t('macro.latestClose')} ·{' '}
                {i18n.timeLabel(latest.utcEndIso)} UTC
              </dt>
              <dd>
                {!raw && latest.returnPct != null && <Move value={latest.returnPct} />}
                <span>PLXY {i18n.decimal(latest.displayClose, 4)}</span>
              </dd>
            </div>
          )}
          {checkpoints.map(value => (
            <Checkpoint key={value.horizon} value={value} />
          ))}
          {rank && (
            <div className="md-label">
              <dt className="sr-only">{i18n.t('macro.historicalRank')}</dt>
              <dd>{i18n.t('macro.rankByMove', { rank: rank.rank, total: rank.total, ties: rank.ties })}</dd>
            </div>
          )}
        </dl>
      )}
      {!metrics?.points.length ? (
        <p className="md-no-chart" role="status">
          {vm.isLiveWindow ? i18n.t('macro.waitingForPlxyPricesPastReleases') : i18n.t('macro.noPlxyPriceWindowWasRecorded')}
        </p>
      ) : (
        <>
          <ReactionChart
            compact
            key={event.slug + ':' + windowKey}
            mode={raw ? 'raw_plxy' : 'relative'}
            activePoints={metrics.points}
            activeLabel={symbol(catalyst.key) + ' · ' + i18n.dateLabel(date, true)}
            peers={withHistory ? peers : []}
            pointwiseBand={showBand ? cohort.pointwiseBand : null}
            isolatedPeerSlug={withHistory ? isolated : null}
            onClearIsolation={onClear}
            primaryMarker={conference ? 'press_conference' : catalyst.key === 'boj' ? 'decision' : undefined}
            maxOffset={end}
            markers={conference ? [] : vm.markers}
            hideReleaseMarker={session}
            sessionReleaseOffset={releaseOffset}
            height={240}
          />
          {!conference && event.values.report?.kind === 'ecb' && <NearbyData report={event.values.report} />}
          <p className="md-note">
            {raw
              ? session
                ? event.effectiveAt
                  ? i18n.t('macro.absolutePlxyUtcDecisionAtUtc', { timeLabel: i18n.timeLabel(event.effectiveAt) })
                  : i18n.t('macro.absolutePlxyUtcTheDecisionHas')
                : i18n.t('macro.absolutePlxyUntilThePreRelease')
              : i18n.t(conference ? 'macro.fromBeforePress' : 'macro.fromBeforeRelease')}
            {showBand && i18n.t('macro.shadingMarksTheMiddle50Of')}
            {conference &&
              event.pressConferenceWindow &&
              i18n.t('macro.conferenceBeganAtUtc', {
                timeLabel: i18n.timeLabel(event.pressConferenceWindow.scheduledAt),
              })}
            {checkpoints.some(value => value.hasInteriorGap) && i18n.t('macro.missingMinutesExcludeThisReturnFrom')}
          </p>
        </>
      )}
    </div>
  )
}

export function ReactionDetails({
  metrics,
  cohort,
  conference = false,
}: {
  metrics: MacroWindowMetrics | null
  cohort?: MacroCohortComparison
  conference?: boolean
}) {
  if (!metrics?.referenceValid) return null
  return (
    <>
      {metrics.takeaway && (
        <p className="md-takeaway" data-testid="macro-takeaway">
          <span lang="en" dir="ltr">
            {metrics.takeaway}
          </span>{' '}
          <SourceLanguage />
        </p>
      )}
      {!conference && metrics.statementPresserReversal && (
        <StatementPresserRecapCallout reversal={metrics.statementPresserReversal} stats={cohort?.statementPresserStats} />
      )}
      <LeverageScaleStrip metrics={metrics} />
    </>
  )
}
