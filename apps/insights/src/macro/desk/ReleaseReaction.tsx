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
import { dateLabel, symbol, timeLabel } from './format'
import { Source } from './StatementComparison'

function NearbyData({ report }: { report: EcbReport }) {
  const other = nearbyRelease(report)
  if (!other) return null
  return (
    <div className="md-note ecb-timing">
      <p>{other.label} · {timeLabel(other.publishedAt)} UTC · {Math.abs(other.offset)} minutes {other.offset < 0 ? 'before' : 'after'} the decision.
        {other.offset === 15 && ' The +15m close precedes the first US data minute. The move before the press conference includes that release.'}</p>
      {other.kind === 'ppi' ? <>
        <Link className="md-link" to={'/macro/ppi-' + other.publishedAt.slice(0, 10)}>US PPI report →</Link>
        <Source url={other.sourceUrl}>BLS release</Source>
      </> : <>
        <Link className="md-link" to={'/macro/gdp-' + other.publishedAt.slice(0, 10)}>US GDP report →</Link>
        <Link className="md-link" to={'/macro/pce-' + other.publishedAt.slice(0, 10)}>US PCE report →</Link>
        <Source url={other.sourceUrl}>GDP estimate</Source>
        <Source url={other.incomeUrl}>Personal income and outlays</Source>
      </>}
    </div>
  )
}

function Checkpoint({ value }: { value: MacroHorizonReturn }) {
  return (
    <div>
      <dt>+{value.horizon}<span className="sr-only"> PLXY return</span></dt>
      <dd>
        {value.returnPct == null ? <small>Pending</small> : <Move value={value.returnPct} />}
        {value.hasInteriorGap && <span className="md-warning"> *</span>}
      </dd>
    </div>
  )
}

export function ReleaseReaction({ snapshot, vm, metrics, peers = [], cohort, isolated, onClear, conference = false }: {
  snapshot: MacroEventSnapshot
  vm: MacroEventViewModel
  metrics: MacroWindowMetrics | null
  peers?: MacroSeriesReleaseRow[]
  cohort?: MacroCohortComparison
  isolated?: string
  onClear?: () => void
  conference?: boolean
}) {
  const [hideHistory, setHideHistory] = useState(false)
  const { event, catalyst } = snapshot
  const session = !conference && ((event.timingPrecision === 'day_only' && !event.effectiveAt) ||
    (!!metrics && snapshot.archivedSessionMetrics === metrics))
  const at = session && event.effectiveAt ? Date.parse(event.effectiveAt) / 1000 : null
  const releaseOffset = at == null ? undefined : metrics?.points.find(p => p.endTimestamp === at)?.offsetMinutes
  const raw = session || metrics?.mode === 'raw_plxy' || vm.phase === 'live_waiting' || !metrics?.referenceValid
  const end = conference ? 60 : catalyst.windowPostMinutes ?? 60
  const title = session ? 'PLXY · Tokyo session' : conference ? 'PLXY · Press conference'
    : vm.phase === 'live_waiting' ? 'Pre-release PLXY'
      : vm.phase === 'live_reaction' ? 'Live PLXY' : 'PLXY replay'
  const canCompare = !raw && peers.length > 0
  // The paths may be narrowed by estimate, surprise or overlapping releases.
  // Use that same sample and the usual minimum count for the visible rank.
  const rank = !isolated && !conference && !session && metrics?.return15m.eligibleForAggregate
    ? computeAbs15mRank(metrics.return15m.returnPct, peers.flatMap(p =>
        p.eligibleForPrice && p.return15mPct != null ? [p.return15mPct] : []))
    : null
  const withHistory = canCompare && (!hideHistory || !!isolated)
  const showBand = withHistory && !isolated && !!cohort?.pointwiseBand?.length
  const checkpoints = metrics && !raw ? [metrics.return15m, metrics.return60m, metrics.return90m]
    .filter((value): value is MacroHorizonReturn => !!value) : []
  const latest = vm.isLiveWindow && !conference ? metrics?.points.at(-1) : null
  const date = event.effectiveAt ?? event.sessionWindow?.startAt ?? event.originalScheduledAt
  return (
    <div className="md-reaction">
      <div className="md-between">
        <h2>{snapshot.companion && 'PCE + GDP · '}{title}</h2>
        {canCompare && !isolated && (
          <button type="button" className="md-btn" aria-pressed={withHistory}
            onClick={() => { setHideHistory(!hideHistory); }}>
            {withHistory ? 'Hide' : 'Show'} history · {peers.length}
          </button>
        )}
      </div>
      {(latest != null || checkpoints.length > 0) && (
        <dl className="md-checkpoint-strip" aria-label="PLXY checkpoints">
          {latest && (
            <div className="md-latest">
              <dt>{latest.provisional ? 'In progress' : 'Latest close'} · {timeLabel(latest.utcEndIso)} UTC</dt>
              <dd>
                {!raw && latest.returnPct != null && <Move value={latest.returnPct} />}
                <span>PLXY {latest.displayClose.toFixed(4)}</span>
              </dd>
            </div>
          )}
          {checkpoints.map(value => <Checkpoint key={value.horizon} value={value} />)}
          {rank && (
            <div className="md-label">
              <dt className="sr-only">Historical rank</dt>
              <dd>{rank.label}</dd>
            </div>
          )}
        </dl>
      )}
      {!metrics?.points.length ? (
        <p className="md-no-chart" role="status">{vm.isLiveWindow
          ? 'Waiting for PLXY prices. Past releases remain available below.'
          : 'No PLXY price window was recorded for this release.'}</p>
      ) : (
        <>
          <ReactionChart compact key={title} mode={raw ? 'raw_plxy' : 'relative'}
            activePoints={metrics.points} activeLabel={symbol(catalyst.key) + ' · ' + dateLabel(date, true)}
            peers={withHistory ? peers : []} pointwiseBand={showBand ? cohort.pointwiseBand : null}
            isolatedPeerSlug={withHistory ? isolated : null} onClearIsolation={onClear}
            primaryMarker={conference ? 'press_conference' : catalyst.key === 'boj' ? 'decision' : undefined}
            maxOffset={end} markers={conference ? [] : vm.markers} hideReleaseMarker={session} sessionReleaseOffset={releaseOffset} height={240} />
          {!conference && event.values.report?.kind === 'ecb' && <NearbyData report={event.values.report} />}
          <p className="md-note">
            {raw ? session ? event.effectiveAt ? 'Absolute PLXY · UTC. Decision at ' + timeLabel(event.effectiveAt) + ' UTC.' :
              'Absolute PLXY · UTC. The decision has no verified release minute.' :
              'Absolute PLXY until the pre-release close is final.' :
              'PLXY from the ' + (conference ? 'pre-conference' : 'pre-release') + ' close.'}
            {showBand && ' Shading marks the middle 50% of complete prior paths. The dashed line is their median.'}
            {conference && event.pressConferenceWindow && ' Conference began at ' + timeLabel(event.pressConferenceWindow.scheduledAt) + ' UTC.'}
            {checkpoints.some(value => value.hasInteriorGap) && ' * Missing minutes exclude this return from aggregates.'}
          </p>
        </>
      )}
    </div>
  )
}

export function ReactionDetails({ metrics, cohort, conference = false }: {
  metrics: MacroWindowMetrics | null
  cohort?: MacroCohortComparison
  conference?: boolean
}) {
  if (!metrics?.referenceValid) return null
  return (
    <>
      {metrics.takeaway && <p className="md-takeaway" data-testid="macro-takeaway">{metrics.takeaway}</p>}
      {!conference && metrics.statementPresserReversal && (
        <StatementPresserRecapCallout reversal={metrics.statementPresserReversal} stats={cohort?.statementPresserStats} />
      )}
      <LeverageScaleStrip metrics={metrics} />
    </>
  )
}
