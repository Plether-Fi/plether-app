import { useMemo, useRef, useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { SlidingGroup } from '../../components/SlidingGroup'
import { buildCohortComparisonFromRows } from '../math'
import type { MacroEventSnapshot, MacroManifest, MacroPolicyAction, MacroWindowPart } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { GROUPS, groupPaths, overlaps, releasePaths, type Group, type TimeWindow } from './analysis'
import { Choice, Segments, WindowControls } from './Controls'
import { dateLabel, eventTime, minute, scheduleLabel, symbol, timeLabel } from './format'
import { EarlyRisk, HistoricalOutcomes } from './HistoricalOutcomes'
import { PathsChart } from './PathsChart'
import { ReleaseHistory } from './ReleaseHistory'
import { ReactionDetails, ReleaseReaction } from './ReleaseReaction'
import { changeParams, readWindow, type ParamChanges } from './selection'

interface ReleaseProps {
  snapshot: MacroEventSnapshot
  vm: MacroEventViewModel
}

const actions: MacroPolicyAction[] = ['hike', 'hold', 'cut']

export function EventPlaybook({ snapshot, vm, historyOnly }: ReleaseProps & { historyOnly: boolean }) {
  const { catalyst } = snapshot
  const [params, setParams] = useSearchParams()
  const [highlight, setHighlight] = useState<string>()
  const [comparison, setComparison] = useState<string>()
  const chart = useRef<HTMLDivElement>(null)
  const longer = catalyst.windowPostMinutes === 90
  const ends = longer ? [15, 60, 90] : [15, 60]
  const window = historyOnly ? readWindow(params, ends) : { start: 0, end: 15 }
  const { start, end } = window

  // Use only the peers frozen into this release, including when revisiting an
  // old replay after the current series has gained more observations.
  const palette = useMemo(() => releasePaths({ catalyst, releases: snapshot.peers }), [catalyst, snapshot.peers])
  const policies = catalyst.category === 'central_bank'
    ? actions.filter(action => palette.some(path => path.row.policyAction === action)) : []
  const overlapCount = palette.filter(path => overlaps(path.row).length > 0).length
  const exclude = overlapCount > 0 && params.get('overlaps') === 'exclude'
  const complete = palette.filter(path => path.returns.length > end && (!exclude || !overlaps(path.row).length))
  const policy = policies.find(action => action === params.get('policy') && complete.some(p => p.row.policyAction === action))
  const byPolicy = policies.length > 0 && complete.length > 0 &&
    complete.every(path => path.row.eligibleForSurprise && path.row.surprise.direction === 'zero')
  const available = policy ? complete.filter(path => policy === path.row.policyAction) : complete
  const requested = params.get('group') ?? 'all'
  const matching = Object.hasOwn(GROUPS, requested) ? groupPaths(available, requested as Group) : []
  const group: Group = matching.length && matching.length < available.length ? requested as Group : 'all'
  const paths = groupPaths(available, group)
  const peers = paths.map(p => p.row)
  const isolated = peers.find(peer => peer.slug === comparison)?.slug
  const cohort = policy || exclude || group !== 'all' || paths.length !== snapshot.cohort.eligiblePriceCount
    ? buildCohortComparisonFromRows(catalyst, peers) : snapshot.cohort
  const rebase = start > 0 && params.get('base') === 'start'
  const compare = (slug?: string) => {
    setComparison(slug)
    if (slug) chart.current?.scrollIntoView({ block: 'nearest' })
  }
  const change = (changes: ParamChanges) => {
    setHighlight(undefined)
    setComparison(undefined)
    setParams(changeParams(params, changes), { replace: true })
  }
  const setWindow = (range: TimeWindow) => { change({ start: range.start, end: range.end }); }
  const hasFilters = policy != null || exclude || group !== 'all'
  const showPicker = policies.length > 0 && !byPolicy
  const historicalRisk = historyOnly || vm.phase === 'live_waiting'
  const showResults = !historicalRisk || paths.length > 0

  if (historyOnly && !palette.length) return (
    <div className="md-no-chart" role="status">
      <p>{vm.phase === 'recap' && vm.schedulingStatus !== 'cancelled' ? 'No PLXY price window was recorded for this release.' :
        'No comparable price paths have been published yet.'}</p>
      <Link to={'/macro/' + catalyst.key} className="md-link action-target">See the full {symbol(catalyst.key)} history →</Link>
    </div>
  )

  return (
    <>
      <div className={'md-release-grid' + (historyOnly ? '' : ' md-release-live')}>
        <div className="md-compare">
          <HistoricalOutcomes paths={byPolicy ? complete : available} group={group} window={window}
            byPolicy={byPolicy} policy={policy} action={snapshot.policyAction ?? snapshot.event.policyAction}
            onPolicy={value => { change({ policy: value, group: null }); }}
            actual={vm.schedulingStatus === 'delayed' ? 'unclassified' : vm.surprise.direction}
            onSelect={next => { change({ group: next === 'all' ? null : next }); }} />
          {(showPicker || overlapCount > 0) && (
            <div className="md-peer-filters">
              {showPicker && (
                <Choice label="Past policy decisions" value={policy ?? 'all'}
                  onChange={value => { change({ policy: value === 'all' ? null : value, group: null }); }}>
                  <option value="all">All decisions</option>
                  {policies.map(action => (
                    <option key={action} value={action}>
                      {action === 'hike' ? 'Hikes' : action === 'hold' ? 'Holds' : 'Cuts'}
                    </option>
                  ))}
                </Choice>
              )}
              {overlapCount > 0 && (
                <label>
                  <input type="checkbox" checked={exclude} onChange={() => { change({ overlaps: exclude ? null : 'exclude', group: null }); }} />
                  Exclude overlaps ({overlapCount})
                </label>
              )}
              {hasFilters && (
                <button type="button" className="md-link action-target" onClick={() => { change({ policy: null, overlaps: null, group: null }); }}>Reset</button>
              )}
            </div>
          )}
          {showResults && (
            <EarlyRisk catalyst={catalyst} paths={paths} current={historicalRisk ? undefined : vm.metrics?.earlyExcursion ?? null}
              basis={cohort.rangeBasisLabel} window={window} />
          )}
        </div>
        <div className="md-release-plot" ref={chart}>
          {historyOnly ? (
            <>
              <div className="md-between md-plot-title">
                <h2>{snapshot.companion ? 'PCE + GDP' : symbol(catalyst.key)} {paths.length === 1 ? 'path' : 'paths'} <span className="md-muted">· {paths.length}</span></h2>
                {start ? (
                  <div className="md-from">
                    <span className="md-label">PLXY from</span>
                    <Segments label="Chart baseline" options={['Pre-release', minute(start)]}
                      value={rebase ? minute(start) : 'Pre-release'}
                      onChange={value => { change({ base: value === 'Pre-release' ? null : 'start' }); }} />
                  </div>
                ) : <span className="md-label">PLXY from pre-release close</span>}
              </div>
              {paths.length ? (
                <PathsChart paths={paths} palette={palette} start={start} end={end} presser={!!catalyst.supportsStatementPresserReversal}
                  rebase={rebase} highlight={highlight} onStart={value => { setWindow({ start: value, end }); }} />
              ) : (
                <p className="md-no-chart" role="status">Try a shorter window or clear the filters.</p>
              )}
              <WindowControls window={window} ends={ends} onChange={setWindow} />
            </>
          ) : (
            <ReleaseReaction snapshot={snapshot} vm={vm} metrics={vm.metrics} peers={peers} cohort={cohort}
              isolated={isolated} onClear={() => { compare(); }} />
          )}
        </div>
      </div>
      {!historyOnly && <ReactionDetails metrics={vm.metrics} cohort={cohort} />}
      {paths.length > 0 && (
        <ReleaseHistory paths={paths} palette={palette} window={window} longer={longer} isolated={isolated}
          highlight={historyOnly ? setHighlight : undefined}
          onCompare={!historyOnly && vm.metrics?.referenceValid && vm.phase !== 'live_waiting' ? compare : undefined} />
      )}
    </>
  )
}

// The original absolute session stays available when the Bank subsequently
// confirms a release minute. Only the decision enters the timed comparison.
export function SessionPlaybook({ snapshot, vm, manifest, part, setPart }: ReleaseProps & {
  manifest: MacroManifest
  part: MacroWindowPart | 'tokyo'
  setPart: (part: MacroWindowPart | 'tokyo') => void
}) {
  const { event, catalyst } = snapshot
  const press = event.pressConferenceWindow
  const conference = part === 'press_conference' && !!snapshot.archivedPressConferenceMetrics
  const timed = !!event.effectiveAt
  const metrics = conference ? snapshot.archivedPressConferenceMetrics ?? null :
    part === 'tokyo' ? snapshot.archivedSessionMetrics ?? null : vm.metrics
  const showSession = !timed || part !== 'decision'
  const sessions = new Set(snapshot.peers.filter(peer => peer.activeWindowRevision != null).map(peer => peer.slug))
  const history = manifest.events.filter(item => {
    if (!sessions.has(item.slug)) return false
    if (conference) return item.pressConferenceWindow && item.activePressConferenceWindowRevision != null
    if (part === 'tokyo') return item.sessionWindow && (!item.effectiveAt || item.sessionWindow.archiveRevision != null)
    return true
  })
    .sort((a, b) => Date.parse(eventTime(b)) - Date.parse(eventTime(a)))
  return (
    <>
      <div className="md-session-detail">
        {snapshot.archivedPressConferenceMetrics || snapshot.archivedSessionMetrics ? (
          <SlidingGroup className="md-segments" role="group" aria-label="Session window">
            <button type="button" aria-pressed={part === 'decision'} onClick={() => { setPart('decision'); }}>
              {timed ? 'Decision' : 'Decision window'}</button>
            {snapshot.archivedSessionMetrics && <button type="button" aria-pressed={part === 'tokyo'}
              onClick={() => { setPart('tokyo') }}>Tokyo session</button>}
            {snapshot.archivedPressConferenceMetrics && <button type="button" aria-pressed={conference}
              onClick={() => { setPart('press_conference'); }}>
              Press conference{!timed && press && ' (' + timeLabel(press.scheduledAt) + ' UTC)'}
            </button>}
          </SlidingGroup>
        ) : (
          <>
            <h2>{event.sessionWindow?.label ?? 'Decision window'}</h2>
            <p className="md-note">The exact decision minute is unconfirmed. PLXY is tracked across the session.
              {press && <> The press conference has a separate window at <b>{timeLabel(press.scheduledAt)} UTC</b>.</>}</p>
          </>
        )}
        {showSession && (metrics != null || vm.phase === 'recap') && vm.schedulingStatus !== 'cancelled' && (
          <ReleaseReaction vm={vm} snapshot={snapshot} metrics={metrics} conference={conference} />
        )}
        {conference && metrics && (
          <EarlyRisk catalyst={catalyst} paths={[]} current={metrics.earlyExcursion} conference
            basis={metrics.evidenceLabel} window={{ start: 0, end: 15 }} />
        )}
      </div>
      {conference && <ReactionDetails metrics={metrics} conference />}
      {showSession && <section className="md-history" aria-label="Session replays">
        <h2>Session replays <span>· {history.length}</span></h2>
        {history.map(item => (
          <Link className="md-session-row" key={item.slug} to={'/macro/' + item.slug + (part === 'decision' ? '' : '?window=' + part)}>
            <span>{dateLabel(eventTime(item), true)}</span>
            <span className="md-table-extra">{conference && item.pressConferenceWindow
              ? timeLabel(item.pressConferenceWindow.scheduledAt)
              : part === 'tokyo' && item.sessionWindow
                ? timeLabel(item.sessionWindow.startAt) + '–' + timeLabel(item.sessionWindow.endAt)
                : scheduleLabel(item)} UTC</span>
            <span className="md-mono">{item.valuesSummary.firstActualText ?? '—'}</span>
            <span className="md-accent">Replay →</span>
          </Link>
        ))}
        {!history.length && <p className="md-note">No archived sessions yet.</p>}
      </section>}
    </>
  )
}
