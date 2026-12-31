import { useMessages } from '../../i18n/macro'
import { useMemo, useRef, useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { SlidingGroup } from '../../components/SlidingGroup'
import { buildCohortComparisonFromRows } from '../math'
import type { MacroEventSnapshot, MacroManifest, MacroPolicyAction, MacroWindowPart } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { isGroup, groupPaths, overlaps, releasePaths, type Group, type TimeWindow } from './analysis'
import { Choice, Segments, WindowControls } from './Controls'
import { eventTime, symbol } from './format'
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
  const i18n = useMessages()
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
  const policies =
    catalyst.category === 'central_bank' ? actions.filter(action => palette.some(path => path.row.policyAction === action)) : []
  const overlapCount = palette.filter(path => overlaps(path.row).length > 0).length
  const exclude = overlapCount > 0 && params.get('overlaps') === 'exclude'
  const complete = palette.filter(path => path.returns.length > end && (!exclude || !overlaps(path.row).length))
  const policy = policies.find(action => action === params.get('policy') && complete.some(p => p.row.policyAction === action))
  const byPolicy =
    policies.length > 0 &&
    complete.length > 0 &&
    complete.every(path => path.row.eligibleForSurprise && path.row.surprise.direction === 'zero')
  const available = policy ? complete.filter(path => policy === path.row.policyAction) : complete
  const value = params.get('group') ?? 'all'
  const requested = isGroup(value) ? value : 'all'
  const matching = groupPaths(available, requested)
  const group: Group = matching.length && matching.length < available.length ? requested : 'all'
  const paths = groupPaths(available, group)
  const peers = paths.map(p => p.row)
  const isolated = peers.find(peer => peer.slug === comparison)?.slug
  const cohort =
    policy || exclude || group !== 'all' || paths.length !== snapshot.cohort.eligiblePriceCount
      ? buildCohortComparisonFromRows(catalyst, peers)
      : snapshot.cohort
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
  const setWindow = (range: TimeWindow) => {
    change({ start: range.start, end: range.end })
  }
  const hasFilters = policy != null || exclude || group !== 'all'
  const showPicker = policies.length > 0 && !byPolicy
  const historicalRisk = historyOnly || vm.phase === 'live_waiting'
  const showResults = !historicalRisk || paths.length > 0

  if (historyOnly && !palette.length)
    return (
      <div className="md-no-chart" role="status">
        <p>
          {vm.phase === 'recap' && vm.schedulingStatus !== 'cancelled'
            ? i18n.t('macro.noPlxyPriceWindowWasRecorded')
            : i18n.t('macro.noComparablePricePathsHaveBeen')}
        </p>
        <Link to={'/macro/' + catalyst.key} className="md-link action-target">
          {i18n.t('macro.seeTheFullHistory', { symbol: symbol(catalyst.key) })}
        </Link>
      </div>
    )

  return (
    <>
      <div className={'md-release-grid' + (historyOnly ? '' : ' md-release-live')}>
        <div className="md-compare">
          <HistoricalOutcomes
            paths={byPolicy ? complete : available}
            group={group}
            window={window}
            byPolicy={byPolicy}
            policy={policy}
            action={snapshot.policyAction ?? snapshot.event.policyAction}
            onPolicy={value => {
              change({ policy: value, group: null })
            }}
            actual={vm.schedulingStatus === 'delayed' ? 'unclassified' : vm.surprise.direction}
            onSelect={next => {
              change({ group: next === 'all' ? null : next })
            }}
          />
          {(showPicker || overlapCount > 0) && (
            <div className="md-peer-filters">
              {showPicker && (
                <Choice
                  label={i18n.t('macro.pastPolicyDecisions')}
                  value={policy ?? 'all'}
                  onChange={value => {
                    change({ policy: value === 'all' ? null : value, group: null })
                  }}
                >
                  <option value="all">{i18n.t('macro.allDecisions')}</option>
                  {policies.map(action => (
                    <option key={action} value={action}>
                      {action === 'hike'
                        ? i18n.t('macro.hikes')
                        : action === 'hold'
                          ? i18n.t('macro.holds')
                          : i18n.t('macro.cuts')}
                    </option>
                  ))}
                </Choice>
              )}
              {overlapCount > 0 && (
                <label>
                  <input
                    type="checkbox"
                    checked={exclude}
                    onChange={() => {
                      change({ overlaps: exclude ? null : 'exclude', group: null })
                    }}
                  />
                  {i18n.t('macro.excludeOverlapsOverlapcount', { overlapCount })}
                </label>
              )}
              {hasFilters && (
                <button
                  type="button"
                  className="md-link action-target"
                  onClick={() => {
                    change({ policy: null, overlaps: null, group: null })
                  }}
                >
                  {i18n.t('macro.reset')}
                </button>
              )}
            </div>
          )}
          {showResults && (
            <EarlyRisk
              catalyst={catalyst}
              paths={paths}
              current={historicalRisk ? undefined : (vm.metrics?.earlyExcursion ?? null)}
              basis={i18n.basis(cohort.rangeBasis)}
              window={window}
            />
          )}
        </div>
        <div className="md-release-plot" ref={chart}>
          {historyOnly ? (
            <>
              <div className="md-between md-plot-title">
                <h2>
                  {snapshot.companion ? i18n.t('macro.bea.pair') : symbol(catalyst.key)} {paths.length === 1 ? i18n.t('macro.path') : i18n.t('macro.paths')}{' '}
                  <span className="md-muted">· {i18n.number(paths.length)}</span>
                </h2>
                {start ? (
                  <div className="md-from">
                    <span className="md-label">{i18n.t('macro.plxyFrom')}</span>
                    <Segments
                      label={i18n.t('macro.chartBaseline')}
                      options={[0, start]}
                      renderOption={value => i18n.minute(value, i18n.t('macro.preRelease'))}
                      value={rebase ? start : 0}
                      onChange={value => {
                        change({ base: value === 0 ? null : 'start' })
                      }}
                    />
                  </div>
                ) : (
                  <span className="md-label">{i18n.t('macro.plxyFromPreReleaseClose')}</span>
                )}
              </div>
              {paths.length ? (
                <PathsChart
                  paths={paths}
                  palette={palette}
                  start={start}
                  end={end}
                  presser={!!catalyst.supportsStatementPresserReversal}
                  rebase={rebase}
                  highlight={highlight}
                  onStart={value => {
                    setWindow({ start: value, end })
                  }}
                />
              ) : (
                <p className="md-no-chart" role="status">
                  {i18n.t('macro.tryAShorterWindowOrClear')}
                </p>
              )}
              <WindowControls window={window} ends={ends} onChange={setWindow} />
            </>
          ) : (
            <ReleaseReaction
              snapshot={snapshot}
              vm={vm}
              metrics={vm.metrics}
              peers={peers}
              cohort={cohort}
              isolated={isolated}
              onClear={() => {
                compare()
              }}
            />
          )}
        </div>
      </div>
      {!historyOnly && <ReactionDetails metrics={vm.metrics} cohort={cohort} />}
      {paths.length > 0 && (
        <ReleaseHistory
          paths={paths}
          palette={palette}
          window={window}
          longer={longer}
          isolated={isolated}
          highlight={historyOnly ? setHighlight : undefined}
          onCompare={!historyOnly && vm.metrics?.referenceValid && vm.phase !== 'live_waiting' ? compare : undefined}
        />
      )}
    </>
  )
}

// The original absolute session stays available when the Bank subsequently
// confirms a release minute. Only the decision enters the timed comparison.
export function SessionPlaybook({
  snapshot,
  vm,
  manifest,
  part,
  setPart,
}: ReleaseProps & {
  manifest: MacroManifest
  part: MacroWindowPart | 'tokyo'
  setPart: (part: MacroWindowPart | 'tokyo') => void
}) {
  const i18n = useMessages()
  const { event, catalyst } = snapshot
  const press = event.pressConferenceWindow
  const conference = part === 'press_conference' && !!snapshot.archivedPressConferenceMetrics
  const timed = !!event.effectiveAt
  const metrics = conference
    ? (snapshot.archivedPressConferenceMetrics ?? null)
    : part === 'tokyo'
      ? (snapshot.archivedSessionMetrics ?? null)
      : vm.metrics
  const showSession = !timed || part !== 'decision'
  const sessions = new Set(snapshot.peers.filter(peer => peer.activeWindowRevision != null).map(peer => peer.slug))
  const history = manifest.events
    .filter(item => {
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
          <SlidingGroup className="md-segments" role="group" aria-label={i18n.t('macro.sessionWindow')}>
            <button
              type="button"
              aria-pressed={part === 'decision'}
              onClick={() => {
                setPart('decision')
              }}
            >
              {timed ? i18n.t('macro.decision') : i18n.t('macro.decisionWindow')}
            </button>
            {snapshot.archivedSessionMetrics && (
              <button
                type="button"
                aria-pressed={part === 'tokyo'}
                onClick={() => {
                  setPart('tokyo')
                }}
              >
                {i18n.t('macro.tokyoSession')}
              </button>
            )}
            {snapshot.archivedPressConferenceMetrics && (
              <button
                type="button"
                aria-pressed={conference}
                onClick={() => {
                  setPart('press_conference')
                }}
              >
                {i18n.t('macro.pressConference', {
                  value: !timed && press && i18n.t('macro.timelabelUtc', { timeLabel: i18n.timeLabel(press.scheduledAt) }),
                })}
              </button>
            )}
          </SlidingGroup>
        ) : (
          <>
            <h2>{event.sessionWindow ? i18n.tokyoSession(event.sessionWindow) : i18n.t('macro.decisionWindow')}</h2>
            <p className="md-note">
              {i18n.rich('macro.theExactDecisionMinuteIsUnconfirmed', {
                press: press && (
                  <>
                    {i18n.rich('macro.thePressConferenceHasASeparate', {
                      value: <b>{i18n.timeLabel(press.scheduledAt)} UTC</b>,
                    })}
                  </>
                ),
              })}
            </p>
          </>
        )}
        {showSession && (metrics != null || vm.phase === 'recap') && vm.schedulingStatus !== 'cancelled' && (
          <ReleaseReaction vm={vm} snapshot={snapshot} metrics={metrics} conference={conference} />
        )}
        {conference && metrics && (
          <EarlyRisk
            catalyst={catalyst}
            paths={[]}
            current={metrics.earlyExcursion}
            conference
            basis={i18n.evidence(metrics)}
            window={{ start: 0, end: 15 }}
          />
        )}
      </div>
      {conference && <ReactionDetails metrics={metrics} conference />}
      {showSession && (
        <section className="md-history" aria-label={i18n.t('macro.sessionReplays')}>
          <h2>
            {i18n.t('macro.sessionReplays2')}
            <span>· {i18n.number(history.length)}</span>
          </h2>
          {history.map(item => (
            <Link
              className="md-session-row"
              key={item.slug}
              to={'/macro/' + item.slug + (part === 'decision' ? '' : '?window=' + part)}
            >
              <span>{i18n.dateLabel(eventTime(item), true)}</span>
              <span className="md-table-extra">
                {conference && item.pressConferenceWindow
                  ? i18n.timeLabel(item.pressConferenceWindow.scheduledAt)
                  : part === 'tokyo' && item.sessionWindow
                    ? i18n.timeLabel(item.sessionWindow.startAt) + '–' + i18n.timeLabel(item.sessionWindow.endAt)
                    : i18n.scheduleLabel(item)}{' '}
                UTC
              </span>
              <span className="md-mono">{i18n.manifestValue(item.valuesSummary.firstActualText, item.catalyst) ?? '—'}</span>
              <span className="md-accent">{i18n.t('macro.replay2')}</span>
            </Link>
          ))}
          {!history.length && <p className="md-note">{i18n.t('macro.noArchivedSessionsYet')}</p>}
        </section>
      )}
    </>
  )
}
