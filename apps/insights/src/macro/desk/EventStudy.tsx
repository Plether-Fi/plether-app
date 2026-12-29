import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { useQuery } from '@tanstack/react-query'
import { trackInteraction } from '../../analytics/client'
import { macroSeriesOptions } from '../../api/macro'
import { SlidingGroup } from '../../components/SlidingGroup'
import { EmptyState, ErrorState, LoadingState } from '../../components/ui'
import { EventMeta } from '../EventBrief'
import { MacroCountdown } from '../MacroCountdown'
import type { MacroCatalyst, MacroManifest } from '../types'
import { adverse, GROUPS, groupByEstimate, groupPaths, reactionGroups, releasePaths, type Group, type ReleasePath, type RiskSettings, type TimeWindow } from './analysis'
import { estimateNames } from '../bea'
import { SAMPLE_MEDIAN_MIN, formatReferencePeriod } from '../math'
import type { CalendarEntry } from './calendar'
import { Segments, WindowControls } from './Controls'
import { DeskShare } from './DeskShare'
import { dateLabel, eventTime, eventTitle, minute, percent, scheduleLabel, symbol } from './format'
import { PathsChart } from './PathsChart'
import { changeParams, CHECKPOINTS, readRisk, readWindow, SCAN_ENDS, scannerLink } from './selection'
import { Checkpoints, PastReleases, StudyStats } from './StudyResults'

export function EventHeading({ entry, offset, live, replay, latest, onBack, onReplay }: {
  entry: CalendarEntry
  offset: number
  live: boolean
  replay?: ReleasePath
  latest?: ReleasePath
  onBack?: () => void
  onReplay?: (path: ReleasePath) => void
}) {
  const { next, catalyst } = entry
  const values = next?.valuesSummary
  const title = eventTitle(catalyst)
  const release = replay?.row ?? next
  return (
    <header className="md-event-header">
      <h1>{replay ? symbol(catalyst.key) + ' · ' + dateLabel(replay.date, true) : title}</h1>
      <EventMeta catalyst={catalyst} note={!replay && next?.scheduleNotice && <p>{next.scheduleNotice}</p>}
        showNote={next?.schedulingStatus === 'rescheduled'}>
        {replay ? (
          <>
            <span>Actual <b>{replay.row.firstActualText ?? '—'}</b></span>
            <span>Forecast <b>{replay.row.consensusText ?? '—'}</b></span>
            {replay.row.eligibleForSurprise && <b>{replay.row.surprise.label}</b>}
          </>
        ) : next ? (
          <>
            <Link to={'/macro/' + next.slug} className={live ? 'md-up' : 'md-link'}>
              {live ? 'Live · ' : ''}{dateLabel(eventTime(next), true)} · {scheduleLabel(next)} UTC →
            </Link>
            {values?.previousText && <span>Previous <b>{values.previousText}</b></span>}
            {values?.firstActualText && <span>Actual <b>{values.firstActualText}</b></span>}
            <span>{values?.consensusText ? <>Forecast <b>{values.consensusText}</b></> : 'Forecast pending'}</span>
            {next.effectiveAt && (
              <MacroCountdown effectiveAt={next.effectiveAt} schedulingStatus={next.schedulingStatus}
                timingPrecision={next.timingPrecision} windowPostMinutes={next.windowPostMinutes}
                serverClockOffsetMs={offset} compact />
            )}
            {next.sessionWindow && !next.effectiveAt && <span>Tokyo session · Decision minute pending</span>}
            {!!next.overlappingReleases?.length && <span className="md-warning" title={next.overlappingReleases.join(', ')}>Overlap</span>}
          </>
        ) : <span>Next release unscheduled</span>}
        {release?.gdpEstimate && <span>{formatReferencePeriod(release.referencePeriod)} · {estimateNames[release.gdpEstimate]} estimate</span>}
        {release?.companion && <Link className="md-link" to={'/macro/' + release.companion.slug}>
          Shared PLXY window with {symbol(release.companion.catalyst)} →
        </Link>}
      </EventMeta>
      <div className="md-event-actions">
        {replay ? (
          <button type="button" className="md-btn" onClick={onBack} aria-label={'Back to history for ' + symbol(catalyst.key)}>
            ← Back <span className="md-extra">to history</span>
          </button>
        ) : latest && onReplay ? (
          <button type="button" className="md-btn" onClick={() => { onReplay(latest); }}
            aria-label={'Replay ' + dateLabel(latest.date) + ' ' + symbol(catalyst.key)}>
            <svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="1.8" aria-hidden="true">
              <path d="M4 10a8 8 0 1 1 1 7M4 4v6h6M10 8l6 4-6 4Z" />
            </svg>
            Replay <span className="md-extra">{dateLabel(latest.date)}</span>
          </button>
        ) : null}
        {release && <DeskShare key={release.slug} release={release} />}
      </div>
    </header>
  )
}

function ReactionFilters({ paths, group, onSelect, presser }: {
  paths: ReleasePath[]
  group: Group
  onSelect: (group: Group) => void
  presser: boolean
}) {
  const estimates = groupByEstimate(paths)
  const groups = (['all', ...reactionGroups(paths)] as const).map(key => ({
    key, label: GROUPS[key], count: groupPaths(paths, key).length,
  })).filter(item => item.count > 0)
  if (groups.length === 1 || (presser && groups.find(item => item.key === 'zero')?.count === paths.length)) {
    return (
      <p className="md-filter-note">
        {groups.length === 1 ? 'No classified forecasts in this sample.' : 'All ' + String(paths.length) + ' rate decisions matched forecasts.'}
        {presser && ' Press conference at +30m.'}
      </p>
    )
  }
  return (
    <SlidingGroup className="md-filters" indicatorClassName="md-filter-line" role="group"
      data-insights-filter={estimates ? 'macro_estimate' : 'macro_forecast'}
      aria-label={estimates ? 'GDP estimate' : 'Actual versus forecast'}>
      {groups.map(({ key, label, count }) => (
        <button key={key} type="button" aria-pressed={group === key} onClick={() => { onSelect(key); }}>
          {label.replace(' forecast', '')}{label.endsWith(' forecast') && <span className="md-forecast-word"> forecast</span>}
          <span className="md-n"> {count}</span>
          <span className="sr-only">{count === 1 ? ' release' : ' releases'}</span>
        </button>
      ))}
      <span className="md-group-note">
        {estimates ? 'GDP estimate' : groupPaths(paths, group).length < SAMPLE_MEDIAN_MIN ? 'Small sample' : 'Past ' + symbol(paths[0].row.catalyst) + ' releases'}
      </span>
      <span className="md-group-compact">{estimates ? 'GDP' : 'vs forecast'}</span>
    </SlidingGroup>
  )
}

function ReplayRisk({ path, window, source }: { path: ReleasePath; window: TimeWindow; source?: RiskSettings }) {
  const riskEnd = window.end <= 15 ? 15 : 60
  const settings = source ?? { side: 'long', limit: 0.15, start: window.start < riskEnd ? window.start : 0, end: riskEnd }
  return (
    <div className="md-excursions">
      {(['long', 'short'] as const).map(side => {
        const { worst, at } = adverse(path, window, side)
        return (
          <span key={side}>
            <span className="md-label">Worst against <span className={side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{side}</span></span>
            <b className="md-mono">{percent(worst)}{worst > 0 && ' at ' + minute(at)}</b>
          </span>
        )
      })}
      <Link to={scannerLink(path.row.catalyst, settings)} className="md-link">
        {source ? 'Back to risk scanner' : 'Risk scanner'} →
      </Link>
    </div>
  )
}

function studyEnds(catalyst: MacroCatalyst, replay?: ReleasePath) {
  if (replay) return CHECKPOINTS.filter(t => t < replay.returns.length)
  return catalyst.windowPostMinutes === 90 ? [15, 60, 90] : SCAN_ENDS
}

export function EventStudy({ entry, manifest, live, offset, requestedReplay }: {
  entry: CalendarEntry
  manifest: MacroManifest
  live: boolean
  offset: number
  requestedReplay?: string
}) {
  const { catalyst } = entry
  const [params, setParams] = useSearchParams()
  const [highlight, setHighlight] = useState<string>()
  const query = useQuery(macroSeriesOptions(manifest, catalyst.key))
  if (query.isError && !query.data) return (
    <ErrorState title="Release history unavailable" message={query.error.message} onRetry={() => void query.refetch()} />
  )
  if (query.isLoading) return <div className="min-h-dvh"><LoadingState rows={6} /></div>

  const paths = query.data ? releasePaths(query.data) : []
  const replay = paths.find(p => p.row.slug === requestedReplay)
  const risk = params.get('scan') === '1' ? readRisk(params) : undefined
  const ends = studyEnds(catalyst, replay)
  const window = replay ? readWindow(params, ends, true) : risk ?? readWindow(params, ends)
  const { start, end } = window
  const available = paths.filter(path => path.returns.length > end)
  const presser = !!catalyst.supportsStatementPresserReversal
  const requested = params.get('group') ?? 'all'
  const group: Group = !risk && Object.hasOwn(GROUPS, requested) && groupPaths(available, requested as Group).length
    ? requested as Group : 'all'
  const visible = replay ? [replay] : groupPaths(available, group)
  const scan = replay ? undefined : risk
  const baseKey = replay ? 'replayBase' : 'base'
  const rebase = !!scan || (start > 0 && params.get(baseKey) === 'start')
  // Pin the series on first interaction. A shared study must not switch
  // to a different catalyst when the next scheduled event changes.
  const selection = changeParams(params, { series: catalyst.key, group, replay: replay?.row.slug ?? null })
  const historyParams = changeParams(selection, {
    replay: null, from: null, until: null, replayBase: null,
  })
  const open = (path: ReleasePath, full = false) => {
    trackInteraction('replay', 'macro_release')
    setHighlight(undefined)
    setParams(changeParams(historyParams, {
      replay: path.row.slug, from: full ? 0 : start, until: full ? studyEnds(catalyst, path).at(-1) ?? 15 : end,
      replayBase: rebase ? 'start' : null,
    }))
  }
  const setWindow = (next: TimeWindow) => {
    setParams(changeParams(selection, replay
      ? { from: next.start, until: next.end }
      : { start: next.start, end: next.end }), { replace: true })
  }
  return (
    <>
      <div className="md-study" data-insights-filter="macro_view">
        <EventHeading entry={entry} offset={offset} live={live} replay={replay} latest={paths[0]}
          onBack={() => { setParams(historyParams); }} onReplay={path => { open(path, true); }} />
        {requestedReplay && !replay && <p role="status" className="md-warning">This replay is unavailable. Showing series history.</p>}
        {scan ? (
          <div className="md-linked md-between">
            <Link to={scannerLink(catalyst.key, scan)} className="md-link">← Risk scanner</Link>
            <span className={scan.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{scan.side === 'long' ? 'Long' : 'Short'} USD · {percent(scan.limit, 2)} adverse move</span>
            <button type="button" className="md-link" onClick={() => { setParams(changeParams(params, { scan: null, side: null, limit: null })); }}>
              Clear overlay
            </button>
          </div>
        ) : !replay && available.length ? (
          <ReactionFilters paths={available} group={group} presser={presser}
            onSelect={key => { setParams(changeParams(selection, { group: key }), { replace: true }); }} />
        ) : null}
        {visible.length > 0 ? (
          <>
            <StudyStats paths={visible} window={window} group={group} risk={scan} />
            <div className="md-chart-head md-between">
              <div>
                <strong>PLXY</strong> · % from
                {start > 0 && !scan ? (
                  <Segments label="Chart baseline" options={['Pre-release', minute(start)]}
                    value={rebase ? minute(start) : 'Pre-release'}
                    onChange={value => { setParams(changeParams(selection, { [baseKey]: value === 'Pre-release' ? null : 'start' }), { replace: true }); }} />
                ) : <span>{minute(start, 'Pre-release close')}</span>}
              </div>
              {scan ? <span className="md-down">● First threshold hit</span> : <span className="md-extra">Select a minute to move the start</span>}
            </div>
            <PathsChart paths={visible} start={start} end={end} rebase={rebase} risk={scan} presser={presser}
              highlight={visible.some(path => path.row.slug === highlight) ? highlight : undefined}
              onStart={value => { setWindow({ start: value, end }); }} />
          </>
        ) : (
          <EmptyState title="No complete paths in this window" message="Open the series history for release times and coverage." />
        )}
        {!!paths.length && <WindowControls window={window} ends={scan ? SCAN_ENDS : ends} onChange={setWindow} />}
        {replay && <ReplayRisk path={replay} window={window} source={risk} />}
      </div>
      {replay ? (
        <Checkpoints path={replay} window={window} presser={presser}
          onEnd={value => { setWindow({ start: start < value ? start : 0, end: value }); }} />
      ) : visible.length > 0 && (
        <PastReleases paths={visible} window={window} risk={scan} onReplay={open} onHighlight={setHighlight} />
      )}
    </>
  )
}
