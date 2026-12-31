import { useMessages } from '../../i18n/macro'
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
import { adverse, groupByEstimate, reactionGroups, isGroup, groupPaths, releasePaths, type Group, type ReleasePath, type RiskSettings, type TimeWindow } from './analysis'
import { SAMPLE_MEDIAN_MIN } from '../math'
import type { CalendarEntry } from './calendar'
import { Segments, WindowControls } from './Controls'
import { DeskShare } from './DeskShare'
import { eventTime, symbol } from './format'
import { PathsChart } from './PathsChart'
import { changeParams, CHECKPOINTS, readRisk, readWindow, SCAN_ENDS, scannerLink } from './selection'
import { Checkpoints, PastReleases, StudyStats } from './StudyResults'

export function EventHeading({
  entry,
  offset,
  live,
  replay,
  latest,
  onBack,
  onReplay,
}: {
  entry: CalendarEntry
  offset: number
  live: boolean
  replay?: ReleasePath
  latest?: ReleasePath
  onBack?: () => void
  onReplay?: (path: ReleasePath) => void
}) {
  const i18n = useMessages()
  const { next, catalyst } = entry
  const values = next?.valuesSummary
  const title = i18n.eventTitle(catalyst)
  const release = replay?.row ?? next
  return (
    <header className="md-event-header">
      <h1>{replay ? symbol(catalyst.key) + ' · ' + i18n.dateLabel(replay.date, true) : title}</h1>
      <EventMeta
        catalyst={catalyst}
        note={
          !replay &&
          next?.scheduleNotice && (
            <p>
              <span lang="en" dir="ltr">
                {next.scheduleNotice}
              </span>
            </p>
          )
        }
        showNote={next?.schedulingStatus === 'rescheduled'}
      >
        {replay ? (
          <>
            <span>
              {i18n.t('macro.actual2')}
              <b>{i18n.releaseValue(replay.row) ?? '—'}</b>
            </span>
            <span>
              {i18n.t('macro.forecast2')}
              <b>{i18n.releaseValue(replay.row, 'forecast') ?? '—'}</b>
            </span>
            {replay.row.eligibleForSurprise && <b>{i18n.surprise(replay.row.catalyst, replay.row.surprise.direction)}</b>}
          </>
        ) : next ? (
          <>
            <Link to={'/macro/' + next.slug} className={live ? 'md-up' : 'md-link'}>
              {i18n.t('macro.stateDatelabelSchedulelabelUtc', {
                state: live ? i18n.t('macro.live2') : '',
                dateLabel: i18n.dateLabel(eventTime(next), true),
                scheduleLabel: i18n.scheduleLabel(next),
              })}
            </Link>
            {values?.previousText && (
              <span>
                {i18n.t('macro.previous3')}
                <b>{i18n.manifestValue(values.previousText, catalyst.key)}</b>
              </span>
            )}
            {values?.firstActualText && (
              <span>
                {i18n.t('macro.actual2')}
                <b>{i18n.manifestValue(values.firstActualText, catalyst.key)}</b>
              </span>
            )}
            <span>
              {values?.consensusText ? (
                <>
                  {i18n.t('macro.forecast2')}
                  <b>{i18n.manifestValue(values.consensusText, catalyst.key)}</b>
                </>
              ) : (
                i18n.t('macro.forecastPending')
              )}
            </span>
            {next.effectiveAt && (
              <MacroCountdown
                effectiveAt={next.effectiveAt}
                schedulingStatus={next.schedulingStatus}
                timingPrecision={next.timingPrecision}
                windowPostMinutes={next.windowPostMinutes}
                serverClockOffsetMs={offset}
                compact
              />
            )}
            {next.sessionWindow && !next.effectiveAt && <span>{i18n.t('macro.tokyoSessionDecisionMinutePending')}</span>}
            {!!next.overlappingReleases?.length && (
              <span className="md-warning" title={next.overlappingReleases.join(', ')}>
                {i18n.t('macro.overlap2')}
              </span>
            )}
          </>
        ) : (
          <span>{i18n.t('macro.nextReleaseUnscheduled')}</span>
        )}
        {release?.gdpEstimate && (
          <span>{i18n.period(release.referencePeriod)} · {i18n.t(`macro.bea.estimate.${release.gdpEstimate}`)}</span>
        )}
        {release?.companion && (
          <Link className="md-link" to={'/macro/' + release.companion.slug}>
            {i18n.t('macro.bea.sharedWith', { symbol: symbol(release.companion.catalyst) })} →
          </Link>
        )}
      </EventMeta>
      <div className="md-event-actions">
        {replay ? (
          <button
            type="button"
            className="md-btn"
            onClick={onBack}
            aria-label={i18n.t('macro.backToHistoryFor', { symbol: symbol(catalyst.key) })}
          >
            {i18n.t('macro.back')}
            <span className="md-extra">{i18n.t('macro.toHistory')}</span>
          </button>
        ) : latest && onReplay ? (
          <button
            type="button"
            className="md-btn"
            onClick={() => {
              onReplay(latest)
            }}
            aria-label={i18n.t('macro.replayDatelabelSymbol', {
              dateLabel: i18n.dateLabel(latest.date),
              symbol: symbol(catalyst.key),
            })}
          >
            <svg
              width="16"
              height="16"
              viewBox="0 0 24 24"
              fill="none"
              stroke="currentColor"
              strokeWidth="1.8"
              aria-hidden="true"
            >
              <path d="M4 10a8 8 0 1 1 1 7M4 4v6h6M10 8l6 4-6 4Z" />
            </svg>
            {i18n.t('macro.replay3')}
            <span className="md-extra">{i18n.dateLabel(latest.date)}</span>
          </button>
        ) : null}
        {release && <DeskShare key={release.slug} release={release} />}
      </div>
    </header>
  )
}

function ReactionFilters({
  paths,
  group,
  onSelect,
  presser,
}: {
  paths: ReleasePath[]
  group: Group
  onSelect: (group: Group) => void
  presser: boolean
}) {
  const i18n = useMessages()
  const estimates = groupByEstimate(paths)
  const groups = (['all', ...reactionGroups(paths)] as const).map(key => ({
    key,
    label: i18n.t(`macro.scenario.${key}`),
    count: groupPaths(paths, key).length,
  })).filter(item => item.count > 0)
  if (groups.length === 1 || (presser && groups.find(item => item.key === 'zero')?.count === paths.length)) {
    return (
      <p className="md-filter-note">
        {groups.length === 1
          ? i18n.t('macro.noClassifiedForecastsInThisSample')
          : i18n.t('macro.allRateDecisionsMatchedForecasts', { count: i18n.number(paths.length) })}
        {presser && i18n.t('macro.pressConferenceAt30m')}
      </p>
    )
  }
  return (
    <SlidingGroup
      className="md-filters"
      indicatorClassName="md-filter-line"
      role="group"
      data-insights-filter={estimates ? 'macro_estimate' : 'macro_forecast'}
      aria-label={i18n.t(estimates ? 'macro.gdpEstimate' : 'macro.actualVersusForecast')}
    >
      {groups.map(({ key, label, count }) => (
        <button
          key={key}
          type="button"
          aria-pressed={group === key}
          onClick={() => {
            onSelect(key)
          }}
        >
          <span className="md-filter-full" aria-hidden="true">
            {label}
          </span>
          <span className="md-filter-short" aria-hidden="true">
            {key === 'advance' || key === 'second' || key === 'third' ? label : i18n.t(`macro.scenarioShort.${key}`)}
          </span>
          <span className="md-n" aria-hidden="true">
            {' '}
            {i18n.number(count)}
          </span>
          <span className="sr-only">
            {label} {i18n.t('macro.releaseCount', { count })}
          </span>
        </button>
      ))}
      <span className="md-group-note">
        {estimates ? i18n.t('macro.gdpEstimate') : groupPaths(paths, group).length < SAMPLE_MEDIAN_MIN
          ? i18n.t('macro.smallSample2')
          : i18n.t('macro.pastReleases', { symbol: symbol(paths[0].row.catalyst) })}
      </span>
      <span className="md-group-compact">{estimates ? i18n.t('macro.gdp') : i18n.t('macro.vsForecast2')}</span>
    </SlidingGroup>
  )
}

function ReplayRisk({ path, window, source }: { path: ReleasePath; window: TimeWindow; source?: RiskSettings }) {
  const i18n = useMessages()
  const riskEnd = window.end <= 15 ? 15 : 60
  const settings = source ?? { side: 'long', limit: 0.15, start: window.start < riskEnd ? window.start : 0, end: riskEnd }
  return (
    <div className="md-excursions">
      {(['long', 'short'] as const).map(side => {
        const { worst, at } = adverse(path, window, side)
        return (
          <span key={side}>
            <span className="md-label">
              {i18n.t('macro.worstAgainst')}
              <span className={side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{i18n.t(`macro.side.${side}`)}</span>
            </span>
            <b className="md-mono">
              {i18n.percent(worst)}
              {worst > 0 && i18n.t('macro.atMinute', { minute: i18n.minute(at) })}
            </b>
          </span>
        )
      })}
      <Link to={scannerLink(path.row.catalyst, settings)} className="md-link">
        {source ? i18n.t('macro.backToRiskScanner') : i18n.t('macro.riskScanner2')} →
      </Link>
    </div>
  )
}

function studyEnds(catalyst: MacroCatalyst, replay?: ReleasePath) {
  if (replay) return CHECKPOINTS.filter(t => t < replay.returns.length)
  return catalyst.windowPostMinutes === 90 ? [15, 60, 90] : SCAN_ENDS
}

export function EventStudy({
  entry,
  manifest,
  live,
  offset,
  requestedReplay,
}: {
  entry: CalendarEntry
  manifest: MacroManifest
  live: boolean
  offset: number
  requestedReplay?: string
}) {
  const i18n = useMessages()
  const { catalyst } = entry
  const [params, setParams] = useSearchParams()
  const [highlight, setHighlight] = useState<string>()
  const query = useQuery(macroSeriesOptions(manifest, catalyst.key))
  if (query.isError && !query.data)
    return (
      <ErrorState
        title={i18n.t('macro.releaseHistoryUnavailable')}
        message={i18n.t('macro.requestError')}
        onRetry={() => void query.refetch()}
      />
    )
  if (query.isLoading)
    return (
      <div className="min-h-dvh">
        <LoadingState rows={6} />
      </div>
    )

  const paths = query.data ? releasePaths(query.data) : []
  const replay = paths.find(p => p.row.slug === requestedReplay)
  const risk = params.get('scan') === '1' ? readRisk(params) : undefined
  const ends = studyEnds(catalyst, replay)
  const window = replay ? readWindow(params, ends, true) : (risk ?? readWindow(params, ends))
  const { start, end } = window
  const available = paths.filter(path => path.returns.length > end)
  const presser = !!catalyst.supportsStatementPresserReversal
  const requested = params.get('group') ?? 'all'
  const group: Group = !risk && isGroup(requested) && groupPaths(available, requested).length ? requested : 'all'
  const visible = replay ? [replay] : groupPaths(available, group)
  const scan = replay ? undefined : risk
  const baseKey = replay ? 'replayBase' : 'base'
  const rebase = !!scan || (start > 0 && params.get(baseKey) === 'start')
  // Pin the series on first interaction. A shared study must not switch
  // to a different catalyst when the next scheduled event changes.
  const selection = changeParams(params, { series: catalyst.key, group, replay: replay?.row.slug ?? null })
  const historyParams = changeParams(selection, {
    replay: null,
    from: null,
    until: null,
    replayBase: null,
  })
  const open = (path: ReleasePath, full = false) => {
    trackInteraction('replay', 'macro_release')
    setHighlight(undefined)
    setParams(
      changeParams(historyParams, {
        replay: path.row.slug,
        from: full ? 0 : start,
        until: full ? (studyEnds(catalyst, path).at(-1) ?? 15) : end,
        replayBase: rebase ? 'start' : null,
      }),
    )
  }
  const setWindow = (next: TimeWindow) => {
    setParams(changeParams(selection, replay ? { from: next.start, until: next.end } : { start: next.start, end: next.end }), {
      replace: true,
    })
  }
  return (
    <>
      <div className="md-study" data-insights-filter="macro_view">
        <EventHeading
          entry={entry}
          offset={offset}
          live={live}
          replay={replay}
          latest={paths[0]}
          onBack={() => {
            setParams(historyParams)
          }}
          onReplay={path => {
            open(path, true)
          }}
        />
        {requestedReplay && !replay && (
          <p role="status" className="md-warning">
            {i18n.t('macro.thisReplayIsUnavailableShowingSeries')}
          </p>
        )}
        {scan ? (
          <div className="md-linked md-between">
            <Link to={scannerLink(catalyst.key, scan)} className="md-link">
              {i18n.t('macro.riskScanner3')}
            </Link>
            <span className={scan.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>
              {i18n.t('macro.usdAdverseMove', {
                state: scan.side === 'long' ? i18n.t('macro.long') : i18n.t('macro.short'),
                limit: i18n.percent(scan.limit, 2),
              })}
            </span>
            <button
              type="button"
              className="md-link"
              onClick={() => {
                setParams(changeParams(params, { scan: null, side: null, limit: null }))
              }}
            >
              {i18n.t('macro.clearOverlay')}
            </button>
          </div>
        ) : !replay && available.length ? (
          <ReactionFilters
            paths={available}
            group={group}
            presser={presser}
            onSelect={key => {
              setParams(changeParams(selection, { group: key }), { replace: true })
            }}
          />
        ) : null}
        {visible.length > 0 ? (
          <>
            <StudyStats paths={visible} window={window} group={group} risk={scan} />
            <div className="md-chart-head md-between">
              <div>
                {i18n.rich('macro.from', { strong: <strong>PLXY</strong> })}
                {start > 0 && !scan ? (
                  <Segments
                    label={i18n.t('macro.chartBaseline')}
                    options={[0, start]}
                    renderOption={value => i18n.minute(value, i18n.t('macro.preRelease'))}
                    value={rebase ? start : 0}
                    onChange={value => {
                      setParams(changeParams(selection, { [baseKey]: value === 0 ? null : 'start' }), { replace: true })
                    }}
                  />
                ) : (
                  <span>{i18n.minute(start, i18n.t('macro.preClose'))}</span>
                )}
              </div>
              {scan ? (
                <span className="md-down">{i18n.t('macro.firstThresholdHit')}</span>
              ) : (
                <span className="md-extra">{i18n.t('macro.selectAMinuteToMoveThe')}</span>
              )}
            </div>
            <PathsChart
              paths={visible}
              start={start}
              end={end}
              rebase={rebase}
              risk={scan}
              presser={presser}
              highlight={visible.some(path => path.row.slug === highlight) ? highlight : undefined}
              onStart={value => {
                setWindow({ start: value, end })
              }}
            />
          </>
        ) : (
          <EmptyState
            title={i18n.t('macro.noCompletePathsInThisWindow')}
            message={i18n.t('macro.openTheSeriesHistoryForRelease')}
          />
        )}
        {!!paths.length && <WindowControls window={window} ends={scan ? SCAN_ENDS : ends} onChange={setWindow} />}
        {replay && <ReplayRisk path={replay} window={window} source={risk} />}
      </div>
      {replay ? (
        <Checkpoints
          path={replay}
          window={window}
          presser={presser}
          onEnd={value => {
            setWindow({ start: start < value ? start : 0, end: value })
          }}
        />
      ) : (
        visible.length > 0 && (
          <PastReleases paths={visible} window={window} risk={scan} onReplay={open} onHighlight={setHighlight} />
        )
      )}
    </>
  )
}
