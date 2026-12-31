import { useMessages } from '../../i18n/macro'
import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { useMacroEventSnapshot } from '../../api/macro'
import { median, SAMPLE_MEDIAN_MIN } from '../math'
import {
  adverse, estimateAtRelease, groupByEstimate, measureRisk, move, overlaps, type Group, type ReleasePath, type RiskSettings, type TimeWindow,
} from './analysis'
import { Move } from './Controls'
import { pathColor, symbol } from './format'
import { CHECKPOINTS } from './selection'

function Stat({ label, children }: { label: ReactNode; children: ReactNode }) {
  return <div><dt className="md-label">{label}</dt><dd>{children}</dd></div>
}

function Count({ count, total }: { count: number; total: number }) {
  const i18n = useMessages()
  return <>{i18n.number(count)}<small>{i18n.t('macro.ofTotal', { total: i18n.number(total) })}</small></>
}

function Stats({
  paths,
  window,
  group,
  risk,
}: {
  paths: ReleasePath[]
  window: TimeWindow
  group: Group
  risk?: RiskSettings
}) {
  const i18n = useMessages()
  const { start, end } = window
  const n = paths.length
  const interval = i18n.minute(start) + ' → ' + i18n.minute(end)
  const full = i18n.t('macro.preToMinute', { minute: i18n.minute(end) })
  if (risk) {
    const { hits, worst, typical } = measureRisk(paths, risk)
    return (
      <>
        <Stat label={i18n.t('macro.reached', { limit: i18n.percent(risk.limit, 2) })}>
          <Count count={hits} total={n} />
        </Stat>
        <Stat label={i18n.t('macro.medianAdverse2')}>
          {typical == null ? <small>{i18n.t('macro.smallSample2')}</small> : i18n.percent(typical)}
        </Stat>
        <Stat label={i18n.t('macro.worstAdverse')}>{i18n.percent(worst)}</Stat>
      </>
    )
  }
  if (n === 1) {
    const path = paths[0]
    const range = adverse(path, window, 'long').worst + adverse(path, window, 'short').worst
    return (
      <>
        {end === 1 ? (
          <Stat label={i18n.t('macro.interval')}>{i18n.t('macro.period1Min')}</Stat>
        ) : (
          <Stat label={start ? full : i18n.t('macro.firstMinute')}>
            <Move value={move(path, 0, start ? end : 1)} />
          </Stat>
        )}
        <Stat label={interval}>
          <Move value={move(path, start, end)} />
        </Stat>
        <Stat label={i18n.t('macro.closeRange')}>{i18n.percent(range)}</Stat>
      </>
    )
  }
  const moves = paths.map(p => move(p, start, end))
  const sizes = moves.map(Math.abs)
  const statistic =
    n < SAMPLE_MEDIAN_MIN ? (
      <Stat
        label={
          <>
            {i18n.t('macro.largestMove')}
            <span className="md-extra"> · {interval}</span>
          </>
        }
      >
        <Move value={moves[sizes.indexOf(Math.max(...sizes))]} />
      </Stat>
    ) : (
      <Stat
        label={
          <>
            {i18n.t('macro.medianSize')}
            <span className="md-extra"> · {interval}</span>
          </>
        }
      >
        {i18n.percent(median(sizes) ?? 0)}
      </Stat>
    )
  if (!start) {
    return (
      <>
        {statistic}
        <Stat label={i18n.t('macro.plxyRose')}>
          <span className="md-up">
            <Count count={moves.filter(v => v > 0).length} total={n} />
          </span>
        </Stat>
        <Stat label={i18n.t('macro.plxyFell')}>
          <span className="md-down">
            <Count count={moves.filter(v => v < 0).length} total={n} />
          </span>
        </Stat>
      </>
    )
  }
  const down = group === 'negative'
  const direction = (from: number) => (
    <>
      <Count count={paths.filter(path => move(path, from, end) * (down ? -1 : 1) > 0).length} total={n} />
      <em className={down ? 'md-down' : 'md-up'}>{down ? i18n.t('macro.down4') : i18n.t('macro.up3')}</em>
    </>
  )
  return (
    <>
      <Stat label={full}>{direction(0)}</Stat>
      <Stat label={<span className="md-accent">{interval}</span>}>{direction(start)}</Stat>
      {statistic}
    </>
  )
}

export function StudyStats(props: Parameters<typeof Stats>[0]) {
  return <dl className="md-stats" aria-live="polite"><Stats {...props} /></dl>
}

export function PastReleases({
  paths,
  window,
  risk,
  onReplay,
  onHighlight,
}: {
  paths: ReleasePath[]
  window: TimeWindow
  risk?: RiskSettings
  onReplay: (path: ReleasePath) => void
  onHighlight: (slug?: string) => void
}) {
  const i18n = useMessages()
  const { start, end } = window
  const years = new Set(paths.map(p => p.date.slice(0, 4)))
  const estimates = groupByEstimate(paths)
  const collisions = paths.some(p => overlaps(p.row).length)
  const last = risk
    ? i18n.t('macro.vsSide', { side: i18n.t(`macro.side.${risk.side}`) })
    : start
      ? i18n.minute(start) + ' → ' + i18n.minute(end)
      : i18n.t('macro.maxDrop')
  return (
    <section className="md-history" aria-label={i18n.t('macro.pastReleases2')}>
      <div className="md-between">
        <h2>
          {i18n.t('macro.pastReleases3')}
          <span className="md-muted">· {i18n.number(paths.length)}</span>
        </h2>
        <span className="md-label">
          {paths.length < SAMPLE_MEDIAN_MIN && i18n.t('macro.smallSample3')}
          {years.size > 1 ? 'UTC' : paths[0].date.slice(0, 4)}
        </span>
      </div>
      <div className="md-row md-columns">
        <span>{i18n.t('macro.release2')}</span>
        <span className="md-extra">{i18n.t(estimates ? 'macro.bea.gdpStage' : 'macro.forecast')}</span>
        <span>{i18n.t('macro.actual')}</span>
        <span>{i18n.t('macro.preMinute', { minute: i18n.minute(end) })}</span>
        <span className="md-accent">{last}</span>
        <span />
      </div>
      {paths.map((path, i) => {
        const { row } = path
        const stage = estimates && estimateAtRelease(row)
        const loss = adverse(path, window, risk?.side ?? 'long', risk?.limit)
        const other = overlaps(row)
        const full = move(path, 0, end)
        return (
          <button
            type="button"
            className="md-row"
            key={row.slug}
            title={[i18n.evidence(row), ...other].join(' · ')}
            onClick={() => {
              onReplay(path)
            }}
            onFocus={() => {
              onHighlight(row.slug)
            }}
            onBlur={() => {
              onHighlight()
            }}
            onPointerEnter={() => {
              onHighlight(row.slug)
            }}
            onPointerLeave={() => {
              onHighlight()
            }}
          >
            <span>
              {paths.length > 1 && <i className="md-dot" style={{ backgroundColor: pathColor(i) }} />}
              <span className="sr-only">{i18n.t('macro.replay3')}</span>
              {i18n.dateLabel(path.date, years.size > 1)}
              <span className="sr-only">
                {years.size === 1 && path.date.slice(0, 4)} {symbol(row.catalyst)}
              </span>
              {other.length > 0 && '*'}
            </span>
            <span className="md-mono md-forecast-value md-muted">
              <span className="sr-only">{stage ? i18n.t('macro.gdpEstimate') + ' ' : i18n.t('macro.forecast2')}</span>
              {stage ? i18n.t(`macro.scenario.${stage}`) : i18n.releaseValue(row, 'forecast') ?? <Unavailable />}
            </span>
            <span className="md-mono">
              <span className="sr-only">{i18n.t('macro.actual2')}</span>
              {i18n.releaseValue(row) ?? <Unavailable />}
            </span>
            <span className="sr-only">{i18n.t('macro.preTo', { minute: i18n.minute(end) })}</span>
            <Move value={full} />
            <span className="sr-only">{last} </span>
            {risk ? (
              <span className={'md-mono ' + (loss.firstHit == null ? 'md-muted' : 'md-down')}>{i18n.percent(loss.worst)}</span>
            ) : (
              <Move value={start ? move(path, start, end) : -loss.worst} />
            )}
            <span className="md-chevron" aria-hidden="true" />
          </button>
        )
      })}
      <p className="md-note">
        {i18n.t('macro.minuteClosesOnlyHistoricalIndexMoves', {
          collisions: collisions && i18n.t('macro.overlappingReleases'),
          value: i18n.evidenceCounts(paths),
        })}
      </p>
    </section>
  )
}

function Unavailable() {
  const i18n = useMessages()
  return <><span aria-hidden="true">—</span><span className="sr-only">{i18n.t('macro.unavailable2')}</span></>
}

export function Checkpoints({
  path,
  window,
  presser,
  onEnd,
}: {
  path: ReleasePath
  window: TimeWindow
  presser: boolean
  onEnd: (end: number) => void
}) {
  const i18n = useMessages()
  const { row } = path
  const { snapshot, eventQuery } = useMacroEventSnapshot(row.slug)
  const points =
    snapshot?.event.slug === row.slug && snapshot.event.activeWindowRevision === row.activeWindowRevision
      ? snapshot.archivedMetrics?.points
      : undefined
  const other = overlaps(row)
  return (
    <section className="md-history" aria-label={i18n.t('macro.replayCheckpoints')}>
      <div className="md-between">
        <h2>{i18n.t('macro.replayCheckpoints')}</h2>
        <Link className="md-link" to={'/macro/' + row.slug}>
          {i18n.t('macro.fullReplay')}
        </Link>
      </div>
      <div className="md-row md-columns md-check">
        <span>{i18n.t('macro.time')}</span>
        <span className="md-extra">{i18n.t('macro.phase')}</span>
        <span>PLXY</span>
        <span className="text-chart-blue">{i18n.t('macro.longUsd')}</span>
        <span className="text-chart-violet">{i18n.t('macro.shortUsd')}</span>
        <span />
      </div>
      {CHECKPOINTS.filter(t => t < path.returns.length).map(t => {
        const close = points?.find(p => p.offsetMinutes === t && p.priceComplete && !p.provisional)?.displayClose
        const change = t < window.start ? null : move(path, window.start, t)
        return (
          <button
            key={t}
            type="button"
            className="md-row md-check"
            aria-pressed={t === window.end}
            onClick={() => {
              onEnd(t)
            }}
          >
            <span>{i18n.minute(t)}</span>
            <span className="md-extra md-muted">
              {t === window.start
                ? i18n.t('macro.start')
                : presser && t === 30
                  ? i18n.t('macro.presser')
                  : t === 1
                    ? i18n.t('macro.firstClose')
                    : ''}
            </span>
            <span className="md-mono">{close == null ? '—' : i18n.decimal(close, 4)}</span>
            {change == null ? (
              <>
                <span>—</span>
                <span>—</span>
              </>
            ) : (
              <>
                <Move value={change} />
                <Move value={-change} />
              </>
            )}
            <span className="md-chevron" aria-hidden="true" />
          </button>
        )
      })}
      {eventQuery.isError && (
        <p className="md-warning">
          {i18n.t('macro.indexClosesUnavailable')}
          <button className="md-link" type="button" onClick={() => void eventQuery.refetch()}>
            {i18n.t('macro.retry')}
          </button>
        </p>
      )}
      <p className="md-note">
        {i18n.t('macro.equalUsdIndexExposureFromGross', {
          note: other.length > 0 && i18n.t('macro.overlappingReleasesOther', { other: other.join(', ') }),
          evidenceLabel: i18n.evidence(row),
          minute: i18n.minute(window.start, i18n.t('macro.thePreClose')),
        })}
      </p>
    </section>
  )
}
