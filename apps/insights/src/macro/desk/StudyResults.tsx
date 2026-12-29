import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { useMacroEventSnapshot } from '../../api/macro'
import { estimateNames } from '../bea'
import { median, SAMPLE_MEDIAN_MIN } from '../math'
import {
  adverse, estimateAtRelease, evidenceType, groupByEstimate, measureRisk, move, overlaps, type Group, type ReleasePath, type RiskSettings, type TimeWindow,
} from './analysis'
import { Move } from './Controls'
import { dateLabel, minute, pathColor, percent, symbol } from './format'
import { CHECKPOINTS } from './selection'

function Stat({ label, children }: { label: ReactNode; children: ReactNode }) {
  return <div><dt className="md-label">{label}</dt><dd>{children}</dd></div>
}

function Count({ count, total }: { count: number; total: number }) {
  return <>{count}<small> of {total}</small></>
}

function Stats({ paths, window, group, risk }: {
  paths: ReleasePath[]
  window: TimeWindow
  group: Group
  risk?: RiskSettings
}) {
  const { start, end } = window
  const n = paths.length
  const interval = minute(start) + ' → ' + minute(end)
  const full = <>Pre<span className="md-extra">-release</span> → {minute(end)}</>
  if (risk) {
    const { hits, worst, typical } = measureRisk(paths, risk)
    return (
      <>
        <Stat label={'Reached ' + percent(risk.limit, 2)}><Count count={hits} total={n} /></Stat>
        <Stat label="Median adverse">{typical == null ? <small>Small sample</small> : percent(typical)}</Stat>
        <Stat label="Worst adverse">{percent(worst)}</Stat>
      </>
    )
  }
  if (n === 1) {
    const path = paths[0]
    const range = adverse(path, window, 'long').worst + adverse(path, window, 'short').worst
    return (
      <>
        {end === 1 ? <Stat label="Interval">1 min</Stat> : (
          <Stat label={start ? full : 'First minute'}><Move value={move(path, 0, start ? end : 1)} /></Stat>
        )}
        <Stat label={interval}><Move value={move(path, start, end)} /></Stat>
        <Stat label="Close range">{percent(range)}</Stat>
      </>
    )
  }
  const moves = paths.map(p => move(p, start, end))
  const sizes = moves.map(Math.abs)
  const statistic = n < SAMPLE_MEDIAN_MIN
    ? <Stat label={<>Largest move<span className="md-extra"> · {interval}</span></>}><Move value={moves[sizes.indexOf(Math.max(...sizes))]} /></Stat>
    : <Stat label={<>Median size<span className="md-extra"> · {interval}</span></>}>{percent(median(sizes) ?? 0)}</Stat>
  if (!start) {
    return (
      <>
        {statistic}
        <Stat label="PLXY rose"><span className="md-up"><Count count={moves.filter(v => v > 0).length} total={n} /></span></Stat>
        <Stat label="PLXY fell"><span className="md-down"><Count count={moves.filter(v => v < 0).length} total={n} /></span></Stat>
      </>
    )
  }
  const down = group === 'negative'
  const direction = (from: number) => (
    <>
      <Count count={paths.filter(path => move(path, from, end) * (down ? -1 : 1) > 0).length} total={n} />
      <em className={down ? 'md-down' : 'md-up'}>{down ? 'down' : 'up'}</em>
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

export function PastReleases({ paths, window, risk, onReplay, onHighlight }: {
  paths: ReleasePath[]
  window: TimeWindow
  risk?: RiskSettings
  onReplay: (path: ReleasePath) => void
  onHighlight: (slug?: string) => void
}) {
  const { start, end } = window
  const years = new Set(paths.map(p => p.date.slice(0, 4)))
  const estimates = groupByEstimate(paths)
  const basis = paths.map(p => evidenceType(p.row))
  const collisions = paths.some(p => overlaps(p.row).length)
  const last = risk ? 'Vs ' + risk.side : start ? minute(start) + ' → ' + minute(end) : 'Max drop'
  return (
    <section className="md-history" aria-label="Past releases">
      <div className="md-between">
        <h2>Past releases <span className="md-muted">· {paths.length}</span></h2>
        <span className="md-label">{paths.length < SAMPLE_MEDIAN_MIN && 'Small sample · '}{years.size > 1 ? 'UTC' : paths[0].date.slice(0, 4)}</span>
      </div>
      <div className="md-row md-columns">
        <span>Release</span><span className="md-extra">{estimates ? 'GDP stage' : 'Forecast'}</span><span>Actual</span>
        <span>Pre → {minute(end)}</span><span className="md-accent">{last}</span><span />
      </div>
      {paths.map((path, i) => {
        const { row } = path
        const stage = estimates && estimateAtRelease(row)
        const loss = adverse(path, window, risk?.side ?? 'long', risk?.limit)
        const other = overlaps(row)
        const full = move(path, 0, end)
        return (
          <button type="button" className="md-row" key={row.slug}
            title={[row.evidenceLabel, ...other].join(' · ')}
            onClick={() => { onReplay(path); }} onFocus={() => { onHighlight(row.slug); }} onBlur={() => { onHighlight(); }}
            onPointerEnter={() => { onHighlight(row.slug); }} onPointerLeave={() => { onHighlight(); }}>
            <span>
              {paths.length > 1 && <i className="md-dot" style={{ backgroundColor: pathColor(i) }} />}
              <span className="sr-only">Replay </span>
              {dateLabel(path.date, years.size > 1)}
              <span className="sr-only">{years.size === 1 && path.date.slice(0, 4)} {symbol(row.catalyst)}</span>
              {other.length > 0 && '*'}
            </span>
            <span className="md-mono md-forecast-value md-muted">
              <span className="sr-only">{stage ? 'GDP estimate ' : 'Forecast '}</span>{stage ? estimateNames[stage] : row.consensusText ?? <Unavailable />}
            </span>
            <span className="md-mono">
              <span className="sr-only">Actual </span>{row.firstActualText ?? <Unavailable />}
            </span>
            <span className="sr-only">Pre to {minute(end)} </span>
            <Move value={full} />
            <span className="sr-only">{last} </span>
            {risk ? (
              <span className={'md-mono ' + (loss.firstHit == null ? 'md-muted' : 'md-down')}>{percent(loss.worst)}</span>
            ) : <Move value={start ? move(path, start, end) : -loss.worst} />}
            <span className="md-chevron" aria-hidden="true" />
          </button>
        )
      })}
      <p className="md-note">
        {collisions && '* Overlapping releases. '}
        {[...new Set(basis)].map(kind => String(basis.filter(v => v === kind).length) + ' ' + kind).join(' · ')}.
        {' '}Minute closes only. Historical index moves exclude trading costs.
      </p>
    </section>
  )
}

function Unavailable() {
  return <><span aria-hidden="true">—</span><span className="sr-only">unavailable</span></>
}

export function Checkpoints({ path, window, presser, onEnd }: {
  path: ReleasePath
  window: TimeWindow
  presser: boolean
  onEnd: (end: number) => void
}) {
  const { row } = path
  const { snapshot, eventQuery } = useMacroEventSnapshot(row.slug)
  const points = snapshot?.event.slug === row.slug && snapshot.event.activeWindowRevision === row.activeWindowRevision
    ? snapshot.archivedMetrics?.points : undefined
  const other = overlaps(row)
  return (
    <section className="md-history" aria-label="Replay checkpoints">
      <div className="md-between">
        <h2>Replay checkpoints</h2>
        <Link className="md-link" to={'/macro/' + row.slug}>Full replay →</Link>
      </div>
      <div className="md-row md-columns md-check">
        <span>Time</span><span className="md-extra">Phase</span><span>PLXY</span><span className="text-chart-blue">Long USD</span><span className="text-chart-violet">Short USD</span><span />
      </div>
      {CHECKPOINTS.filter(t => t < path.returns.length).map(t => {
        const close = points?.find(p => p.offsetMinutes === t && p.priceComplete && !p.provisional)?.displayClose
        const change = t < window.start ? null : move(path, window.start, t)
        return (
          <button key={t} type="button" className="md-row md-check" aria-pressed={t === window.end} onClick={() => { onEnd(t); }}>
            <span>{minute(t)}</span>
            <span className="md-extra md-muted">{t === window.start ? 'Start' : presser && t === 30 ? 'Presser' : t === 1 ? 'First close' : ''}</span>
            <span className="md-mono">{close?.toFixed(4) ?? '—'}</span>
            {change == null ? <><span>—</span><span>—</span></> : <><Move value={change} /><Move value={-change} /></>}
            <span className="md-chevron" aria-hidden="true" />
          </button>
        )
      })}
      {eventQuery.isError && (
        <p className="md-warning">Index closes unavailable. <button className="md-link" type="button" onClick={() => void eventQuery.refetch()}>Retry</button></p>
      )}
      <p className="md-note">
        {other.length > 0 && 'Overlapping releases · ' + other.join(', ') + '. '}
        {row.evidenceLabel}. Equal USD index exposure from {minute(window.start, 'the pre-release close')}.
        {' '}Gross price moves exclude leverage, fills and costs.
      </p>
    </section>
  )
}
