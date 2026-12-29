import { useState } from 'react'
import { Link } from 'react-router-dom'
import { estimateNames } from '../bea'
import { reportNumber } from './reportRows'
import { formatStatementPresserOutcomeLabel, SAMPLE_MEDIAN_MIN } from '../math'
import { estimateAtRelease, evidenceType, groupByEstimate, move, overlaps, type ReleasePath, type TimeWindow } from './analysis'
import { Move, Segments } from './Controls'
import { dateLabel, minute, pathColor, percent, symbol } from './format'

function RiskCell({ value }: { value: number | null }) {
  return <td className="md-mono">{value == null ? '—' : percent(value)}</td>
}

function ReturnCell({ path, from = 0, to, className }: {
  path: ReleasePath
  from?: number
  to: number
  className?: string
}) {
  return <td className={className}>{to < path.returns.length ? <Move value={move(path, from, to)} /> : '—'}</td>
}

export function ReleaseHistory({ paths, palette, window, longer, highlight, isolated, onCompare }: {
  paths: ReleasePath[]
  palette: ReleasePath[]
  window: TimeWindow
  longer: boolean
  highlight?: (slug?: string) => void
  isolated?: string
  onCompare?: (slug?: string) => void
}) {
  const [view, setView] = useState<'Returns' | '5m risk'>('Returns')
  const [order, setOrder] = useState<'date' | 'best' | 'worst'>('date')
  const { start, end } = window
  const estimates = groupByEstimate(paths)
  const otherTitle = paths[0]?.row.catalyst === 'gdp' ? 'PCE · m/m' : 'GDP · ann.'
  const risk = view === '5m risk'
  const sorted = risk || order === 'date' ? paths : [...paths].sort((a, b) =>
    (order === 'best' ? 1 : -1) * (move(b, start, end) - move(a, start, end)),
  )
  const years = new Set(paths.map(p => p.date.slice(0, 4)))
  const basis = paths.map(p => evidenceType(p.row))
  const other = paths.some(path => overlaps(path.row).length)
  const interval = minute(start) + ' → ' + minute(end)
  // Keep the checkpoints chronological. A custom start adds a distinct interval.
  const checkpoints = (longer ? [1, 5, 15, 60, 90] : [1, 5, 15, 60])
    .map(t => ({ from: 0, to: t, selected: !start && t === end }))
  if (start) checkpoints.push({ from: start, to: end, selected: true })

  return (
    <section className="md-history md-priors" aria-label="Past releases">
      <div className="md-between">
        <h2>Past releases <span>· {paths.length}</span></h2>
        <Segments label="Release columns" options={['Returns', '5m risk'] as const} value={view} onChange={setView} />
      </div>
      <table className={onCompare || risk ? undefined : 'md-show-forecast'}>
        <thead>
          <tr>
            <th scope="col">Release{years.size === 1 && <span className="md-table-extra"> · {paths[0].date.slice(0, 4)}</span>}</th>
            <th className="md-table-extra md-forecast" scope="col">{estimates ? 'GDP estimate' : 'Forecast'}</th>
            <th scope="col">Actual</th>
            <th className="md-table-context" scope="col">{longer ? 'Decision' : estimates ? otherTitle : 'Surprise'}</th>
            {risk ? (
              <>
                <th scope="col" className="md-table-extra">Range</th>
                <th scope="col">Vs <span className="text-chart-blue">long</span></th>
                <th scope="col">Vs <span className="text-chart-violet">short</span></th>
              </>
            ) : (
              checkpoints.map(({ to, selected }) => selected ? (
                <th key="interval" scope="col" aria-sort={order === 'date' ? 'none' : order === 'best' ? 'descending' : 'ascending'}>
                  <button type="button" className="md-accent" onClick={() => {
                    setOrder(order === 'date' ? 'best' : order === 'best' ? 'worst' : 'date')
                  }} aria-label={'Sort by PLXY return ' + interval}>
                    {interval} <span aria-hidden="true">{order === 'date' ? '↕' : order === 'best' ? '↓' : '↑'}</span>
                  </button>
                </th>
              ) : <th className="md-table-detail" scope="col" key={to}>{minute(to)}</th>)
            )}
            {longer && <th className="md-table-context" scope="col">Presser</th>}
            {onCompare && <th scope="col"><span className="sr-only">Compare paths</span></th>}
            <th className="md-table-extra" scope="col"><span className="sr-only">Replay</span></th>
          </tr>
        </thead>
        <tbody>
          {sorted.map(path => {
            const { row } = path
            const otherEvents = overlaps(row)
            const label = dateLabel(path.date, true) + ' ' + symbol(row.catalyst)
            const reversal = row.statementPresserReversal
            const stage = estimates && estimateAtRelease(row)
            const peer = isolated === row.slug
            return (
              <tr key={row.slug} className={peer ? 'md-comparing' : undefined}
                onPointerEnter={() => { highlight?.(row.slug); }} onPointerLeave={() => { highlight?.(); }}
                onFocus={() => { highlight?.(row.slug); }} onBlur={() => { highlight?.(); }}
                title={[row.evidenceLabel, ...otherEvents].join(' · ')}>
                <th scope="row">
                  <Link className="action-target justify-start" to={'/macro/' + row.slug} aria-label={'Replay ' + label}>
                    {highlight && paths.length > 1 && <i className="md-dot" style={{ backgroundColor: pathColor(palette.indexOf(path)) }} />}
                    {dateLabel(path.date, years.size > 1)}{otherEvents.length > 0 && '*'}
                  </Link>
                </th>
                <td className="md-table-extra md-forecast md-mono md-muted">{stage ? estimateNames[stage] : row.consensusText ?? '—'}</td>
                <td className="md-mono">{row.firstActualText ?? '—'}</td>
                <td className="md-table-context md-muted">
                  {longer ? <span className="capitalize">{row.policyAction ?? '—'}</span>
                    : estimates && row.companion?.actual != null ? reportNumber(row.companion.actual, 'rate')
                      : row.eligibleForSurprise ? row.surprise.formattedDelta ?? row.surprise.label : '—'}
                </td>
                {risk ? (
                  <>
                    <td className="md-table-extra md-mono">
                      {row.eligibleForExcursion && row.first5mRangePct != null ? percent(row.first5mRangePct) : '—'}
                    </td>
                    <RiskCell value={row.eligibleForExcursion ? row.first5mDownsideLongPct : null} />
                    <RiskCell value={row.eligibleForExcursion ? row.first5mUpsideShortPct : null} />
                  </>
                ) : (
                  checkpoints.map(({ from, to, selected }) => (
                    <ReturnCell key={selected ? 'interval' : to} path={path} from={from} to={to}
                      className={selected ? 'md-measured' : 'md-table-detail'} />
                  ))
                )}
                {longer && (
                  <td className="md-table-context md-muted">
                    {reversal?.complete ? formatStatementPresserOutcomeLabel(reversal.outcome) : '—'}
                  </td>
                )}
                {onCompare && (
                  <td>
                    <button className="md-link" type="button" aria-pressed={peer} aria-label={'Compare ' + label}
                      onClick={() => { onCompare(peer ? undefined : row.slug); }}>
                      {peer ? 'Clear' : 'Compare'}
                    </button>
                  </td>
                )}
                <td className="md-table-extra"><i className="md-chevron" aria-hidden="true" /></td>
              </tr>
            )
          })}
        </tbody>
      </table>
      <p className="md-note">
        {paths.length < SAMPLE_MEDIAN_MIN && 'Small sample. '}{other && '* Overlapping releases. '}
        {[...new Set(basis)].map(kind => String(basis.filter(v => v === kind).length) + ' ' + kind).join(' · ')}.
        {' '}{risk ? 'Largest moves against each side in the first five minutes.' :
          'PLXY moves from the pre-release close unless marked. Trading costs excluded.'}
      </p>
    </section>
  )
}
