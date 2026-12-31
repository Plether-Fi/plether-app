import { useMessages } from '../../i18n/macro'
import { useState } from 'react'
import { Link } from 'react-router-dom'
import { SAMPLE_MEDIAN_MIN } from '../math'
import { estimateAtRelease, groupByEstimate, move, overlaps, type ReleasePath, type TimeWindow } from './analysis'
import { Move, Segments } from './Controls'
import { pathColor, symbol } from './format'

function RiskCell({ value }: { value: number | null }) {
  const i18n = useMessages()
  return <td className="md-mono">{value == null ? '—' : i18n.percent(value)}</td>
}

function ReturnCell({ path, from = 0, to, className }: {
  path: ReleasePath
  from?: number
  to: number
  className?: string
}) {
  return <td className={className}>{to < path.returns.length ? <Move value={move(path, from, to)} /> : '—'}</td>
}

export function ReleaseHistory({
  paths,
  palette,
  window,
  longer,
  highlight,
  isolated,
  onCompare,
}: {
  paths: ReleasePath[]
  palette: ReleasePath[]
  window: TimeWindow
  longer: boolean
  highlight?: (slug?: string) => void
  isolated?: string
  onCompare?: (slug?: string) => void
}) {
  const i18n = useMessages()
  const [view, setView] = useState<'Returns' | '5m risk'>('Returns')
  const [order, setOrder] = useState<'date' | 'best' | 'worst'>('date')
  const { start, end } = window
  const estimates = groupByEstimate(paths)
  const otherTitle = i18n.t(paths[0]?.row.catalyst === 'gdp' ? 'macro.bea.pceMonth' : 'macro.bea.gdpAnn')
  const risk = view === '5m risk'
  const sorted =
    risk || order === 'date'
      ? paths
      : [...paths].sort((a, b) => (order === 'best' ? 1 : -1) * (move(b, start, end) - move(a, start, end)))
  const years = new Set(paths.map(p => p.date.slice(0, 4)))
  const other = paths.some(path => overlaps(path.row).length)
  const interval = i18n.minute(start) + ' → ' + i18n.minute(end)
  // Keep the checkpoints chronological. A custom start adds a distinct interval.
  const checkpoints = (longer ? [1, 5, 15, 60, 90] : [1, 5, 15, 60]).map(t => ({
    from: 0,
    to: t,
    selected: !start && t === end,
  }))
  if (start) checkpoints.push({ from: start, to: end, selected: true })

  return (
    <section className="md-history md-priors" aria-label={i18n.t('macro.pastReleases2')}>
      <div className="md-between">
        <h2>
          {i18n.t('macro.pastReleases3')}
          <span>· {i18n.number(paths.length)}</span>
        </h2>
        <Segments
          label={i18n.t('macro.releaseColumns')}
          options={['Returns', '5m risk'] as const}
          value={view}
          onChange={setView}
        />
      </div>
      <div className="relative overflow-x-auto" role="region" aria-label={i18n.t('macro.releaseHistory')} tabIndex={0}>
        <table className={onCompare || risk ? undefined : 'md-show-forecast'}>
          <thead>
            <tr>
              <th scope="col">
                {i18n.rich('macro.releaseHeader', {
                  year: years.size === 1 && <span className="md-table-extra"> · {paths[0].date.slice(0, 4)}</span>,
                })}
              </th>
              <th className="md-table-extra md-forecast" scope="col">
                {i18n.t(estimates ? 'macro.gdpEstimate' : 'macro.forecast')}
              </th>
              <th scope="col">{i18n.t('macro.actual')}</th>
              <th className="md-table-context" scope="col">
                {longer ? i18n.t('macro.decision') : estimates ? otherTitle : i18n.t('macro.surprise')}
              </th>
              {risk ? (
                <>
                  <th scope="col" className="md-table-extra">
                    {i18n.t('macro.range2')}
                  </th>
                  <th scope="col">
                    {i18n.t('macro.vs')}
                    <span className="text-chart-blue">{i18n.t('macro.long2')}</span>
                  </th>
                  <th scope="col">
                    {i18n.t('macro.vs')}
                    <span className="text-chart-violet">{i18n.t('macro.short2')}</span>
                  </th>
                </>
              ) : (
                checkpoints.map(({ to, selected }) =>
                  selected ? (
                    <th
                      key="interval"
                      scope="col"
                      aria-sort={order === 'date' ? 'none' : order === 'best' ? 'descending' : 'ascending'}
                    >
                      <button
                        type="button"
                        className="md-accent"
                        onClick={() => {
                          setOrder(order === 'date' ? 'best' : order === 'best' ? 'worst' : 'date')
                        }}
                        aria-label={i18n.t('macro.sortByPlxyReturn', { interval })}
                      >
                        {interval} <span aria-hidden="true">{order === 'date' ? '↕' : order === 'best' ? '↓' : '↑'}</span>
                      </button>
                    </th>
                  ) : (
                    <th className="md-table-detail" scope="col" key={to}>
                      {i18n.minute(to)}
                    </th>
                  ),
                )
              )}
              {longer && (
                <th className="md-table-context" scope="col">
                  {i18n.t('macro.presser')}
                </th>
              )}
              {onCompare && (
                <th scope="col">
                  <span className="sr-only">{i18n.t('macro.comparePaths')}</span>
                </th>
              )}
              <th className="md-table-extra" scope="col">
                <span className="sr-only">{i18n.t('macro.replay')}</span>
              </th>
            </tr>
          </thead>
          <tbody>
            {sorted.map(path => {
              const { row } = path
              const stage = estimates && estimateAtRelease(row)
              const otherEvents = overlaps(row)
              const label = i18n.dateLabel(path.date, true) + ' ' + symbol(row.catalyst)
              const reversal = row.statementPresserReversal
              const peer = isolated === row.slug
              return (
                <tr
                  key={row.slug}
                  className={peer ? 'md-comparing' : undefined}
                  onPointerEnter={() => {
                    highlight?.(row.slug)
                  }}
                  onPointerLeave={() => {
                    highlight?.()
                  }}
                  onFocus={() => {
                    highlight?.(row.slug)
                  }}
                  onBlur={() => {
                    highlight?.()
                  }}
                  title={[i18n.evidence(row), ...otherEvents].join(' · ')}
                >
                  <th scope="row">
                    <Link className="action-target justify-start" to={'/macro/' + row.slug} aria-label={i18n.t('macro.replayLabel', { label })}>
                      {highlight && paths.length > 1 && (
                        <i className="md-dot" style={{ backgroundColor: pathColor(palette.indexOf(path)) }} />
                      )}
                      {i18n.dateLabel(path.date, years.size > 1)}
                      {otherEvents.length > 0 && '*'}
                    </Link>
                  </th>
                  <td className="md-table-extra md-forecast md-mono md-muted">
                    {stage ? i18n.t(`macro.scenario.${stage}`) : i18n.releaseValue(row, 'forecast') ?? '—'}
                  </td>
                  <td className="md-mono">{i18n.releaseValue(row) ?? '—'}</td>
                  <td className="md-table-context md-muted">
                    {longer ? (
                      <span className="capitalize">
                        {row.policyAction ? i18n.t(`macro.policyAction.${row.policyAction}`) : '—'}
                      </span>
                    ) : estimates && row.companion?.actual != null ? (
                      i18n.scaled(row.companion.actual, row.companion.catalyst)
                    ) : row.eligibleForSurprise ? (
                      (i18n.scaled(row.surprise.deltaScaledInt, row.catalyst, { asDelta: true }) ??
                      i18n.surprise(row.catalyst, row.surprise.direction))
                    ) : (
                      '—'
                    )}
                  </td>
                  {risk ? (
                    <>
                      <td className="md-table-extra md-mono">
                        {row.eligibleForExcursion && row.first5mRangePct != null ? i18n.percent(row.first5mRangePct) : '—'}
                      </td>
                      <RiskCell value={row.eligibleForExcursion ? row.first5mDownsideLongPct : null} />
                      <RiskCell value={row.eligibleForExcursion ? row.first5mUpsideShortPct : null} />
                    </>
                  ) : (
                    checkpoints.map(({ from, to, selected }) => (
                      <ReturnCell
                        key={selected ? 'interval' : to}
                        path={path}
                        from={from}
                        to={to}
                        className={selected ? 'md-measured' : 'md-table-detail'}
                      />
                    ))
                  )}
                  {longer && (
                    <td className="md-table-context md-muted">{reversal?.complete ? i18n.outcome(reversal.outcome) : '—'}</td>
                  )}
                  {onCompare && (
                    <td>
                      <button
                        className="md-link"
                        type="button"
                        aria-pressed={peer}
                        aria-label={i18n.t('macro.compare', { label })}
                        onClick={() => {
                          onCompare(peer ? undefined : row.slug)
                        }}
                      >
                        {peer ? i18n.t('macro.clear') : i18n.t('macro.compare2')}
                      </button>
                    </td>
                  )}
                  <td className="md-table-extra">
                    <i className="md-chevron" aria-hidden="true" />
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>
      <p className="md-note">
        {paths.length < SAMPLE_MEDIAN_MIN && i18n.t('macro.smallSample')}
        {other && i18n.t('macro.overlappingReleases')}
        {i18n.evidenceCounts(paths)}.{' '}
        {risk ? i18n.t('macro.largestMovesAgainstEachSideIn') : i18n.t('macro.plxyMovesFromThePreRelease')}
      </p>
    </section>
  )
}
