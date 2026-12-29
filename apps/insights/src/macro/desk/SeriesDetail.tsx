import { Link } from 'react-router-dom'
import { estimateNames } from '../bea'
import { CompanionLink } from './InsideBea'
import { bojVote } from '../boj'
import { formatReferencePeriod } from '../math'
import { Move } from './Controls'
import { basisPoints, dateLabel, symbol, timeLabel, tone } from './format'
import { overlaps } from './analysis'
import { breakdown, horizonLabel, reaction, releaseLink, type Horizon, type Observation, type Study } from './series'
import { reportNumber } from './reportRows'
import { voteTally } from './fedFormat'
import { policyRate } from './policyFormat'

function OtherWindows({ item, end }: { item: Observation; end: Horizon }) {
  const { session, conference } = item.row.context ?? {}
  const windows = (['Tokyo', 'Conference'] as const).flatMap(window => {
    const yen = breakdown(item, window)?.legs.find(leg => leg.code === 'JPY')
    const value = reaction(item, window)
    if (!yen || value == null) return []
    const time = window === 'Tokyo' && session ? timeLabel(session.firstClose) + '–' + timeLabel(session.lastClose) :
      conference ? timeLabel(conference.scheduledAt) + ' +60m' : ''
    return [{ window, yen, value, time }]
  })
  if (!windows.length) return <p className="md-note series-unpriced">No complete six-currency breakdown for this window.</p>
  return (
    <section className="series-basket boj-windows" aria-label="Other BoJ windows">
      <h2>Other windows · UTC</h2>
      <p className="md-note">No currency split for the {horizonLabel(end)} decision move. These returns use separate starting prices.</p>
      <table>
        <caption className="sr-only">PLXY change and JPY contribution in other windows</caption>
        <thead><tr><th scope="col">Replay</th><th scope="col">PLXY</th><th scope="col">JPY · bp</th></tr></thead>
        <tbody>
          {windows.map(row => <tr key={row.window}>
            <th scope="row"><Link className="md-link" to={releaseLink(item, row.window)}>{row.window} →</Link>
              <small>{row.time}</small></th>
            <td><Move value={row.value} /></td>
            <td className={'md-mono ' + tone(row.yen.bp)}>{basisPoints(row.yen.bp)}</td>
          </tr>)}
        </tbody>
      </table>
      <p className="md-label">JPY is the yen’s contribution to PLXY in basis points.</p>
    </section>
  )
}

function CurrencyMoves({ item, end }: { item: Observation; end: Horizon }) {
  const data = breakdown(item, end)
  if (!data && typeof end === 'number' && item.row.catalyst === 'boj') return <OtherWindows item={item} end={end} />
  if (!data) return <p className="md-note series-unpriced">No complete six-currency breakdown for this window.</p>
  const { legs, higher, lower, total, differs } = data
  const max = Math.max(0.001, ...legs.map(leg => Math.abs(leg.bp)))
  return (
    <section className="series-basket" aria-label="USD by currency">
      <div className="md-between">
        <h2>{higher === lower ? 'USD mixed' : 'USD ' + (higher > lower ? 'up' : 'down') +
          ' vs ' + String(Math.max(higher, lower)) + ' of ' + String(legs.length)}</h2>
        <span className="md-label">Contribution · bp</span>
      </div>
      <ul>
        {legs.map(({ code, bp }) => (
          <li key={code} className={'md-mono ' + tone(bp)}>
            <span>{code}</span>
            <div aria-hidden="true">
              <i style={{ width: String(Math.abs(bp) / max * 50) + '%', [bp < 0 ? 'right' : 'left']: '50%' }} />
            </div>
            <strong>{basisPoints(bp)}</strong>
          </li>
        ))}
      </ul>
      <div className="series-basket-note md-label">
        <span>Pyth minute closes</span>{differs ? <Move value={total} /> : <span>1 bp = 0.01%</span>}
      </div>
      {differs && <p className="md-label">The archived PLXY return uses different price samples.</p>}
    </section>
  )
}

export function SeriesDetail({ study, index, select }: {
  study: Study
  index: number
  select: (i: number) => void
}) {
  const { items, end, catalyst } = study
  const item = items[index]
  const { row, date } = item
  const report = row.context?.report
  const replay = !report || !!item.path
  const value = reaction(item, end)
  const links = overlaps(row).filter(label => !/^[a-z]+-\d{4}-\d{2}-\d{2}$/.test(label))
  const policy = row.policyAction
  const title = symbol(catalyst.key)
  const evidence = end === 'Conference' ? row.context?.conference?.evidenceLabel : row.evidenceLabel
  return (
    <section className="series-inspect" aria-label="Selected release">
      <header className="md-between">
        <button type="button" className="series-step" aria-label="Previous release"
          disabled={index === 0} onClick={() => { select(index - 1) }}><i className="md-chevron" /></button>
        <Link className="series-replay" to={releaseLink(item, end)} aria-label={(replay ? 'Replay ' : 'Report ') + dateLabel(date, true) + ' ' + title}>
          {dateLabel(date, true)}<span className="md-link">{replay ? 'Replay →' : 'Report →'}</span>
        </Link>
        <button type="button" className="series-step" aria-label="Next historical release"
          disabled={index === items.length - 1} onClick={() => { select(index + 1) }}><i className="md-chevron" /></button>
      </header>
      <dl className="series-readout">
        <div><dt>Actual</dt><dd>{row.firstActualText ?? '—'}</dd></div>
        {item.forecast == null && report?.kind === 'pce' ?
          <div><dt>PCE · y/y</dt><dd>{reportNumber(report.annual, 'rate')}</dd></div> :
          item.forecast == null && report?.kind === 'gdp' ?
            <div><dt>{report.previousEstimate ? 'Prior estimate' : 'Prior quarter'}</dt>
              <dd>{reportNumber(report.previousEstimate?.headline ?? report.priorQuarter, 'rate')}</dd></div> :
            <div><dt>Forecast</dt><dd>{item.forecast == null ? '—' : row.consensusText}</dd></div>}
        <div><dt>PLXY · {end === 'Conference' ? '+60m' : horizonLabel(end)}</dt>
          <dd>{value == null ? '—' : <Move value={value} />}</dd></div>
      </dl>
      <p className="md-label series-readout-note">
        {policy ? <span className="capitalize">{policy}</span> : formatReferencePeriod(row.referencePeriod)}
        {row.surprise.direction !== 'unclassified' && ' · ' + row.surprise.label}
        {overlaps(row).length > 0 && <span className="md-warning" title={links.join(', ')}> · Overlap</span>}
        {value != null && evidence && <span className="series-evidence">{evidence}</span>}
        {report && <span className="series-report-fact">
          {report.kind === 'fomc'
            ? 'Vote ' + voteTally(report) + (report.projections ? ' · New projections' : '')
            : report.kind === 'ecb'
              ? 'Refinancing ' + policyRate(report.refinancing) + ' · Lending ' + policyRate(report.lending) +
                (report.projections ? ' · New projections' : '')
            : report.kind === 'boj'
              ? 'Vote ' + bojVote(report) + (report.vote.absent.length ? ' · ' + String(report.vote.absent.length) + ' absent' : '') +
                (report.projections ? ' · New Outlook' : '')
            : report.kind === 'gdp'
              ? estimateNames[report.estimate] + ' estimate · Private demand ' + reportNumber(report.demand, 'rate')
            : report.kind === 'pce'
              ? 'Core ' + reportNumber(report.core, 'rate') + ' · Real spending ' + reportNumber(report.realSpending, 'rate')
            : report.kind === 'nfp'
            ? 'Private ' + reportNumber(report.private, 'jobs') + ' · Government ' + reportNumber(report.industries.government, 'jobs')
            : report.kind === 'ppi'
              ? 'Goods ' + reportNumber(report.finalDemand.goods.monthly, 'rate') + ' · Services ' + reportNumber(report.finalDemand.services.monthly, 'rate')
              : 'Core ' + reportNumber(report.components.core.monthly, 'rate') + ' · Energy ' + reportNumber(report.components.energy.effect, 'effect')}
        </span>}
      </p>
      {row.companion && <div className="md-note bea-companion">{value == null ? 'Released together' : 'Shared PLXY move'} · <CompanionLink other={row.companion} /></div>}
      <CurrencyMoves item={item} end={end} />
    </section>
  )
}
