import type { ReactNode } from 'react'
import { indexCurrencies } from '../../hedge/reference'
import { Link } from 'react-router-dom'
import { formatStatementPresserOutcomeLabel } from '../math'
import { Choice, Move } from './Controls'
import { move, overlaps } from './analysis'
import { dateLabel, percent, symbol, tone } from './format'
import { breakdown, comparePair, horizonLabel, reaction, type Horizon, type Observation, type Study } from './series'
import type { ParamChanges } from './selection'

type Field = [label: string, value: (item: Observation) => ReactNode]

function price(item: Observation, end: Horizon) {
  const value = reaction(item, end)
  return value == null ? '—' : <Move value={value} />
}

function detail(item: Observation, label: string) {
  const value = item.row.context?.details.find(field => field.label === label)?.value
  return value?.startsWith('Omitted (') ? 'Omitted*' : value ?? '—'
}

function comparisonFields({ catalyst, end }: Study, pair: readonly Observation[]): Field[] {
  const fields: Field[] = [
    ['Actual', item => item.row.firstActualText ?? '—'],
    ['Forecast', item => item.forecast == null ? '—' : item.row.consensusText],
    ['PLXY · ' + horizonLabel(end), item => price(item, end)],
  ]
  switch (catalyst.key) {
    case 'cpi':
      fields.push(['Core CPI · m/m', item => detail(item, 'Core CPI-U (m/m SA)')],
        ['CPI · y/y', item => detail(item, 'All-items 12-month (NSA)')])
      break
    case 'nfp':
      if (end !== 1) fields.push(['PLXY · +1m', item => price(item, 1)])
      fields.push(['PLXY · +5 to +15m', ({ path }) => path ? <Move value={move(path, 5, 15)} /> : '—'],
        ['Unemployment', item => detail(item, 'Unemployment rate')])
      break
    case 'ppi':
      fields.push(['CPI · same month', item => item.related?.row.firstActualText ?? '—'],
        ['CPI reaction · ' + horizonLabel(end), item => item.related ? (
          <Link className="series-related" to={'/macro/' + item.related.row.slug}>
            {price(item.related, end)} <span className="md-muted">↗</span>
          </Link>
        ) : '—'])
      break
    case 'fomc':
      if (end !== 15) fields.push(['Statement · +15m', item => price(item, 15)])
      fields.push(['Presser · +30 to +90m', ({ row, path }) => {
        const rev = row.statementPresserReversal
        return path && rev?.eligibleForAggregate && rev.presserReturnPct != null ? <Move value={rev.presserReturnPct} /> : '—'
      }], ['Outcome at +90m', ({ row, path }) => path && row.statementPresserReversal?.eligibleForAggregate
        ? formatStatementPresserOutcomeLabel(row.statementPresserReversal.outcome) : '—'])
      break
    case 'ecb':
      fields.push(['Fed upper bound', item => item.related?.actual != null ? (
        <Link className="series-related" to={'/macro/' + item.related.row.slug}>
          {item.related.row.firstActualText} <span className="md-muted">↗</span>
        </Link>
      ) : '—'], ['Fed minus ECB', ({ actual, related }) => actual != null && related?.actual != null
        ? String(related.actual - actual).replace('-', '−') + ' bp' : '—'])
      break
    case 'boj':
      fields.push(end === 'Tokyo' ? ['Presser · +60m', item => price(item, 'Conference')]
        : ['Tokyo session', item => price(item, 'Tokyo')],
      ['Tokyo range', ({ row }) => row.context?.session ? percent(row.context.session.rangePct) : '—'])
  }
  if (pair.some(item => overlaps(item.row).length)) fields.push(['Overlap', item => overlaps(item.row).length ? 'Yes' : 'None'])
  return fields
}

function PairBreadth({ pair, end, years }: { pair: readonly Observation[]; end: Horizon; years: boolean }) {
  const groups = pair.map(item => ({ date: item.date, data: breakdown(item, end) }))
  if (groups.some(group => !group.data)) return null
  return (
    <section className="series-breadth" aria-label="Dollar breadth">
      <h3>Dollar breadth <span className="md-label">· {horizonLabel(end)}</span></h3>
      {groups.map(({ date, data }) => data && (
        <div key={date}>
          <div className="md-between">
            <strong>{dateLabel(date, years)}</strong>
            <span>USD up vs <b>{data.higher} of {data.legs.length}</b></span>
          </div>
          <ul>
            {indexCurrencies.map(code => {
              const bp = data.legs.find(leg => leg.code === code)?.bp ?? 0
              const direction = bp > 0 ? 'up' : bp < 0 ? 'down' : 'flat'
              return <li key={code} className={tone(bp)} aria-label={'USD ' + direction + ' vs ' + code}>
                <span>{code}</span>
                <b aria-hidden="true">{bp > 0 ? '↑' : bp < 0 ? '↓' : '–'}</b>
              </li>
            })}
          </ul>
        </div>
      ))}
      <p className="md-label">USD direction against each currency, from Pyth minute closes.</p>
    </section>
  )
}

export function SeriesCompare({ study, params, change, selected }: {
  study: Study
  params: URLSearchParams
  change: (params: ParamChanges) => void
  selected: Observation
}) {
  const { items, catalyst } = study
  const pair = comparePair(items, params)
  if (!pair) return null
  const [a, b] = pair
  const match = a.actual != null && a.actual === b.actual && a.forecast != null && a.forecast === b.forecast
  const custom = params.has('a') || params.has('b')
  const sameAction = !!a.row.policyAction && a.row.policyAction === b.row.policyAction
  const similar = a.forecast != null && b.forecast != null &&
    a.row.surprise.direction === b.row.surprise.direction && a.row.policyAction === b.row.policyAction
  const reason = match ? 'Matching prints and forecasts' : custom ? null :
    sameAction ? 'Same policy action' : similar ? 'Closest surprise in the same direction' : 'Latest two releases'
  const swap = () => { change({ a: b.row.slug, b: a.row.slug }) }
  const years = items[0].date.slice(0, 4) !== items[items.length - 1].date.slice(0, 4)
  return (
    <section className="series-compare" aria-label="Compare releases">
      <div className="series-pair">
        <div className="md-between">
          <h2>Compare releases{reason && <span className="md-label">{reason}</span>}</h2>
          {custom && <button className="md-link" type="button" onClick={() => { change({ a: null, b: null }) }}>Reset</button>}
        </div>
        <table>
          <caption className="sr-only">{symbol(catalyst.key)} comparison by release date</caption>
          <colgroup><col /><col /><col /></colgroup>
          <thead><tr>
            <th scope="col">Release{!years && ' · ' + a.date.slice(0, 4)}</th>
            {pair.map((item, i) => <th key={i} scope="col">
              <Choice label={i ? 'Second release' : 'First release'} value={item.row.slug} onChange={value => {
                if (value === pair[1 - i].row.slug) swap()
                else change({ a: i ? a.row.slug : value, b: i ? value : b.row.slug })
              }}>
                {items.slice().reverse().map(option => <option key={option.row.slug} value={option.row.slug}>
                  {dateLabel(option.date, years)}
                </option>)}
              </Choice>
            </th>)}
          </tr></thead>
          <tbody>
            {comparisonFields(study, pair).map(([label, render]) => (
              <tr key={label}>
                <th scope="row">{label}</th>
                {pair.map(item => <td key={item.row.slug} className="md-mono">{render(item)}</td>)}
              </tr>
            ))}
          </tbody>
          <tfoot><tr>
            <th scope="row">
              {!pair.includes(selected) && <button type="button" className="md-link"
                aria-label={'Use ' + dateLabel(selected.date, true) + ' for the second release'} onClick={() => {
                change({ a: a.row.slug, b: selected.row.slug })
              }}>Use {dateLabel(selected.date)}</button>}
            </th>
            {pair.map(item => <td key={item.row.slug}>
              <Link to={'/macro/' + item.row.slug} className="md-link"
                aria-label={'Open ' + dateLabel(item.date, true) + ' replay'}>Replay →</Link>
            </td>)}
          </tr></tfoot>
        </table>
        {catalyst.key === 'cpi' && pair.map(item => {
          const omitted = item.row.context?.details.find(field => field.value.startsWith('Omitted ('))
          return omitted && <p key={item.row.slug} className="md-note">
            * {dateLabel(item.date, years)} · {omitted.label} · {omitted.value}
          </p>
        })}
      </div>
      <PairBreadth pair={pair} end={study.end} years={years} />
    </section>
  )
}
