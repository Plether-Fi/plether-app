import { useSearchParams } from 'react-router-dom'
import {
  projectionMeasures, scenarioMeasures, scenarioNames, staffName, type EcbMetric, type EcbProjections as Edition,
  type Scenario,
} from '../ecb'
import { Choice } from './Controls'
import { projectionDelta, projectionValue } from './ecbFormat'
import { EcbProjectionChart } from './EcbProjectionChart'
import { dateLabel } from './format'
import { forecastChange, forecastRate } from './policyFormat'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

const groups = [
  ['Inflation and growth', scenarioMeasures],
  ['Inflation components', ['energy', 'food', 'goods', 'services']],
  ['Labour market and costs', ['unemployment', 'employment', 'compensation', 'productivity', 'costs', 'profits']],
  ['Technical assumptions', ['oil', 'gas', 'usd', 'euribor']],
] as const
const measures = Object.keys(projectionMeasures) as EcbMetric[]
const paths = Object.keys(scenarioNames) as Scenario[]

function Baselines({ releases, year, metric, history }: {
  releases: Edition[]; year: string; metric: EcbMetric; history: boolean
}) {
  if (history) return (
    <table className="fed-table fed-rates">
      <caption className="sr-only">{projectionMeasures[metric]} for {year} by projection round</caption>
      <thead><tr><th scope="col">Release</th><th scope="col">{year}</th><th scope="col">Change</th></tr></thead>
      <tbody>{releases.map((r, i) => {
        const value = r.horizons[year]?.[metric]
        return <tr key={r.releasedOn}>
          <th scope="row"><Source url={r.sourceUrl}>{dateLabel(r.releasedOn, true)}</Source></th>
          <td className="md-mono">{projectionValue(metric, value)}</td>
          <td className="md-mono">{projectionDelta(metric, releases[i - 1]?.horizons[year]?.[metric], value)}</td>
        </tr>
      })}</tbody>
    </table>
  )
  return (
    <table className="fed-table fed-bands ecb-baselines">
      <caption className="sr-only">Staff projections for {year}</caption>
      <thead><tr><th scope="col">{year} outlook</th>{releases.map(r => <th scope="col" key={r.releasedOn}>
        {dateLabel(r.releasedOn, true)}</th>)}</tr></thead>
      {groups.map(([group, ids]) => (
        <tbody key={group}>
          <tr><th scope="rowgroup" colSpan={releases.length + 1}>{group}</th></tr>
          {ids.map(id => <tr key={id} data-selected={metric === id}>
            <th scope="row">{projectionMeasures[id]}</th>
            {releases.map((r, i) => {
              const value = r.horizons[year]?.[id]
              const previous = releases[i - 1]?.horizons[year]?.[id]
              return <td key={r.releasedOn} className="md-mono">{projectionValue(id, value)}
                {previous != null && value != null && <small>{projectionDelta(id, previous, value)}</small>}
              </td>
            })}
          </tr>)}
        </tbody>
      ))}
    </table>
  )
}

function Scenarios({ releases, year }: { releases: Edition[]; year: string }) {
  return (
    <>
      <p className="md-note">Each alternative shows what could happen under different assumptions. These scenarios have no assigned probabilities.
        Changes are in percentage points from the same round’s baseline.</p>
      <div className="ecb-scenarios">
        {releases.map(r => {
          const base = r.horizons[year]
          return <div key={r.releasedOn}>
            <Source url={r.sourceUrl}>{dateLabel(r.releasedOn, true)} · {staffName(r.releasedOn)}</Source>
            {base?.scenarios ? <>
              <table className="fed-table ecb-paths">
                <caption className="sr-only">{year} scenarios published {dateLabel(r.releasedOn, true)}</caption>
                <thead><tr><th scope="col">{year}</th><th scope="col">HICP</th><th scope="col">Core</th><th scope="col">GDP</th></tr></thead>
                <tbody>
                  <tr><th scope="row">Baseline</th>{scenarioMeasures.map(id =>
                    <td className="md-mono" key={id}>{forecastRate(base[id])}</td>)}</tr>
                  {paths.map(key => {
                    const path = base.scenarios?.[key]
                    return path && <tr key={key}><th scope="row">{scenarioNames[key]}</th>
                      {scenarioMeasures.map(id => <td className="md-mono" key={id}>{forecastRate(path[id])}
                        <small>{forecastChange(base[id], path[id])}</small></td>)}
                    </tr>
                  })}
                </tbody>
              </table>
              <p className="report-explainer">{r.scenarioNote}</p>
            </> : <p className="md-note">No alternative scenarios for {year} in this edition.</p>}
          </div>
        })}
      </div>
      <p className="report-explainer">HICP is the Harmonised Index of Consumer Prices. Core excludes energy and food.
        GDP is real growth. The assumptions behind a scenario can change from one release to another.</p>
    </>
  )
}

export function EcbProjections({ releases, history, scenarios }: {
  releases: Edition[]; history: boolean; scenarios: boolean
}) {
  const [params, setParams] = useSearchParams()
  const years = [...new Set(releases.flatMap(r => Object.keys(r.horizons)))].sort()
  const latest = releases.reduce((date, r) => r.releasedOn > date ? r.releasedOn : date, releases[0].releasedOn)
  const year = years.find(y => y === params.get('year')) ?? String(Number(latest.slice(0, 4)) + 1)
  const metric = measures.find(m => m === params.get('metric')) ?? 'hicp'
  return (
    <>
      <div className="md-between report-history-options">
        <h3>{scenarios ? 'Alternative scenarios' : 'Staff projections'}</h3>
        <div className="ecb-options">
          {!scenarios && <Choice label="Projection measure" value={metric}
            onChange={value => { setParams(changeParams(params, { metric: value }), { replace: true }) }}>
            {groups.map(([label, ids]) => <optgroup key={label} label={label}>
              {ids.map(id => <option key={id} value={id}>{projectionMeasures[id]}</option>)}
            </optgroup>)}
          </Choice>}
          <Choice label="Projection year" value={year}
            onChange={value => { setParams(changeParams(params, { year: value }), { replace: true }) }}>
            {years.map(y => <option key={y} value={y}>{y}</option>)}
          </Choice>
        </div>
      </div>
      {scenarios ? <Scenarios releases={releases} year={year} /> : <>
        <p className="md-note">HICP measures consumer price inflation. {history ? 'Changes compare consecutive forecast rounds in this selection.' :
          releases.length > 1 && 'Changes compare the second release with the first for the same year.'} A dash means the measure or year was unavailable.</p>
        <div className="ecb-forecast">
          <div className="ecb-trend">
            <EcbProjectionChart releases={releases} years={years} year={year} metric={metric} />
            <p className="report-explainer">Annual percentages use percentage points for changes. Oil, gas and the exchange rate
              use their stated units. EURIBOR is a market assumption, separate from the Council’s rate decisions.</p>
            <ul className="ecb-rounds">
              {releases.map(r => <li key={r.releasedOn}>
                <Source url={r.sourceUrl}>{dateLabel(r.releasedOn, true)} · {staffName(r.releasedOn)}</Source>
                <span>Market data through {dateLabel(r.assumptionsAsOf, true)}</span>
              </li>)}
            </ul>
          </div>
          <Baselines releases={releases} year={year} history={history} metric={metric} />
        </div>
      </>}
    </>
  )
}
