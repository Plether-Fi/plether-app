import { type Messages, useMessages } from '../../i18n/macro'
import { useSearchParams } from 'react-router-dom'
import {
  projectionMeasures, scenarioMeasures, scenarioNames, type EcbMetric, type EcbProjections as Edition,
  type Scenario,
} from '../ecb'
import { Choice } from './Controls'
import { projectionDelta, projectionValue } from './ecbFormat'
import { EcbProjectionChart } from './EcbProjectionChart'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function getGroups(i18n: Messages) {
  return [
    [i18n.t('macro.inflationAndGrowth'), scenarioMeasures],
    [i18n.t('macro.inflationComponents'), ['energy', 'food', 'goods', 'services']],
    [i18n.t('macro.labourMarketAndCosts'), ['unemployment', 'employment', 'compensation', 'productivity', 'costs', 'profits']],
    [i18n.t('macro.technicalAssumptions'), ['oil', 'gas', 'usd', 'euribor']],
  ] as const
}
const measures = Object.keys(projectionMeasures) as EcbMetric[]
const paths = Object.keys(scenarioNames) as Scenario[]

function Baselines({ releases, year, metric, history }: {
  releases: Edition[]; year: string; metric: EcbMetric; history: boolean
}) {
  const i18n = useMessages()
  if (history) return (
    <table className="fed-table fed-rates">
      <caption className="sr-only">{i18n.t('macro.forByProjectionRound', { label: i18n.t(`macro.projectionMeasures.${metric}`), year })}</caption>
      <thead><tr><th scope="col">{i18n.t('macro.release2')}</th><th scope="col">{year}</th><th scope="col">{i18n.t('macro.change')}</th></tr></thead>
      <tbody>{releases.map((r, i) => {
        const value = r.horizons[year]?.[metric]
        return <tr key={r.releasedOn}>
          <th scope="row"><Source url={r.sourceUrl}>{i18n.dateLabel(r.releasedOn, true)}</Source></th>
          <td className="md-mono">{projectionValue(metric, value, i18n)}</td>
          <td className="md-mono">{projectionDelta(metric, releases[i - 1]?.horizons[year]?.[metric], value, i18n)}</td>
        </tr>
      })}</tbody>
    </table>
  )
  return (
    <table className="fed-table fed-bands ecb-baselines">
      <caption className="sr-only">{i18n.t('macro.staffProjectionsFor', { year })}</caption>
      <thead><tr><th scope="col">{i18n.t('macro.yearOutlook', { year })}</th>{releases.map(r => <th scope="col" key={r.releasedOn}>
        {i18n.dateLabel(r.releasedOn, true)}</th>)}</tr></thead>
      {getGroups(i18n).map(([group, ids]) => (
        <tbody key={group}>
          <tr><th scope="rowgroup" colSpan={releases.length + 1}>{group}</th></tr>
          {ids.map(id => <tr key={id} data-selected={metric === id}>
            <th scope="row">{i18n.t(`macro.projectionMeasures.${id}`)}</th>
            {releases.map((r, i) => {
              const value = r.horizons[year]?.[id]
              const previous = releases[i - 1]?.horizons[year]?.[id]
              return <td key={r.releasedOn} className="md-mono">{projectionValue(id, value, i18n)}
                {previous != null && value != null && <small>{projectionDelta(id, previous, value, i18n)}</small>}
              </td>
            })}
          </tr>)}
        </tbody>
      ))}
    </table>
  )
}

function Scenarios({ releases, year }: { releases: Edition[]; year: string }) {
  const i18n = useMessages()
  return (
    <>
      <p className="md-note">{i18n.t('macro.eachAlternativeShowsWhatCouldHappen')}</p>
      <div className="ecb-scenarios">
        {releases.map(r => {
          const base = r.horizons[year]
          return (
            <div key={r.releasedOn}>
              <Source url={r.sourceUrl}>
                {i18n.dateLabel(r.releasedOn, true)} ·{' '}
                {i18n.t(['06', '12'].includes(r.releasedOn.slice(5, 7)) ? 'macro.staff.eurosystem' : 'macro.staff.ecb')}
              </Source>
              {base?.scenarios ? (
                <>
                  <table className="fed-table ecb-paths">
                    <caption className="sr-only">
                      {i18n.t('macro.scenariosPublished', { year, dateLabel: i18n.dateLabel(r.releasedOn, true) })}
                    </caption>
                    <thead>
                      <tr>
                        <th scope="col">{year}</th>
                        <th scope="col">{i18n.t('macro.hicp')}</th>
                        <th scope="col">{i18n.t('macro.core')}</th>
                        <th scope="col">{i18n.t('macro.gdp')}</th>
                      </tr>
                    </thead>
                    <tbody>
                      <tr>
                        <th scope="row">{i18n.t('macro.baseline')}</th>
                        {scenarioMeasures.map(id => (
                          <td className="md-mono" key={id}>
                            {i18n.forecastRate(base[id])}
                          </td>
                        ))}
                      </tr>
                      {paths.map(key => {
                        const path = base.scenarios?.[key]
                        return (
                          path && (
                            <tr key={key}>
                              <th scope="row">{i18n.t(`macro.scenarioNames.${key}`)}</th>
                              {scenarioMeasures.map(id => (
                                <td className="md-mono" key={id}>
                                  {i18n.forecastRate(path[id])}
                                  <small>{i18n.forecastChange(base[id], path[id])}</small>
                                </td>
                              ))}
                            </tr>
                          )
                        )
                      })}
                    </tbody>
                  </table>
                  <p lang="en" dir="ltr" className="report-explainer">
                    {r.scenarioNote}
                  </p>
                </>
              ) : (
                <p className="md-note">{i18n.t('macro.noAlternativeScenariosForInThis', { year })}</p>
              )}
            </div>
          )
        })}
      </div>
      <p className="report-explainer">{i18n.t('macro.hicpIsTheHarmonisedIndexOf')}</p>
    </>
  )
}

export function EcbProjections({
  releases,
  history,
  scenarios,
}: {
  releases: Edition[]
  history: boolean
  scenarios: boolean
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const years = [...new Set(releases.flatMap(r => Object.keys(r.horizons)))].sort()
  const latest = releases.reduce((date, r) => (r.releasedOn > date ? r.releasedOn : date), releases[0].releasedOn)
  const year = years.find(y => y === params.get('year')) ?? String(Number(latest.slice(0, 4)) + 1)
  const metric = measures.find(m => m === params.get('metric')) ?? 'hicp'
  return (
    <>
      <div className="md-between report-history-options">
        <h3>{scenarios ? i18n.t('macro.alternativeScenarios') : i18n.t('macro.staffProjections')}</h3>
        <div className="ecb-options">
          {!scenarios && (
            <Choice
              label={i18n.t('macro.projectionMeasure')}
              value={metric}
              onChange={value => {
                setParams(changeParams(params, { metric: value }), { replace: true })
              }}
            >
              {getGroups(i18n).map(([label, ids]) => (
                <optgroup key={ids[0]} label={label}>
                  {ids.map(id => (
                    <option key={id} value={id}>
                      {i18n.t(`macro.projectionMeasures.${id}`)}
                    </option>
                  ))}
                </optgroup>
              ))}
            </Choice>
          )}
          <Choice
            label={i18n.t('macro.projectionYear')}
            value={year}
            onChange={value => {
              setParams(changeParams(params, { year: value }), { replace: true })
            }}
          >
            {years.map(y => (
              <option key={y} value={y}>
                {y}
              </option>
            ))}
          </Choice>
        </div>
      </div>
      {scenarios ? (
        <Scenarios releases={releases} year={year} />
      ) : (
        <>
          <p className="md-note">
            {i18n.t('macro.hicpMeasuresConsumerPriceInflationA', {
              state: history
                ? i18n.t('macro.changesCompareConsecutiveForecastRoundsIn')
                : releases.length > 1 && i18n.t('macro.changesCompareTheSecondReleaseWith'),
            })}
          </p>
          <div className="ecb-forecast">
            <div className="ecb-trend">
              <EcbProjectionChart releases={releases} years={years} year={year} metric={metric} />
              <p className="report-explainer">{i18n.t('macro.annualPercentagesUsePercentagePointsFor')}</p>
              <ul className="ecb-rounds">
                {releases.map(r => (
                  <li key={r.releasedOn}>
                    <Source url={r.sourceUrl}>
                      {i18n.dateLabel(r.releasedOn, true)} ·{' '}
                      {i18n.t(['06', '12'].includes(r.releasedOn.slice(5, 7)) ? 'macro.staff.eurosystem' : 'macro.staff.ecb')}
                    </Source>
                    <span>{i18n.t('macro.marketDataThrough', { dateLabel: i18n.dateLabel(r.assumptionsAsOf, true) })}</span>
                  </li>
                ))}
              </ul>
            </div>
            <Baselines releases={releases} year={year} history={history} metric={metric} />
          </div>
        </>
      )}
    </>
  )
}
