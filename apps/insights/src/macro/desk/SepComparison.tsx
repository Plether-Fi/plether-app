import { type Messages, useMessages } from '../../i18n/macro'
import { useSearchParams } from 'react-router-dom'
import { outlookMeasures, type EconomicMeasure, type OutlookMeasure, type SepHorizon, type SepRelease } from '../fomc'
import { Choice, Segments } from './Controls'
import { dotLevel } from './fedFormat'
import { changeParams } from './selection'
import { RatePath, SepDotPlot } from './SepDotPlot'

const measures = Object.keys(outlookMeasures) as OutlookMeasure[]
const economic = measures.filter(m => m !== 'funds')
function getYearName(i18n: Messages) {
  return (year: string) => (year === 'longer' ? i18n.t('macro.longerRun') : year)
}

function getInterval(i18n: Messages) {
  return (low: number, high: number) => i18n.decimal(low / 10, 1) + '–' + i18n.decimal(high / 10, 1)
}

interface Edition {
  label: string
  horizon?: SepHorizon
  color: string
}

function ProjectionBands({
  editions,
  metrics,
  history,
  byYear = false,
}: {
  editions: Edition[]
  metrics: OutlookMeasure[]
  history: boolean
  byYear?: boolean
}) {
  const i18n = useMessages()
  return (
    <table className="fed-table fed-bands">
      <caption className="sr-only">{i18n.t('macro.summaryOfEconomicProjectionsTable1')}</caption>
      <thead>
        <tr>
          <th scope="col">{byYear ? i18n.t('macro.horizon') : i18n.t('macro.release2')}</th>
          <th scope="col">{i18n.t('macro.median')}</th>
          <th scope="col">{i18n.t('macro.centralTendency')}</th>
          <th scope="col">{i18n.t('macro.fullRange')}</th>
        </tr>
      </thead>
      {metrics.map(m => (
        <tbody key={m}>
          <tr>
            <th colSpan={4} scope="rowgroup">
              {i18n.t(`macro.outlookMeasures.${m}`)} · %
            </th>
          </tr>
          {editions.map(({ horizon, label, color }, i) => {
            const band = horizon?.[m]
            const prior = editions[i - 1]?.horizon?.[m]
            return (
              <tr key={label}>
                <th scope="row">
                  <span className={horizon ? color : ''}>{label}</span>
                </th>
                {band ? (
                  <>
                    <td className="md-mono">
                      {i18n.forecastRate(band[0])}
                      {!byYear && i > 0 && prior && <small>{i18n.forecastChange(prior[0], band[0])}</small>}
                    </td>
                    <td className="md-mono">{getInterval(i18n)(band[1], band[2])}</td>
                    <td className="md-mono">{getInterval(i18n)(band[3], band[4])}</td>
                  </>
                ) : (
                  <td colSpan={3}>{i18n.t('macro.noProjection')}</td>
                )}
              </tr>
            )
          })}
        </tbody>
      ))}
      <tfoot>
        <tr>
          <td colSpan={4}>
            {i18n.t('macro.centralTendencyExcludesTheThreeHighest', {
              value:
                !byYear &&
                editions.length > 1 &&
                (history
                  ? i18n.t('macro.changesCompareMediansWithThePrevious')
                  : i18n.t('macro.changesAreTheSecondMedianMinus')),
            })}
          </td>
        </tr>
      </tfoot>
    </table>
  )
}

function DistributionTable({ editions, measure }: { editions: Edition[]; measure: OutlookMeasure }) {
  const i18n = useMessages()
  const columns = editions.map(({ label, horizon, color }) => {
    const rows = measure === 'funds' ? horizon?.dots : horizon?.distribution[measure]
    return { label, color, values: rows && new Map(rows) }
  })
  const bins = [...new Set(columns.flatMap(({ values }) => values ? [...values.keys()] : []))].sort((a, b) => b - a)
  const rates = measure === 'funds'
  return (
    <div className="fed-counts">
      <table className="fed-table">
        <caption className="sr-only">{i18n.t('macro.participantCounts', { label: i18n.t(`macro.outlookMeasures.${measure}`) })}</caption>
        <thead><tr>
          <th scope="col">{rates ? i18n.t('macro.midpoint') : i18n.t('macro.range3')}</th>
          {columns.map(col => <th key={col.label} scope="col">
            <span className={col.values ? col.color : ''}>{col.label}</span>
          </th>)}
        </tr></thead>
        <tbody>
          {bins.map(bin => <tr key={bin}>
            <th scope="row" className="md-mono">{rates ? dotLevel(bin, i18n) : getInterval(i18n)(bin, bin + 1)}</th>
            {columns.map(col => <td key={col.label} className="md-mono">{col.values ? col.values.get(bin) ?? 0 : '—'}</td>)}
          </tr>)}
        </tbody>
        <tfoot><tr><th scope="row">{i18n.t('macro.total')}</th>
          {columns.map(col => <td key={col.label} className="md-mono">
            {col.values ? [...col.values.values()].reduce((a, b) => a + b, 0) : '—'}
          </td>)}
        </tr></tfoot>
      </table>
    </div>
  )
}

export function SepComparison({ releases, dots, history }: { releases: SepRelease[]; dots: boolean; history: boolean }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const years = [...new Set(releases.flatMap(r => Object.keys(r.horizons)))].sort()
  const latest =
    releases
      .map(r => r.publishedAt)
      .sort()
      .at(-1) ?? ''
  const defaultYear = Number(latest.slice(0, 4)) + (latest.slice(5, 7) === '12' ? 1 : 0)
  const year = years.find(y => y === params.get('year')) ?? String(defaultYear)
  const byYear = dots && params.get('plot') === 'path'
  const selected =
    releases.find(r => r.publishedAt.slice(0, 10) === params.get('sep')) ??
    releases.find(r => r.publishedAt === latest) ??
    releases[0]
  const colorAt = (index: number) => 'fed-series-' + String(index % 4)
  const color = colorAt(releases.indexOf(selected))
  const choices = economic.filter(id => id !== 'core' || year !== 'longer')
  const measure: EconomicMeasure = choices.find(id => id === params.get('metric')) ?? 'gdp'
  const editions: Edition[] = byYear
    ? Object.entries(selected.horizons).map(([key, horizon]) => ({
        label: getYearName(i18n)(key),
        horizon,
        color,
      }))
    : releases.map(({ publishedAt, horizons }, index) => ({
        label: i18n.dateLabel(publishedAt, true),
        horizon: horizons[year],
        color: colorAt(index),
      }))
  const missing = editions.filter(e => !e.horizon)
  const panels = editions.flatMap(e => (e.horizon ? [{ ...e, horizon: e.horizon }] : []))
  return (
    <>
      <div className="md-between report-history-options">
        <h3>
          {dots
            ? byYear
              ? i18n.t('macro.fedFundsRatePath')
              : year === 'longer'
                ? i18n.t('macro.longerRunFedFundsRate')
                : i18n.t('macro.yearEndFedFundsMidpoint')
            : i18n.t('macro.economicProjections')}
        </h3>
        {dots && (
          <Segments
            label={i18n.t('macro.dotPlotView')}
            options={['Same year', 'All years']}
            value={byYear ? 'All years' : 'Same year'}
            onChange={value => {
              setParams(changeParams(params, { plot: value === 'All years' ? 'path' : null }), { replace: true })
            }}
          />
        )}
        {byYear ? (
          <Choice
            label={i18n.t('macro.projectionRelease')}
            value={selected.publishedAt.slice(0, 10)}
            onChange={value => {
              setParams(changeParams(params, { sep: value }), { replace: true })
            }}
          >
            {releases.map(r => (
              <option key={r.publishedAt} value={r.publishedAt.slice(0, 10)}>
                {i18n.dateLabel(r.publishedAt, true)}
              </option>
            ))}
          </Choice>
        ) : (
          <Choice
            label={i18n.t('macro.projectionHorizon')}
            value={year}
            onChange={value => {
              setParams(changeParams(params, { year: value }), { replace: true })
            }}
          >
            {years.map(y => (
              <option key={y} value={y}>
                {getYearName(i18n)(y)}
              </option>
            ))}
          </Choice>
        )}
      </div>
      {missing.map(e => (
        <p key={e.label} className="md-note">
          {i18n.t('macro.theSepHasNoProjectionsA', { label: e.label, yearName: getYearName(i18n)(year).toLowerCase() })}
        </p>
      ))}
      {dots ? (
        <>
          <p className="md-note">{i18n.t('macro.eachDotRepresentsOneParticipantIncluding')}</p>
          <div className={'fed-distribution' + (byYear ? ' fed-path' : '')}>
            {byYear ? (
              <RatePath key={selected.publishedAt} release={selected} color={color} year={year} />
            ) : (
              <SepDotPlot panels={panels} year={getYearName(i18n)(year)} />
            )}
            <DistributionTable editions={editions} measure="funds" />
            <ProjectionBands editions={editions} metrics={['funds']} history={history} byYear={byYear} />
          </div>
        </>
      ) : (
        <>
          <p className="md-note">
            {year === 'longer'
              ? i18n.t('macro.theFedDoesNotPublishLonger')
              : i18n.t('macro.gdpGrowthAndInflationCompareFourth')}
          </p>
          <ProjectionBands editions={editions} metrics={['funds', ...choices]} history={history} />
          <div className="md-between report-history-options">
            <h3>{i18n.t('macro.participantsByForecastRange')}</h3>
            <Choice
              label={i18n.t('macro.projectionDistribution')}
              value={measure}
              onChange={value => {
                setParams(changeParams(params, { metric: value }), { replace: true })
              }}
            >
              {choices.map(id => (
                <option key={id} value={id}>
                  {i18n.t(`macro.outlookMeasures.${id}`)}
                </option>
              ))}
            </Choice>
          </div>
          <DistributionTable editions={editions} measure={measure} />
        </>
      )}
      <div className="fed-sources">
        <span>{i18n.t('macro.summaryOfEconomicProjectionsSep')}</span>
        {releases.map(
          (r, i) =>
            (!byYear || r === selected) && (
              <a
                key={r.publishedAt}
                className={'md-link ' + (byYear || editions[i].horizon ? colorAt(i) : '')}
                href={r.sourceUrl}
                target="_blank"
                rel="noopener noreferrer"
              >
                {i18n.dateLabel(r.publishedAt, true)} ↗
              </a>
            ),
        )}
      </div>
    </>
  )
}
