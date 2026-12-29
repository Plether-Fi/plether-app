import type { RefObject } from 'react'
import { formatReferencePeriod } from '../math'
import { isBeaReport, estimateNames } from '../bea'
import { BeaBreakdown } from './BeaBreakdown'
import { isBlsReport } from '../report'
import { BojBreakdown } from './BojBreakdown'
import { Segments } from './Controls'
import { DecisionBreakdown } from './DecisionBreakdown'
import { EcbBreakdown } from './EcbBreakdown'
import { dateLabel } from './format'
import { ReportBreakdown } from './ReportBreakdown'
import type { ParamChanges } from './selection'
import type { Observation, Study } from './series'

export function SeriesReports({ study, pair, history, change, anchor }: {
  study: Study
  pair: readonly [Observation, Observation] | null
  history: boolean
  change: (params: ParamChanges) => void
  anchor: RefObject<HTMLElement | null>
}) {
  const { items, catalyst } = study
  if (!items.some(({ row }) => row.context?.report?.kind === catalyst.key)) return null

  // Either selected release can still be waiting for detail. History is an
  // independent view over the filtered dates, including their missing cells.
  const dates = !history && pair ? pair : items
  const missing = dates.filter(({ row }) => row.context?.report?.kind !== catalyst.key)
  const policy = catalyst.category === 'central_bank'
  const title = policy ? 'Inside the decision' : 'Inside the release'
  const two = policy ? 'Two meetings' : 'Two releases'
  const filtered = !!study.estimate || !!study.meeting || !!study.policy || study.exclude || study.opposedOnly
  const all = (filtered ? 'Selected' : 'All') + (policy ? ' meetings' : catalyst.key === 'gdp' ? ' estimates' : ' months')
  const years = dates[0].date.slice(0, 4) !== dates[dates.length - 1].date.slice(0, 4)
  const label = (item: Observation) => policy
    ? dateLabel(item.date, years)
    : formatReferencePeriod(item.row.referencePeriod, 'short') + (item.row.gdpEstimate ? ' · ' + estimateNames[item.row.gdpEstimate] : '')
  const bls = dates.flatMap(({ row }) => {
    const report = row.context?.report
    return isBlsReport(report) ? [{ ...report, jobsDay: row.context?.jobsDay, cpiAtRelease: row.context?.cpiAtRelease, indexes: study.cpiIndexes }] : []
  })
  function breakdown() {
    if (!history && missing.length) return null
    const scope = { history, total: dates.length }
    switch (catalyst.key) {
      case 'pce':
      case 'gdp':
        return <BeaBreakdown monthlyEditions={study.monthlyEditions} editions={dates.flatMap(({ row }) => isBeaReport(row.context?.report)
          ? [{ report: row.context.report, companion: row.companion }] : [])}
          history={history ? items.map(item => item.row) : undefined} />
      case 'boj':
        return <BojBreakdown {...scope} meetings={dates.flatMap(({ row }) =>
          row.context?.report?.kind === 'boj' ? [row.context.report] : [])} />
      case 'ecb':
        return <EcbBreakdown {...scope} meetings={dates.flatMap(({ row }) =>
          row.context?.report?.kind === 'ecb' ? [row.context.report] : [])} />
      case 'fomc':
        return <DecisionBreakdown {...scope} meetings={dates.flatMap(({ row }) =>
          row.context?.report?.kind === 'fomc' ? [{ report: row.context.report, slug: row.slug }] : [])} />
      default:
        return <ReportBreakdown report={bls[0]} compare={history ? undefined : bls[1]}
          history={history ? items.map(item => item.row) : undefined} ppiEditions={study.monthlyEditions} />
    }
  }
  return (
    <section className="report-comparison" aria-label={title} id={policy ? 'decision' : undefined} ref={anchor}>
      <div className="md-between">
        <h2>{title}</h2>
        {!history && pair && <span className="md-label">A · {label(pair[0])} &nbsp; B · {label(pair[1])}</span>}
        {pair && <Segments label="Comparison view" options={[two, all]} value={history ? all : two}
          onChange={value => { change({ history: value === all ? 'all' : null }) }} />}
      </div>
      {missing.length > 0 && <p className="md-note" role="status">
        Breakdown unavailable for {missing.map(item => dateLabel(item.date, true)).join(', ')}.
      </p>}
      {breakdown()}
    </section>
  )
}
