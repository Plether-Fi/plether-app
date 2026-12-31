import { useMessages } from '../../i18n/macro'
import type { RefObject } from 'react'
import { isBeaReport } from '../bea'
import { BeaBreakdown } from './BeaBreakdown'
import { isBlsReport } from '../report'
import { BojBreakdown } from './BojBreakdown'
import { Segments } from './Controls'
import { DecisionBreakdown } from './DecisionBreakdown'
import { EcbBreakdown } from './EcbBreakdown'
import { ReportBreakdown } from './ReportBreakdown'
import type { ParamChanges } from './selection'
import type { Observation, Study } from './series'

export function SeriesReports({
  study,
  pair,
  history,
  change,
  anchor,
}: {
  study: Study
  pair: readonly [Observation, Observation] | null
  history: boolean
  change: (params: ParamChanges) => void
  anchor: RefObject<HTMLElement | null>
}) {
  const i18n = useMessages()
  const { items, catalyst } = study
  if (!items.some(({ row }) => row.context?.report?.kind === catalyst.key)) return null

  // Either selected release can still be waiting for detail. History is an
  // independent view over the filtered dates, including their missing cells.
  const dates = !history && pair ? pair : items
  const missing = dates.filter(({ row }) => row.context?.report?.kind !== catalyst.key)
  const policy = catalyst.category === 'central_bank'
  const title = policy ? i18n.t('macro.insideTheDecision') : i18n.t('macro.insideTheRelease')
  const two = policy ? i18n.t('macro.twoMeetings') : i18n.t('macro.twoReleases')
  const filtered = !!study.estimate || !!study.meeting || !!study.policy || study.exclude || study.opposedOnly
  const all = catalyst.key === 'gdp' ? i18n.t(filtered ? 'macro.bea.selectedEstimates' : 'macro.bea.allEstimates') : policy
    ? filtered
      ? i18n.t('macro.selectedMeetings')
      : i18n.t('macro.allMeetings')
    : filtered
      ? i18n.t('macro.selectedMonths')
      : i18n.t('macro.allMonths')
  const years = dates[0].date.slice(0, 4) !== dates[dates.length - 1].date.slice(0, 4)
  const label = (item: Observation) =>
    policy ? i18n.dateLabel(item.date, years) : i18n.period(item.row.referencePeriod, 'short') +
      (item.row.gdpEstimate ? ' · ' + i18n.t(`macro.scenario.${item.row.gdpEstimate}`) : '')
  const bls = dates.flatMap(({ row }) => {
    const report = row.context?.report
    return isBlsReport(report)
      ? [{ ...report, jobsDay: row.context?.jobsDay, cpiAtRelease: row.context?.cpiAtRelease, indexes: study.cpiIndexes }]
      : []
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
        return (
          <BojBreakdown
            {...scope}
            meetings={dates.flatMap(({ row }) => (row.context?.report?.kind === 'boj' ? [row.context.report] : []))}
          />
        )
      case 'ecb':
        return (
          <EcbBreakdown
            {...scope}
            meetings={dates.flatMap(({ row }) => (row.context?.report?.kind === 'ecb' ? [row.context.report] : []))}
          />
        )
      case 'fomc':
        return (
          <DecisionBreakdown
            {...scope}
            meetings={dates.flatMap(({ row }) =>
              row.context?.report?.kind === 'fomc' ? [{ report: row.context.report, slug: row.slug }] : [],
            )}
          />
        )
      default:
        return (
          <ReportBreakdown
            report={bls[0]}
            compare={history ? undefined : bls[1]}
            history={history ? items.map(item => item.row) : undefined}
            ppiEditions={study.monthlyEditions}
          />
        )
    }
  }
  return (
    <section className="report-comparison" aria-label={title} id={policy ? 'decision' : undefined} ref={anchor}>
      <div className="md-between">
        <h2>{title}</h2>
        {!history && pair && (
          <span className="md-label">{i18n.t('macro.aB', { label: label(pair[0]), label2: label(pair[1]) })}</span>
        )}
        {pair && (
          <Segments
            label={i18n.t('macro.comparisonView')}
            options={[0, 1]}
            value={history ? 1 : 0}
            renderOption={option => (option ? all : two)}
            onChange={value => {
              change({ history: value === 1 ? 'all' : null })
            }}
          />
        )}
      </div>
      {missing.length > 0 && (
        <p className="md-note" role="status">
          {i18n.t('macro.breakdownUnavailableFor', {
            missing: missing.map(item => i18n.dateLabel(item.date, true)).join(', '),
          })}
        </p>
      )}
      {breakdown()}
    </section>
  )
}
