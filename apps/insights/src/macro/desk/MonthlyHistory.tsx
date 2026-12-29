import { Fragment, useState } from 'react'
import { Link } from 'react-router-dom'
import { formatReferencePeriod } from '../math'
import type { MacroSeriesReleaseRow } from '../types'
import { dateLabel } from './format'
import { reportNumber } from './reportRows'

export interface MonthlyPrint {
  slug: string
  publishedAt: string
  value: number
  change: number | null
}

export function MonthlyHistory({ rows, id, label, agency, initial }: {
  rows: { release: MacroSeriesReleaseRow; prints: MonthlyPrint[] }[]
  id: string
  label: string
  agency: 'BEA' | 'BLS'
  initial: string
}) {
  const [expanded, setExpanded] = useState<string>()
  const unit = id === 'saving' ? 'percent' : 'rate'
  const query = '?breakdown=revisions' + (id === 'headline' ? '' : '&metric=' + id)
  return (
    <table className="report-table report-revisions report-editions">
      <caption className="sr-only">{label} · first and latest monthly {unit === 'rate' ? 'changes' : 'levels'} by reference month</caption>
      <thead>
        <tr><th scope="col">Month</th><th scope="col">First</th><th scope="col">Latest</th><th scope="col">Change</th></tr>
      </thead>
      <tbody>
        {rows.map(({ release, prints }) => {
          const month = formatReferencePeriod(release.referencePeriod, 'short')
          const open = expanded === release.slug
          const first = prints.at(0)
          const last = prints.length > 1 ? prints.at(-1) : undefined
          return (
            <Fragment key={release.slug}>
              <tr data-depth="0">
                <th scope="row">{first ? (
                  <button type="button" aria-expanded={open} onClick={() => { setExpanded(open ? undefined : release.slug) }}>
                    <i className="md-chevron" />{month}
                  </button>
                ) : month}</th>
                <td>{first ? reportNumber(first.value, unit) : '—'}</td>
                <td>{last ? reportNumber(last.value, unit) : '—'}</td>
                <td>{first && last ? reportNumber(last.value - first.value, 'points') : '—'}</td>
              </tr>
              {open && first && <tr><td colSpan={4}>
                <div className="report-edition-labels">
                  <span>{agency} release</span><span>{unit === 'rate' ? 'm/m' : 'Share'}</span><span>Revision</span>
                </div>
                <ol aria-label={month + ' publication history'}>
                  {prints.map(print => (
                    <li key={print.slug}>
                      <Link className="md-link" to={'/macro/' + print.slug + (print.change === null ? '?breakdown=' + initial : query)}>
                        {dateLabel(print.publishedAt, true)} →
                      </Link>
                      <span><span className="sr-only">Monthly rate </span>{reportNumber(print.value, unit)}</span>
                      <span>{print.change === null ? 'First' : <><span className="sr-only">Revision </span>{reportNumber(print.change, 'points')}</>}</span>
                    </li>
                  ))}
                </ol>
              </td></tr>}
            </Fragment>
          )
        })}
      </tbody>
    </table>
  )
}
