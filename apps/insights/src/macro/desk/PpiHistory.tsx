import { Fragment, useState } from 'react'
import { Link } from 'react-router-dom'
import { formatReferencePeriod } from '../math'
import { revisionSeries, type RevisionId } from '../ppi'
import type { MacroSeriesReleaseRow } from '../types'
import { dateLabel } from './format'
import type { PpiPrint } from './ppiRows'
import { reportNumber } from './reportRows'

export function PpiHistory({ rows, id }: {
  rows: { release: MacroSeriesReleaseRow; prints: PpiPrint[] }[]
  id: RevisionId
}) {
  const [expanded, setExpanded] = useState<string>()
  const query = '?breakdown=revisions' + (id === 'headline' ? '' : '&metric=' + id.toLowerCase())
  return (
    <table className="report-table report-revisions report-editions">
      <caption className="sr-only">{revisionSeries[id][1]} · first and latest monthly changes by reference month</caption>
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
                <td>{first ? reportNumber(first.value, 'rate') : '—'}</td>
                <td>{last ? reportNumber(last.value, 'rate') : '—'}</td>
                <td>{first && last ? reportNumber(last.value - first.value, 'points') : '—'}</td>
              </tr>
              {open && first && <tr><td colSpan={4}>
                <div className="report-edition-labels">
                  <span>BLS release</span><span>m/m</span><span>Revision</span>
                </div>
                <ol aria-label={month + ' publication history'}>
                  {prints.map(print => (
                    <li key={print.slug}>
                      <Link className="md-link" to={'/macro/' + print.slug + (print.change === null ? '?breakdown=final-demand' : query)}>
                        {dateLabel(print.publishedAt, true)} →
                      </Link>
                      <span><span className="sr-only">Monthly rate </span>{reportNumber(print.value, 'rate')}</span>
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
