import { useMessages } from '../../i18n/macro'
import { Fragment, useState } from 'react'
import { Link } from 'react-router-dom'
import type { MacroSeriesReleaseRow } from '../types'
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
  const i18n = useMessages()
  const [expanded, setExpanded] = useState<string>()
  const unit = id === 'saving' ? 'percent' : 'rate'
  const query = '?breakdown=revisions' + (id === 'headline' ? '' : '&metric=' + id)
  return (
    <table className="report-table report-revisions report-editions">
      <caption className="sr-only">
        {i18n.t('macro.firstAndLatestMonthlyChangesBy', { revisionSeries: label })}
      </caption>
      <thead>
        <tr>
          <th scope="col">{i18n.t('macro.month')}</th>
          <th scope="col">{i18n.t('macro.first2')}</th>
          <th scope="col">{i18n.t('macro.latest')}</th>
          <th scope="col">{i18n.t('macro.change')}</th>
        </tr>
      </thead>
      <tbody>
        {rows.map(({ release, prints }) => {
          const month = i18n.period(release.referencePeriod, 'short')
          const open = expanded === release.slug
          const first = prints.at(0)
          const last = prints.length > 1 ? prints.at(-1) : undefined
          return (
            <Fragment key={release.slug}>
              <tr data-depth="0">
                <th scope="row">
                  {first ? (
                    <button
                      type="button"
                      aria-expanded={open}
                      onClick={() => {
                        setExpanded(open ? undefined : release.slug)
                      }}
                    >
                      <i className="md-chevron" />
                      {month}
                    </button>
                  ) : (
                    month
                  )}
                </th>
                <td>{first ? reportNumber(first.value, unit, undefined, i18n) : '—'}</td>
                <td>{last ? reportNumber(last.value, unit, undefined, i18n) : '—'}</td>
                <td>{first && last ? reportNumber(last.value - first.value, 'points', undefined, i18n) : '—'}</td>
              </tr>
              {open && first && (
                <tr>
                  <td colSpan={4}>
                    <div className="report-edition-labels">
                      <span>{i18n.t(agency === 'BLS' ? 'macro.blsRelease2' : 'macro.bea.release')}</span>
                      <span>{i18n.t(unit === 'rate' ? 'macro.mM' : 'macro.bea.share')}</span>
                      <span>{i18n.t('macro.revision2')}</span>
                    </div>
                    <ol aria-label={i18n.t('macro.publicationHistory', { month })}>
                      {prints.map(print => (
                        <li key={print.slug}>
                          <Link
                            className="md-link"
                            to={'/macro/' + print.slug + (print.change === null ? '?breakdown=' + initial : query)}
                          >
                            {i18n.dateLabel(print.publishedAt, true)} →
                          </Link>
                          <span>
                            <span className="sr-only">{i18n.t(unit === 'rate' ? 'macro.monthlyRate' : 'macro.bea.share')}</span>
                            {reportNumber(print.value, unit, undefined, i18n)}
                          </span>
                          <span>
                            {print.change === null ? (
                              i18n.t('macro.first2')
                            ) : (
                              <>
                                <span className="sr-only">{i18n.t('macro.revision3')}</span>
                                {reportNumber(print.change, 'points', undefined, i18n)}
                              </>
                            )}
                          </span>
                        </li>
                      ))}
                    </ol>
                  </td>
                </tr>
              )}
            </Fragment>
          )
        })}
      </tbody>
    </table>
  )
}
