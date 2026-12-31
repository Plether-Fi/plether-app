import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { tokyoDate, type BojPrior, type BojReport } from '../boj'
import { BojOutlook } from './BojOutlook'
import { BojVotes } from './BojVotes'
import { Segments } from './Controls'
import { changeParams } from './selection'
import { Source, StatementComparison } from './StatementComparison'
import './report.css'
import './fomc.css'
import './ecb.css'
import './boj.css'

const views = ['rates', 'votes', 'statement', 'projections', 'records'] as const
const rates = ['headline', 'deposit', 'lending'] as const

export function LastOutlook({ prior }: { prior?: BojPrior }) {
  const i18n = useMessages()
  if (!prior?.projections) return null
  const label = i18n.t('macro.lastOutlook', {
    dateLabel: i18n.dateLabel(prior.projections.publishedAt, true),
  })
  return prior.projectionSlug ? (
    <Link className="md-link" to={'/macro/' + prior.projectionSlug + '?breakdown=projections'}>{label} →</Link>
  ) : <Source url={prior.projections.sourceUrl}>{label}</Source>
}

function Rates({ meetings, single }: { meetings: BojReport[]; single: boolean }) {
  const i18n = useMessages()
  const rows: (BojReport | BojReport['previous'])[] = single ? [meetings[0].previous, ...meetings] : meetings
  return (
    <>
      <div className="report-caption">
        <h3>{i18n.t('macro.policyRates')}</h3>
        <span>{i18n.t('macro.changesFromEachPrecedingDecision')}</span>
      </div>
      <table className="fed-table ecb-rates">
        <caption className="sr-only">{i18n.t('macro.bojRatesAndEffectiveDates')}</caption>
        <thead>
          <tr>
            <th scope="col">
              {i18n.t('macro.decision')}
              <small>{i18n.t('macro.effective')}</small>
            </th>
            <th scope="col">{i18n.t('macro.target')}</th>
            <th scope="col">{i18n.t('macro.deposit')}</th>
            <th scope="col">{i18n.t('macro.loan')}</th>
          </tr>
        </thead>
        <tbody>
          {rows.map(r => (
            <tr key={r.publishedAt}>
              <th scope="row">
                <Source url={r.sourceUrl}>{i18n.dateLabel(r.publishedAt, true)}</Source>
                <small>{i18n.dateLabel(r.effectiveOn, true)}</small>
              </th>
              {rates.map(key => (
                <td key={key} className="md-mono">
                  {i18n.policyRate(r[key])}
                  {'previous' in r && <small>{i18n.rateChange(r[key] - r.previous[key])}</small>}
                </td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
      <div className="report-context">
        <div>
          <strong>{i18n.t('macro.overnightTarget')}</strong>
          <p>{i18n.t('macro.theBankAimsToKeepThe')}</p>
        </div>
        <div>
          <strong>{i18n.t('macro.depositAndLoanRates')}</strong>
          <p>{i18n.t('macro.theDepositRateAppliesToEligible')}</p>
        </div>
      </div>
      <div className="report-caption">
        <h3>{i18n.t('macro.bondPurchasesAndFundSales')}</h3>
        <span>{i18n.t('macro.approximatePlansInBillion')}</span>
      </div>
      <table className="fed-table ecb-rates boj-operations">
        <caption className="sr-only">{i18n.t('macro.plannedMonthlyJapaneseGovernmentBondPurchases')}</caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.decision')}</th>
            <th scope="col">
              {i18n.t('macro.jgb')}
              <small>{i18n.t('macro.monthly')}</small>
            </th>
            <th scope="col">
              {i18n.t('macro.etf')}
              <small>{i18n.t('macro.annual')}</small>
            </th>
            <th scope="col">
              {i18n.t('macro.jReit')}
              <small>{i18n.t('macro.annual')}</small>
            </th>
          </tr>
        </thead>
        <tbody>
          {meetings.map(({ publishedAt, operations: op }) => (
            <tr key={publishedAt}>
              <th scope="row">{i18n.dateLabel(publishedAt, true)}</th>
              <td className="md-mono">
                {i18n.number(op.monthlyJgb)}
                <small>{op.quarterlyReduction ? '−' + i18n.number(op.quarterlyReduction) : i18n.t('macro.unchanged')}</small>
              </td>
              <td className="md-mono">{i18n.number(op.annualEtf)}</td>
              <td className="md-mono">{i18n.number(op.annualReit)}</td>
            </tr>
          ))}
        </tbody>
      </table>
      <p className="report-explainer">{i18n.t('macro.jgbFiguresShowPlannedMonthlyPurchases')}</p>
      <ol className="fed-chronology boj-log">
        {meetings.map(({ operations: op, publishedAt }, i) => {
          const earlier = i > 0 ? meetings[i - 1].operations : undefined
          if (
            earlier?.planUrl === op.planUrl &&
            earlier.quarterlyReduction === op.quarterlyReduction &&
            earlier.salesUrl === op.salesUrl
          )
            return null
          return (
            <li key={publishedAt}>
              <div>{i18n.dateLabel(publishedAt, true)}</div>
              <div>
                <p>
                  <Source url={op.planUrl}>{i18n.t('macro.bondPlan')}</Source> ·{' '}
                  <span lang="en" dir="ltr">
                    {op.plan}
                  </span>
                </p>
                <p>
                  <Source url={op.salesUrl}>{i18n.t('macro.fundSales')}</Source>
                  {op.nextEtf && (
                    <>
                      {i18n.t('macro.etfSalesRiseToAboutBn', {
                        annual: op.nextEtf.annual,
                        period: i18n.period(op.nextEtf.from),
                      })}
                    </>
                  )}
                </p>
              </div>
            </li>
          )
        })}
      </ol>
    </>
  )
}

function Records({ meetings }: { meetings: BojReport[] }) {
  const i18n = useMessages()
  return (
    <>
      <div className="report-caption">
        <h3>{i18n.t('macro.decisionAndMeetingRecords')}</h3>
        <span>{i18n.t('macro.tokyoTimeJstUtc9')}</span>
      </div>
      <p className="md-note">{i18n.t('macro.onlyTheDecisionAndAnyNew')}</p>
      <ol className="fed-chronology boj-log">
        {meetings.map(({ publishedAt, sourceUrl, releasePage, conference, opinions, minutes, verifiedAt }) => (
          <li key={publishedAt}>
            <div>
              <strong>{i18n.dateLabel(publishedAt, true)}</strong>
              <p>
                {i18n.t('macro.jstUtc', {
                  value: i18n.fmt.date(new Date(publishedAt), { timeStyle: 'short', timeZone: 'Asia/Tokyo' }),
                  timeLabel: i18n.timeLabel(publishedAt),
                })}
              </p>
              <Source url={sourceUrl + '#page=' + String(releasePage)}>{i18n.t('macro.releaseTimeP', { releasePage })}</Source>
            </div>
            <div>
              {conference ? (
                <p>
                  <Source url={conference.sourceUrl}>
                    {i18n.t('macro.transcriptJa', { dateLabel: i18n.dateLabel(conference.transcriptOn, true) })}
                  </Source>
                  {i18n.t('macro.spokeAtJstForAboutMinutes', {
                    speaker: conference.speaker,
                    date: i18n.fmt.date(new Date(conference.startsAt), { timeStyle: 'short', timeZone: 'Asia/Tokyo' }),
                    duration: conference.duration,
                  })}
                </p>
              ) : (
                <p>{i18n.t('macro.noPressTranscriptInThisSnapshot')}</p>
              )}
              {opinions ? (
                <p>
                  <Source url={opinions.sourceUrl}>
                    {i18n.t('macro.summaryOfOpinions', {
                      dateLabel: i18n.dateLabel(tokyoDate(opinions.publishedAt), true),
                    })}
                  </Source>{' '}
                  ·{' '}
                  <span lang="en" dir="ltr">
                    {opinions.note}
                  </span>
                </p>
              ) : (
                <p>{i18n.t('macro.noSummaryOfOpinionsInThis')}</p>
              )}
              {minutes ? (
                <p>
                  <Source url={minutes.sourceUrl}>
                    {i18n.t('macro.minutes', {
                      dateLabel: i18n.dateLabel(tokyoDate(minutes.publishedAt), true),
                    })}
                  </Source>{' '}
                  ·{' '}
                  <span lang="en" dir="ltr">
                    {minutes.note}
                  </span>
                </p>
              ) : (
                <p>{i18n.t('macro.noMinutesInThisSnapshot')}</p>
              )}
              <small>{i18n.t('macro.verified', { verifiedAt: i18n.fmt.formatUtc(verifiedAt) })}</small>
            </div>
          </li>
        ))}
      </ol>
    </>
  )
}

export function BojBreakdown({
  meetings,
  prior,
  history = false,
  total = 1,
}: {
  meetings: BojReport[]
  prior?: BojPrior
  history?: boolean
  total?: number
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const view = views.find(name => name === params.get('breakdown')) ?? 'rates'
  const projections = meetings.flatMap(r => (r.projections ? [r.projections] : []))
  const missing = meetings.filter(r => !r.projections)
  const viewsAtDecision =
    prior?.projections && prior.projections.publishedAt === prior.statement?.publishedAt
      ? [prior.projections, ...projections]
      : projections
  const releases = prior?.projections && projections.length ? [prior.projections, ...projections] : projections
  return (
    <div className="report-detail fed-detail boj-detail">
      <div className="md-between report-controls">
        <Segments
          label={i18n.t('macro.decisionBreakdown')}
          options={views}
          value={view}
          onChange={value => {
            setParams(changeParams(params, { breakdown: value }), { replace: true })
          }}
        />
        {meetings.length !== total && (
          <span className="md-label">{i18n.t('macro.ofDecisionsAvailable', { count: meetings.length, total })}</span>
        )}
      </div>
      {view === 'rates' && <Rates meetings={meetings} single={!history && total === 1} />}
      {view === 'votes' && <BojVotes meetings={meetings} />}
      {view === 'records' && <Records meetings={meetings} />}
      {view === 'statement' && (
        <>
          {viewsAtDecision.length > 0 && (
            <div className="fed-sources">
              <span>{i18n.t('macro.includesTheSameDayBankS')}</span>
              {viewsAtDecision.map(p => (
                <Source key={p.publishedAt} url={p.sourceUrl}>
                  {i18n.dateLabel(p.publishedAt, true)}
                </Source>
              ))}
            </div>
          )}
          <StatementComparison
            statements={meetings}
            prior={prior?.statement}
            history={history}
            labels={i18n.bojTopics}
            defaultTopic="guidance"
          />
        </>
      )}
      {view === 'projections' && (
        <>
          {missing.length > 0 && (
            <div className="fed-missing">
              <p>
                {i18n.t('macro.noNewOutlook', {
                  state: history
                    ? i18n.t('macro.atOfMeetings', {
                        count: i18n.number(missing.length),
                        total: i18n.number(meetings.length),
                      })
                    : i18n.t('macro.onMissing', {
                        missing: i18n.fmt.or(missing.map(r => i18n.dateLabel(r.publishedAt, true))),
                      }),
                })}
              </p>
              <LastOutlook prior={prior} />
              {!prior?.projections && (!history || !projections.length) && (
                <Link className="md-link" to="/macro/boj?meeting=projections&breakdown=projections&history=all#decision">
                  {i18n.t('macro.meetingsWithProjections')}
                </Link>
              )}
            </div>
          )}
          {releases.length > 0 && <BojOutlook releases={releases} history={history} />}
        </>
      )}
    </div>
  )
}
