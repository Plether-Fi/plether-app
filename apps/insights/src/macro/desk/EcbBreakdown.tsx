import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { ecbRatesUrl, type EcbPrior, type EcbReport } from '../ecb'
import { Segments } from './Controls'
import { EcbProjections } from './EcbProjections'
import { changeParams } from './selection'
import { Source, StatementComparison } from './StatementComparison'
import './report.css'
import './fomc.css'
import './ecb.css'

const views = ['rates', 'statement', 'projections', 'scenarios', 'briefing'] as const
const rates = ['headline', 'refinancing', 'lending'] as const

export function PriorForecast({ prior }: { prior?: EcbPrior }) {
  const i18n = useMessages()
  if (!prior?.projections) return null
  const label = i18n.t('macro.lastProjections', {
    dateLabel: i18n.dateLabel(prior.projections.releasedOn, true),
  })
  return prior.projectionSlug ? (
    <Link className="md-link" to={'/macro/' + prior.projectionSlug + '?breakdown=projections'}>{label} →</Link>
  ) : <Source url={prior.projections.sourceUrl}>{label}</Source>
}

function Rates({ meetings, single }: { meetings: EcbReport[]; single: boolean }) {
  const i18n = useMessages()
  const rows: (EcbReport | EcbReport['previous'])[] = single ? [meetings[0].previous, ...meetings] : meetings
  return (
    <>
      <div className="report-caption">
        <h3>{i18n.t('macro.keyPolicyRates')}</h3>
        <span>{i18n.t('macro.changesFromEachPrecedingDecision')}</span>
        <span>
          <Source url={ecbRatesUrl}>{i18n.t('macro.rateHistory')}</Source>
        </span>
      </div>
      <table className="fed-table ecb-rates">
        <caption className="sr-only">{i18n.t('macro.ecbPolicyRatesAndEffectiveDates')}</caption>
        <thead>
          <tr>
            <th scope="col">
              {i18n.t('macro.decision')}
              <small>{i18n.t('macro.effective')}</small>
            </th>
            <th scope="col">{i18n.t('macro.deposit')}</th>
            <th scope="col">{i18n.t('macro.mro')}</th>
            <th scope="col">{i18n.t('macro.lending')}</th>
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
          <strong>{i18n.t('macro.depositFacility')}</strong>
          <p>{i18n.t('macro.banksEarnThisRateOnOvernight')}</p>
        </div>
        <div>
          <strong>{i18n.t('macro.borrowingAboveTheDepositRate')}</strong>
          <p>{i18n.t('macro.mainRefinancingOperationsMroProvideWeekly')}</p>
          {meetings.length <= 2 &&
            meetings.map(r => (
              <p key={r.publishedAt}>
                {i18n.t('macro.weeklyBpOvernightBp', {
                  dateLabel: i18n.dateLabel(r.publishedAt, true),
                  refinancing: r.refinancing - r.headline,
                  lending: r.lending - r.headline,
                })}
              </p>
            ))}
        </div>
      </div>
      <p className="report-explainer">{i18n.t('macro.theDateBelowEachDecisionIs')}</p>
    </>
  )
}

function Briefing({ meetings }: { meetings: EcbReport[] }) {
  const i18n = useMessages()
  return (
    <>
      <div className="report-caption">
        <h3>{i18n.t('macro.creditConditions')}</h3>
        <span>{i18n.t('macro.asReportedAtThePressConference')}</span>
      </div>
      <table className="fed-table ecb-credit">
        <caption className="sr-only">{i18n.t('macro.loanRatesAndAnnualLendingGrowth')}</caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.briefing')}</th>
            <th scope="col">{i18n.t('macro.measure')}</th>
            <th scope="col">{i18n.t('macro.firms')}</th>
            <th scope="col">{i18n.t('macro.mortgages')}</th>
          </tr>
        </thead>
        {meetings.map(r => {
          const qa = r.briefing
          return (
            <tbody key={r.publishedAt}>
              {qa ? (
                <>
                  <tr>
                    <th scope="rowgroup" rowSpan={2}>
                      <Source url={qa.sourceUrl}>{i18n.dateLabel(qa.startsAt, true)}</Source>
                    </th>
                    <th scope="row">
                      {i18n.t('macro.newLoans')}
                      <small>{i18n.period(qa.ratesMonth, 'short')}</small>
                    </th>
                    <td className="md-mono">{i18n.forecastRate(qa.firmRate)}</td>
                    <td className="md-mono">{i18n.forecastRate(qa.mortgageRate)}</td>
                  </tr>
                  <tr>
                    <th scope="row">
                      {i18n.t('macro.growthYY')}
                      <small>{i18n.period(qa.growthMonth, 'short')}</small>
                    </th>
                    <td className="md-mono">{i18n.forecastRate(qa.firmGrowth)}</td>
                    <td className="md-mono">{i18n.forecastRate(qa.mortgageGrowth)}</td>
                  </tr>
                </>
              ) : (
                <tr>
                  <th scope="row">{i18n.dateLabel(r.publishedAt, true)}</th>
                  <td colSpan={3}>{i18n.t('macro.briefingUnavailable')}</td>
                </tr>
              )}
            </tbody>
          )
        })}
      </table>
      <p className="report-explainer">{i18n.t('macro.newLoansShowTheAverageBorrowing')}</p>
      <div className="report-caption ecb-notes">
        <h3>{i18n.t('macro.pressConferenceAndLaterAccount')}</h3>
      </div>
      <p className="md-note">{i18n.t('macro.theBriefingStarted30MinutesAfter')}</p>
      {meetings.map(r => (
        <div className="report-context fed-pair" key={r.publishedAt}>
          <div>
            <strong>{i18n.t('macro.briefingDatelabel', { dateLabel: i18n.dateLabel(r.publishedAt, true) })}</strong>
            {r.briefing ? (
              <>
                <p>
                  {r.briefing.support
                    ? i18n.t('macro.councilSupport', { support: i18n.t(`macro.council.${r.briefing.support}`) })
                    : i18n.t('macro.noLevelOfSupportSpecified')}
                </p>
                <p>
                  <span lang="en" dir="ltr">
                    {r.briefing.note}
                  </span>
                </p>
                <Source url={r.briefing.sourceUrl}>
                  {i18n.t('macro.qA', { startsAt: i18n.fmt.formatUtc(r.briefing.startsAt) })}
                </Source>
              </>
            ) : (
              <p>{i18n.t('macro.briefingUnavailableInThisSnapshot')}</p>
            )}
          </div>
          <div>
            <strong>
              {i18n.t('macro.meetingAccount', {
                account: r.account && ' · ' + i18n.dateLabel(r.account.releasedOn, true),
              })}
            </strong>
            {r.account ? (
              <>
                <p>
                  <span lang="en" dir="ltr">
                    {r.account.note}
                  </span>
                </p>
                <Source url={r.account.sourceUrl}>{i18n.t('macro.readAccount')}</Source>
              </>
            ) : (
              <p>{i18n.t('macro.noAccountInThisSnapshot')}</p>
            )}
            <p>{i18n.t('macro.verified', { verifiedAt: i18n.fmt.formatUtc(r.verifiedAt) })}</p>
          </div>
        </div>
      ))}
    </>
  )
}

export function EcbBreakdown({
  meetings,
  prior,
  history = false,
  total = 1,
}: {
  meetings: EcbReport[]
  prior?: EcbPrior
  history?: boolean
  total?: number
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const view = views.find(name => name === params.get('breakdown')) ?? 'rates'
  const projections = meetings.flatMap(r => (r.projections ? [r.projections] : []))
  const missing = meetings.filter(r => !r.projections)
  if (projections.length && prior?.projections) projections.unshift(prior.projections)
  return (
    <div className="report-detail fed-detail ecb-detail">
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
      {view === 'statement' && (
        <StatementComparison
          statements={meetings}
          prior={prior?.statement}
          history={history}
          labels={i18n.ecbTopics}
          defaultTopic="inflation"
        />
      )}
      {view === 'briefing' && <Briefing meetings={meetings} />}
      {(view === 'projections' || view === 'scenarios') && (
        <>
          {missing.length > 0 && (
            <div className="fed-missing">
              <p>
                {i18n.t('macro.noNewProjections', {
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
              <PriorForecast prior={prior} />
              {!prior?.projections && (!history || !projections.length) && (
                <Link className="md-link" to={'/macro/ecb?meeting=projections&breakdown=' + view + '&history=all#decision'}>
                  {i18n.t('macro.meetingsWithProjections')}
                </Link>
              )}
            </div>
          )}
          {projections.length > 0 && (
            <EcbProjections releases={projections} history={history} scenarios={view === 'scenarios'} />
          )}
        </>
      )}
    </div>
  )
}
