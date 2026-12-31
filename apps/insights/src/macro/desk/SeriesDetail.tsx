import { useMessages } from '../../i18n/macro'
import { Link } from 'react-router-dom'
import { CompanionLink } from './InsideBea'
import { bojVote } from '../boj'
import { Move } from './Controls'
import { symbol, tone } from './format'
import { overlaps } from './analysis'
import { breakdown, horizonLabel, reaction, releaseLink, type Horizon, type Observation, type Study } from './series'
import { reportNumber } from './reportRows'
import { voteTally } from './fedFormat'

function OtherWindows({ item, end }: { item: Observation; end: Horizon }) {
  const i18n = useMessages()
  const { session, conference } = item.row.context ?? {}
  const windows = (['Tokyo', 'Conference'] as const).flatMap(window => {
    const yen = breakdown(item, window)?.legs.find(leg => leg.code === 'JPY')
    const value = reaction(item, window)
    if (!yen || value == null) return []
    const time = window === 'Tokyo' && session ? i18n.timeLabel(session.firstClose) + '–' + i18n.timeLabel(session.lastClose) :
      conference ? i18n.t('macro.timelabel60m', { timeLabel: i18n.timeLabel(conference.scheduledAt) }) : ''
    return [{ window, yen, value, time }]
  })
  if (!windows.length) return <p className="md-note series-unpriced">{i18n.t('macro.noCompleteSixCurrencyBreakdownFor')}</p>
  return (
    <section className="series-basket boj-windows" aria-label={i18n.t('macro.otherBojWindows')}>
      <h2>{i18n.t('macro.otherWindowsUtc')}</h2>
      <p className="md-note">{i18n.t('macro.noCurrencySplitForTheDecision', { horizonLabel: horizonLabel(end, i18n) })}</p>
      <table>
        <caption className="sr-only">{i18n.t('macro.plxyChangeAndJpyContributionIn')}</caption>
        <thead><tr><th scope="col">{i18n.t('macro.replay')}</th><th scope="col">PLXY</th><th scope="col">{i18n.t('macro.jpyBp')}</th></tr></thead>
        <tbody>
          {windows.map(row => <tr key={row.window}>
            <th scope="row"><Link className="md-link" to={releaseLink(item, row.window)}>{i18n.option(row.window)} →</Link>
              <small>{row.time}</small></th>
            <td><Move value={row.value} /></td>
            <td className={'md-mono ' + tone(row.yen.bp)}>{i18n.basisPoints(row.yen.bp)}</td>
          </tr>)}
        </tbody>
      </table>
      <p className="md-label">{i18n.t('macro.jpyIsTheYenSContribution')}</p>
    </section>
  )
}

function CurrencyMoves({ item, end }: { item: Observation; end: Horizon }) {
  const i18n = useMessages()
  const data = breakdown(item, end)
  if (!data && typeof end === 'number' && item.row.catalyst === 'boj') return <OtherWindows item={item} end={end} />
  if (!data) return <p className="md-note series-unpriced">{i18n.t('macro.noCompleteSixCurrencyBreakdownFor')}</p>
  const { legs, higher, lower, total, differs } = data
  const max = Math.max(0.001, ...legs.map(leg => Math.abs(leg.bp)))
  return (
    <section className="series-basket" aria-label={i18n.t('macro.usdByCurrency')}>
      <div className="md-between">
        <h2>
          {higher === lower
            ? i18n.t('macro.usdMixed')
            : i18n.t('macro.usdVsOf', {
                state: higher > lower ? i18n.t('macro.up3') : i18n.t('macro.down4'),
                higher: i18n.number(Math.max(higher, lower)),
                count: i18n.number(legs.length),
              })}
        </h2>
        <span className="md-label">{i18n.t('macro.contributionBp')}</span>
      </div>
      <ul>
        {legs.map(({ code, bp }) => (
          <li key={code} className={'md-mono ' + tone(bp)}>
            <span>{code}</span>
            <div aria-hidden="true">
              <i style={{ width: String((Math.abs(bp) / max) * 50) + '%', [bp < 0 ? 'right' : 'left']: '50%' }} />
            </div>
            <strong>{i18n.basisPoints(bp)}</strong>
          </li>
        ))}
      </ul>
      <div className="series-basket-note md-label">
        <span>{i18n.t('macro.pythMinuteCloses')}</span>
        {differs ? <Move value={total} /> : <span>{i18n.t('macro.period1Bp001')}</span>}
      </div>
      {differs && <p className="md-label">{i18n.t('macro.theArchivedPlxyReturnUsesDifferent')}</p>}
    </section>
  )
}

export function SeriesDetail({ study, index, select }: { study: Study; index: number; select: (i: number) => void }) {
  const i18n = useMessages()
  const { items, end, catalyst } = study
  const item = items[index]
  const { row, date } = item
  const report = row.context?.report
  const replay = !report || !!item.path
  const value = reaction(item, end)
  const links = overlaps(row).filter(label => !/^[a-z]+-\d{4}-\d{2}-\d{2}$/.test(label))
  const policy = row.policyAction
  const title = symbol(catalyst.key)
  const evidence = end === 'Conference' ? i18n.conferenceEvidence(row) : i18n.evidence(row)
  return (
    <section className="series-inspect" aria-label={i18n.t('macro.selectedRelease')}>
      <header className="md-between">
        <button
          type="button"
          className="series-step"
          aria-label={i18n.t('macro.previousRelease')}
          disabled={index === 0}
          onClick={() => {
            select(index - 1)
          }}
        >
          <i className="md-chevron" />
        </button>
        <Link
          className="series-replay"
          to={releaseLink(item, end)}
          aria-label={(replay ? i18n.t('macro.replay3') : i18n.t('macro.report2')) + i18n.dateLabel(date, true) + ' ' + title}
        >
          {i18n.dateLabel(date, true)}
          <span className="md-link">{replay ? i18n.t('macro.replay2') : i18n.t('macro.report3')}</span>
        </Link>
        <button
          type="button"
          className="series-step"
          aria-label={i18n.t('macro.nextHistoricalRelease')}
          disabled={index === items.length - 1}
          onClick={() => {
            select(index + 1)
          }}
        >
          <i className="md-chevron" />
        </button>
      </header>
      <dl className="series-readout">
        <div>
          <dt>{i18n.t('macro.actual')}</dt>
          <dd>{i18n.releaseValue(row) ?? '—'}</dd>
        </div>
        {item.forecast == null && report?.kind === 'pce' ? (
          <div>
            <dt>{i18n.t('macro.bea.pceYear')}</dt>
            <dd>{reportNumber(report.annual, 'rate', undefined, i18n)}</dd>
          </div>
        ) : item.forecast == null && report?.kind === 'gdp' ? (
          <div>
            <dt>{i18n.t(report.previousEstimate ? 'macro.bea.priorEstimate' : 'macro.bea.priorQuarter')}</dt>
            <dd>{reportNumber(report.previousEstimate?.headline ?? report.priorQuarter, 'rate', undefined, i18n)}</dd>
          </div>
        ) : (
          <div>
            <dt>{i18n.t('macro.forecast')}</dt>
            <dd>{item.forecast == null ? '—' : i18n.releaseValue(row, 'forecast')}</dd>
          </div>
        )}
        <div>
          <dt>
            {i18n.t('macro.plxyState', {
              state: end === 'Conference' ? i18n.t('macro.60m') : horizonLabel(end, i18n),
            })}
          </dt>
          <dd>{value == null ? '—' : <Move value={value} />}</dd>
        </div>
      </dl>
      <p className="md-label series-readout-note">
        {policy ? (
          <span className="capitalize">{i18n.t(`macro.policyAction.${policy}`)}</span>
        ) : (
          i18n.period(row.referencePeriod)
        )}
        {row.surprise.direction !== 'unclassified' && ' · ' + i18n.surprise(row.catalyst, row.surprise.direction)}
        {overlaps(row).length > 0 && (
          <span className="md-warning" title={links.join(', ')}>
            {i18n.t('macro.overlap3')}
          </span>
        )}
        {value != null && evidence && <span className="series-evidence">{evidence}</span>}
        {report && (
          <span className="series-report-fact">
            {report.kind === 'fomc'
              ? i18n.t('macro.voteVotetallyState', {
                  voteTally: voteTally(report, i18n),
                  state: report.projections ? i18n.t('macro.newProjections2') : '',
                })
              : report.kind === 'ecb'
                ? i18n.t('macro.refinancingLending', {
                    policyRate: i18n.policyRate(report.refinancing),
                    policyRate2: i18n.policyRate(report.lending),
                    state: report.projections ? i18n.t('macro.newProjections2') : '',
                  })
                : report.kind === 'boj'
                  ? i18n.t('macro.voteBojvoteStateState2', {
                      bojVote: bojVote(report),
                      state: report.vote.absent.length
                        ? i18n.t('macro.countAbsent2', { count: i18n.number(report.vote.absent.length) })
                        : '',
                      state2: report.projections ? i18n.t('macro.newOutlook2') : '',
                    })
                  : report.kind === 'nfp'
                    ? i18n.t('macro.privateGovernment', {
                        reportNumber: reportNumber(report.private, 'jobs', undefined, i18n),
                        reportNumber2: reportNumber(report.industries.government, 'jobs', undefined, i18n),
                      })
                    : report.kind === 'gdp'
                      ? i18n.t(`macro.bea.estimate.${report.estimate}`) + ' · ' + i18n.t('macro.bea.privateDemand') +
                        ' ' + reportNumber(report.demand, 'rate', undefined, i18n)
                    : report.kind === 'pce'
                      ? i18n.t('macro.core') + ' ' + reportNumber(report.core, 'rate', undefined, i18n) +
                        ' · ' + i18n.t('macro.bea.realSpending') + ' ' + reportNumber(report.realSpending, 'rate', undefined, i18n)
                    : report.kind === 'ppi'
                      ? i18n.t('macro.goodsServices', {
                          reportNumber: reportNumber(report.finalDemand.goods.monthly, 'rate', undefined, i18n),
                          reportNumber2: reportNumber(report.finalDemand.services.monthly, 'rate', undefined, i18n),
                        })
                      : i18n.t('macro.coreEnergy', {
                          reportNumber: reportNumber(report.components.core.monthly, 'rate', undefined, i18n),
                          reportNumber2: reportNumber(report.components.energy.effect, 'effect', undefined, i18n),
                        })}
          </span>
        )}
      </p>
      {row.companion && (
        <div className="md-note bea-companion">
          {i18n.t(value == null ? 'macro.bea.together' : 'macro.bea.sharedMove')} · <CompanionLink other={row.companion} />
        </div>
      )}
      <CurrencyMoves item={item} end={end} />
    </section>
  )
}
