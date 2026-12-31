import { type Messages, useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { revisionSeries, type RevisionId } from '../ppi'
import { industryRounding, priorMonth, type BlsReport } from '../report'
import type { MacroSeriesReleaseRow } from '../types'
import { Choice, Segments } from './Controls'
import { ppiFields, ppiViews } from './ppiRows'
import { ReportHistory, ReportTable } from './ReportTable'
import { breadthText, cpiViews, payrollViews, priceFields, reportNumber, type ReportData, type ReportField, type ReportView } from './reportRows'
import { changeParams } from './selection'
import './report.css'

function getDescriptions(i18n: Messages): Record<ReportView, string> {
  return {
    industries: i18n.t('macro.monthlyChangeInThousandsOfJobs'),
    revisions: i18n.t('macro.blsRevisesTheTwoPrecedingMonths'),
    'pay-hours': i18n.t('macro.privateNonfarmEmployeesEarningsAreIn'),
    households: i18n.t('macro.theHouseholdSurveyCountsPeopleChanges'),
    components: i18n.t('macro.foodEnergyAndCoreCoverThe'),
    spending: i18n.t('macro.eightSpendingGroupsDescribeTheSame'),
    'real-pay': i18n.t('macro.jobsDayShowsNominalPayAs'),
    trend: i18n.t('macro.annualizedRatesCompoundTheChangeBetween'),
    'final-demand': i18n.t('macro.goodsServicesAndConstructionMakeUp'),
    products: i18n.t('macro.selectedProductsSitInsideTheirParent'),
    services: i18n.t('macro.someProducerPricesInformBeaEstimates'),
    inputs: i18n.t('macro.intermediateDemandTracksPurchasesUsedIn'),
  }
}

function getSources(i18n: Messages): Record<Exclude<ReportView, 'trend'>, string> {
  return {
    industries: i18n.t('macro.summaryBAndTableB1'),
    revisions: i18n.t('macro.revisionNoteAndSummaryB'),
    'pay-hours': i18n.t('macro.summaryBAndTablesB2'),
    households: i18n.t('macro.summaryAAndTablesA1'),
    components: i18n.t('macro.tables1And6'),
    spending: i18n.t('macro.table6'),
    'real-pay': i18n.t('macro.realEarningsTablesA1And'),
    'final-demand': i18n.t('macro.tablesAAnd1'),
    products: i18n.t('macro.tables1And2'),
    services: i18n.t('macro.table2'),
    inputs: i18n.t('macro.tablesBCAnd1'),
  }
}

function ReportContext({ report: r, view, pair }: { report: ReportData; view: Exclude<ReportView, 'trend'>; pair: boolean }) {
  const i18n = useMessages()
  const period = i18n.period(r.referencePeriod, 'short')
  const annualGap =
    r.kind === 'cpi' &&
    (view === 'real-pay'
      ? r.realEarnings?.annual === 'missing_base'
      : r.annual === 'missing_base' || r.coreAnnual === 'missing_base')
  const real = view === 'real-pay' && r.kind === 'cpi'
  const source = real ? r.realEarnings?.sourceUrl : r.sourceUrl
  return (
    <div>
      {pair && <strong>{period}</strong>}
      {annualGap && (
        <p>
          {i18n.t('macro.annualComparisonUnavailableBlsLacksThe', { period: i18n.period(priorMonth(r.referencePeriod, 12)) })}
        </p>
      )}
      {view === 'components' && r.kind === 'cpi' && Object.values(r.components).some(c => c.monthly === 'unavailable') && (
        <p>{i18n.t('macro.blsDidNotPublishAMonthly')}</p>
      )}
      {view === 'pay-hours' && r.kind === 'nfp' && r.pay.monthly === 'not_stated' && (
        <p>{i18n.t('macro.blsReportedTheHourlyChangeIn')}</p>
      )}
      {view === 'industries' && r.kind === 'nfp' && industryRounding(r) !== 0 && (
        <p>
          {i18n.t('macro.roundingDifferenceBetweenTotalJobsAnd', {
            reportNumber: reportNumber(industryRounding(r), 'jobs', undefined, i18n),
          })}
        </p>
      )}
      {r.note && !real && (
        <p>
          <span lang="en" dir="ltr">
            {r.note}
          </span>
        </p>
      )}
      {r.kind === 'ppi' && view === 'final-demand' && (
        <>
          {pair && (
            <p lang="en" dir="ltr">
              {r.drivers}
            </p>
          )}
          {r.cpiAtRelease && (
            <p>
              <Link className="md-link" to={'/macro/' + r.cpiAtRelease.slug}>
                {i18n.t('macro.latestCpiAtReleasePublishedat', {
                  publishedAt: i18n.fmt.formatUtc(r.cpiAtRelease.publishedAt),
                })}
              </Link>
            </p>
          )}
        </>
      )}
      {r.kind === 'ppi' && view === 'revisions' && (
        <p>
          <a className="md-link" href={r.previousRelease.sourceUrl} target="_blank" rel="noopener noreferrer">
            {i18n.t('macro.previousTableA', {
              publishedAt: i18n.fmt.formatUtc(r.previousRelease.publishedAt),
            })}
          </a>
        </p>
      )}
      {real &&
        (r.jobsDay ? (
          <>
            {r.jobsDay.monthly === 'not_stated' && <p>{i18n.t('macro.blsReportedTheHourlyChangeIn')}</p>}
            <p>
              <Link className="md-link" to={'/macro/' + r.jobsDay.slug + '?breakdown=pay-hours'}>
                {i18n.t('macro.payrolls', { publishedAt: i18n.fmt.formatUtc(r.jobsDay.publishedAt) })}
              </Link>
            </p>
          </>
        ) : (
          <p>{i18n.t('macro.earlierPayrollDetailsUnavailable')}</p>
        ))}
      {source ? (
        <a className="md-link" href={source} target="_blank" rel="noopener noreferrer">
          {i18n.t('macro.blsState', {
            state: r.kind === 'ppi' && view === 'revisions' ? i18n.t('macro.newTableA') : getSources(i18n)[view],
          })}
        </a>
      ) : (
        <p>{i18n.t('macro.realEarningsUnavailableForThisRelease')}</p>
      )}
      <p>
        {i18n.t('macro.publishedVerified', {
          publishedAt: i18n.fmt.formatUtc(r.publishedAt),
          verifiedAt: i18n.fmt.formatUtc(r.verifiedAt),
        })}
      </p>
    </div>
  )
}

function viewFact(i18n: Messages, r: BlsReport, view: ReportView) {
  if (view === 'industries' && r.kind === 'nfp') {
    return i18n.t('macro.privateDiffusionManufacturing3MonthAverage', {
      reportNumber: reportNumber(r.privateDiffusion, 'index', undefined, i18n),
      reportNumber2: reportNumber(r.manufacturingDiffusion, 'index', undefined, i18n),
      reportNumber3: reportNumber(r.threeMonthAverage, 'jobs', undefined, i18n),
    })
  }
  if (r.kind === 'ppi' && view === 'final-demand')
    return i18n.t('macro.relativeImportanceAsOf', { period: i18n.period(r.weightsAsOf, 'short') })
  const weights = i18n.t('macro.weightsFrom', {
    period: i18n.period(priorMonth(r.referencePeriod), 'short'),
  })
  if (view === 'spending' && r.kind === 'cpi') return breadthText(r, i18n) + ' · ' + weights
  if (view === 'components') return weights
  return null
}

function producerCaption(i18n: Messages, view: ReportView, field: ReportField) {
  if (view === 'revisions') return i18n.t('macro.monthlyRevisionsPercentagePoints')
  if (field === 'weight') return i18n.t('macro.relativeImportanceOfFinalDemand')
  if (field === 'annual') return i18n.t('macro.period12MonthChangeUnadjusted')
  return view === 'products' || view === 'services' ? i18n.t('macro.monthlyChangeSaOrNsaAs') :
    i18n.t('macro.monthlyChangeSeasonallyAdjusted')
}

function ProducerControls({
  view,
  field,
  update,
}: {
  view: ReportView
  field: ReportField
  update: (view: ReportView, metric: string) => void
}) {
  const i18n = useMessages()
  if (view === 'revisions')
    return (
      <Choice
        label={i18n.t('macro.revisionSeries')}
        value={field}
        onChange={value => {
          update(view, value)
        }}
      >
        {(Object.keys(revisionSeries) as RevisionId[]).map(id => (
          <option key={id} value={id}>
            {i18n.t(`macro.demand.${id}`)}
          </option>
        ))}
      </Choice>
    )
  return (
    <Segments
      label={i18n.t('macro.ppiMeasure')}
      options={ppiFields(view)}
      value={field as Exclude<ReportField, RevisionId>}
      onChange={value => {
        update(view, value)
      }}
    />
  )
}

export function ReportBreakdown({
  report,
  compare,
  history,
  ppiEditions,
}: {
  report: ReportData
  compare?: ReportData
  history?: MacroSeriesReleaseRow[]
  ppiEditions?: MacroSeriesReleaseRow[]
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const series = !!compare || !!history
  const payroll = report.kind === 'nfp'
  const producer = report.kind === 'ppi'
  const views: readonly ReportView[] = payroll
    ? payrollViews
    : producer
      ? ppiViews
      : report.indexes && series
        ? [...cpiViews, 'trend']
        : cpiViews
  const view = views.find(option => option === params.get('breakdown')) ?? views[0]
  const fields: readonly ReportField[] = producer ? ppiFields(view) : priceFields
  const field = fields.find(option => option.toLowerCase() === params.get('metric')?.toLowerCase()) ?? fields[0]
  const prices = view === 'components' || view === 'spending'
  const revisions = producer && view === 'revisions'
  const update = (breakdown: ReportView, metric: string) => {
    const options: readonly string[] = producer ? ppiFields(breakdown) : priceFields
    const keepMetric = producer || (series && (breakdown === 'components' || breakdown === 'spending'))
    setParams(
      changeParams(params, {
        breakdown,
        metric: keepMetric && options.includes(metric) && metric !== options[0] ? metric.toLowerCase() : null,
        history: history && view !== breakdown ? 'all' : params.get('history'),
      }),
      { replace: true },
    )
  }
  return (
    <div className="report-detail">
      <div className="md-between report-controls">
        <Segments
          label={i18n.t('macro.reportBreakdown')}
          options={views}
          value={view}
          onChange={value => {
            update(value, field)
          }}
        />
        {producer && <ProducerControls view={view} field={field} update={update} />}
        {series && prices && (
          <Segments
            label={i18n.t('macro.cpiMeasure')}
            options={priceFields}
            value={field as (typeof priceFields)[number]}
            onChange={value => {
              update(view, value)
            }}
          />
        )}
      </div>
      {!history && (!producer || field === 'weight') && viewFact(i18n, report, view) && (
        <div className="report-highlights">
          {[report, compare].map(
            r =>
              r && (
                <p key={r.referencePeriod}>
                  {compare && <b>{i18n.period(r.referencePeriod, 'short')} · </b>}
                  {viewFact(i18n, r, view)}
                </p>
              ),
          )}
        </div>
      )}
      <div className="report-caption">
        <h3>
          {revisions
            ? i18n.t(`macro.demand.${field as RevisionId}`)
            : view === 'services'
              ? i18n.t('macro.serviceWatchlist')
              : prices && series
                ? field === 'weight'
                  ? i18n.t('macro.priorWeight')
                  : field === 'rate'
                    ? i18n.t('macro.monthlyChange')
                    : i18n.t('macro.effectOnAllItems')
                : i18n.option(view)}
        </h3>
        <span>
          {producer
            ? producerCaption(i18n, view, field)
            : view === 'trend' && report.indexes
              ? i18n.t('macro.indexDataAsOfMayInclude', { asOf: i18n.fmt.formatUtc(report.indexes.asOf) })
              : prices
                ? i18n.t('macro.monthlyRatesSeasonallyAdjustedUnlessMarked')
                : i18n.t('macro.seasonallyAdjusted')}
        </span>
        {compare && !history && <span>{i18n.t('macro.bAIsTheSecondValue')}</span>}
      </div>
      {history ? (
        <ReportHistory report={report} releases={history} view={view} field={field} ppiEditions={ppiEditions} />
      ) : (
        <ReportTable key={view} report={report} compare={compare} view={view} field={compare || producer ? field : 'effect'} />
      )}
      <p className="report-explainer">
        {revisions
          ? history
            ? i18n.t('macro.theFirstPrintStaysFixedLater')
            : i18n.t('macro.eachRevisionComparesThePreviousEdition')
          : history && view === 'industries'
            ? i18n.t('macro.monthlyChangesInThousandsOfJobs')
            : history && prices
              ? i18n.t('macro.eachMonthUsesTheCategoryAs')
              : getDescriptions(i18n)[view]}{' '}
        {producer &&
          (view === 'products' || view === 'services') &&
          field === 'monthly' &&
          i18n.t('macro.saMeansSeasonallyAdjustedNsaMeans')}
        {view === 'services' && (
          <>
            {' '}
            <a
              className="md-link"
              href="https://www.bea.gov/resources/methodologies/nipa-handbook/pdf/chapter-05.pdf"
              target="_blank"
              rel="noopener noreferrer"
            >
              {i18n.t('macro.beaPriceSources')}
            </a>
          </>
        )}
        {!history && view === 'industries' && i18n.t('macro.diffusionAbove50MeansMoreIndustries')}
        {prices && i18n.t('macro.ratesMeasureEachCategorySOwn')}
      </p>
      {view === 'trend' ? (
        <div className="report-context">
          <div>
            <a className="md-link" href="https://fred.stlouisfed.org/data/CPIAUCSL" target="_blank" rel="noopener noreferrer">
              {i18n.t('macro.blsViaFredAllItems')}
            </a>
            <p>
              {i18n.t('macro.verifiedIndexes', {
                indexes: report.indexes && i18n.fmt.formatUtc(report.indexes.verifiedAt),
              })}
            </p>
          </div>
          <div>
            <a className="md-link" href="https://fred.stlouisfed.org/data/CPILFESL" target="_blank" rel="noopener noreferrer">
              {i18n.t('macro.blsViaFredCore')}
            </a>
            <p>{i18n.t('macro.sourceLinksShowTheLatestIndex')}</p>
          </div>
        </div>
      ) : history ? (
        !revisions && (
          <p className="report-explainer">
            {i18n.t('macro.firstEstimatesForEachReportMonth', {
              prices: prices && i18n.t('macro.weightsReferToThePrecedingMonth'),
              producer: producer && field === 'weight' && i18n.t('macro.eachWeightIsFromDecemberOf'),
            })}
          </p>
        )
      ) : (
        <div className="report-context">
          <ReportContext report={report} view={view} pair={!!compare} />
          {compare && <ReportContext report={compare} view={view} pair />}
        </div>
      )}
    </div>
  )
}
