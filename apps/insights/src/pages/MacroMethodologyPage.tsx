import { useCatalog } from '../i18n'
import messages from '../i18n/macroRules/en.json'
import { Link } from 'react-router-dom'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { Panel } from '../components/ui'
import { ecbRatesUrl } from '../macro/ecb'

export function MacroMethodologyPage() {
  const i18n = useCatalog(messages)
  return (
    <article className="mx-auto max-w-4xl space-y-6">
      <PageBreadcrumbBar
        items={[{ label: i18n.t('macroRules.macro'), to: '/macro' }, { label: i18n.t('macroRules.methodology') }]}
      />

      <header>
        <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
          {i18n.t('macroRules.pletherMacroMethodologyCalculationRules')}
        </p>
        <h1 className="mt-2 text-3xl font-bold tracking-tight text-content-primary sm:text-4xl">
          {i18n.t('macroRules.howPlxyMacroReactionsAreMeasured')}
        </h1>
        <p className="mt-3 text-base leading-7 text-content-secondary">
          {i18n.t('macroRules.pletherMacroMeasuresThePlxyDollar')}
        </p>
      </header>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.comparingReleasesAndScanningRisk')}
        </h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.inPreIsTheLastClose', {
            link: (
              <Link className="text-brand-peach underline" to="/macro">
                {i18n.t('macroRules.events')}
              </Link>
            ),
            code: <code className="font-mono">{i18n.t('macroRules.period100DBDA1')}</code>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.allIncludesEveryCompatibleTimedRelease')}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.onAnEventPageShowsThe', {
            em: <em>{i18n.t('macroRules.pastReactions')}</em>,
            em2: <em>{i18n.t('macroRules.size')}</em>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.theChecksEveryCloseAfterA', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/risk-scanner">
                {i18n.t('macroRules.riskScanner')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.theScannerIncludesOverlappingReleasesSessions')}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.workedTimelineVariableReleaseWindows')}
        </h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.forStandardMinuteAlignedUsData', {
            code: <code className="font-mono">{i18n.t('macroRules.t16mT60m')}</code>,
            code2: <code className="font-mono">{i18n.t('macroRules.t16mT90m')}</code>,
            code3: <code className="font-mono">{i18n.t('macroRules.presser30m')}</code>,
          })}
        </p>
        <div className="overflow-x-auto">
          <table className="w-full text-left text-xs font-mono">
            <thead className="border-b border-brand-border/25 text-content-tertiary">
              <tr>
                <th scope="col" className="pb-2 pr-4">
                  {i18n.t('macroRules.chartLabel')}
                </th>
                <th scope="col" className="pb-2 pr-4">
                  {i18n.t('macroRules.sourceBucket1330UtcPrint')}
                </th>
                <th scope="col" className="pb-2">
                  {i18n.t('macroRules.role')}
                </th>
              </tr>
            </thead>
            <tbody className="divide-y divide-brand-border/15 text-content-secondary">
              <tr>
                <td className="py-2 pr-4 font-semibold text-content-primary">{i18n.t('macroRules.15m')}</td>
                <td className="py-2 pr-4">[13:14, 13:15)</td>
                <td className="py-2">{i18n.t('macroRules.liveWindowOpens')}</td>
              </tr>
              <tr>
                <td className="py-2 pr-4 font-semibold text-brand-yellow">{i18n.t('macroRules.period0mReference')}</td>
                <td className="py-2 pr-4">[13:29, 13:30)</td>
                <td className="py-2">{i18n.t('macroRules.priorMinuteCloseAnchorD0')}</td>
              </tr>
              <tr>
                <td className="py-2 pr-4 font-semibold text-content-primary">{i18n.t('macroRules.1m')}</td>
                <td className="py-2 pr-4">[13:30, 13:31)</td>
                <td className="py-2">{i18n.t('macroRules.firstPostReleaseMinute')}</td>
              </tr>
              <tr>
                <td className="py-2 pr-4 font-semibold text-content-primary">{i18n.t('macroRules.15m2')}</td>
                <td className="py-2 pr-4">[13:44, 13:45)</td>
                <td className="py-2">{i18n.t('macroRules.period15MinuteStatementCheckpoint')}</td>
              </tr>
              <tr>
                <td className="py-2 pr-4 font-semibold text-content-primary">{i18n.t('macroRules.30mFomcEcb')}</td>
                <td className="py-2 pr-4">{i18n.t('macroRules.t29mT30m')}</td>
                <td className="py-2">{i18n.t('macroRules.pressConferenceStartAnchorD30')}</td>
              </tr>
              <tr>
                <td className="py-2 pr-4 font-semibold text-content-primary">{i18n.t('macroRules.60m90m')}</td>
                <td className="py-2 pr-4">{i18n.t('macroRules.14291430OrT')}</td>
                <td className="py-2">{i18n.t('macroRules.endOfLiveWindowFrozenReplay')}</td>
              </tr>
            </tbody>
          </table>
        </div>
        <p className="text-xs leading-5 text-content-tertiary">
          {i18n.rich('macroRules.theAnchorIsThePriorMinute', {
            code: <code className="font-mono">{i18n.t('macroRules.period0m')}</code>,
            code2: <code className="font-mono">{i18n.t('macroRules.period02300430Utc')}</code>,
            code3: <code className="font-mono">{i18n.t('macroRules.period0630Utc')}</code>,
          })}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.unitsScalesDataSources')}</h2>
        <ul className="list-disc space-y-2 pl-5 text-sm leading-6 text-content-secondary">
          <li>
            {i18n.rich('macroRules.firstReportedSeasonallyAdjustedMonthlyChange', {
              strong: <strong>{i18n.t('macroRules.usNonfarmPayrollsNfp')}</strong>,
            })}
          </li>
          <li>
            <strong>{i18n.t('macroRules.usCpiUsPpi')}</strong>
            {i18n.rich('macroRules.firstReportedSeasonallyAdjustedMonthlyChangeInAll', {
              code: <code className="font-mono">{i18n.fmt.percent(0.3, 1, true)}</code>,
              code2: <code className="font-mono">3</code>,
              code3: <code className="font-mono">{i18n.fmt.percent(-0.1, 1).replace('-', '−')}</code>,
              code4: <code className="font-mono">-1</code>,
            })}
          </li>
          <li>
            <strong>{i18n.t('macroRules.bea.gdpTitle')}</strong> · {i18n.t('macroRules.bea.gdpUnit')}
          </li>
          <li>
            <strong>{i18n.t('macroRules.centralBankDecisionsFomcEcbBoj')}</strong>
            {i18n.rich('macroRules.policyInstrumentsFomcUpperBoundTarget', {
              code: <code className="font-mono">425</code>,
              code2: <code className="font-mono">{i18n.fmt.percent(4.25)}</code>,
              code3: <code className="font-mono">{i18n.t('macroRules.bps')}</code>,
              em: <em>{i18n.t('macroRules.hikeHoldCut')}</em>,
            })}
          </li>
          <li>
            <strong>{i18n.t('macroRules.expectationConsensusPolicy')}</strong>
            {i18n.t('macroRules.officialAgenciesSupplySchedulesAndActuals')}
            <code className="font-mono">{i18n.t('macroRules.t')}</code>
            {i18n.t('macroRules.anEconomistSurveyMedianForData')}
            <strong>{i18n.t('macroRules.cmeFedwatch')}</strong>
            {i18n.t('macroRules.derivedFrom30DayFedFunds')}
            <strong>{i18n.t('macroRules.oisModal')}</strong>
            {i18n.t('macroRules.pricingSurveyForEcbAndBoj')}
            <em>{i18n.t('macroRules.unclassified')}</em>
            {i18n.t('macroRules.someHistoricalSourceLinksLeadTo')}
          </li>
        </ul>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.aiSummariesAndComparisons')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.aiSummariesHighlightDetailsBehindA', {
            em: <em>{i18n.t('macroRules.sourcesAndMethod')}</em>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.comparisonsNameTheTwoReferenceMonths')}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.insideUsPayrollsCpiAndPpi')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.selectTwoPublicationDatesToCompare', {
            em: <em>{i18n.t('macroRules.allMonths')}</em>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.countJobsPrivateGoodsPrivateServices', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/nfp">
                {i18n.t('macroRules.payrolls')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.groupsPricesInTwoWaysFood', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/cpi">
                {i18n.t('macroRules.cpi')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.measuresPricesReceivedByDomesticProducers', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/ppi">
                {i18n.t('macroRules.ppi')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.ppiRevisionsCompareMonthlyRatesIn', {
            em: <em>{i18n.t('macroRules.allMonths2')}</em>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.monthlyRatesAreSeasonallyAdjustedUnless')}
        </p>
        <p className="text-sm leading-6 text-content-secondary">{i18n.t('macroRules.realPayPairsTheOriginalJobs')}</p>
        <p className="text-sm leading-6 text-content-secondary">{i18n.t('macroRules.theCpiTrendViewUsesA')}</p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.bea.inside')}</h2>
        <p className="text-sm leading-6 text-content-secondary">{i18n.t('macroRules.bea.window')}</p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.bea.pce', {
            link: <Link className="text-brand-peach underline" to="/macro/pce">{i18n.t('macroRules.bea.pceLink')}</Link>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.bea.gdp', {
            link: <Link className="text-brand-peach underline" to="/macro/gdp">{i18n.t('macroRules.bea.gdpLink')}</Link>,
          })}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.insideAFedDecision')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.theShowsThePreviousAndNew', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/fomc">
                {i18n.t('macroRules.fomcComparison')}
              </Link>
            ),
            link2: (
              <Link className="text-brand-peach underline" to="/macro/fomc-2026-04-29?breakdown=votes">
                {i18n.t('macroRules.period29April2026')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.statementChangesCompareReviewedSummariesOf')}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.theComparesTheSameCalendarYear', {
            link: (
              <Link
                className="text-brand-peach underline"
                to="/macro/fomc?meeting=sep&breakdown=dots&history=all#decision"
              >
                {i18n.t('macroRules.dotPlot')}
              </Link>
            ),
            em: <em>{i18n.t('macroRules.allYears')}</em>,
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.figure2SuppliesTheDotLevels', {
            link: (
              <a
                className="text-brand-peach underline"
                target="_blank"
                rel="noopener noreferrer"
                href="https://www.federalreserve.gov/monetarypolicy/guide-to-the-summary-of-economic-projections.htm"
              >
                {i18n.t('macroRules.fedSGuideToTheProjections')}
              </a>
            ),
          })}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.insideAnEcbDecision')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.theUsesTheDepositFacilityRate', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/ecb?breakdown=rates&history=all#decision">
                {i18n.t('macroRules.ecbComparison')}
              </Link>
            ),
            link2: (
              <a className="text-brand-peach underline" href={ecbRatesUrl} target="_blank" rel="noopener noreferrer">
                {i18n.t('macroRules.effectiveDate')}
              </a>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.byCalendarYearEcbStaffPrepare', {
            link: (
              <Link
                className="text-brand-peach underline"
                to="/macro/ecb?meeting=projections&breakdown=projections&history=all#decision"
              >
                {i18n.t('macroRules.compareStaffProjections')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">{i18n.t('macroRules.hicpIsTheHarmonisedIndexOf')}</p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.statementChangesCompareReviewedSummariesAcross', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/ecb-2026-09-10">
                {i18n.t('macroRules.period10September2026')}
              </Link>
            ),
          })}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">{i18n.t('macroRules.insideABojDecision')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.theFollowsTheTargetForThe', {
            link: (
              <Link className="text-brand-peach underline" to="/macro/boj?breakdown=rates&history=all#decision">
                {i18n.t('macroRules.bojComparison')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/boj?breakdown=votes&history=all#decision">
            {i18n.t('macroRules.policyBoardVotes')}
          </Link>
          {i18n.rich('macroRules.countMembersForAndAgainstThe', {
            link: (
              <a
                href="https://www.boj.or.jp/en/mopo/mpmdeci/index.htm"
                className="text-brand-peach underline"
                target="_blank"
                rel="noopener noreferrer"
              >
                {i18n.t('macroRules.bankSDecisions')}
              </a>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.forFiscalYearsRunningFromApril', {
            link: (
              <Link
                className="text-brand-peach underline"
                to="/macro/boj?meeting=projections&breakdown=projections&history=all#decision"
              >
                {i18n.t('macroRules.compareOutlookRounds')}
              </Link>
            ),
            link2: (
              <a
                className="text-brand-peach underline"
                href="https://www.boj.or.jp/en/mopo/outlook/index.htm"
                target="_blank"
                rel="noopener noreferrer"
              >
                {i18n.t('macroRules.outlookReport')}
              </a>
            ),
          })}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.statementVsPressConferenceReversalFomc')}
        </h2>
        <div className="overflow-x-auto border-l-2 border-brand-peach bg-app-bg/65 p-4 font-mono text-xs leading-7 text-content-primary">
          {i18n.t('macroRules.rStmtR15m100D')}
          <br />
          {i18n.t('macroRules.rPresser100D90D')}
          <br />
          {i18n.t('macroRules.noiseDeadZone0055')}
        </div>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.for90MinuteCentralBankWindows')}
          <code className="font-mono">{i18n.t('macroRules.30m90m')}</code>
          {i18n.t('macroRules.reversedTheInitialStatementReaction')}
          <code className="font-mono">{i18n.t('macroRules.15m2')}</code>
          {i18n.t('macroRules.movesSmallerThan')}
          <code className="font-mono">{i18n.fmt.percent(0.05)}</code>
          {i18n.t('macroRules.areTreatedAsFlatA')}
          <strong>{i18n.t('macroRules.fullReversal')}</strong>
          {i18n.t('macroRules.or')}
          <strong>{i18n.t('macroRules.partialFade')}</strong>
          {i18n.t('macroRules.requiresThePressConferenceLegItself')}
          <code className="font-mono">{i18n.t('macroRules.30m')}</code>
          {i18n.t('macroRules.itIsClassifiedSeparatelyAsA')}
          <strong>{i18n.t('macroRules.prePresserReversal')}</strong>
          {i18n.t('macroRules.andNeverAttributedToTheQ')}
          <em>{i18n.t('macroRules.smallSample')}</em>
          {i18n.t('macroRules.badgeAt14')}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.formulasBasketNormalization')}
        </h2>
        <div className="overflow-x-auto border-l-2 border-brand-orange bg-app-bg/65 p-4 font-mono text-xs leading-7 text-content-primary">
          {i18n.t('macroRules.dcloseDisplaypricecapRawcloseprice')}
          <br />
          {i18n.t('macroRules.dhighDisplaypricecapRawlowprice')}
          <br />
          {i18n.t('macroRules.dlowDisplaypricecapRawhighprice')}
          <br />
          {i18n.t('macroRules.rK100DcloseKDclose')}
          <br />
          {i18n.t('macroRules.downsideForLongUsd1st5m')}
          <br />
          {i18n.t('macroRules.upsideForShortUsd1st5m')}
          <br />
          {i18n.t('macroRules.rangeWidthDownsideForLongUsd')}
        </div>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.higherDisplayedPlxyMeansAStronger', {
            code: <code className="font-mono">{i18n.t('macroRules.dxyV1')}</code>,
            code2: <code className="font-mono">200000000</code>,
          })}
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.comparingDatesAndDollarBreadth')}
        </h2>
        <p className="text-sm leading-6 text-content-secondary">{i18n.t('macroRules.onEachCategoryPageTheTwo')}</p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.eachCurrencyContributesItsWeightedBasket')}
        </p>
        <p className="text-sm leading-6 text-content-secondary">{i18n.t('macroRules.allSixPythFxFeedsMust')}</p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.cohortHorizonsOverlapsQualityExclusions')}
        </h2>
        <ul className="list-disc space-y-2 pl-5 text-sm leading-6 text-content-secondary">
          <li>{i18n.t('macroRules.categoryPagesOffer1224Or')}</li>
          <li>
            {i18n.rich('macroRules.whenTwoReleaseWindowsOverlapSuch', {
              em: <em>{i18n.t('macroRules.excludeOverlaps')}</em>,
              em2: <em>{i18n.t('macroRules.pastReactions')}</em>,
            })}
          </li>
          <li>
            {i18n.rich('macroRules.supportsIntraminuteOhlcExcursionsAcrossFive', {
              strong: <strong>{i18n.t('macroRules.qualityLabels')}</strong>,
              em: <em>{i18n.t('macroRules.observedPythBasket')}</em>,
              em2: <em>{i18n.t('macroRules.sampledHistory')}</em>,
              em3: <em>{i18n.t('macroRules.reconstructedPlxyMinuteCloses')}</em>,
            })}
          </li>
          <li>
            {i18n.rich('macroRules.skipsGroupsWithNoReleasesGroups', {
              em: <em>{i18n.t('macroRules.pastReactions')}</em>,
              em2: <em>{i18n.t('macroRules.smallSample')}</em>,
              em3: <em>{i18n.t('macroRules.pastReleases')}</em>,
              code: <code className="font-mono">{i18n.t('macroRules.n1P')}</code>,
            })}
          </li>
          <li>
            <em>{i18n.t('macroRules.leverageSensitivity')}</em>
            {i18n.rich('macroRules.comparesALongAndAShort', {
              code: <code className="font-mono">{i18n.t('macroRules.period2D')}</code>,
              code2: <code className="font-mono">{i18n.t('macroRules.dKD')}</code>,
              code3: <code className="font-mono">{i18n.t('macroRules.rKLD2D')}</code>,
              label: i18n.t('macroRules.leverageDisclosure'),
            })}
          </li>
        </ul>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          {i18n.t('macroRules.correctionsDelaysWhatChartDataCan')}
        </h2>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.t('macroRules.subsequentBlsEconomicRevisionsAreRecorded')}
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          {i18n.rich('macroRules.minuteOhlcCandlesShowReferenceBasket', {
            strong: <strong>{i18n.t('macroRules.whatMinuteCandlesCanAndCannot')}</strong>,
          })}
        </p>
      </Panel>

      <div>
        <Link
          to="/macro"
          className="primary-action inline-flex items-center border px-5 py-2.5 text-sm font-semibold transition-colors"
        >
          {i18n.t('macroRules.backToPletherMacro')}
        </Link>
      </div>
    </article>
  )
}
