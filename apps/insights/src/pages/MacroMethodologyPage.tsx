import { Link } from 'react-router-dom'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { Panel } from '../components/ui'
import { ecbRatesUrl } from '../macro/ecb'
import { INDICATIVE_LEVERAGE_DISCLOSURE } from '../macro/math.ts'

export function MacroMethodologyPage() {
  return (
    <article className="mx-auto max-w-4xl space-y-6">
      <PageBreadcrumbBar
        items={[
          { label: 'Macro', to: '/macro' },
          { label: 'Methodology' },
        ]}
      />

      <header>
        <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
          Plether Macro · Methodology &amp; Calculation Rules
        </p>
        <h1 className="mt-2 text-3xl font-bold tracking-tight text-content-primary sm:text-4xl">
          How PLXY macro reactions are measured
        </h1>
        <p className="mt-3 text-base leading-7 text-content-secondary">
          Plether Macro measures the PLXY dollar basket using published 60-second candles.
          Events and Risk scanner both use the same archived minute closes.
        </p>
      </header>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Comparing releases and scanning risk</h2>
        <p className="text-sm leading-6 text-content-secondary">
          In <Link className="text-brand-peach underline" to="/macro">Events</Link>, Pre is the last close
          before a release. Choose a start minute A and an end minute B. The change between closes
          is <code className="font-mono">100 × (D(B) / D(A) − 1)</code>. Changing the chart baseline
          only changes the plotted paths. The table keeps both the full and the selected move visible.
          For a Pre start, the final column shows the largest drop from Pre.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          All includes every compatible, timed release in the published archive with continuous
          closes from Pre through B. Forecast filters also require a classified surprise. The counts
          compare the same releases at both starts. Flat moves count toward neither direction.
          Median size uses absolute changes from A to B. With two to four releases, the largest move
          keeps its sign. A single release shows the difference between the highest and lowest closes
          as a percentage of the starting close.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          On an event page, <em>Past reactions</em> shows the median signed PLXY return for the
          selected interval and group. The upcoming event card shows the median <em>size</em> of
          the move from Pre to +15m across all eligible prior releases. A fall and a rise of
          the same size count equally. Filters on the page leave that card unchanged. With fewer
          than five eligible releases, the card shows the schedule. A recap card shows the signed
          return for the selected checkpoint.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          The <Link className="text-brand-peach underline" to="/macro/risk-scanner">Risk scanner</Link> checks
          every close after A through B for a fall against a long or a rise against a short.
          The largest adverse move is zero if no close goes against that side. A release counts once
          when the move reaches or exceeds the selected threshold, even if it later reverses.
          The overlay marks the first such close. Median adverse includes zeros and requires at least
          five releases. Ranking uses the fraction that reached the threshold, then the worst move.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          The scanner includes overlapping releases. Sessions without a verified decision minute
          are excluded. Minute closes can miss intraminute moves. These are historical index changes
          before leverage, fees or execution costs. They cannot establish a stop fill or predict the next release.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Worked timeline &amp; variable release windows</h2>
        <p className="text-sm leading-6 text-content-secondary">
          For standard minute-aligned US data releases (NFP, CPI, PPI, PCE, GDP), Plether Macro reads 76
          sixty-second buckets across <code className="font-mono">[T−16m, T+60m)</code>. For
          central-bank decisions with a scheduled press conference (FOMC, ECB), the window extends
          to 106 buckets across <code className="font-mono">[T−16m, T+90m)</code> with a distinct{' '}
          <code className="font-mono">Presser (+30m)</code> marker. Candle timestamps mark the
          bucket start; each close is plotted at the bucket end, preserving the exact release-minute
          jump.
        </p>
        <div className="overflow-x-auto">
          <table className="w-full text-left text-xs font-mono">
            <thead className="border-b border-brand-border/25 text-content-tertiary">
              <tr>
                <th scope="col" className="pb-2 pr-4">Chart label</th>
                <th scope="col" className="pb-2 pr-4">Source bucket (13:30 UTC print)</th>
                <th scope="col" className="pb-2">Role</th>
              </tr>
            </thead>
            <tbody className="divide-y divide-brand-border/15 text-content-secondary">
              <tr><td className="py-2 pr-4 font-semibold text-content-primary">−15m</td><td className="py-2 pr-4">[13:14, 13:15)</td><td className="py-2">Live window opens</td></tr>
              <tr><td className="py-2 pr-4 font-semibold text-brand-yellow">0m (reference)</td><td className="py-2 pr-4">[13:29, 13:30)</td><td className="py-2">Prior minute close anchor D(0)</td></tr>
              <tr><td className="py-2 pr-4 font-semibold text-content-primary">+1m</td><td className="py-2 pr-4">[13:30, 13:31)</td><td className="py-2">First post-release minute</td></tr>
              <tr><td className="py-2 pr-4 font-semibold text-content-primary">+15m</td><td className="py-2 pr-4">[13:44, 13:45)</td><td className="py-2">15-minute / statement checkpoint</td></tr>
              <tr><td className="py-2 pr-4 font-semibold text-content-primary">+30m (FOMC / ECB)</td><td className="py-2 pr-4">[T+29m, T+30m)</td><td className="py-2">Press conference start anchor D(30)</td></tr>
              <tr><td className="py-2 pr-4 font-semibold text-content-primary">+60m / +90m</td><td className="py-2 pr-4">[14:29, 14:30) or [T+89m, T+90m)</td><td className="py-2">End of live window / frozen replay</td></tr>
            </tbody>
          </table>
        </div>
        <p className="text-xs leading-5 text-content-tertiary">
          The anchor <code className="font-mono">0m</code> is the prior minute close based on the
          earliest Pyth component publication time in the basket. It is a reference close, not an
          executable pre-release contract fill. The Bank of Japan has no fixed decision minute.
          After the Bank publishes the time, the decision replay uses the candle ending at that
          minute as its reference. The original <code className="font-mono">02:30–04:30 UTC</code>{' '}
          Tokyo session compares the first and last minute closes. It includes the decision.
          The <code className="font-mono">06:30 UTC</code> press conference has a separate reference close.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Units, scales &amp; data sources</h2>
        <ul className="list-disc space-y-2 pl-5 text-sm leading-6 text-content-secondary">
          <li>
            <strong>US Nonfarm Payrolls (NFP):</strong> First reported seasonally adjusted monthly
            change in total nonfarm payroll employment, stored as signed integers in thousands of
            jobs (decimal scale 0). Unemployment rate and prior-month revisions are shown as sourced
            context only.
          </li>
          <li>
            <strong>US CPI, PPI and PCE</strong> · First reported seasonally adjusted monthly change
            in all-items CPI-U, final demand PPI or the PCE price index, stored as signed integers in tenths of a
            percentage point (decimal scale 1, so <code className="font-mono">+0.3%</code> is
            stored as <code className="font-mono">3</code> and{' '}
            <code className="font-mono">−0.1%</code> as <code className="font-mono">-1</code>).
            Surprises are differences in percentage points (pp). Core and 12-month rates never drive the headline surprise row.
          </li>
          <li>
            <strong>US GDP</strong> · Real output growth from the previous quarter, seasonally adjusted and
            annualized. Each estimate uses tenths of a percent. A forecast must cover the same quarter and estimate.
          </li>
          <li>
            <strong>Central-bank decisions (FOMC, ECB, BoJ):</strong> Policy instruments (FOMC
            upper-bound target, ECB deposit facility rate, BoJ uncollateralized overnight call
            target) are stored as integer basis points (e.g., <code className="font-mono">425</code>{' '}
            displays as <code className="font-mono">4.25%</code>, surprises display in{' '}
            <code className="font-mono">bps</code>). Policy actions (<em>Hike / Hold / Cut</em>) are
            derived directly from official central-bank statements. Foreign central-bank surprises
            carry inverse USD polarity on PLXY (a more hawkish ECB or BoJ strengthens EUR or JPY,
            which can pull PLXY lower).
          </li>
          <li>
            <strong>Expectation &amp; consensus policy:</strong> Official agencies supply schedules
            and actuals. Surprise comparisons use the recorded
            pre-release expectation locked at or before <code className="font-mono">T</code> — an
            economist survey median for data releases, <strong>CME FedWatch</strong> (derived from
            30-Day Fed Funds futures) for FOMC, or <strong>OIS modal</strong> pricing / survey for
            ECB and BoJ. Without a recorded pre-release expectation the result stays <em>Unclassified</em>.
            Some historical source links lead to a market section or tool. They do not reproduce the
            original poll or probabilities. Data and sources shows the recorded observation time
            and flags missing source publication times.
          </li>
        </ul>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">AI summaries and comparisons</h2>
        <p className="text-sm leading-6 text-content-secondary">
          AI summaries highlight details behind a published figure or policy decision. Numbers come
          from the original release, including revisions announced that day and any earlier projections
          used for comparison. Generation dates can be later than the reports. Open <em>Sources and method</em>
          {' '}to check the original publications. AI can misinterpret them.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Comparisons name the two reference months or meeting dates in chronological order. The
          difference follows the columns, second minus first. Swapping the dates reverses its sign.
          Summaries exclude market moves, forecasts from polls and later transcripts. Correcting a
          source retires the affected summary until a replacement is published.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Inside US PCE and GDP</h2>
        <p className="text-sm leading-6 text-content-secondary">
          The Bureau of Economic Analysis (BEA) often releases these reports at the same minute. They share a single
          PLXY window, counted once in the risk scanner when the full samples match. The chart cannot separate the
          effects of the two reports. Overlap filters mark additional releases such as the ECB decision.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/pce">PCE</Link> measures prices for personal consumption
          expenditures. Compare each category’s monthly price change with its contribution to total inflation and
          the change in real spending. Core excludes food and energy. BEA tables 2.6, 2.8.1, 2.8.4, 2.8.7 and 2.8.8
          come from the original release. Revisions compare the preceding three months with the prior edition.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/gdp">GDP</Link> tracks real output. The advance,
          second and third estimates describe the same quarter. Filter by estimate for comparisons across quarters.
          Private domestic demand combines household spending and private fixed investment. Table 1.1.2 gives signed
          contributions in percentage points, including the subtraction for imports. Tables 1.1.7 and 2.3.7 give
          annualized quarterly price changes. These differ from the monthly PCE figures released alongside GDP.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Inside US payrolls, CPI and PPI</h2>
        <p className="text-sm leading-6 text-content-secondary">
          Select two publication dates to compare the months they describe. Each column uses the
          original Bureau of Labor Statistics (BLS) release, including figures recovered later.
          The source links show when BLS published the report and when we verified it. Suggested
          pairs use economic readings and forecasts, independent of how PLXY moved. Choose
          <em> All months</em> to follow a single measure across first estimates. Later releases
          can revise the earlier months, so these rows describe what readers saw at each release.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/nfp">Payrolls</Link> count jobs.
          Private goods, private services and government make up the total. Industry changes use
          thousands of jobs. A difference of 0.1k means 100 jobs. Each revision compares the new
          estimate with the last one available before that release. The three-month average includes
          both revised months. The separate household survey counts people.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/cpi">CPI</Link> groups prices in two
          ways. Food, energy and core cover the same basket as the eight spending groups. Count each
          group once and leave out indented rows when adding effects. The weight is the prior month’s
          relative importance. The rate measures the category’s own price change. The effect comes
          from BLS Table 6 and measures how many percentage points the category added to or subtracted
          from monthly CPI. Separate seasonal adjustment and rounding can leave small differences.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/ppi">PPI</Link> measures prices received by domestic
          producers. Final demand covers goods, services and construction. Trade services measure the margin
          between selling and acquisition prices. The exclusion indexes overlap the sectors. Rates describe
          changes within an index, so adding them does not give the headline. Weights are the December
          relative importance figures published with that report. Intermediate demand covers inputs to production.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          PPI revisions compare monthly rates in two consecutive BLS editions of Table A, matched by reference
          month. The table shows the last four months and older changes within the preceding year. A first
          publication after a gap has no prior estimate. Under <em>All months</em>, open a month to trace its
          first print through later editions. The change in the main row is cumulative. Each dated revision
          compares consecutive editions. The latest CPI at release was already public when PPI
          came out. The same-month comparison includes CPI published later, with its publication date.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Monthly rates are seasonally adjusted unless marked NSA. Annual CPI and PPI use unadjusted prices.
          Real Earnings is a companion release at the same time as CPI. B − A compares the second
          report with the first. Rate and weight differences use percentage points (pp). A dash
          means a value is unavailable. A missing comparison month, forecast or price window stays
          blank even when the headline is available.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Real pay pairs the original jobs report with the same month’s CPI only when payrolls
          had already been published. The payroll filter selects opposite signs for private and
          total jobs. The CPI filter selects opposite signs for the energy and core effects.
          The PPI filter does the same for monthly goods and services rates. These counts use reports
          with verified detail and exclude zero from the matches.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          The CPI Trend view uses a separate dated set of seasonally adjusted BLS indexes from
          FRED. Those levels can include revisions. For a complete span of n months, divide the
          ending index by the starting index, raise the ratio to the power 12/n, subtract one and
          multiply by 100. The result describes the pace of inflation if repeated for a year.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Inside a Fed decision</h2>
        <p className="text-sm leading-6 text-content-secondary">
          The <Link className="text-brand-peach underline" to="/macro/fomc">FOMC comparison</Link> shows the
          previous and new target ranges. The headline, forecast and surprise use the upper bound.
          A vote against the policy statement can reflect disagreement about the rate or the wording.
          For example, on <Link className="text-brand-peach underline" to="/macro/fomc-2026-04-29?breakdown=votes">
            29 April 2026</Link>, three of the four dissenters supported a hold. Board votes on interest
          on reserves and primary credit are separate.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Statement changes compare reviewed summaries of six topics. Each event uses the preceding
          statement. In history, each summary compares with the previous selected meeting. Open either
          date for the Fed’s exact language. Press conference notes describe a later session. Minutes
          can supply names missing from the statement, with the date those minutes became public.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          The <Link className="text-brand-peach underline" to="/macro/fomc?meeting=sep&breakdown=dots&history=all#decision">
            dot plot</Link> compares the same calendar year across editions of the Fed’s Summary of
          Economic Projections (SEP). Choose <em>All years</em> to inspect the full rate path
          from one edition. The comparison on a meeting page uses the preceding SEP.
          A meeting without new projections links to the last release. Each dot is one participant’s
          judgment of an appropriate year-end rate midpoint or longer-run rate. Nonvoters also submit
          projections. The dots are anonymous and cannot be tracked from one meeting to the next.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Figure 2 supplies the dot levels. Median changes use the rounded values in Table 1, in
          percentage points. Central tendency drops the three highest and three lowest values.
          Real GDP and inflation are fourth-quarter changes from a year earlier. Unemployment is a
          fourth-quarter average. Figure 3 groups economic projections in pairs of tenths.
          A zero means no participants in a range. A dash means no estimate was published.
          See the <a className="text-brand-peach underline" target="_blank" rel="noopener noreferrer"
            href="https://www.federalreserve.gov/monetarypolicy/guide-to-the-summary-of-economic-projections.htm">
            Fed’s guide to the projections</a>.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Inside an ECB decision</h2>
        <p className="text-sm leading-6 text-content-secondary">
          The <Link className="text-brand-peach underline" to="/macro/ecb?breakdown=rates&history=all#decision">ECB comparison</Link> uses
          the deposit facility rate for the headline, forecast and surprise. Main refinancing and marginal lending rates are
          the cost of weekly and overnight funding. A hold keeps the previous <a className="text-brand-peach underline"
            href={ecbRatesUrl} target="_blank" rel="noopener noreferrer">effective date</a>. The policy gap subtracts the
          announced deposit rate from the most recent Fed upper bound published by the announcement.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/ecb?meeting=projections&breakdown=projections&history=all#decision">
            Compare staff projections</Link> by calendar year. ECB staff prepare the March and September rounds.
          Eurosystem staff prepare June and December. An event uses the preceding projection round even when the last
          meeting had no new forecast. The chart compares calendar-year averages. Fed PCE projections use a different
          price index and measure the fourth quarter against the same quarter a year earlier.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          HICP is the Harmonised Index of Consumer Prices. Core HICP excludes energy and food. The 2% objective applies
          to headline inflation over the medium term. Changes use the displayed figures, so rounding can produce small
          differences from staff revision tables. The oil, gas, exchange rate and EURIBOR assumptions reflect information
          at each round’s cutoff. Alternative scenarios illustrate how different assumptions could change inflation and
          growth. They give no probabilities or commitments on rates.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Statement changes compare reviewed summaries across seven topics. Open a date for the original wording.
          The briefing reports credit figures for the months cited, wage signals and any support disclosed by the
          President. The meeting account appears with its later publication date. Other US releases can also move PLXY.
          On <Link className="text-brand-peach underline" to="/macro/ecb-2026-09-10">10 September 2026</Link>, US PPI
          arrived 15 minutes after the decision. The +15m close precedes the first minute of US trading on that release.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Inside a BoJ decision</h2>
        <p className="text-sm leading-6 text-content-secondary">
          The <Link className="text-brand-peach underline" to="/macro/boj?breakdown=rates&history=all#decision">BoJ comparison</Link>{' '}
          follows the target for the uncollateralized overnight call rate. Each decision shows when rates took effect,
          including the complementary deposit rate and basic loan rate. The Bank also sets plans for monthly government
          bond purchases and annual fund sales. These plans can differ from realized flows.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/boj?breakdown=votes&history=all#decision">Policy Board votes</Link>{' '}
          count members for and against the overnight target. Absences, objections to wording and votes on other measures
          appear separately. Statement changes compare reviewed summaries of the decision and the same-day Bank’s View.
          Each release links to the <a href="https://www.boj.or.jp/en/mopo/mpmdeci/index.htm" className="text-brand-peach underline"
            target="_blank" rel="noopener noreferrer">Bank’s decisions</a>. Records date the press conference,
          Summary of Opinions and minutes separately in Japan Standard Time.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <Link className="text-brand-peach underline" to="/macro/boj?meeting=projections&breakdown=projections&history=all#decision">
            Compare Outlook rounds</Link> for fiscal years running from April through March. The Board publishes real GDP growth,
          CPI excluding fresh food and CPI excluding fresh food and energy. Each median uses members’ individual forecasts.
          The majority range drops the highest and lowest forecasts. Changes compare the same fiscal year across editions
          of the <a className="text-brand-peach underline" href="https://www.boj.or.jp/en/mopo/outlook/index.htm"
            target="_blank" rel="noopener noreferrer">Outlook Report</a>. April can include realized CPI for the year just
          ended alongside estimated GDP. Actuals stay out of forecast changes.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          Statement vs. Press Conference Reversal (FOMC &amp; ECB)
        </h2>
        <div className="overflow-x-auto border-l-2 border-brand-peach bg-app-bg/65 p-4 font-mono text-xs leading-7 text-content-primary">
          R_stmt = R(+15m) = 100 × (D(15) − D(0)) / D(0)<br />
          R_presser = 100 × (D(90) − D(30)) / D(30)<br />
          Noise dead-zone ε = 0.05% (5 bps)
        </div>
        <p className="text-sm leading-6 text-content-secondary">
          For 90-minute central-bank windows, Plether Macro classifies whether the Chair or
          President&apos;s press conference (<code className="font-mono">+30m → +90m</code>) reversed
          the initial statement reaction (<code className="font-mono">+15m</code>). Moves smaller
          than <code className="font-mono">0.05%</code> are treated as flat. A{' '}
          <strong>Full reversal</strong> or <strong>Partial fade</strong> requires the
          press-conference leg itself to move strictly opposite to the initial statement direction;
          if PLXY already crossed back before <code className="font-mono">+30m</code>, it is
          classified separately as a <strong>Pre-presser reversal</strong> and never attributed to
          the Q&amp;A. Historical reversal percentages appear only at 5+ directional statements (raw
          counts with a <em>Small sample</em> badge at 1–4).
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Formulas &amp; basket normalization</h2>
        <div className="overflow-x-auto border-l-2 border-brand-orange bg-app-bg/65 p-4 font-mono text-xs leading-7 text-content-primary">
          Dclose = displayPriceCap − rawClosePrice<br />
          Dhigh = displayPriceCap − rawLowPrice<br />
          Dlow = displayPriceCap − rawHighPrice<br />
          R(k) = 100 × (Dclose(k) − Dclose(0)) / Dclose(0)<br />
          Downside for long USD (1st 5m) = 100 × max(0, D0 − min(Dlow)) / D0<br />
          Upside for short USD (1st 5m) = 100 × max(0, max(Dhigh) − D0) / D0<br />
          Range width = Downside for long USD + Upside for short USD
        </div>
        <p className="text-sm leading-6 text-content-secondary">
          Higher displayed PLXY means a stronger USD. Arithmetic stays lossless in integer units
          through normalization and rounds only for display. Basket identity is pinned to{' '}
          <code className="font-mono">dxy-v1</code> (cap <code className="font-mono">200000000</code>).
          Missing or nonpositive references suppress all relative returns; interior gaps break lines
          and exclude that horizon from aggregate comparisons while keeping independent horizons
          (such as a complete +15m when a gap occurs at +45m) valid.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">Comparing dates and dollar breadth</h2>
        <p className="text-sm leading-6 text-content-secondary">
          On each category page, the two plots share release dates. The comparison starts with
          the most recent pair with the same actual, forecast and policy action. If no pair
          matches, it compares the latest release with a similar surprise in the same direction
          or the preceding release. The selection is independent of the PLXY returns.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          Each currency contributes its weighted basket value at the start minus its value at
          the end, divided by the starting PLXY and multiplied by 10,000 for basis points.
          A positive contribution means the dollar rose against that currency. Breadth counts
          currencies equally, so it can differ in direction from the weighted index.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          All six Pyth FX feeds must have synchronized minute closes for the breakdown.
          Reconstructed prices must match every archived minute. Observed and sampled prices
          can use different timestamps. When the returns differ, the chart keeps the archived
          PLXY return and the currency panel shows the minute-close return separately.
        </p>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          Cohort horizons, overlaps, quality &amp; exclusions
        </h2>
        <ul className="list-disc space-y-2 pl-5 text-sm leading-6 text-content-secondary">
          <li>
            Category pages offer 12, 24 or 36 months of history when a longer period adds
            releases. Monthly reports default to 12 months and central banks to 24 months
            where available. Published event recaps keep their original peers and price windows.
          </li>
          <li>
            When two release windows overlap, such as an ECB press conference and US PPI,
            select <em>Exclude overlaps</em> under <em>Past reactions</em> to remove those
            releases from the event comparison.
          </li>
          <li>
            <strong>Quality labels:</strong> <em>Observed Pyth basket</em> supports intraminute
            OHLC excursions across five complete observed minutes. <em>Sampled history</em> (legacy
            one-sample-per-minute buckets that may carry a leg forward up to 5 minutes) and{' '}
            <em>Reconstructed PLXY · minute closes</em> compute closes-only ranges. Mixed cohorts
            use closes across the whole cohort and never blend OHLC extremes with sampled closes.
          </li>
          <li>
            <em>Past reactions</em> skips groups with no releases. Groups with one to four
            releases show <em>Small sample</em>. The individual returns appear in <em>Past releases</em>.
            Medians require at least five observations. Six complete comparable paths enable
            the pointwise median and 25th–75th percentile band (linear interpolation at index{' '}
            <code className="font-mono">(n−1)×p</code>). The ranking by absolute 15-minute move
            includes the current release and shows ties.
          </li>
          <li>
            <em>Leverage sensitivity</em> compares a long and a short at the same leverage.
            Plether calculates contract notional from the raw basket price (<code className="font-mono">2 − D₀</code>),
            while P&amp;L uses displayed price changes (<code className="font-mono">D(k) − D₀</code>).
            For a long, the indicative gross return on margin is{' '}
            <code className="font-mono">R(k) × L × D₀ / (2 − D₀)</code>. A short has the opposite
            sign. Theoretical 100%-loss distances are omitted
            because maintenance liquidation can occur earlier and could be mistaken for a liquidation
            threshold. {INDICATIVE_LEVERAGE_DISCLOSURE}
          </li>
        </ul>
      </Panel>

      <Panel className="space-y-4 p-6">
        <h2 className="text-xl font-semibold text-content-primary">
          Corrections, delays &amp; what chart data can establish
        </h2>
        <p className="text-sm leading-6 text-content-secondary">
          Subsequent BLS economic revisions are recorded separately from editorial corrections to a
          transcription error. Corrections increment the revision, display a public notice, preserve
          the original artifact, and never alter the frozen comparison set. Delayed releases suspend
          countdown timers and scenario highlighting until an official verified time is confirmed;
          events are never aligned to the largest price move.
        </p>
        <p className="text-sm leading-6 text-content-secondary">
          <strong>What minute candles can and cannot establish:</strong> Minute OHLC candles show
          reference basket levels and first-5m bounds, but cannot determine whether a minute&apos;s
          high or low occurred first, nor establish executable contract fills, VPI, fees, carry, or
          exact liquidation timing.
        </p>
      </Panel>

      <div>
        <Link
          to="/macro"
          className="primary-action inline-flex items-center border px-5 py-2.5 text-sm font-semibold transition-colors"
        >
          Back to Plether Macro
        </Link>
      </div>
    </article>
  )
}
