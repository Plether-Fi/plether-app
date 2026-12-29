# What sits behind the headline in Plether Macro?

**Product investigation · 28 December 2026**

Plether Insights · NFP, CPI, PPI, FOMC, ECB and Bank of Japan

> **Implementation update · 29 December 2026**
>
> The findings below describe the archive before the backfill. The [Insights guide](../../apps/insights/README.md#first-release-payrolls-and-cpi) now covers 12 payrolls reports, 12 CPI reports, 13 PPI reports, eight FOMC decisions and [eight ECB decisions](../../apps/insights/README.md#ecb-decisions-and-staff-projections). ECB comparisons include all three rates, four staff projection rounds, statement summaries, eight briefings and seven later accounts. The December 2025 baseline supplies earlier comparisons. The February and March 2026 decisions lack verified deposit rate consensus estimates and PLXY windows.
>
> The [BoJ archive](../../apps/insights/README.md#boj-decisions-and-outlook-reports) now covers all eight 2026 decisions and four Outlook rounds. It includes policy and facility rates, named votes, absences, other motions, statement summaries, press transcripts, eight summaries of opinions and seven sets of minutes. The six timed reconstructions below are now separate price revisions. January and March have no verified consensus or price windows. Upcoming meetings remain day-only until the Bank confirms a time.

[Archive findings](#what-insights-already-has) · [Related releases](#bring-related-releases-together) · [Product design](#where-the-detail-belongs-in-insights) · [Data requirements](#evidence-and-implementation) · [16 prioritized improvements](#prioritized-backlog)

## Recommendation

Add **Inside the release** directly below Previous, Forecast and Actual on the event page. Lead with one sentence answering **what changed the reading of the headline?** Support it with three or four figures, then offer a breakdown and the dated source. In **Compare releases**, put those same figures side by side for the selected dates. Keep the existing headline surprise and PLXY chart intact.

Start with payrolls and CPI. Both can tell a materially different story once the reader sees the components. In parallel, recover the official release minutes for the six archived Bank of Japan decisions. All six can support a one-hour replay with prices already in the repository.

| Catalyst | What the reader needs to know | Show first | Expand on demand |
| --- | --- | --- | --- |
| [US payrolls](#us-payrolls) | Who hired, and how much of the previous gain survived? | Private and government jobs, two-month revisions, hourly pay, unemployment | Industry changes, breadth, hours, participation and special factors |
| [US CPI](#us-cpi) | Did a few prices move the index? | Core rate, largest positive and negative effects, shelter | Category tree with weights, rates and effects, then annual and short-run trends |
| [US PPI](#us-ppi) | Were producers paid more for goods, services or distribution? | Goods, services, excluding food, energy and trade services, prior revision | Margins, transport, construction, energy and selected service prices |
| [Federal Reserve](#federal-reserve) | What did members disagree on, and where do they see rates going? | Range, action, dissent reasons, change in the projected rate when available | Dot distribution, inflation and growth forecasts, implementation and press conference |
| [European Central Bank](#european-central-bank) | Was the inflation outlook revised, and what else traded during the meeting? | Deposit rate, next-year headline and underlying inflation revisions, overlap times | All three rates, effective dates, growth, wages, transmission and Q&A |
| [Bank of Japan](#bank-of-japan) | When was the decision, and what else did the board decide? | Verified minute after release, rate vote, alternative proposal, other actions | Fiscal-year projections, bond purchases, asset sales, session and press conference |

**Keep three questions separate.** A component can account for part of the actual number. It can beat its own forecast only if a comparable forecast exists. A market move recorded after publication is a third observation. None of these by itself establishes why the dollar moved. In particular, if gasoline contributed 0.3 percentage points to CPI, a market expecting exactly that gasoline move would see no surprise from it.

### A comparison the current product can almost tell

Both reports below showed **+0.6% CPI** and matched the app's recorded forecast. The weighted effects reveal two different mixes. These are first reports for the named **reference months**.

| Measure | April 2026, released May 12 | September 2026, released October 14 |
| --- | ---: | ---: |
| All items, monthly | +0.6% | +0.6% |
| Core, monthly | +0.4% | +0.3% |
| Food effect | +0.068 pp | +0.006 pp |
| Energy effect | +0.273 pp | +0.377 pp |
| Core effect | +0.299 pp | +0.265 pp |
| Within core, shelter effect | +0.214 pp | +0.138 pp |
| Within energy, gasoline effect | +0.198 pp | +0.337 pp |
| PLXY after 15 minutes | −0.043% | +0.432% |
| USD higher against | 1 of 6 currencies | 6 of 6 currencies |

The largest of the three broad effects changed from core to energy. Shelter and gasoline explain parts of their parents and must stay nested. The comparison gives readers specific differences to investigate without attributing the price move to any one of them. Sources are BLS Table 6 for [April](https://www.bls.gov/news.release/archives/cpi_05122026.htm) and [September](https://www.bls.gov/news.release/archives/cpi_10142026.htm) and Plether's reconstructed minute closes. **pp** means percentage points. **bp** means basis points, with 100 bp equal to 1 pp. Monthly US changes below use the seasonally adjusted (SA) release unless flagged. CPI and PPI 12-month rates use unadjusted (NSA) data.

## What Insights already has

I inspected the [catalyst definitions](../../apps/insights/data/macro/catalysts.json), [event catalog](../../apps/insights/data/macro/events.json), [published manifest](../../apps/insights/public/macro/current.json) and its six series assets at commit `75ea5f73`. This is the checked-in publication `macro-2026-12-24-r1`, dated December 24. It contains 60 rows marked released and 10 scheduled. I checked the first reported values against dated agency and central-bank releases and recalculated the available PLXY windows from the [archived candles](../../apps/insights/data/macro/windows). This was a repository investigation, with no production changes.

| 2026 publication dates | Released rows in app | Rows with actual and context | Current timed +15m coverage | Official dates found | Detail already stored on populated rows |
| --- | ---: | ---: | ---: | ---: | --- |
| NFP | 12 | 9 | 9 | 12 | Unemployment and revised levels for two months as text. No structured wages or industries. |
| CPI | 12 | 9 | 9 | 12 | Monthly core and a 12-month headline field. One annual comparison explicitly omitted. |
| PPI | 12 | 9 | 9 | 13 | Only two have the combined goods/services field. Three mention a prior revision. |
| FOMC | 8 | 6 | 6 | 8 | Range and vote counts. Three mention the SEP without its values. |
| ECB | 8 | 6 | 6 | 8 | Main refinancing rate. Three flag projections without numbers. |
| BoJ | 8 | 6 | 0 | 8 | Vote text and three Outlook flags. Six Tokyo sessions and six separate press windows. |
| **Total** | **60** | **45** | **39** | **61** | **16 official releases have no populated counterpart.** |

All 45 populated headline values matched the official releases. All 45 **Previous** values matched the preceding release’s first figure. The nine sets of payroll revisions and unemployment rates, nine monthly core CPI readings and six Fed vote counts also aligned with the primary documents. **Seven of nine CPI results and all 18 populated central-bank decisions matched the forecasts stored in the app.** This makes composition especially useful on apparently uneventful days. These counts describe the archive. They are too small to infer durable market relationships. The companion workbook provides the 61 dated records, separate first-release components, source URLs and the price evidence where available.

- The [event header](../../apps/insights/src/macro/EventHeader.tsx) flattens secondary details into the same row as the surprise, action, revisions and overlaps. Readers get a primary source and a generic list of related measures. The secondary items' individual links are not rendered there.
- [Series comparisons](../../apps/insights/src/macro/desk/SeriesCompare.tsx) already show U-3 for NFP, core and annual CPI, same-month CPI for PPI, Fed statement and conference performance, the Fed–ECB rate gap and BoJ sessions. Details depend on exact display strings, even an “Omitted” prefix. [Pair selection](../../apps/insights/src/macro/desk/series.ts) already looks for matching results, forecasts and actions independently of returns. Keep that valuable property.
- [Currency contributions](../../apps/insights/src/macro/desk/SeriesDetail.tsx) explain **which exchange rates moved PLXY**. Economic breakdowns answer **what moved the reported statistic**. Give them separate headings and units. Keep the existing currency calculation and different-sample warning.
- The [value types](../../apps/insights/src/macro/types.ts) have an economic revision list that is empty throughout this publication. NFP and some PPI updates live in free text instead. A correction to Plether's transcription, a revision published by BLS and newly added detail need separate histories.

### How often the components tell different stories

I compared all 2026 **publication dates**, including those without a price window. Here “opposite” requires one positive and one negative number. Zero belongs to neither side. These counts describe the selected year and the information available at each release.

| What a headline-only view misses | Occurrences | How to reproduce |
| --- | ---: | --- |
| Payrolls and private employment moved in opposite directions | 2 of 12 | Compare the sign of total and private changes on Payrolls. Both were months when private jobs rose and total jobs fell. |
| The combined two-month payroll revision exceeded the new headline in size | 5 of 12 | Compare the absolute net revision with the absolute headline. This is a scale comparison, never a new measure of current jobs. |
| Energy and core CPI pulled in opposite directions | 3 of 12 | Compare the two signed **effects** from Table 6. Use the published effect even if the category rate rounds to zero. |
| Energy's effect was larger than core's in absolute terms | 5 of 12 | Compare absolute effects from the same table. Food is a third, separate component. |
| Final demand goods and services moved in opposite directions | 4 of 13 | Compare the sign of each monthly rate on PPI. Exclude months when one was unchanged. |
| Inflation-adjusted hourly earnings fell | 6 of 12 | Count monthly declines in the separately published BLS Real Earnings reports on Pay. |

### Fix the historical joins before copying older rows

The 15 empty historical entries are useful starting points. Four need date or period review. January had two PPI releases, which explains the extra record. Preserve permanent links, originally scheduled times, corrections and frozen peers. Record the actual period and publication time explicitly, and reconcile affected comparisons before enabling them.

| Catalog entry | What the official archive says | Repair to review |
| --- | --- | --- |
| `nfp-2026-02-06` | [January employment](https://www.bls.gov/news.release/archives/empsit_02112026.htm) was released February 11. | Retain schedule history and use February 11 for alignment. |
| `ppi-2026-01-14` | [January 14](https://www.bls.gov/news.release/archives/ppi_01142026.htm) covered November 2025. [January 30](https://www.bls.gov/news.release/archives/ppi_01302026.htm) covered December 2025. | Correct the reference month and add the missing release. |
| `ppi-2026-02-12` | [January PPI](https://www.bls.gov/news.release/archives/ppi_02272026.htm) was released February 27. | Verify the new time and keep the original URL resolvable. |
| `ppi-2026-03-12` | [February PPI](https://www.bls.gov/news.release/archives/ppi_03182026.htm) was released March 18. | Apply the same rule and check daylight saving time. |

The recorded forecast locks were at or before publication in all 45 cases, including the six BoJ decisions checked against official minutes of release. There is a separate gap in the supporting evidence. All 45 forecasts show later archival capture dates and null source publication times. The 39 Reuters links point to market sections and the six CME links to the general tool. Those links alone cannot reproduce a dated poll or probability distribution. A later archival capture may still document a valid earlier vintage. Retain the original dated article, provider observation or licensed evidence reference, the exact statistic and cutoff. **Treat the figures here as catalog comparisons.** Review the evidence before reusing them in new studies. Missing proof should leave any new surprise unclassified, while the actual and price remain useful.

## US payrolls

**Suggested summary for July, released August 7**

Payrolls fell 23,000. Private employers added 30,000 jobs, while government payrolls fell 53,000. Local government education accounted for about 50,000 of the decline. BLS also reduced the prior two months by a combined 103,000.

That reading is more precise than a blanket statement that hiring contracted. The [July release](https://www.bls.gov/news.release/archives/empsit_08072026.htm) reports private goods +25k, private services +5k and a private diffusion index of 51.8. The unemployment rate edged from 4.2% to 4.1% as participation went from 61.5% to 61.4% and household employment fell 87k. A lower unemployment rate can coexist with a smaller workforce. Show those household numbers in a separate block. The earnings release reported a two-cent increase to $37.62. Preserve the cents where a rounded percentage would hide it.

| Add | How to show it | Why it matters and source |
| --- | --- | --- |
| Private vs government | Start with private goods, private services and government. Show private total as a subtotal. Rank the largest job gains and losses with signed bars in thousands. | These three buckets reconcile to total payrolls. The [BLS summary table B and B-1](https://www.bls.gov/news.release/archives/empsit_08072026.htm) give detailed monthly changes. |
| Industry detail | Goods → mining and logging, construction, manufacturing. Private services → wholesale, retail, transport and warehousing, utilities, information, finance, professional and business services, private education and health, leisure and hospitality, other services. Government → federal, state and local. | Drill further into temporary help, health care, social assistance, restaurants and public education. Do not count a child twice. Preserve tenths of a thousand and show a small rounding difference when necessary. |
| Breadth and momentum | Show the official one-month private and manufacturing diffusion indexes beside three-month average payroll growth from the same release. | Diffusion counts industries growing plus half of unchanged industries, expressed as a percentage. Above 50 means more growing than shrinking. This gives small industries the same vote as large ones. Never infer the share of workers hired. |
| Revisions | For each of the two prior months show previously known → newly reported, then the signed sum of the changes. | July re-estimated May from +129k to +63k and June from +57k to +20k. The sum is −66k − 37k = −103k. The July headline remains −23k. Comparing May with its original +172k here would count an earlier revision again. |
| Pay and hours | All private employees' average hourly earnings in dollars, monthly and yearly growth, weekly hours and change, aggregate hours index. Offer production and nonsupervisory pay as a secondary row. | Pay can change with the mix of jobs. A shorter workweek can offset additional headcount. Use [summary B, B-2, B-3 and B-4](https://www.bls.gov/news.release/archives/empsit_05082026.htm) for hours, pay and aggregate activity. |
| Household survey | U-3 unemployment, U-6 underutilization, participation, employment/population, change in people employed and involuntary part-time work. | Establishments count jobs. Households count people. [Summary A, A-1, A-8 and A-15](https://www.bls.gov/news.release/archives/empsit_05082026.htm) give complementary measures. Keep the two surveys out of the same stacked total. |
| Known disruptions | Attach a dated note for strikes, weather, survey interruptions, benchmark revisions or population controls where the agency identifies an effect. | In [March](https://www.bls.gov/news.release/archives/empsit_04032026.htm) returning strikers affected physicians' offices. Label the reported effect. Avoid an invented strike-adjusted headline. |

### What the private payroll subtotal hides

In July, private services added just **5k** on net. The industry rows show **−40k** in leisure and hospitality, **−19.4k** in retail and **−14k** in financial activities alongside **+25k** in private education and health, **+18k** in professional and business services and **+11k** in information. Retail, restaurants, health care and government education deserve a direct path from the main industry rows. A reader can then distinguish weakness in customer-facing industries from a broad fall in service jobs.

| Monthly change, thousands of jobs | [March](https://www.bls.gov/news.release/archives/empsit_04032026.htm) | [July](https://www.bls.gov/news.release/archives/empsit_08072026.htm) | [November](https://www.bls.gov/news.release/archives/empsit_12042026.htm) |
| --- | ---: | ---: | ---: |
| Mining and logging | +2.0 | −2.0 | 0.0 |
| Construction | +26.0 | +22.0 | +8.0 |
| Manufacturing | +15.0 | +5.0 | +13.0 |
| Wholesale trade | +3.3 | +4.7 | −2.4 |
| Retail trade | +9.7 | −19.4 | −5.7 |
| Transportation and warehousing | +21.0 | +9.7 | −12.6 |
| Utilities | −1.2 | +0.7 | −0.4 |
| Information | −3.0 | +11.0 | +1.0 |
| Financial activities | −15.0 | −14.0 | −5.0 |
| Professional and business services | +2.0 | +18.0 | +17.0 |
| Private education and health services | +91.0 | +25.0 | +24.0 |
| Leisure and hospitality | +44.0 | −40.0 | −31.0 |
| Other services | −9.0 | +9.0 | 0.0 |
| Government | −8.0 | −53.0 | −12.0 |
| **Reported total** | **+178** | **−23** | **−6** |

Each column is the first estimate in that month's release. The 14 lines use BLS summary B and table B-1. Small differences from the total reflect rounding of published series. In March, health care accounted for 76.4k within the broader 91k education and health gain. BLS attributed an increase of roughly 35k at physicians' offices to staff returning from a strike. A dated explanation belongs next to the affected industry.

**Let readers expand the government line.** In [July, Table B-1](https://www.bls.gov/news.release/archives/empsit_08072026.htm), local government payrolls fell 57k, with education down 49.6k and the remaining local jobs down 7.8k. In the [next release](https://www.bls.gov/news.release/archives/empsit_09042026.htm), local education added 41.9k. That is a useful follow-up for August. The reversal was not known on July's publication day. Keep each release's estimates intact and avoid summing different vintages for a trend. The workbook separates state and local education from other government jobs.

**A second test case.** [November, released December 4](https://www.bls.gov/news.release/archives/empsit_12042026.htm), showed −6k total, +6k private, −12k government, +21k goods and −15k private services. The private diffusion index was 56.8. The two revisions totaled −78k. The technical note puts the approximate 90% sampling interval for a monthly payroll change on the order of ±122k. A small negative estimate merits cautious wording. Percentage shares of a near-zero net total are especially misleading. Prefer signed counts.

## US CPI

**Suggested summary for November, released December 10**

Consumer prices fell 0.1% as cheaper gasoline took 0.347 percentage points off the index. Core prices rose 0.2%. Shelter alone added 0.144 points.

The [November report, Tables 1, 6 and 7](https://www.bls.gov/news.release/archives/cpi_12102026.htm) is a strong reason to use **effects**. Gasoline fell 8.6% in its own category. Energy's overall effect was −0.347 pp, food added 0.070 pp and core added 0.193 pp. The sum of the three displayed effects is −0.084 pp, consistent with the rounded monthly headline of −0.1%. Adding gasoline again would double-count it. In the [March report](https://www.bls.gov/news.release/archives/cpi_04102026.htm), gasoline went the other way, up 21.2% with a +0.644 pp effect on a +0.9% headline.

| Depth | Show | Reading and calculation |
| --- | --- | --- |
| First screen | Headline and core month over month, 12-month rates, food / energy / core signed effects in pp. Surface the largest positive and negative when both exist. | Give each bar a zero line and a printed value. When all three are positive, say which added most. A fall in an inflation rate can still mean prices rose. |
| One level down | Food at home and away. Gasoline, fuel oil, electricity and utility gas. Core goods and services less energy services. | Show prior relative importance, own monthly % change and official all-items effect side by side. Give the weight date. A large price move in a small category may have little impact. |
| Within core | New and used vehicles, apparel and medical goods. Shelter → primary rent, owners’ equivalent rent and lodging. Non-shelter examples include motor insurance, airfares and medical services. | Separate household rents from the rental value of owner-occupied homes. Do not equate either to current house prices or asking rents. Group the work by the BLS item hierarchy. |
| Trend | Same-vintage 3- and 6-month annualized core and headline. Show recent monthly bars and last year's month dropping out of the annual comparison. | Use full-precision index levels where possible. Annualized change is `100 × [(I_t / I_(t−n))^(12/n) − 1]`. For the annual comparison use NSA levels on both sides. Suppress unsupported comparisons across missing observations. |
| Breadth | Optionally count rising, flat and falling categories in a named, fixed set of mutually exclusive series. Show coverage, adjustment and missing entries. | A simple category count is unweighted. A weight-based version needs full coverage or an explicit denominator. Use the eight major groups below. The 13 rows in the separate CPI detail view overlap. |

Use [BLS's effects methodology](https://www.bls.gov/cpi/factsheets/contributions-effects.htm). The official **effect** is in percentage points of the total change. BLS uses **contribution** for a share of the change, a fragile quantity near zero. Store the actual Table 6 effects at three decimals. Multiplying last month's weight by a rounded published rate can produce a different number. Independent seasonal adjustment and rounding can also make children differ from their parent. Show the reported parent and a transparent reconciliation note. Never force equality by rescaling.

### A second CPI view by household spending category

Offer a switch between **Food / energy / core** and **Spending categories**. Each classifies the same basket differently. The eight [BLS major expenditure groups](https://www.bls.gov/cpi/additional-resources/cpi-item-aggregation.htm) give a reader a familiar sector view and a defensible denominator for a basic breadth count. The clearest case is November. **Five groups rose, two fell and one was flat**, yet overall CPI fell. Transportation had the largest negative effect. Housing was the strongest offset.

| November 2026 group | Prior relative importance | Monthly rate | Effect on all items |
| --- | ---: | ---: | ---: |
| Housing | 44.006% | +0.4% | +0.169 pp |
| Transportation | 17.273% | −2.1% | −0.356 pp |
| Food and beverages | 14.297% | +0.5% | +0.069 pp |
| Medical care | 8.202% | 0.0% | −0.003 pp |
| Education and communication | 5.788% | +0.4% | +0.021 pp |
| Recreation | 5.083% | +0.1% | +0.005 pp |
| Other goods and services | 2.895% | +0.5% | +0.014 pp |
| Apparel | 2.456% | −0.1% | −0.002 pp |

Source is [November CPI, Table 6](https://www.bls.gov/news.release/archives/cpi_12102026.htm). Rank by the size of the effect, with separate signs. The count uses the displayed one-decimal category rates. Medical care illustrates why the two measures need independent fields. Its rate rounds to 0.0%, while its effect is −0.003 pp. An unweighted group count says nothing about the share of household spending affected. The sum of the eight rounded effects is −0.083 pp. The two views differ by just 0.001 pp at published precision.

For the matched [April](https://www.bls.gov/news.release/archives/cpi_05122026.htm) and [September](https://www.bls.gov/news.release/archives/cpi_10142026.htm) reports, housing's effect fell from +0.308 to +0.160 pp while transportation's rose from +0.228 to +0.419 pp. Both had the same headline. The default screen can say **“Housing led in April. Transportation led in September.”** The workbook includes all 96 group observations with their weights, rates and effects.

Do not stack housing with shelter, transportation with gasoline, or the eight categories with food, energy and core. The first two pairs are parent and child. The final pair represents two alternative classifications of the entire basket. Food and beverages includes items outside the narrower food index.

**Annual and seasonal gaps.** [October 2026](https://www.bls.gov/news.release/archives/cpi_11102026.htm) had a monthly comparison but lacked the standard 12-month CPI comparison because of missing October 2025 observations. A short “October 2025 unavailable” is enough, with a reason on expansion. Never substitute zero or a 13-month rate. Freeze the original SA readings when annual seasonal factors update. A later series for trend analysis gets its own vintage. See the [BLS technical note](https://www.bls.gov/news.release/archives/cpi_12102026.htm).

**Optional specialist view.** Name any exclusion exactly, such as “services less rent of shelter” with its official series definition, and list whether energy services remain. Avoid a generic “supercore” chip. An ex-shelter all-items index, a core services index and core PCE services excluding housing answer different questions. Do not derive a rate by subtracting two percentage changes. Add secondary forecasts for core monthly CPI first, provided the pre-release record is verifiable.

## US PPI

**Suggested summary for November, released December 15**

Final demand prices fell 0.1%. Goods fell 1.4% while services rose 0.5%. Excluding food, energy and trade services, prices rose 0.4%. October's increase was revised from 0.3% to 0.1%.

In the app, “Hotter” here means the decline was smaller than the stored forecast of −0.2%. Show “−0.1% monthly · 0.1 pp above forecast” so readers can understand both directions. The [November report](https://www.bls.gov/news.release/archives/ppi_12152026.htm) includes a useful contrast within fuel. Gasoline prices fell 15.6%, while margins for retailing fuels and lubricants rose 27.4%. Trade indexes track the distributor's selling price less acquisition cost. This is different from the fuel price a driver pays.

| Layer | Add to the report | Interpretation |
| --- | --- | --- |
| Final demand | Headline monthly and annual, two specifically named exclusions, prior value as known and as revised. | In [April](https://www.bls.gov/news.release/archives/ppi_05132026.htm), headline was +1.4%, excluding foods and energy +1.0%, and excluding foods, energy and trade services +0.6%. A generic “core” would obscure 0.4 pp. |
| Goods | Food, energy and goods less food and energy. Expand to gasoline, diesel, electricity, food products, machinery and other examples named by BLS. | Distinguish a commodity shock from changes across a wider set of products. Keep food and energy visible even if the default trend excludes them. |
| Services | Trade margins, transportation and warehousing, other services. Include wholesale and retail detail and the largest BLS-identified drivers. | In November, those three branches rose 0.8%, 0.9% and 0.3%. In April, services rose less than goods, yet BLS attributed nearly 60% of the headline increase to services. |
| Construction and inputs | Show final demand construction alongside goods and services. Put processed, unprocessed and services for intermediate demand in a separate expandable panel. | Goods and services alone omit a final-demand branch. Intermediate demand describes earlier transactions and cannot be stacked into the final-demand number. |
| Services relevant to PCE | A small watchlist of hospital inpatient and outpatient care, physician services and passenger air. Offer portfolio management as a separate flagged series. | Some PPI series inform BEA estimates. Coverage, adjustment, weights, timing and source substitutions differ. Preserve per-row SA/NSA flags, including unadjusted portfolio management. |
| Revision history | Show earlier publication → value now printed for each changing period, with the most recent revision next to the headline. | In all nine populated PPI events the previous month changed. For example, [May first printed at +1.1%](https://www.bls.gov/news.release/archives/ppi_06112026.htm) and [in July's release was +0.6%](https://www.bls.gov/news.release/archives/ppi_07152026.htm), a −0.5 pp revision. |

Use BLS Tables A, 1 and 2, the release narrative and the [revision notes](https://www.bls.gov/news.release/archives/ppi_12152026.htm) for the rolling months subject to update. Treat category changes as **rates**. Only display weighted shares if the source attributes them explicitly or a separately validated decomposition exists. Do not add services and goods rates, or convert selected PPI changes into a predicted CPI or core PCE number. The [BEA NIPA Handbook, chapter 5](https://www.bea.gov/resources/methodologies/nipa-handbook/pdf/chapter-05.pdf) describes the price sources used for consumer expenditures by category.

**Fix the comparison clock.** The app's same-reference-month CPI comparison is useful retrospectively. [August PPI](https://www.bls.gov/news.release/archives/ppi_09102026.htm) was published on September 10, one day **before** [August CPI](https://www.bls.gov/news.release/archives/cpi_09112026.htm). In the release-time view show “August CPI due tomorrow” and the latest CPI actually available. In retrospective mode allow the later number with its publication date. Keep the two measures' product scope and price concepts visible.

## Federal Reserve

**Suggested summary for April 29**

The Fed kept its target range at 3.50–3.75%. Of four dissenters, one wanted a rate cut. Three supported leaving rates where they were and disagreed with the guidance about easing.

That [8–4 vote](https://www.federalreserve.gov/newsevents/pressreleases/monetary20260429a.htm) shows how a count alone can mislead. Compare three consecutive holds at the same range, all matching the stored expectation. PLXY data in this table are reconstructed. They describe the sequence of moves.

| Decision | New information beyond the hold | PLXY to +15m | +30m to +90m | Net to +90m |
| --- | --- | ---: | ---: | ---: |
| [April 29](https://www.federalreserve.gov/newsevents/pressreleases/monetary20260429a.htm) | Split over both the rate and the wording | +0.112% | +0.015% | +0.108% |
| [June 17](https://www.federalreserve.gov/newsevents/pressreleases/monetary20260617a.htm) | The statement recorded 12–0. Rate projections rose. | +0.374% | +0.408% | +0.758% |
| [July 29](https://www.federalreserve.gov/newsevents/pressreleases/monetary20260729a.htm) | Three dissenters preferred a 25 bp increase | −0.250% | −0.220% | −0.428% |

**Add four views in publication order.**

1. **Decision.** Show the old and new ranges, change in bp, upper bound vs the locked expectation and time it takes effect. Keep the app's upper-bound comparison. If rights permit, show the full pre-decision probability distribution and timestamp. A narrow plurality for a hold differs from near certainty. Use the most likely target range for the classification. A probability-weighted average is a separate quantity. [CME's methodology](https://www.cmegroup.com/articles/2023/understanding-the-cme-group-fedwatch-tool-methodology.html) describes its futures-based probabilities.
2. **Vote and language.** Group named dissents by desired change or specific wording. Highlight a short, reviewed change in descriptions of labor, inflation, risk balance or conditions for the next move. Link to both statements. Separate policy votes from operational votes by the Board. On [December 9](https://www.federalreserve.gov/newsevents/pressreleases/monetary20261209a.htm), a 25 bp hike brought the target to 4.00–4.25%. The [implementation note](https://www.federalreserve.gov/newsevents/pressreleases/monetary20261209a1.htm) gives 4.15% interest on reserves, 4.25% standing repo and 4.00% overnight reverse repo. The December statement records a 12–0 FOMC vote. A useful import test is the June template change. [April's statement](https://www.federalreserve.gov/newsevents/pressreleases/monetary20260429a.htm) names voters near the end. [June](https://www.federalreserve.gov/newsevents/pressreleases/monetary20260617a.htm) and subsequent statements give the tally in their opening line. Read both formats and retain separate fields for the FOMC and Board votes.
3. **Projections.** On Summary of Economic Projections (SEP) dates, compare the same years against the last SEP. Show the median, change, distribution, central tendency and range for rates, real GDP, unemployment, PCE and core PCE where available. In [March](https://www.federalreserve.gov/monetarypolicy/fomcprojtabl20260318.htm) → [June](https://www.federalreserve.gov/monetarypolicy/fomcprojtabl20260617.htm), the rounded 2026 year-end rate midpoint median went 3.4% → 3.8%, the 2027 median 3.1% → 3.6% and 2026 core PCE 2.7% → 3.3%. In [September](https://www.federalreserve.gov/monetarypolicy/fomcprojtabl20260916.htm) → [December](https://www.federalreserve.gov/monetarypolicy/fomcprojtabl20261209.htm), the 2027 median moved 4.1% → 4.6%. December's 18 dots for 2027 split 9 at 4.625%, 8 at 4.875% and 1 at 3.625%. Show dots at their actual levels. Avoid inferring a precise number of moves from rounded medians. Participants include nonvoters, and these are individual judgments. GDP and inflation are Q4-over-Q4, unemployment a Q4 average, rates year-end midpoints. See the [Fed guide](https://www.federalreserve.gov/monetarypolicy/guide-to-the-summary-of-economic-projections.htm).
4. **Operations and Q&A.** Surface changes to balance-sheet runoff, purchases, reinvestment, rates on facilities or implementation dates only when material. Keep statement, intervening 15 minutes and conference separate. Attach reviewed topics to verified question times. Without reliable audio timing use a session-level note. On December 9 the observed basket moved +0.423% by +15m, −0.322% during +30m to +90m and finished +0.025% from baseline. This is a fade under [Plether's 0.05% rule](../../apps/insights/src/macro/math.ts). The segments have different starting prices.

Use the [Fed meeting calendar](https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm) to distinguish new projections from a carry-forward. If no SEP is scheduled, say when the last one appeared. Add subsequent minutes as dated follow-up material.

## European Central Bank

**Suggested summary for December 17**

The ECB raised its deposit rate 25 bp to 2.75%, effective December 23. Staff raised next year's inflation projection from 2.5% to 3.1%. The growth projection stayed at 1.4%.

| 2027 staff projection, annual average | [September 10](https://www.ecb.europa.eu/press/pr/date/2026/html/ecb.mp260910~314e508016.en.html) | [December 17](https://www.ecb.europa.eu/press/pr/date/2026/html/ecb.mp261217~97b834c192.en.html) | Change |
| --- | ---: | ---: | ---: |
| Headline HICP | 2.5% | 3.1% | +0.6 pp |
| HICP excluding energy and food | 2.6% | 2.8% | +0.2 pp |
| Real GDP growth | 1.4% | 1.4% | 0.0 pp |

**What to add**

- **Rate structure.** Keep deposit facility rate as the headline. Show main refinancing and marginal lending rates alongside it, 2.90% and 3.15% in December. Record announcement and effective dates. The Fed upper bound minus ECB deposit rate was 150 bp on the two latest announced settings after that decision. Label both instruments and the sign. Do not mix a new announcement with yesterday's effective rate.
- **Staff outlook.** Show changes to headline and underlying inflation and GDP with matched years, forecasts vs the 2% objective, key energy and exchange-rate assumptions, and an explanation of the risk scenarios when supplied. HICP is the harmonised consumer price index. These are staff projections, distinct from a Governing Council rate path. An annual euro-area HICP forecast cannot be compared directly to a Fed Q4 PCE forecast.
- **Transmission and wages.** Summarize evidence on wages, productivity, margins, services prices, bank lending rates and credit growth. The [December Q&A](https://www.ecb.europa.eu/press/press_conference/monetary-policy-statement/2026/html/ecb.is261217~6ec8abb070.en.html) discussed a 2.7% negotiated wage tracker reading for 2026 and 2027, subject to future agreements. Identify the tracker vintage and the outstanding coverage instead of presenting it as final realized pay.
- **Other actions and deliberations.** Flag changes to APP and PEPP portfolio runoff, refinancing terms and the Transmission Protection Instrument. Use “unanimous”, “broad support” or a specific alternative only where the President or a dated publication supports it. Leave absent vote counts blank. Publish the [account of the meeting](https://www.ecb.europa.eu/press/accounts/html/index.en.html) on its own later date.
- **Reaction timeline.** Pair EUR's signed contribution to PLXY with the other five currencies and the complete basket. Show the statement, intervening releases and press conference. Dollar news can matter even if the selected catalyst is European.

### Why timing can change the reading

On [September 10](https://www.ecb.europa.eu/press/pr/date/2026/html/ecb.mp260910~314e508016.en.html), the ECB decision was at 12:15 UTC. [US PPI](https://www.bls.gov/news.release/archives/ppi_09102026.htm) followed at 12:30 and the conference began at 12:45. The +15m endpoint uses the minute **ending** at 12:30. It precedes the first US PPI minute.

| September 10 interval | Reconstructed PLXY | What the label should say |
| --- | ---: | --- |
| Decision to +15m | −0.0263% | Initial window ended immediately before PPI |
| +15m to +30m | +0.1511% | US PPI released at the start of this interval |
| +30m to +90m | −0.1211% | ECB press conference interval |
| Decision to +90m | +0.0035% | Little net movement despite the intraday swings |

The [US PPI release 15 minutes after the June decision](https://www.bls.gov/news.release/archives/ppi_06112026.htm) is another example. The archive already flags both pairs. Add timestamps to place the flags on the chart. The [BEA calendar](https://www.bea.gov/news/schedule/full) also puts US GDP and personal income and outlays at +15m on [April 30](https://www.ecb.europa.eu/press/pr/date/2026/html/ecb.mp260430~81b7179e6f.en.html), outside the app's six catalysts. On [October 29](https://www.ecb.europa.eu/press/pr/date/2026/html/ecb.mp261029~9a493adf17.en.html) the US releases were 45 minutes **before** the ECB, during the transatlantic daylight-saving gap. Show earlier context separately from an overlap. Compute offsets from verified instants in native time zones for each date.

## Bank of Japan

**Suggested summary for October 30**

The board held the overnight call rate around 1.25% by 8–1. One member preferred 1.50%. In a separate unanimous decision, the bank increased the planned pace of ETF sales from about ¥330 billion to ¥860 billion annually at book value, starting in January 2027.

The [October decision](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k261030a.pdf) would otherwise look like a routine hold. These are separate decisions with different vote counts, units and effective dates. A similar split matters for [April's 6–3 hold](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260428a.pdf) at 0.75%, when three members wanted 1.00%, and [June's 7–1 hike](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260616a.pdf), when one preferred a hold and the Governor was absent.

1. **Decision time.** Retain “time unconfirmed” ahead of the event. After release, read the official publication time in the decision PDF's final reference section. Capture date, JST, UTC, page, precision and confirmation time. A meeting end time or the time a document was downloaded is a different field.
2. **Rate and alternatives.** Show the operating target, move in bp, vote and each alternative. Include any separate changes to interest on current accounts or facility terms. Distinguish an absence from a dissent.
3. **Balance sheet.** Separate the monthly JGB purchase level, planned quarterly change, next review and any flexibility from ETF or J-REIT disposal rates. The [June bond plan](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260616d.pdf) describes reductions of about ¥200 billion per quarter in the monthly purchase amount through January–March 2027, then about ¥2 trillion per month from April 2027. Show both unit and time base.
4. **Outlook.** Use Japan's fiscal years, beginning in April. Compare the medians of Policy Board members' forecasts and published ranges. From [July](https://www.boj.or.jp/en/mopo/outlook/gor2607b.pdf) to [October](https://www.boj.or.jp/en/mopo/outlook/gor2610b.pdf), FY2027 CPI excluding fresh food went 2.4% → 2.6%, CPI excluding fresh food and energy 2.6% → 2.7%, real GDP 0.8% → 0.7%. Show wages, services inflation, consumption, currency pass-through and price risks only when the text supports them. Japan's exclusion of fresh food differs from the US exclusion of food and energy.
5. **Communication.** Keep the initial Bank's View, later full Outlook, Summary of Opinions and minutes distinct, per the [BoJ calendar](https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm). Display a verified conference speaker and start time. [June's conference record](https://www.boj.or.jp/about/press/kaiken_2026/kk260617a.pdf) identifies Deputy Governor Uchida and 15:30 JST. Avoid hard-coding the Governor as speaker.

### Six recoverable decision windows

The six populated BoJ records have no effective release minute in the app. Each has 03:00 UTC on the first-actual field, which differs from all six official times. Keep the existing 02:30–04:30 UTC Tokyo window. A separate **decision replay** is feasible with the checked-in minute candles. I used the publication times on the cited pages and ran the existing relative-window calculator. The following +15m and +60m results are research reconstructions, pending a versioned app backfill.

| Official decision / page | JST | UTC | +15m | +60m | Tokyo session | Separate conference +60m |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| [April 28, p. 2](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260428a.pdf) | 12:04 | 03:04 | −0.0597% | −0.0670% | −0.0608% | +0.0679% |
| [June 16, p. 6](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260616a.pdf) | 12:19 | 03:19 | +0.0025% | +0.0588% | +0.0857% | −0.0900% |
| [July 31, p. 2](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260731a.pdf) | 12:11 | 03:11 | +0.0498% | +0.0012% | +0.0365% | +0.0584% |
| [September 18, p. 6](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k260918a.pdf) | 11:54 | 02:54 | +0.0464% | +0.0178% | −0.0021% | +0.0425% |
| [October 30, p. 3](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k261030a.pdf) | 12:02 | 03:02 | −0.0464% | +0.0194% | +0.0147% | −0.0234% |
| [December 18, p. 6](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/k261218a.pdf) | 11:53 | 02:53 | +0.0112% | +0.0276% | +0.0351% | +0.1389% |

In September and October even the signs of the session and the first 15 minutes differ. Both differences are small. The important point is which question the interval answers. Each session contains all 76 complete buckets in `[T−16m, T+60m)`. Only two sessions cover the full 106 buckets through +90m. Start with **+15m and +60m** per the [active configuration](../../apps/insights/data/macro/catalysts.json). Require additional verified candles if the design later adopts 90 minutes. Keep the separately timed 06:30 UTC conference on its own baseline. A confirmed timestamp after the fact must never imply that the minute was knowable beforehand.

## Bring related releases together

**A particularly useful bridge is purchasing power.** Match employment and CPI by reference month, then add the [BLS Real Earnings release](https://www.bls.gov/bls/news-release/realer.htm) at its own publication time. All 12 Real Earnings reports checked here were published at 08:30 ET alongside CPI. Only the December CPI entry in the app has this explicit note. Because real pay uses both employment and price data, flag it as a related publication. Treat an independent release such as US PPI during an ECB meeting as a separate kind of overlap. Excluding every CPI observation for having a companion would make the comparison unusable.

| Reference month | Pay reported on jobs day | CPI reported later | Real hourly pay | Real weekly pay |
| --- | ---: | ---: | ---: | ---: |
| March | [April 3](https://www.bls.gov/news.release/archives/empsit_04032026.htm) · +0.2% | [April 10](https://www.bls.gov/news.release/archives/cpi_04102026.htm) · +0.9% | [−0.6%](https://www.bls.gov/news.release/archives/realer_04102026.htm) | −0.9% |
| June | [July 2](https://www.bls.gov/news.release/archives/empsit_07022026.htm) · +0.3% | [July 14](https://www.bls.gov/news.release/archives/cpi_07142026.htm) · −0.4% | [+0.8%](https://www.bls.gov/news.release/archives/realer_07142026.htm) | +0.8% |
| November | [December 4](https://www.bls.gov/news.release/archives/empsit_12042026.htm) · +0.2% | [December 10](https://www.bls.gov/news.release/archives/cpi_12102026.htm) · −0.1% | [+0.3%](https://www.bls.gov/news.release/archives/realer_12102026.htm) | +0.3% |

All columns show monthly SA rates. The pay columns cover all employees on private nonfarm payrolls. The weekly measure also reflects hours. Use published real earnings, since subtracting rounded headline rates can miss the official result. November's monthly improvement coexisted with a **0.7% year-on-year fall** in real hourly pay. The production and nonsupervisory series uses a different deflator, CPI-W. Show it as a labeled alternative.

**Two optional inflation checks.** Once published, the [Cleveland Fed's median and 16% trimmed-mean CPI](https://www.clevelandfed.org/indicators-and-data/median-cpi) help test whether the center of the price-change distribution moved with the headline. The [Atlanta Fed's sticky and flexible measures](https://www.atlantafed.org/research-and-data/data/sticky-price-cpi/explainer) group prices by how often they change. Only compare matching horizons and units. Attach their own as-of dates and never backdate them to 08:30.

**Expansion order after the six catalysts.** Consider Personal Income and Outlays first. It would close the loop between the CPI and PPI detail and realized PCE inflation, with a different scope and weights. Then consider the Employment Cost Index for compensation and claims for weekly labor context. Start with timestamped markers and links. Admit a new full catalyst only when the headline definition, expectation source, schedule exceptions, archival snapshots and usable price windows are ready.

## Where the detail belongs in Insights

The goal is that someone checking a live print can read the essentials in seconds, while someone comparing two releases can verify each number. Keep the date, reference period, headline, surprise and chart easy to find.

| Existing surface | Proposed behavior |
| --- | --- |
| [Events and series](../../apps/insights/src/pages/MacroSeriesPage.tsx) | Keep the rows compact. Add one useful fact, such as “Private +30k · government −53k”, and a link to the breakdown. Never repeat the entire data table in the list. |
| [Release page](../../apps/insights/src/pages/MacroEventPage.tsx) | Put one sentence and up to four companion figures beneath the headline. Place the full table behind “Show breakdown”, with “Compare previous” and “Source table”. Preserve the live chart's position during updates. |
| [Compare releases](../../apps/insights/src/macro/desk/SeriesCompare.tsx) | Add the same rows and units for both dates, matched to a stable measure ID. Show the difference only when definitions align. Use the same axis scale on both sides. A useful preset is “Same headline, different mix”. |
| [Chart](../../apps/insights/src/macro/ReactionChart.tsx) | Add dated markers for simultaneous or subsequent news, each with offset and source. Mark all fields from a single release at the same instant unless timing evidence supports separate points. |
| [Related currency breakdown](../../apps/insights/src/macro/desk/SeriesDetail.tsx) | Label the sections “Inside the release” and “Inside PLXY”. Use jobs, percentage points or rate changes in the first, signed currency impacts and USD breadth in the second. Preserve the different-sample caveat. |
| [Methodology](../../apps/insights/src/pages/MacroMethodologyPage.tsx) and exports | Explain horizons, weights, seasonal adjustment, missing history and revisions. Include measure ID, vintage, units, source URL and formula version in downloads. Shared summaries should carry the reference period, price quality and any material overlap. |

### How the report should unfold

1. **Before release.** Show the previous report as it was known, what to watch and each documented forecast. Example for NFP, “Watch private hiring, pay and revisions.” For an upcoming BoJ decision give the date and session without a countdown to a guessed minute.
2. **At release.** Publish a verified actual immediately. Preserve the forecast lock and previous value. If only some tables are ready, show “Industry detail pending” with the last update time. An absent detail must never block the headline or appear as zero.
3. **Once verified.** Order the explanation by a deterministic rule. On payrolls lead with opposing private/government signs, otherwise the two largest disjoint industries. On CPI use the largest broad positive and negative effects, followed by one nested example. On PPI show the goods/services split and revision. On decisions lead with a material additional action, a documented split or a same-year projection revision. If none exists, say what was unchanged. Keep one main point per sentence.
4. **Later.** Offer “At release” and “Later updates” with dates. Minutes, revised data or a related print that arrived later must never leak into an earlier replay. If an earlier source is newly recovered, distinguish what the agency had published from what Plether had actually shown.

**Mobile and accessibility.** Use a two-column summary, then disclosure rows, keyboard controls and a readable table alternative. Start diverging bars at zero, display signs and units as text, and keep positive and negative policy signals neutral in tone. Preserve the product's color conventions for long and short exposure. Avoid a wall of status badges, sideways scrolling for the main figures, or color as the only cue. Show the reason for an unavailable figure on focus or expansion. In live mode announce the verified change once.

**Examples for Compare releases.** Match a pair on headline and forecast first, then compare the largest effects, revision direction or decision details. Let a user filter for “private and total payrolls moved in opposite directions”, “energy offset core”, “PPI goods and services opposed”, “same rate, changed guidance”, “new forecasts” or “other news in window”. Define each filter in terms of values known at the time. Never pick pairs for how differently PLXY moved. Keep individual examples visible with the sample count. Follow the [existing small-sample rules](../../apps/insights/src/pages/MacroMethodologyPage.tsx) for historical reactions, with five comparable observations for medians and six complete paths for bands. Even then results are descriptive.

### Evidence and implementation

Use dated BLS archive tables and dated decision documents as the source for first reports. Reserve continuously updated time series for an explicitly later-vintage view. At present all 18 populated central-bank actuals link to archive or calendar pages. Give each a direct decision URL and each detailed number a table, paragraph or PDF page. The workbook supplies those dated starting points.

**Suggested storage.** Put a versioned economic detail file beside the event and reference it by slug and content revision, following the [currency archive pattern](../../apps/insights/README.md#macro-category-data). Keep facts independent of price-window revisions. Send only the key fields in the series summary and fetch the complete tree on demand. A typed inline block would also work if bundle sizes stay small. Retain the old text list as a fallback during migration.

| Required data | Example or rule |
| --- | --- |
| Stable identity and hierarchy | `cpi.energy.gasoline` under `cpi.energy`, role `child`, measure `effect_on_all_items`. Distinguish partitions, subtotals, alternative exclusions, related survey rows and projections. |
| Reference and measurement | Period, frequency, population, unit, SA/NSA flag, comparison basis, price concept and horizon. Store fiscal or calendar year for projections. |
| Value and precision | Integer `−347`, scale 3, unit pp for November gasoline's effect. Its own rate is `−86`, scale 1, unit %. A policy rate of 4.25% is 425 bp. Never reuse the headline scale for all children. |
| Vintage and history | First report, prior as known, revised value, period being revised, reporting release and source. Separate agency revisions, editorial corrections and supplemental context. |
| Provenance and time | Agency, exact URL, table/row or PDF page, original publication time or known precision, capture time, verification time, Plether visibility time, revision and source digest. No fabricated exact time. |
| Forecast or derived value | Independent forecast ID, statistic, provider, timestamp, lock, rights status and original evidence. For calculations retain inputs and formula version. Preserve precision until display. |
| Missing state | Distinguish pending verification, omitted by agency, unavailable history, inapplicable and superseded. Never parse state from English copy. |
| Policy and co-events | Decision instrument, operating/effective dates, proposals and vote counts by action, projection vintage, other event time, relationship, affected interval and source. |

**Ingestion path**

- Start with a human-verified import of the archived examples. For BLS read labeled rows and headers plus footnotes, check the release date and period, and store the original snapshot reference. Fail closed on renamed rows, ambiguous headers or unexpected units. For banks use a reviewer for vote language, alternatives and guidance changes, with a link back to each paragraph. A text summary should be generated only from verified data.
- Extend [types](../../apps/insights/src/macro/types.ts), [validation](../../apps/insights/src/macro/validation.ts), [series context](../../apps/insights/src/macro/seriesContext.ts) and the [builder](../../apps/insights/src/macro/builder.ts). Enforce approved HTTPS sources alongside unit, period, date, missing-state and parent checks. Remove dependence on exact display strings in comparisons. Version the data schema and retain compatibility with existing snapshots.
- Support **publishing detail without changing the actual**. The [current publisher](../../apps/insights/scripts/publish-macro-actual.mjs) expects an integer for each actual update and requires a correction reason for replacing a verified actual. A new detail operation should advance the content revision while preserving the original actual, verification and forecast lock. Retain stale-write checks, rollback, immutable snapshots and frozen comparison sets. Validate that a late editor cannot overwrite a newer live result.
- Add a separate, reviewed time-confirmation operation for BoJ. Derive a timed window from the preserved session, rebase offsets and validate continuity. Keep the original day-only snapshot and original peers resolvable. Do not silently include the new timed history in older cohorts, risk statistics or share cards.
- Treat a forecast for unemployment, pay, core CPI or another component as a separate input. Verify the same definition, period, adjustment, cutoff and precision. Distinguish survey median, futures-implied probabilities and a model-implied rate. A single OIS rate cannot identify a modal outcome without assumptions. Show the release's **own rate**, **effect on the total**, and **difference from its own forecast** in separate fields. With no valid forecast, omit the last field.

### What can be checked automatically

| Test | Expected outcome |
| --- | --- |
| July payrolls | Goods +25k and services +5k give private +30k. Government −53k brings total to −23k. Revisions sum to −103k separately. All 12 reports reconcile at this level. |
| CPI effects | For November the three effects sum to −0.084 pp. Do not add shelter or gasoline again. All 12 sums are within 0.051 pp of their rounded headlines in this sample. Review abnormal differences instead of overwriting official data. |
| Missing or zero | October's annual comparisons have an explicit omission reason. A legitimate 0.0% remains visible. In the [December 2025 release](https://www.bls.gov/news.release/archives/cpi_01132026.htm) unavailable monthly vehicle insurance and its available weighted effect are independent fields. |
| PPI revisions and dates | Two January releases stay distinct. May +1.1% → +0.6% is attached to the June data report released in July. August CPI is unavailable in the September 10 release-time view. |
| Policy distinctions | April FOMC dissents split by reason. An implementation vote never supplies a policy tally. A non-projection meeting may show a prior forecast with its original date. Fed midpoints and upper bounds cannot share a subtraction. |
| Time boundaries | The September ECB +15m endpoint excludes the first PPI candle. April and October BEA markers have opposite offset signs. All six timed BoJ trials support +60m. A missing candle suppresses the affected horizon. |
| Compatibility | Legacy views still load. Re-publishing identical details is idempotent. Stale writes fail. A context-only revision cannot change first actual, surprise, PLXY or a frozen peer. |

**How the market numbers were checked.** I verified the built archive with `npm run macro:check -- --verify-built` in `apps/insights` and independently compared the return from the stored closes to the [window calculator](../../apps/insights/src/macro/math.ts). For minute-aligned time T, D(0) is the displayed close of the minute just before T. D(k) is the close of the minute starting at T + (k−1) minutes. Displayed close equals the window cap less the stored raw close, in the same integer units. Return is `100 × (D(b) / D(a) − 1)`. The Tokyo session uses first and last session closes. Press windows and intervening returns reset their denominators. Do not sum rounded returns. Retain observed, sampled and reconstructed quality labels and never mix intraminute extremes with sampled closes. These calculations are historical price observations, with no causal or execution claim.

## Prioritized backlog

These priorities reflect the examples and observed gaps. They are product judgments, without user analytics or delivery estimates. **P0** protects the record. **P1** is the first visible release. **P2** completes the six-catalyst treatment and links reports. **P3** adds historical research and licensed data. Relative scope **S** is a bounded content or mapping task, **M** spans data and presentation or publishing, **L** requires new history or an external data relationship.

| Priority | Area | Improvement | Scope | Test for completion |
| --- | --- | --- | :---: | --- |
| P0 | All | **Make each fact traceable.** Store source, period, unit, adjustment, vintage and missing reason. Replace generic actual links with dated releases. | M | One dated source per displayed fact. No label parsing. |
| P0 | Archive | **Repair four historical joins.** Preserve old slugs, fix dates and periods and add the second January PPI release. | S | 61 releases map to unique records by catalyst, date and period. |
| P0 | All | **Protect release-time evidence.** Audit forecast proof and keep later facts, revisions and market commentary out of earlier views. | M | Missing evidence leaves new surprises unclassified. |
| P0 | All | **Publish detail independently.** Separate supplementary context, agency revisions and editorial corrections. Test stale writes, replay and rollback. | M | A detail update preserves actual, forecast, prices and frozen peers. |
| P1 | NFP | **Explain hiring and revisions.** Show private, government, pay, hours, unemployment and both revisions. Expand industries and diffusion. | M | July and November reconcile. The household survey stays separate. |
| P1 | CPI | **Show weighted price effects.** Use Table 6 for signed food, energy and core bars. Add shelter, gasoline and a same-headline comparison. | M | The April and September mix is visible. No parent is counted twice. |
| P1 | BoJ | **Recover decision timing.** Confirm official minutes and build separate timed replays alongside the existing session and conference. | M | Six +15m and +60m trials match. No guessed countdown. |
| P1 | Compare | **Reuse the breakdown in comparisons.** Use stable IDs and common scales. Separate inside-the-release facts from currency attribution. | M | The same rows are comparable on mobile and desktop. |
| P2 | PPI | **Separate margins and prices.** Add goods, services, construction, two exclusions, margins and previous-month revisions. | M | November splits correctly. All nine prior changes are reproducible. |
| P2 | FOMC | **Explain dissent and projections.** Group dissents by reason and show changes to the same SEP year and dot distribution. | M | April and July votes differ. Dots and votes remain distinct. |
| P2 | ECB | **Add the outlook and overlaps.** Show all rates, effective dates, staff forecasts and statement-to-conference markers. | M | September US PPI is visible at +15m. October US data appear earlier. |
| P2 | BoJ | **Capture separate policy actions.** Add fiscal forecasts, alternative proposals, JGB path and asset-sale votes. | M | October rate and ETF decisions have separate votes. |
| P2 | Across reports | **Link nominal and real pay.** Join BLS Real Earnings to CPI and the matching payroll month with an availability time. | S | All 12 pairs align. No later pay data appear on jobs day. |
| P3 | History | **Add dated trends and filters.** Add matched index vintages, breadth, prior-month base effects and clearly defined comparison groups. | L | Every group shows coverage and passes sample rules. |
| P3 | Forecasts | **Source companion expectations.** Check rights and retain dated distributions or polls for wages, U-3 and core inflation. | L | Each surprise has its own comparable locked forecast. |
| P3 | Expansion | **Evaluate PCE and labor follow-ups.** Pilot PCE, compensation and claims as markers before supporting a full historical study. | L | Each proposed series passes the same evidence and timing checks. |

**First release plan.** Prove the design using July payrolls and the April/September CPI comparison. Use the existing 45 populated events for integration tests, then backfill the other 16 official reports with dated sources alone where prices or forecast proof are missing. Run a private publishing rehearsal against the next scheduled US releases on [January 8, 13 and 14, 2027](https://www.bls.gov/schedule/2027/01_sched.htm), checking the schedule again before each. Rehearse release delays, omitted values, revised months and the annual household seasonal update. No live dispatch is required for these tests.

**Measure success.** Test whether readers can identify the main driver, name a countervailing fact and distinguish actual from expectation without assistance. Use the same questions on the current and proposed views. Track median time to a correct answer, incorrect interpretations, opening a breakdown or source, and use of comparisons. Monitor first-actual and detail publication latency separately, exact-source coverage, missing reasons, reconciliation exceptions and corrections. A faster breakdown is useful only if it preserves the headline's reliability.

**Avoid for now.** A blended “true payrolls” number, a single hawkishness score, automated causal explanations of PLXY, unsupported component forecasts and predictive win rates on tiny samples would hide the distinctions this work is intended to reveal.
