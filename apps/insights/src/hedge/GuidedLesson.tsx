import { useMemo, type ReactNode } from 'react'
import { dollar, fxScale, inUnits, isIndexCurrency, type Market } from './basket'
import { parseSetup } from './form'
import { color, number, rate, signed, usd } from './format'
import { GuidedNumbers } from './GuidedNumbers'
import { guidedRates } from './guidedRates'
import { BeforeAfter, Comparison, Movement, Outcome, RateExplorer, Replay } from './GuidedResults'
import { GuidedHeader, StorageNote } from './HedgeQuiz'
import { RateSource, RateWarning } from './LabShell'
import type { Lesson } from './lesson'
import type { Persistence, Profile, SpendingCurrency } from './preferences'
import { priceRenewal, renewalHistory, type RevenueResult } from './revenue'
import { parseRevenue, stressRenewal } from './revenueForm'
import { backtest, risingCosts, stressTest, type Valuation } from './simulation'

interface Data {
  lesson: Lesson
  markets: Market[]
  explore: (lesson: Lesson) => void
}

interface LessonProps extends Data {
  advanced: () => void
  retake: () => void
  profile: Profile
  scope: Persistence
  snapshot: boolean
  personalized: boolean
  apply: (next: Lesson) => void
  restore: () => void
}

export function GuidedLesson({ profile, retake, advanced, scope, snapshot, personalized, apply, restore, ...data }: LessonProps) {
  const { markets, lesson } = data
  const numbers = <GuidedNumbers profile={profile} lesson={lesson} personalized={personalized} apply={apply} restore={restore} />
  return (
    <div className="lab lab-intro">
      <GuidedHeader advanced={advanced} goal={profile.goal} />
      <div className="guide-content">
        <div className="guide-top">
          <span className="guide-eyebrow">
            {profile.goal === 'revenue' ? 'Long USD' : 'Short USD'} · {profile.example === 'history' ? 'Past year' : '30-day example'}
          </span>
          <button type="button" className="guide-link" onClick={retake}>Change answers</button>
        </div>
        <RateWarning latest={markets[markets.length - 1].date} />
        {profile.goal === 'expenses'
          ? <SpendingLesson {...data} currency={profile.focus} numbers={numbers} />
          : <RevenueLesson {...data} focus={profile.focus} numbers={numbers} />}
        <div className="guide-footer">
          <StorageNote scope={scope} />
          <button type="button" className="lab-button lab-export" onClick={advanced}>Explore in Advanced mode <span aria-hidden="true">→</span></button>
        </div>
        <RateSource date={markets[markets.length - 1].date} snapshot={snapshot} />
      </div>
    </div>
  )
}

const amount = (value: bigint) => usd(value, false, value % dollar ? 2 : 0)
const euro = (value: bigint) => '€' + number(inUnits(value), 2)
const months = (value: number) => value < 0.005 ? 'less than 0.01' : number(value, 2)
const percent = (bps: number) => signed(bps / 100, 0) + '%'
const quote = (cents: number) => '$' + number(cents / 100, 2)

function spendingDetail(point: Valuation, money: (value: number) => string, currency: SpendingCurrency, replay: boolean) {
  const { close, hedged, plain } = point
  if (!close || !hedged) return null
  // Only the chosen currency moves in a guided stress test. Historical
  // replays also reprice all six basket currencies on each observed date.
  if (!replay && !isIndexCurrency(currency)) {
    return <>{currency} is outside the dollar index. Moving it alone leaves the index unchanged, so you only pay the {usd(close.cost)} hedge cost.</>
  }
  if (close.gross > 0n && close.net < 0n) {
    return <>The hedge earned {usd(close.gross)}, less than the {usd(close.cost)} you paid in costs.</>
  }
  if (close.gross === 0n) {
    return <>The index stayed flat. The {usd(close.cost)} cost of the hedge reduces what your {amount(plain.usd)} can buy.</>
  }
  return <>With the hedge, {amount(plain.usd)} buys {money(hedged.power)} instead of {money(plain.power)}.</>
}

function SpendingLesson({ currency, lesson, markets, explore, numbers }: Data & { currency: SpendingCurrency; numbers: ReactNode }) {
  const { setup, scenario, mode } = lesson
  const input = useMemo(() => parseSetup(setup), [setup])
  const latest = markets[markets.length - 1]
  const rates = useMemo(() => input && mode === 'stress'
    ? guidedRates(0, 2000, 100, value => currency + ' ' + percent(value), value => {
        const { hedge, outcome } = stressTest(input, latest, { [currency]: value }, scenario.days, false)
        return { hedge, ...outcome }
      })
    : null, [input, mode, latest, currency, scenario.days])
  if (!input) return null
  const review = mode === 'history' ? risingCosts(input, markets) : null
  if (review && !review.replay) return <p className="lab-pad">There was no increase in {currency} bills in these 30-day windows.</p>
  const history = review?.replay ? backtest(input, review.replay, 365) : null
  const move = scenario.shocks[currency] ?? 0
  const stress = rates?.at(move).result
  const hedge = history?.hedge ?? stress?.hedge
  const point = history?.points.at(-1) ?? stress
  if (!point || !hedge) return null
  const codeRate = (market: Market) => '$' + rate(inUnits(market.rates[currency], fxScale))
  const local = new Intl.NumberFormat('en-US', { style: 'currency', currency })
  const money = (value: number) => local.format(value)
  const bill = new Intl.NumberFormat('en-US', { style: 'currency', currency, maximumFractionDigits: 2 })
    .format(inUnits(input.expenses[0].monthly))
  const difference = point.hedged ? point.hedged.power - point.plain.power : 0
  const differenceText = money(Math.abs(difference))
  const change = (next: number) => { explore({ ...lesson, scenario: { ...scenario, shocks: { [currency]: next } } }); }
  // USD needed at the closing rate to buy the same local amount as at entry.
  const exposure = input.treasury * (point.market.rates[currency] - hedge.start.rates[currency]) / hedge.start.rates[currency]
  const headline = difference === 0 ? 'Your buying power stays the same with or without the hedge'
    : differenceText === money(0) ? <>Your buying power changes by less than {money(currency === 'JPY' ? 1 : 0.01)}</>
    : <>Your dollars buy <strong className={color(difference)}>{differenceText} {difference > 0 ? 'more' : 'less'}</strong></>
  return (
    <section className="guide-grid">
      <Outcome hedge={hedge} close={point.close} headline={headline} detail={spendingDetail(point, money, currency, !!review)}
        riskExample={rates?.breach && 'A ' + number(-rates.breach.value / 100) + '% drop in ' + currency} breachDate={history?.breach?.date}>
        {numbers}
      </Outcome>
      <div className="guide-case">
        {review ? <Replay {...review} risk={currency + ' bills rose in dollar terms'} hedge={hedge} close={point.close}
          days={point.days} end={point.market.date} />
          : rates && <RateExplorer rates={rates} value={move} change={change} initialDistance={1000}
            label={'Dollar cost of ' + currency} display={percent(move)} low={percent(rates.min)} high={percent(rates.max)}
            belowMinimum={hedge.belowMinimum} />}
        <BeforeAfter label={'Cost of 1 ' + currency} before={codeRate(hedge.start)} after={codeRate(point.market)} />
      </div>
      <Comparison hedge={hedge} close={point.close} title="Your buying power" exposure={exposure} stress={mode === 'stress'}
        plain={money(point.plain.power)} hedged={point.hedged ? money(point.hedged.power) : 'Unknown'}
        note={point.hedged && !hedge.belowMinimum && <>At {bill} a month, your balance lasts {months(point.hedged.months)} months with the hedge and {months(point.plain.months)} without it.</>}>
        This position can gain when the dollar weakens against PLXY’s six currencies.{' '}
        {!isIndexCurrency(currency) ? <>{currency} is outside that basket. A move in {currency} alone can’t generate a gain, and costs still apply.</>
          : <>The other five currencies can offset a move in {currency}. If the dollar strengthens, the hedge can lose money.</>}
      </Comparison>
    </section>
  )
}

function revenueHeadline({ close, discount, lostContribution }: RevenueResult, prices: boolean) {
  if (!close) return null
  if (close.net === 0n) return 'Your hedge breaks even'
  if (close.net < 0n) return <>The hedge leaves you <strong className="lab-loss">{usd(-close.net)} worse off</strong></>
  const cost = prices ? discount : lostContribution
  if (!cost) return <>Your hedge gains <strong className="text-positive">{usd(close.net)}</strong></>
  const covered = close.net < cost ? close.net : cost
  return <>The hedge covers <strong className="text-positive">{usd(covered)}</strong> {prices ? 'of your discount' : 'in lost earnings'}</>
}

function revenueDetail(result: RevenueResult, prices: boolean, cost: bigint, remaining: bigint) {
  const { change, discount, lost, entryEUR } = result
  if (change === 0) return 'Rates stayed flat. There was no currency gain to offset the cost of the hedge.'
  if (!discount) return 'The price in euros hasn’t risen, so this example assumes no discount and no lost customers.'
  if (!prices && !lost) return 'No customers leave at this price, so there are no lost sales to cover.'
  if (!prices && !cost) return 'Each sale costs as much as it earns. Losing customers leaves earnings unchanged before the hedge.'
  if (remaining < 0n) return <>After covering {usd(cost)} in {prices ? 'discounts' : 'lost earnings'}, you have {usd(-remaining)} left over.</>
  if (prices) return <>Keeping the price at {euro(entryEUR)} costs you {usd(remaining)} instead of {usd(discount)}.</>
  return <>If {lost === 1n ? 'one customer leaves' : number(Number(lost)) + ' customers leave'}, you lose {usd(remaining)} instead of {usd(cost)} after variable costs.</>
}

function pricingNote({ cappedPrice, entryEUR, input, funding }: RevenueResult) {
  return <>
    A {usd(cappedPrice)} invoice keeps the bill at or below {euro(entryEUR)}.{' '}
    {cappedPrice < input.unitCost
      ? <>This is {usd(input.unitCost - cappedPrice)} below your cost per customer.</>
      : <>That leaves {usd(cappedPrice - input.unitCost)} per sale after variable costs.</>}
    {funding && funding.funded > 0n && funding.remaining > 0n && <> Passing on just the hedge gain lowers the bill to {euro(funding.fundedEUR)}.</>}
  </>
}

function RevenueLesson({ focus, lesson, markets, explore, numbers }: Data & { focus: 'prices' | 'demand'; numbers: ReactNode }) {
  const { business } = lesson
  const { setup, stress, days, mode } = business
  const input = useMemo(() => parseRevenue(setup), [setup])
  const latest = markets[markets.length - 1]
  const { start, others, frozen } = stress
  const rates = useMemo(() => input && mode === 'stress'
    ? guidedRates(Math.round(Number(start) * 100), 22, 1, cents => '€1 = ' + quote(cents), cents => {
        const renewal = stressRenewal(latest, { start, end: (cents / 100).toFixed(4), others, frozen }, days)
        return renewal ? priceRenewal(input, renewal) : null
      })
    : null, [input, mode, latest, start, others, frozen, days])
  if (!input) return null
  const report = mode === 'history' ? renewalHistory(input, markets, days) : null
  const value = Math.round(Number(stress.end) * 100)
  const change = (next: number) => {
    explore({ ...lesson, business: { ...business, stress: { ...stress, end: (next / 100).toFixed(4) } } })
  }
  const result = report ? report.largest : rates?.at(value).result
  if (!result) return <p className="lab-pad">{report ? 'No euro price increases occurred in these 30-day windows.' : 'This example is outside the PLXY price range.'}</p>
  const { hedge, close, discount, listEUR, entryEUR, lost, lostContribution } = result
  const prices = focus === 'prices'
  const cost = prices ? discount : lostContribution
  const remaining = close ? cost - close.net : 0n
  return (
    <section className="guide-grid">
      <Outcome hedge={hedge} close={close} headline={revenueHeadline(result, prices)} detail={revenueDetail(result, prices, cost, remaining)}
        riskExample={rates?.breach && 'A rise to ' + quote(rates.breach.value) + ' per euro'}
        breachDate={report && result.risk?.reason ? result.risk.date : undefined}>
        {numbers}
      </Outcome>
      <div className="guide-case">
        <p className="guide-inputs">You charge {input.customers === 1n
          ? <>one overseas customer {amount(input.price)}</>
          : <>{number(Number(input.customers))} overseas customers {amount(input.price)} each</>}. In this example, their local currency is the euro.</p>
        {report ? <Replay total={report.results.length} rising={report.weaker} complete={report.complete} helped={report.helped}
          risk="The euro price rose" hedge={hedge} close={close} days={result.renewal.days} end={result.renewal.end.date} />
          : rates && <RateExplorer rates={rates} value={value} change={change} initialDistance={10}
            label={`Value of €1 after ${String(days)} days`} display={quote(rates.base) + ' → ' + quote(value)}
            low={quote(rates.min)} high={quote(rates.max)} belowMinimum={hedge.belowMinimum} />}
        <BeforeAfter label={'What customers pay at ' + amount(input.price)} before={euro(entryEUR)} after={euro(listEUR)} />
        {!prices && discount > 0n && <Movement label="Customers you might lose" value={input.lostPercent} min={0} max={100} step={1}
          display={String(input.lostPercent) + '%'} low="None" high="All"
          change={lostPercent => { explore({ ...lesson, business: { ...business, setup: { ...setup, lostPercent } } }); }} />}
      </div>
      <Comparison hedge={hedge} close={close} exposure={cost} stress={mode === 'stress'}
        title={!cost ? 'Net cost to your business' : prices ? 'Cost of the discount' : 'Lost earnings after variable costs'}
        plain={usd(cost)} hedged={remaining < 0n ? usd(-remaining) + ' gain' : usd(remaining)}
        note={discount > 0n && (prices ? pricingNote(result)
          : <>Each sale brings in {usd(input.price - input.unitCost)} after {usd(input.unitCost)} in costs.
            {lost > 0n && <> Losing {lost === 1n ? 'one customer' : number(Number(lost)) + ' customers'} means {usd(result.lostSales)} less in sales.</>}</>)}>
        A long USD position can gain when the dollar strengthens. PLXY tracks six currencies, so the hedge can still lose money when the euro falls.
      </Comparison>
    </section>
  )
}
