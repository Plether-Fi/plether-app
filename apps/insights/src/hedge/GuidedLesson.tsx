import { type Messages, useMessages } from '../i18n/sandbox'
import { useMemo, useState, type ReactNode } from 'react'
import { dollar, fxScale, inUnits, isIndexCurrency, type Market } from './basket'
import { parseSetup } from './form'
import { color } from './format'
import { GuidedNumbers } from './GuidedNumbers'
import { guidedRates } from './guidedRates'
import { BeforeAfter, Comparison, DollarScenarios, Explanation, Movement, Outcome, RateExplorer, Replay } from './GuidedResults'
import { GuidedHeader, StorageNote } from './HedgeQuiz'
import { RateSource, RateWarning, SimulationResults } from './LabShell'
import { euroMoveCents, spendingMoveBps, type Lesson } from './lesson'
import type { Example, Persistence, Profile, SpendingCurrency } from './preferences'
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

export function GuidedLesson({
  profile,
  retake,
  advanced,
  scope,
  snapshot,
  personalized,
  apply,
  restore,
  ...data
}: LessonProps) {
  const i18n = useMessages()
  const { markets, lesson } = data
  const mode = profile.goal === 'expenses' ? lesson.mode : lesson.business.mode
  // Exploring the other example keeps the quiz answers and private inputs.
  function showExample(next: Example) {
    data.explore(
      profile.goal === 'expenses'
        ? { ...lesson, mode: next, period: next === 'history' ? 'replay' : 365 }
        : { ...lesson, business: { ...lesson.business, mode: next } },
    )
  }
  const numbers = (
    <GuidedNumbers profile={profile} lesson={lesson} personalized={personalized} apply={apply} restore={restore} />
  )
  const description =
    profile.goal === 'expenses'
      ? isIndexCurrency(profile.focus)
        ? i18n.t('sandbox.aShortUsdHedgeCanGain')
        : i18n.t('sandbox.isOutsideTheSixCurrencyIndex', { focus: profile.focus })
      : profile.focus === 'prices'
        ? i18n.t('sandbox.aLongUsdHedgeCanHelp')
        : i18n.t('sandbox.aLongUsdHedgeCanOffset')
  return (
    <div className="lab lab-intro">
      <GuidedHeader advanced={advanced} description={description} />
      <div className="guide-content">
        <div className="guide-top">
          <div className="guide-example">
            <label>
              <select
                aria-label={i18n.t('sandbox.exampleType')}
                value={mode}
                onChange={event => {
                  showExample(event.target.value === 'history' ? 'history' : 'stress')
                }}
              >
                <option value="history">{i18n.t('sandbox.replay2')}</option>
                <option value="stress">{i18n.t('sandbox.simulation')}</option>
              </select>
              <svg className="size-3" viewBox="0 0 12 12" aria-hidden="true">
                <path d="m2 4 4 4 4-4" />
              </svg>
            </label>
            <span className="guide-eyebrow">
              {personalized ? i18n.t('sandbox.yourNumbers') : i18n.t('sandbox.sampleAmounts')}
            </span>
          </div>
          <button type="button" className="guide-link" onClick={retake}>
            {i18n.t('sandbox.changeAnswers')}
          </button>
        </div>
        <RateWarning latest={markets[markets.length - 1].date} />
        <SimulationResults mode={mode}>
          {profile.goal === 'expenses' ? (
            <SpendingLesson {...data} currency={profile.focus} numbers={numbers} />
          ) : (
            <RevenueLesson {...data} focus={profile.focus} numbers={numbers} />
          )}
        </SimulationResults>
        <div className="guide-footer">
          <StorageNote scope={scope} />
          <button type="button" className="lab-button lab-export" onClick={advanced}>
            <span className="insights-label">{i18n.t('sandbox.exploreInAdvancedMode')}</span> <span aria-hidden="true">→</span>
          </button>
        </div>
        <RateSource date={markets[markets.length - 1].date} snapshot={snapshot} />
      </div>
    </div>
  )
}

function months(i18n: Messages, value: number) {
  return value < 0.005 ? i18n.t('sandbox.lessThanThreshold', { value: i18n.number(0.01, 2) }) : i18n.number(value, 2)
}

function percent(i18n: Messages, bps: number) {
  return i18n.percent(bps / 100, 0, true)
}

function quote(i18n: Messages, cents: number) {
  return i18n.usd(BigInt(cents) * 10000n)
}

// Reflect custom slider stops around the starting rate. Visiting the middle
// option should preserve both alternatives, including after a drag to zero.
function useRateSelection(value: number, base: number, initial: number, update: (next: number) => void) {
  const [lastMove, setLastMove] = useState(initial)
  const distance = Math.abs(value - base) || lastMove
  function change(next: number) {
    if (next === base) setLastMove(distance)
    update(next)
  }
  return { value, distance, change }
}

// Subtract the balances people see, rounded to the local currency's smallest
// unit. Keep the simulation and the recovery percentage at full precision.
function spendingAmounts(i18n: Messages, point: Valuation, currency: SpendingCurrency, startRate: bigint) {
  const local = new Intl.NumberFormat(i18n.locale, { style: 'currency', currency })
  const units = 10n ** BigInt(local.resolvedOptions().maximumFractionDigits ?? 2)
  const step = dollar / units
  const display = (usdBalance: bigint, fx: bigint) => (usdBalance * fxScale / fx + step / 2n) / step
  const money = (value: bigint) => local.format(inUnits(value, units))
  const endRate = point.market.rates[currency]
  const start = display(point.plain.usd, startRate)
  const plain = display(point.plain.usd, endRate)
  const hedged = point.hedged ? display(point.hedged.usd, endRate) : null
  return { money, start, plain, hedged }
}

type SpendingAmounts = ReturnType<typeof spendingAmounts>

function spendingHeadline(i18n: Messages, { money, start, plain, hedged }: SpendingAmounts, point: Valuation) {
  if (hedged === null) return null
  const difference = hedged - plain
  if (difference === 0n)
    return point.close?.net ? (
      <>{i18n.t('sandbox.yourBuyingPowerChangesByLess', { money: money(1n) })}</>
    ) : (
      i18n.t('sandbox.yourBuyingPowerStaysTheSame')
    )
  if (difference > 0n && hedged <= start) {
    return (
      <>
        {i18n.rich('sandbox.youRecoverInBuyingPower', {
          strong: <strong className="text-positive">{money(difference)}</strong>,
        })}
      </>
    )
  }
  if (plain > hedged && hedged > start) {
    return (
      <>
        {i18n.rich('sandbox.youKeepOfTheGain', {
          strong: <strong className="text-positive">{money(hedged - start)}</strong>,
        })}
      </>
    )
  }
  return (
    <>
      {i18n.rich('sandbox.yourDollarsBuy', {
        strong: (
          <strong className={color(difference)}>
            {money(difference > 0n ? difference : -difference)}{' '}
            {difference > 0n ? i18n.t('sandbox.more') : i18n.t('sandbox.less')}
          </strong>
        ),
      })}
    </>
  )
}

function spendingDetail(i18n: Messages, point: Valuation, amounts: SpendingAmounts, currency: SpendingCurrency, replay: boolean) {
  const { close } = point
  const { money, start, plain, hedged } = amounts
  if (!close || hedged === null) return null
  // Only the chosen currency moves in a guided stress test. Historical
  // replays also reprice all six basket currencies on each observed date.
  if (!replay && !isIndexCurrency(currency)) {
    return <>{i18n.t('sandbox.isOutsideTheDollarIndexMoving', { currency, usd: i18n.usd(close.cost) })}</>
  }
  if (close.gross > 0n && close.net < 0n) {
    return <>{i18n.t('sandbox.theHedgeEarnedLessThanThe', { usd: i18n.usd(close.gross), usd2: i18n.usd(close.cost) })}</>
  }
  if (close.gross === 0n) {
    return <>{i18n.t('sandbox.theIndexStayedFlatFeesAnd', {
      usd: i18n.usd(close.cost),
      amount: i18n.amount(point.plain.usd),
    })}</>
  }
  if (start < hedged && hedged < plain) {
    return <>{i18n.t('sandbox.aStrongerDollarAddsInBuying', {
      money: money(plain - start),
      usd: i18n.usd(-close.net),
      money2: money(plain - hedged),
    })}</>
  }
  const loss = start - plain
  const remaining = start - hedged
  if (loss > 0n && hedged > plain) {
    if (remaining === 0n) return <>{i18n.t('sandbox.theHedgeOffsetsTheFullDrop', { money: money(loss) })}</>
    return remaining > 0n
      ? <>{i18n.t('sandbox.afterCostsTheGainOnYour', {
        usd: i18n.usd(close.net),
        money: money(loss),
        money2: money(remaining),
      })}</>
      : <>{i18n.t('sandbox.theHedgeOffsetsTheDropIn', { money: money(loss), money2: money(-remaining) })}</>
  }
  if (close.net === 0n) return i18n.t('sandbox.theHedgeEarnedJustEnoughTo')
  if (close.net < 0n) return <>{i18n.t('sandbox.theHedgeLostAfterCostsThat', { usd: i18n.usd(-close.net), currency })}</>
  return <>{i18n.t('sandbox.afterCostsTheHedgeAddsTo', { usd: i18n.usd(close.net) })}</>
}

function SpendingLesson({
  currency,
  lesson,
  markets,
  explore,
  numbers,
}: Data & { currency: SpendingCurrency; numbers: ReactNode }) {
  const i18n = useMessages()
  const { setup, scenario, mode } = lesson
  const input = useMemo(() => parseSetup(setup), [setup])
  const latest = markets[markets.length - 1]
  const move = scenario.shocks[currency] ?? 0
  const selection = useRateSelection(move, 0, spendingMoveBps, next => {
    explore({ ...lesson, scenario: { ...scenario, shocks: { [currency]: next } } })
  })
  const rates = useMemo(
    () =>
      input && mode === 'stress'
        ? guidedRates(
            0,
            2000,
            100,
            i18n.usd,
            value => currency + ' ' + percent(i18n, value),
            value => {
              const { hedge, outcome } = stressTest(input, latest, { [currency]: value }, scenario.days, false)
              return { hedge, ...outcome }
            },
          )
        : null,
    [i18n, input, mode, latest, currency, scenario.days],
  )
  if (!input) return null
  const review = mode === 'history' ? risingCosts(input, markets) : null
  if (review && !review.replay) return <p className="lab-pad">{i18n.t('sandbox.thereWasNoIncreaseInBills', { currency })}</p>
  const history = review?.replay ? backtest(input, review.replay, 365) : null
  const stress = rates?.at(move).result
  const hedge = history?.hedge ?? stress?.hedge
  const point = history?.points.at(-1) ?? stress
  if (!point || !hedge) return null
  const codeRate = (market: Market) =>
    i18n.t('sandbox.chart.dollars', { sign: '', amount: i18n.rate(inUnits(market.rates[currency], fxScale)) })
  const startRate = hedge.start.rates[currency]
  const amounts = spendingAmounts(i18n, point, currency, startRate)
  const { money, start, plain, hedged } = amounts
  const bill = new Intl.NumberFormat(i18n.locale, { style: 'currency', currency, maximumFractionDigits: 2 }).format(
    inUnits(input.expenses[0].monthly),
  )
  // Both comparisons spend the same starting balance at the closing rate.
  // Express lost buying power in closing dollars to compare it with hedge P&L.
  const rateChange = point.market.rates[currency] - startRate
  const exposure = (input.treasury * rateChange) / startRate
  const rise = 100 * inUnits(rateChange, startRate)
  return (
    <section className="guide-grid">
      {rates && !hedge.belowMinimum && <DollarScenarios rates={rates} days={point.days} {...selection} />}
      <Comparison
        hedge={hedge}
        close={point.close}
        title={i18n.t('sandbox.buyingPowerAfterDays', { days: i18n.number(point.days) })}
        exposure={exposure}
        coverageLabel={i18n.t('sandbox.ofTheLossCovered')}
        end={history ? point.market.date : undefined}
        plain={money(plain)}
        hedged={hedged !== null ? money(hedged) : i18n.t('sandbox.unknown')}
      >
        {i18n.rich('sandbox.youStartWithEnoughToBuy', {
          strong: <strong>{i18n.amount(input.treasury)}</strong>,
          strong2: <strong>{money(start)}</strong>,
        })}
        {history ? (
          <>
            {i18n.rich('sandbox.afterDaysTheSameBillsCost', {
              days: point.days,
              currency,
              strong: (
                <strong>
                  {i18n.t('sandbox.stateMore', {
                    state: rise < 0.005
                      ? i18n.t('sandbox.lessThanThreshold', { value: i18n.percent(0.01, 2) })
                      : i18n.percent(rise, 2),
                  })}
                </strong>
              ),
            })}
          </>
        ) : (
          <>
            {i18n.rich('sandbox.supposeYourBillsCostInDollars', {
              currency,
              strong: (
                <strong>
                  {move === 0
                    ? i18n.t('sandbox.theSame')
                    : i18n.t(move > 0 ? 'sandbox.costMore' : 'sandbox.costLess', {
                        value: i18n.percent(Math.abs(move) / 100, 0),
                      })}
                </strong>
              ),
              days: point.days,
            })}
          </>
        )}
      </Comparison>
      <Outcome
        hedge={hedge}
        close={point.close}
        headline={spendingHeadline(i18n, amounts, point)}
        detail={spendingDetail(i18n, point, amounts, currency, !!review)}
        riskExample={rates?.breach && i18n.t('sandbox.aDropIn', { number: i18n.number(-rates.breach.value / 100), currency })}
        breachDate={history?.breach?.date}
      >
        {numbers}
      </Outcome>
      <div className="guide-case">
        {review ? (
          <Replay
            {...review}
            risk={i18n.t('sandbox.billsRoseInDollarTerms', { currency })}
            hedge={hedge}
            close={point.close}
            days={point.days}
          />
        ) : (
          rates && (
            <RateExplorer
              rates={rates}
              {...selection}
              label={i18n.t('sandbox.dollarCostOf', { currency })}
              display={percent(i18n, move)}
              low={percent(i18n, rates.min)}
              high={percent(i18n, rates.max)}
              belowMinimum={hedge.belowMinimum}
            />
          )
        )}
        <BeforeAfter
          label={i18n.t('sandbox.costOf1', { currency })}
          before={codeRate(hedge.start)}
          after={codeRate(point.market)}
        />
        <Explanation
          hedge={hedge}
          close={point.close}
          stress={mode === 'stress'}
          note={
            point.hedged &&
            !hedge.belowMinimum && (
              <>
                {i18n.t('sandbox.atAMonthYourBalanceLasts', {
                  bill,
                  months: months(i18n, point.plain.months),
                  months2: months(i18n, point.hedged.months),
                })}
              </>
            )
          }
        >
          {i18n.rich('sandbox.thisPositionCanGainWhenThe', {
            state: !isIndexCurrency(currency) ? (
              <>{i18n.t('sandbox.isOutsideThatBasketAMove', { currency, currency2: currency })}</>
            ) : (
              <>{i18n.t('sandbox.theOtherFiveCurrenciesCanOffset', { currency })}</>
            ),
          })}
        </Explanation>
      </div>
    </section>
  )
}

function revenueHeadline(i18n: Messages, { close, discount, lostContribution }: RevenueResult, prices: boolean) {
  if (!close) return null
  if (close.net === 0n) return i18n.t('sandbox.yourHedgeBreaksEven')
  if (close.net < 0n) return <>{i18n.rich('sandbox.theHedgeLeavesYou', {
    strong: <strong className="lab-loss">{i18n.t('sandbox.worseOff', { usd: i18n.usd(-close.net) })}</strong>,
  })}</>
  const cost = prices ? discount : lostContribution
  if (!cost) return <>{i18n.rich('sandbox.yourHedgeGains', {
    strong: <strong className="text-positive">{i18n.usd(close.net)}</strong>,
  })}</>
  const covered = close.net < cost ? close.net : cost
  return <>{i18n.rich('sandbox.theHedgeCovers', {
    strong: <strong className="text-positive">{i18n.usd(covered)}</strong>,
    state: prices ? i18n.t('sandbox.ofYourDiscount') : i18n.t('sandbox.inLostEarnings'),
  })}</>
}

function revenueDetail(i18n: Messages, result: RevenueResult, prices: boolean, cost: bigint, remaining: bigint) {
  const { change, discount, lost, input, cappedPrice, close, renewal } = result
  if (!renewal.path && change === 0) return i18n.t('sandbox.ratesStayedFlatTheOnlyCost')
  if (!renewal.path && change < 0 && close && close.net < 0n) {
    return <>{i18n.t('sandbox.aWeakerDollarMakesYourProduct')}</>
  }
  if (!discount) return i18n.t('sandbox.thePriceInEurosHasnT')
  if (!prices && !lost) return i18n.t('sandbox.noCustomersLeaveAtThisPrice')
  if (!prices && !cost) return i18n.t('sandbox.eachSaleCostsAsMuchAs')
  if (remaining < 0n) return <>{i18n.t('sandbox.afterCoveringInYouHaveLeft', {
    usd: i18n.usd(cost),
    state: prices ? i18n.t('sandbox.discounts') : i18n.t('sandbox.lostEarnings'),
    usd2: i18n.usd(-remaining),
  })}</>
  if (prices) return <>{i18n.t('sandbox.eachCustomerSavesWithTheHedge', {
    amount: i18n.amount(input.price - cappedPrice),
    usd: i18n.usd(remaining),
  })}</>
  return <>{i18n.t('sandbox.ifYouLosePerSaleAfter', {
    state: lost === 1n ? i18n.t('sandbox.oneCustomerLeaves') : i18n.t('sandbox.customersLeave', { lost: i18n.number(Number(lost)) }),
    amount: i18n.amount(input.price - input.unitCost),
    usd: i18n.usd(remaining),
  })}</>
}

function pricingNote(i18n: Messages, { cappedPrice, entryEUR, input, funding }: RevenueResult) {
  return (
    <>
      {i18n.rich('sandbox.aInvoiceKeepsTheBillAt', {
        usd: i18n.usd(cappedPrice),
        euro: i18n.euro(entryEUR),
        state:
          cappedPrice < input.unitCost ? (
            <>{i18n.t('sandbox.thisIsBelowYourCostPer', { usd: i18n.usd(input.unitCost - cappedPrice) })}</>
          ) : (
            <>{i18n.t('sandbox.thatLeavesPerSaleAfterVariable', { usd: i18n.usd(cappedPrice - input.unitCost) })}</>
          ),
        funding: funding && funding.funded > 0n && funding.remaining > 0n && (
          <>{i18n.t('sandbox.passingOnJustTheHedgeGain', { euro: i18n.euro(funding.fundedEUR) })}</>
        ),
      })}
    </>
  )
}

function CustomerExample({ result, prices }: { result: RevenueResult; prices: boolean }) {
  const i18n = useMessages()
  const { input, renewal, entryEUR, listEUR, discount, cappedPrice, lost } = result
  return (
    <>
    {i18n.rich('sandbox.youCharge', {
      customers: Number(input.customers),
      price: <strong>{i18n.amount(input.price)}</strong>,
      state: entryEUR === listEUR
      ? <>{i18n.rich('sandbox.afterDaysTheBillIsStill', {
        days: renewal.days,
        strong: <strong>{i18n.euro(entryEUR)}</strong>,
      })}</>
      : <>{i18n.rich('sandbox.overDaysTheSameBillGoes', {
        days: renewal.days,
        strong: <strong>{i18n.euro(entryEUR)}</strong>,
        strong2: <strong>{i18n.euro(listEUR)}</strong>,
        path: renewal.path && i18n.t('sandbox.thisWasTheSteepestRiseWe'),
      })}</>,
      decision: discount <= 0n ? null : prices
        ? i18n.rich('sandbox.youCutThePriceToTo', { strong: <strong>{i18n.amount(cappedPrice)}</strong> })
        : i18n.rich('sandbox.keepPrice', {
            lost: Number(lost),
            count: <strong>{i18n.t('sandbox.leavers', { lost: Number(lost) })}</strong>,
          }),
    })}
    </>
  )
}

function RevenueLesson({
  focus,
  lesson,
  markets,
  explore,
  numbers,
}: Data & { focus: 'prices' | 'demand'; numbers: ReactNode }) {
  const i18n = useMessages()
  const { business } = lesson
  const { setup, stress, days, mode } = business
  const input = useMemo(() => parseRevenue(setup), [setup])
  const latest = markets[markets.length - 1]
  const { start, others, frozen } = stress
  const base = Math.round(Number(start) * 100)
  const value = Math.round(Number(stress.end) * 100)
  const selection = useRateSelection(value, base, euroMoveCents, next => {
    explore({ ...lesson, business: { ...business, stress: { ...stress, end: (next / 100).toFixed(4) } } })
  })
  const rates = useMemo(
    () =>
      input && mode === 'stress'
        ? guidedRates(
            base,
            22,
            1,
            i18n.usd,
            cents => i18n.t('sandbox.euroQuote', { quote: quote(i18n, cents) }),
            cents => {
              const renewal = stressRenewal(latest, { start, end: (cents / 100).toFixed(4), others, frozen }, days)
              return renewal ? priceRenewal(input, renewal) : null
            },
          )
        : null,
    [i18n, input, mode, latest, base, start, others, frozen, days],
  )
  if (!input) return null
  const report = mode === 'history' ? renewalHistory(input, markets, days) : null
  const result = report ? report.largest : rates?.at(value).result
  if (!result)
    return (
      <p className="lab-pad">
        {report ? i18n.t('sandbox.noEuroPriceIncreasesOccurredIn') : i18n.t('sandbox.thisExampleIsOutsideThePlxy')}
      </p>
    )
  const { hedge, close, discount, listEUR, entryEUR, lost, lostContribution } = result
  const prices = focus === 'prices'
  const cost = prices ? discount : lostContribution
  const remaining = close ? cost - close.net : 0n
  return (
    <section className="guide-grid">
      {rates && !hedge.belowMinimum && <DollarScenarios rates={rates} days={days} {...selection} />}
      <Comparison
        hedge={hedge}
        close={close}
        exposure={cost}
        end={report ? result.renewal.end.date : undefined}
        coverageLabel={prices ? i18n.t('sandbox.ofTheDiscountCovered') : i18n.t('sandbox.ofLostEarningsRecovered')}
        title={
          !cost
            ? i18n.t('sandbox.netCostToYourBusiness')
            : prices
              ? i18n.t('sandbox.costOfTheDiscount')
              : i18n.t('sandbox.lostEarningsAfterVariableCosts')
        }
        plain={i18n.usd(cost)}
        hedged={remaining < 0n ? i18n.t('sandbox.gain', { usd: i18n.usd(-remaining) }) : i18n.usd(remaining)}
      >
        <CustomerExample result={result} prices={prices} />
      </Comparison>
      <Outcome
        hedge={hedge}
        close={close}
        headline={revenueHeadline(i18n, result, prices)}
        detail={revenueDetail(i18n, result, prices, cost, remaining)}
        riskExample={rates?.breach && i18n.t('sandbox.aRiseToPerEuro', { quote: quote(i18n, rates.breach.value) })}
        breachDate={report && result.risk?.reason ? result.risk.date : undefined}
      >
        {numbers}
      </Outcome>
      <div className="guide-case">
        {report ? (
          <Replay
            total={report.results.length}
            rising={report.weaker}
            complete={report.complete}
            helped={report.helped}
            risk={i18n.t('sandbox.theEuroPriceRose')}
            hedge={hedge}
            close={close}
            days={result.renewal.days}
          />
        ) : (
          rates && (
            <RateExplorer
              rates={rates}
              {...selection}
              label={i18n.t('sandbox.valueOf1AfterDays', { days: i18n.number(days) })}
              display={quote(i18n, rates.base) + ' → ' + quote(i18n, value)}
              low={quote(i18n, rates.min)}
              high={quote(i18n, rates.max)}
              belowMinimum={hedge.belowMinimum}
            />
          )
        )}
        <BeforeAfter
          label={i18n.t('sandbox.whatCustomersPayAt', { amount: i18n.amount(input.price) })}
          before={i18n.euro(entryEUR)}
          after={i18n.euro(listEUR)}
        />
        {!prices && discount > 0n && (
          <Movement
            label={i18n.t('sandbox.customersYouMightLose')}
            value={input.lostPercent}
            min={0}
            max={100}
            step={1}
            display={i18n.percentInput(input.lostPercent)}
            low={i18n.t('sandbox.none')}
            high={i18n.t('sandbox.all')}
            change={lostPercent => {
              explore({ ...lesson, business: { ...business, setup: { ...setup, lostPercent } } })
            }}
          />
        )}
        <Explanation
          hedge={hedge}
          close={close}
          stress={mode === 'stress'}
          note={
            discount > 0n &&
            (prices ? (
              pricingNote(i18n, result)
            ) : (
              <>
                {i18n.rich('sandbox.eachSaleBringsInAfterIn', {
                  usd: i18n.usd(input.price - input.unitCost),
                  usd2: i18n.usd(input.unitCost),
                  lost: lost > 0n && (
                    <>
                      {i18n.t('sandbox.losingMeansLessInSales', {
                        state:
                          lost === 1n
                            ? i18n.t('sandbox.oneCustomer')
                            : i18n.t('sandbox.lostCustomers', { lost: i18n.number(Number(lost)) }),
                        usd: i18n.usd(result.lostSales),
                      })}
                    </>
                  ),
                })}
              </>
            ))
          }
        >
          {i18n.t('sandbox.aLongUsdPositionCanGain')}
        </Explanation>
      </div>
    </section>
  )
}
