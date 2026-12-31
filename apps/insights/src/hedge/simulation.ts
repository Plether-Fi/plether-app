import { fxScale, inUnits, shockedMarket, type Market, type Shocks } from './basket'
import { checkHistory, closeHedge, health, openPosition, type Health, type PositionSettings } from './position'
import { dayMs, type Currency } from './reference'

export { economics, version, type Health } from './position'

export interface Expense {
  currency: Currency
  monthly: bigint // millionths of that currency
}

export interface Inputs extends PositionSettings {
  treasury: bigint // USD, 6 decimals
  expenses: Expense[]
  coverage: number // percent of non-USD exposure
}

const usdCost = (line: Expense, market: Market) => line.monthly * market.rates[line.currency] / fxScale
const monthlyCost = (lines: Expense[], market: Market) => lines.reduce((sum, line) => sum + usdCost(line, market), 0n)

export function openHedge(input: Inputs, start: Market) {
  const { treasury, expenses, coverage } = input
  const monthly = monthlyCost(expenses, start)
  const usd = expenses.find(e => e.currency === 'USD')?.monthly ?? 0n
  if (monthly <= 0n || treasury <= 0n || expenses.some(e => e.monthly <= 0n) ||
      new Set(expenses.map(e => e.currency)).size !== expenses.length ||
      !Number.isInteger(coverage) || coverage < 0 || coverage > 100) {
    throw new RangeError('Invalid hedge inputs')
  }
  // Normalize at entry only. Size remains fixed even when the effective FX
  // weights change. A short USD position profits when the raw basket rises.
  const exposed = treasury * (monthly - usd) / monthly
  const target = exposed * BigInt(coverage) / 100n
  return { ...openPosition(input, start, 'shortUSD', target, treasury), input, monthly, exposed }
}

export type Hedge = ReturnType<typeof openHedge>

export interface Balance {
  usd: bigint
  power: number
  months: number
}

function balance(hedge: Hedge, usd: bigint, monthly: bigint, market: Market): Balance {
  // Exchange a single-currency balance directly. Dividing by a bill rounded
  // to micro-USD would make buying power depend on the size of that bill.
  const expenses = hedge.input.expenses
  if (expenses.length === 1) {
    const bill = expenses[0]
    const rate = market.rates[bill.currency]
    return { usd, power: inUnits(usd * fxScale / rate), months: inUnits(usd * fxScale, bill.monthly * rate) }
  }
  // For a mix, value the same number of expense baskets at their starting price.
  return {
    usd,
    power: inUnits(usd * hedge.monthly / monthly),
    months: Number(usd) / Number(monthly),
  }
}

function valueAt(hedge: Hedge, market: Market, days: number, risk: Health | null, frozen = false) {
  const { treasury, expenses } = hedge.input
  const monthly = monthlyCost(expenses, market)
  const plain = balance(hedge, treasury, monthly, market)
  const close = risk?.reason ? null : closeHedge(hedge, market, days, frozen)
  const hedged = close ? balance(hedge, treasury + close.net, monthly, market) : null
  return { market, days, monthly, plain, hedged, close, risk, frozen }
}

export type Valuation = ReturnType<typeof valueAt>

export function runwayDays(point: Valuation) {
  return point.close ? inUnits(point.close.net, point.plain.usd) * point.plain.months * 365 / 12 : null
}

// Variance reduction of close-to-close purchasing power returns. Never
// annualize or report a statistic on a truncated or constant series.
function effectiveness(points: Valuation[]) {
  if (points.length < 11 || !points.at(-1)?.hedged) return null
  function variance(series: number[]) {
    const returns = series.slice(1).map((current, i) => current / series[i] - 1)
    const mean = returns.reduce((a, b) => a + b, 0) / returns.length
    return returns.reduce((total, r) => total + (r - mean) ** 2, 0) / returns.length
  }
  const base = variance(points.map(p => p.plain.months))
  if (base < 1e-16) return null
  const covered = variance(points.flatMap(p => p.hedged ? [p.hedged.months] : []))
  return 1 - covered / base
}

export function backtest(input: Inputs, history: Market[], lookback: number) {
  const end = Date.parse(history[history.length - 1].date)
  const markets = history.filter(market => end - Date.parse(market.date) <= lookback * dayMs)
  const hedge = openHedge(input, markets[0])
  const start = Date.parse(hedge.start.date)
  const { checks, breach, worst } = checkHistory(hedge, markets)
  const points = markets.map((market, i) => valueAt(hedge, market, (Date.parse(market.date) - start) / dayMs, checks[i]))
  return { hedge, points, worst, breach, effectiveness: effectiveness(points) }
}
export type HistoryResult = ReturnType<typeof backtest>

// Keep dates, costs, leverage and the expense mix identical across rows.
// Comparing only the observed prefix of a stopped hedge would bias its low.
export function compareCoverage(history: HistoryResult) {
  const { input } = history.hedge
  const markets = history.points.map(point => point.market)
  const levels = [...new Set([0, 25, 50, 75, 100, input.coverage])].sort((a, b) => a - b)
  return levels.map(coverage => {
    const result = coverage === input.coverage ? history : backtest({ ...input, coverage }, markets, 365)
    const { points, breach, hedge, effectiveness } = result
    const end = points[points.length - 1]
    if (breach || hedge.belowMinimum) {
      return { coverage, issue: breach ? { code: 'stopped' as const, date: breach.date } : { code: 'minimum' as const } } as const
    }
    const low = points.reduce((a, b) => (a.hedged && b.hedged && a.hedged.months < b.hedged.months) ? a : b)
    return { coverage, issue: null, low: low.hedged, end: end.hedged, effectiveness, cost: end.close?.cost } as const
  })
}

// Each opening is independent, with the same treasury and native monthly
// quantities. The first quote on or after day 30 is the simulated exit.
export function risingCosts(input: Inputs, history: Market[]) {
  const cutoff = Date.parse(history[history.length - 1].date) - 365 * dayMs
  const markets = history.filter(m => Date.parse(m.date) >= cutoff)
  const monthly = markets.map(m => input.expenses.length === 1
    ? m.rates[input.expenses[0].currency] : monthlyCost(input.expenses, m))
  const windows: { start: number; end: number; rise: number; daysGained: number | null }[] = []
  let end = 0
  let total = 0
  let breached = 0
  let tooSmall = 0
  for (let start = 0; start < markets.length; start++) {
    const earliestExit = Date.parse(markets[start].date) + 30 * dayMs
    while (end < markets.length && Date.parse(markets[end].date) < earliestExit) end++
    if (end === markets.length) break
    total++
    if (monthly[end] <= monthly[start]) continue
    const { points, hedge, breach } = backtest(input, markets.slice(start, end + 1), 365)
    if (breach) breached++
    if (hedge.belowMinimum) tooSmall++
    const daysGained = hedge.belowMinimum ? null : runwayDays(points[points.length - 1])
    windows.push({ start, end, rise: inUnits(monthly[end] - monthly[start], monthly[start]), daysGained })
  }
  const worst = windows.reduce<(typeof windows)[number] | undefined>((top, row) =>
    !top || top.rise < row.rise ? row : top, undefined)
  const replay = worst ? markets.slice(worst.start, worst.end + 1) : null
  const complete = windows.filter(w => w.daysGained !== null).length
  const helped = windows.filter(w => w.daysGained !== null && w.daysGained > 0).length
  return { total, rising: windows.length, helped, complete, breached, tooSmall, worst, replay }
}
export type RisingCosts = ReturnType<typeof risingCosts>

export function stressTest(input: Inputs, start: Market, shocks: Shocks, days: number, frozen: boolean) {
  const hedge = openHedge(input, start)
  const mark = shockedMarket(start, shocks)
  const risk = hedge.lots ? health(hedge, mark, days, frozen) : null
  const outcome = valueAt(hedge, mark, days, risk, frozen)
  return { hedge, risk, outcome }
}
export type StressResult = ReturnType<typeof stressTest>

export function expenseShare(hedge: Hedge, code: Currency) {
  const line = hedge.input.expenses.find(e => e.currency === code)
  return line ? inUnits(usdCost(line, hedge.start), hedge.monthly) : 0
}

export function sensitivity(hedge: Hedge, code: Currency) {
  const spending = inUnits(hedge.input.treasury) * expenseShare(hedge, code) / 100
  const shocked = shockedMarket(hedge.start, { [code]: 100 })
  const offset = inUnits(hedge.lots * (shocked.raw - hedge.start.raw))
  return { spending, offset, residual: offset - spending }
}
