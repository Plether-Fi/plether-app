import { bps, dollar, fxScale, inUnits, type Market } from './basket'
import { checkHistory, closeHedge, health, openPosition, type PositionSettings } from './position'
import { dayMs } from './reference'

export interface RevenueInputs extends PositionSettings {
  customers: bigint
  price: bigint // USD per renewal, 6 decimals
  unitCost: bigint // variable cost of serving one paying customer
  lostPercent: number // user scenario only, no estimated demand curve
  sizePercent: number // contract notional as a percentage of forecast billings
}

export interface Renewal {
  start: Market
  end: Market
  days: number
  frozen: boolean
  path?: Market[] // historical only
}

const cent = dollar / 100n
const positive = (n: bigint) => n > 0n ? n : 0n
const euroPrice = (usd: bigint, market: Market) => usd * fxScale / market.rates.EUR

function strategy(sales: bigint, cost: bigint, net = 0n) {
  const contribution = sales - cost + net
  return { sales, contribution, margin: sales ? inUnits(contribution, sales) : null }
}

// Number of otherwise lost renewals that must be saved for the euro cap
// to match the fixed USD strategy. Keep the unrounded dollar threshold.
function breakEven(cost: bigint, unitContribution: bigint) {
  if (cost <= 0n) return 0n
  return unitContribution > 0n ? (cost + unitContribution - 1n) / unitContribution : null
}

export function priceRenewal(input: RevenueInputs, renewal: Renewal) {
  const { price, customers, unitCost, lostPercent, sizePercent } = input
  const { start, end, days, frozen, path } = renewal
  const lossBps = Math.round(lostPercent * 100)
  if (price <= 0n || customers <= 0n || unitCost < 0n || unitCost > price ||
      !Number.isInteger(sizePercent) || sizePercent < 0 || sizePercent > 200 ||
      lossBps / 100 !== lostPercent || lostPercent < 0 || lostPercent > 100 ||
      !Number.isInteger(days) || days < 0 || days > 365) throw new RangeError('Invalid renewal assumptions')

  const sales = price * customers
  const target = sales * BigInt(sizePercent) / 100n
  // Future invoices are not collateral. Report the required capital separately.
  const hedge = openPosition(input, start, 'longUSD', target)
  const checks = path ? checkHistory(hedge, path) : null
  const risk = checks ? checks.breach ?? checks.worst : hedge.lots ? health(hedge, end, days, frozen) : null
  const close = risk?.reason ? null : closeHedge(hedge, end, days, frozen)
  const entryEUR = euroPrice(price, start)
  const listEUR = euroPrice(price, end)
  const higher = end.rates.EUR < start.rates.EUR
  const change = inUnits(start.rates.EUR - end.rates.EUR, end.rates.EUR)
  // Same euro buying power as at entry. Round down to a whole US cent so
  // the USD invoice never exceeds the cap or the original list price.
  const cappedPrice = higher ? price * end.rates.EUR / (start.rates.EUR * cent) * cent : price
  const cappedEUR = euroPrice(cappedPrice, end)
  const discount = (price - cappedPrice) * customers
  const lost = higher ? (customers * BigInt(lossBps) + bps / 2n) / bps : 0n
  const kept = customers - lost
  const list = strategy(kept * price, kept * unitCost)
  const listHedged = close ? strategy(list.sales, kept * unitCost, close.net) : null
  const capped = strategy(customers * cappedPrice, customers * unitCost)
  const hedged = close ? strategy(capped.sales, customers * unitCost, close.net) : null
  const withoutHedge = breakEven(discount, price - unitCost)
  // The hedge is opened against the original plan. Its P&L is identical
  // either way, so it cannot change the incremental value of a price cut.
  const lostSales = price * lost
  const lostContribution = (price - unitCost) * lost
  const capImpact = lostContribution - discount

  // A hedge loss cannot fund a discount. Excess gains do not imply that
  // the customer receives more than the required reduction.
  let funding = null
  if (close) {
    const gain = positive(close.net)
    const funded = gain < discount ? gain : discount
    const perCustomer = funded / (cent * customers) * cent
    const remaining = discount - close.net
    funding = {
      funded,
      fraction: discount ? inUnits(funded, discount) : null,
      remaining, // signed economic cost, including any hedge loss or excess gain
      fundedPrice: price - perCustomer,
      fundedEUR: euroPrice(price - perCustomer, end),
      breakEven: breakEven(remaining, price - unitCost),
    }
  }

  return { input, renewal, hedge, risk, close, sales, entryEUR, listEUR, cappedEUR, change,
    cappedPrice, discount, lost, lostSales, lostContribution, capImpact,
    list, listHedged, capped, hedged, withoutHedge, funding }
}
export type RevenueResult = ReturnType<typeof priceRenewal>

export function compareRevenue(result: RevenueResult) {
  const levels = [...new Set([0, 50, 100, 150, 200, result.input.sizePercent])].sort((a, b) => a - b)
  return levels.map(sizePercent => sizePercent === result.input.sizePercent
    ? result : priceRenewal({ ...result.input, sizePercent }, result.renewal))
}

// One separate cohort per start date. No summing or compounding overlapping
// results. Use the first available quote on or after the selected horizon.
export function renewalHistory(input: RevenueInputs, history: Market[], days: number) {
  const cutoff = Date.parse(history[history.length - 1].date) - 365 * dayMs
  const quotes = history.filter(m => Date.parse(m.date) >= cutoff)
  const results: RevenueResult[] = []
  let j = 0
  for (const [i, start] of quotes.entries()) {
    const earliest = Date.parse(start.date) + days * dayMs
    while (j < quotes.length && Date.parse(quotes[j].date) < earliest) j++
    if (j === quotes.length) break
    const end = quotes[j]
    results.push(priceRenewal(input, {
      start, end, path: quotes.slice(i, j + 1), frozen: false,
      days: (Date.parse(end.date) - Date.parse(start.date)) / dayMs,
    }))
  }
  const weaker = results.filter(r => r.discount > 0n)
  const complete = weaker.filter(r => r.close && r.hedge.lots > 0n)
  const helped = complete.filter(r => r.funding && r.funding.funded > 0n)
  const full = helped.filter(r => r.funding && r.funding.remaining <= 0n).length
  const failed = weaker.filter(r => !r.close).length
  const largest = weaker.reduce<RevenueResult | undefined>((top, r) =>
    !top || r.change > top.change ? r : top, undefined)
  const worstGap = complete.reduce<RevenueResult | undefined>((top, r) =>
    !top?.funding || (r.funding && r.funding.remaining > top.funding.remaining) ? r : top, undefined)
  const other = results.filter(r => !r.discount && r.hedge.lots > 0n)
  const losses = other.filter(r => r.close && r.close.net < 0n)
  const worstLoss = losses.reduce<RevenueResult | undefined>((top, r) =>
    !top?.close || (r.close && r.close.net < top.close.net) ? r : top, undefined)
  const otherStopped = other.filter(r => !r.close)
  return {
    results, largest, worstGap, weaker: weaker.length, complete: complete.length, helped: helped.length, full, failed,
    other: {
      complete: other.length - otherStopped.length, losses: losses.length, worstLoss,
      stopped: otherStopped.length, firstStop: otherStopped.at(0),
    },
  }
}

export type RenewalHistory = ReturnType<typeof renewalHistory>
