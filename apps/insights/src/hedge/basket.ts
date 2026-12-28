import { currencies, indexCurrencies, type Currency, type IndexCurrency, type ReferenceDay } from './reference.ts'

// Match Plether.Pyth.Basket.basketComponents (Arbitrum One, Core v2.3.0).
// The effective shares change with spot prices. Each contribution is floored
// independently at the protocol's 8 decimals, before summation.
const coefficients: Record<IndexCurrency, [weightBps: bigint, base8: bigint]> = {
  EUR: [5760n, 117_500_000n],
  JPY: [1360n, 638_000n],
  GBP: [1190n, 134_480_000n],
  CAD: [910n, 72_880_000n],
  SEK: [420n, 10_860_000n],
  CHF: [360n, 126_100_000n],
}

export const priceScale = 100_000_000n
export const cap = 2n * priceScale
export const fxScale = 1_000_000_000_000n
export const dollar = 1_000_000n
export const bps = 10_000n
export type Rates = Record<Currency, bigint>
export type Shocks = Partial<Record<Currency, number>> // change in USD per currency unit, in basis points
export interface Market {
  date: string
  rates: Rates
  contributions: Record<IndexCurrency, bigint>
  raw: bigint
}

export function componentValue8(code: IndexCurrency, usdPerUnit8: bigint) {
  const [weight, base] = coefficients[code]
  return usdPerUnit8 * weight * 10_000n / base
}

function priceMarket(date: string, rates: Rates): Market {
  const contributions = {} as Market['contributions']
  let raw = 0n
  for (const code of indexCurrencies) {
    const spot8 = rates[code] * priceScale / fxScale
    contributions[code] = componentValue8(code, spot8)
    raw += contributions[code]
  }
  if (raw <= 0n || raw >= cap) throw new RangeError('Outside the PLXY price range')
  return { date, rates, contributions, raw }
}

function quote8(value: string) {
  const [whole, fraction = ''] = value.split('.')
  return BigInt(whole + fraction.padEnd(8, '0'))
}

export function referenceMarket(day: ReferenceDay): Market {
  const usd = quote8(day.USD)
  const rates = {} as Rates
  for (const code of currencies) {
    // All legs use the same ECB observation. Keep extra precision for
    // converting expenses in e.g. JPY, separate from the PLXY pricing rule.
    const perEuro = code === 'EUR' ? priceScale : quote8(day[code])
    rates[code] = usd * fxScale / perEuro
    // A one-cent expense must still cost at least one micro-dollar at −30%.
    if (rates[code] * 7n < fxScale / 1000n) throw new RangeError('FX quote too small for expense precision')
  }
  const market = priceMarket(day.date, rates)
  // Verify that the entire offered stress range has a valid positive PLXY price.
  shockedMarket(market, Object.fromEntries(indexCurrencies.map(code => [code, 3000])))
  return market
}

export function shockedMarket(start: Market, shocks: Shocks): Market {
  const rates = { ...start.rates }
  for (const code of currencies) {
    if (code === 'USD') continue
    const change = BigInt(shocks[code] ?? 0)
    if (change < -3000n || change > 3000n) throw new RangeError('Shock outside ±30%')
    rates[code] = rates[code] * (bps + change) / bps
  }
  return priceMarket(start.date, rates)
}

// Keep a quoted EUR/USD level exact. Rounding a move such as 1.10 → 1.00
// to a whole basis point before pricing would distort the per-invoice cap.
export function withEuroQuote(market: Market, usdPerEuro: bigint): Market {
  if (usdPerEuro <= 0n) throw new RangeError('Invalid EUR/USD quote')
  return priceMarket(market.date, { ...market.rates, EUR: usdPerEuro })
}

export function isIndexCurrency(code: Currency): code is IndexCurrency {
  return indexCurrencies.some(c => c === code)
}

export function contribution(market: Market, code: Currency) {
  return isIndexCurrency(code) ? market.contributions[code] : 0n
}

export function inUnits(value: bigint, scale = dollar): number {
  return Number(value) / Number(scale)
}
