import { bps, cap, fxScale, inUnits, shockedMarket, withEuroQuote, type Market, type Shocks } from './basket'
import { parseAmount } from './format'
import { initialPositionSettings } from './position'
import { indexCurrencies } from './reference'
import { priceRenewal, type Renewal, type RevenueInputs, type RevenueResult } from './revenue'
import { offsettingMoves, parallelMove } from './scenarios'

export const otherComponents = indexCurrencies.filter(c => c !== 'EUR')
export const fxPresets = ['To parity', 'EUR −10%', 'USD rally', 'Offsetting moves', 'EUR +10%', 'Flat FX'] as const
export type FxPreset = typeof fxPresets[number]

export interface RevenueStress {
  start: string
  end: string
  others: Shocks
  frozen: boolean
}

export interface RevenueSetup extends Omit<RevenueInputs, 'customers' | 'price' | 'unitCost'> {
  customers: string
  price: string
  unitCost: string
}

export const initialRevenue: RevenueSetup = {
  customers: '1000',
  price: '110',
  unitCost: '22',
  lostPercent: 0,
  sizePercent: 100,
  ...initialPositionSettings,
}

export const parity: RevenueStress = { start: '1.1000', end: '1.0000', others: {}, frozen: false }

export interface BusinessPlan {
  setup: RevenueSetup
  stress: RevenueStress
  mode: 'stress' | 'history'
  days: number
  selection: string
}

export const initialBusiness: BusinessPlan = {
  setup: initialRevenue, stress: parity, mode: 'stress', days: 30, selection: 'largest',
}

export function customerCount(text: string) {
  if (!/^(?:\d{1,9}|\d{1,3}(?:,\d{3}){1,2})$/.test(text.trim())) return null
  return BigInt(text.trim().replaceAll(',', '')) || null
}

export function revenueFields(setup: RevenueSetup) {
  const customers = customerCount(setup.customers)
  const price = parseAmount(setup.price)
  const unitCost = /^0+(?:\.0{1,2})?$/.test(setup.unitCost.trim()) ? 0n : parseAmount(setup.unitCost)
  return { customers, price, unitCost: price && unitCost !== null && unitCost > price ? null : unitCost }
}

export function parseRevenue(setup: RevenueSetup): RevenueInputs | null {
  const { customers, price, unitCost } = revenueFields(setup)
  if (!customers || !price || unitCost === null) return null
  return { ...setup, customers, price, unitCost }
}

export function fxText(value: bigint) {
  return inUnits(value, fxScale).toFixed(6).replace(/(\.\d{4})0{2}$/, '$1')
}

export function quote(text: string) {
  const cleaned = text.trim().replace(',', '.')
  if (!/^(?:\d(?:\.\d{0,6})?|\.\d{1,6})$/.test(cleaned)) return null
  const [whole, fraction = ''] = cleaned.split('.')
  const value = BigInt(whole + fraction.padEnd(12, '0'))
  return value >= fxScale / 10n ? value : null
}

export function revenuePreset(preset: FxPreset, latest: Market): Omit<RevenueStress, 'frozen'> {
  if (preset === 'To parity') return { start: parity.start, end: parity.end, others: {} }
  const move = preset === 'Flat FX' ? 0 : preset === 'EUR +10%' ? 1000 : -1000
  const shocks = preset === 'USD rally' ? parallelMove(move)
    : preset === 'Offsetting moves' ? offsettingMoves(latest, 'EUR', move) : {}
  const others = Object.fromEntries(otherComponents.map(code => [code, shocks[code] ?? 0]))
  const end = shockedMarket(latest, { EUR: move })
  return { start: fxText(latest.rates.EUR), end: fxText(end.rates.EUR), others }
}

// Override only the euro leg of the reference basket. A hypothetical change
// in the EUR/USD quote must never mechanically reprice the other five legs.
export function stressRenewal(latest: Market, scenario: RevenueStress, days: number): Renewal | null {
  const from = quote(scenario.start)
  const to = quote(scenario.end)
  if (!from || !to) return null
  try {
    const start = withEuroQuote(latest, from)
    const end = withEuroQuote(shockedMarket(latest, scenario.others), to)
    // An adverse closing adjustment must also fit in the PLXY price range.
    if (end.raw + end.raw * 6n / bps >= cap) return null
    return { start, end, days, frozen: scenario.frozen }
  } catch (error) {
    if (error instanceof RangeError) return null
    throw error
  }
}

// Hold the entered euro path and customer economics fixed. Only reprice the
// other five legs, at the same one-basis-point resolution as the sliders.
export function basketAlternatives(latest: Market, stress: RevenueStress, result: RevenueResult) {
  const { start, end, days } = result.renewal
  const parallel = Math.round(10_000 * inUnits(end.rates.EUR - start.rates.EUR, start.rates.EUR))
  const offset = Math.round(10_000 * inUnits(start.contributions.EUR - end.contributions.EUR,
    start.raw - start.contributions.EUR))
  const moves = [['Flat', 0], ['Follow EUR', parallel], ['Offset EUR', offset]] as const
  return moves.map(([label, move]) => {
    const others: Shocks = Object.fromEntries(otherComponents.map(code => [code, move]))
    const renewal = stressRenewal(latest, { ...stress, others }, days)
    const selected = otherComponents.every(code => (stress.others[code] ?? 0) === move)
    return { label, move, others, selected, outcome: renewal ? priceRenewal(result.input, renewal) : null }
  })
}
