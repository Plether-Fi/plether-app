import { dollar } from './basket'
import type { Currency } from './reference'
import { runwayDays, type Hedge, type Valuation } from './simulation'

const numberFormats = new Map<number, Intl.NumberFormat>()

export function number(value: number, precision = 0) {
  let formatter = numberFormats.get(precision)
  if (!formatter) {
    formatter = new Intl.NumberFormat('en-US', { minimumFractionDigits: precision, maximumFractionDigits: precision })
    numberFormats.set(precision, formatter)
  }
  return formatter.format(Math.abs(value) < 0.5 * 10 ** -precision ? 0 : value)
}

export function signed(value: number, digits = 1) {
  const magnitude = number(Math.abs(value), digits)
  return (magnitude === number(0, digits) ? '' : value < 0 ? '−' : '+') + magnitude
}

const integer = new Intl.NumberFormat('en-US')

// Price × customer count can exceed Number's exact integer range. Keep
// the six-decimal amount intact until rounding for display.
export function usd(amount: bigint, showSign = false, precision: 0 | 2 = 2) {
  const absolute = amount < 0n ? -amount : amount
  const sign = amount < 0n ? '−' : amount > 0n && showSign ? '+' : ''
  const cent = dollar / 100n
  if (absolute > 0n && absolute < cent) return sign + '<$0.01'
  if (precision === 0 && absolute >= dollar) return sign + '$' + integer.format((absolute + dollar / 2n) / dollar)
  const cents = (absolute + cent / 2n) / cent
  return sign + '$' + integer.format(cents / 100n) + '.' + String(cents % 100n).padStart(2, '0')
}

export function fundedPercent(fraction: number) {
  if (fraction > 0 && fraction < 0.0005) return '<0.1%'
  if (fraction < 1 && fraction >= 0.9995) return '>99.9%'
  return number(100 * fraction, 1) + '%'
}

export function color(value: bigint | number) {
  return value > 0 ? 'text-positive' : value < 0 ? 'lab-loss' : 'text-content-primary'
}

const dates = new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'short', year: 'numeric', timeZone: 'UTC' })
export function prettyDate(date: string) {
  return dates.format(new Date(date))
}

export type Metric = 'months' | 'power'

export function unit(hedge: Hedge, metric: Metric): string {
  if (metric === 'months') return 'months'
  const { expenses } = hedge.input
  return expenses.length === 1 ? expenses[0].currency : 'start USD'
}

export function metricAmount(value: number, metric: Metric) {
  return number(value, metric === 'months' || Math.abs(value) < 1000 ? 2 : 0)
}

export function powerChange(point: Valuation, metric: Metric) {
  if (!point.hedged) return null
  return metric === 'months'
    ? runwayDays(point)
    : point.hedged.power - point.plain.power
}

export function rate(value: number) {
  return number(value, value < 0.01 ? 7 : value < 0.1 ? 6 : 4)
}

// Format display values only. Keep valid user-entered cents independent of
// floating-point conversions and reject ambiguous groupings instead of guessing.
export function parseAmount(text: string): bigint | null {
  const cleaned = text.trim()
  if (!/^(?:\d{1,12}|\d{1,3}(?:,\d{3}){1,3})(?:\.\d{1,2})?$/.test(cleaned)) return null
  const [whole, fraction = ''] = cleaned.replaceAll(',', '').split('.')
  const amount = BigInt(whole) * dollar + BigInt(fraction.padEnd(6, '0'))
  return amount > 0n ? amount : null
}

export function formatInput(value: string) {
  return parseAmount(value) === null ? value : value.replaceAll(',', '').replace(/^(\d+)(.*)$/, (_, digits: string, rest: string) =>
    digits.replace(/\B(?=(\d{3})+(?!\d))/g, ',') + rest)
}

const names = new Intl.DisplayNames('en', { type: 'currency' })
export const currencyName = (code: Currency) => names.of(code) ?? code
