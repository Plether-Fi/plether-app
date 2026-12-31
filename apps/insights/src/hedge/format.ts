import { english } from '../i18n'
import { dollar } from './basket'
import { formatInput } from './input'
import type { Currency } from './reference'
import { runwayDays, type Valuation } from './simulation'

export type Metric = 'months' | 'power'

export function color(value: bigint | number) {
  return value > 0 ? 'text-positive' : value < 0 ? 'lab-loss' : 'text-content-primary'
}

export function powerChange(point: Valuation, metric: Metric) {
  if (!point.hedged) return null
  return metric === 'months' ? runwayDays(point) : point.hedged.power - point.plain.power
}

export function sandboxFormatters({ locale, fmt }: Pick<typeof english, 'locale' | 'fmt'>) {
  const names = new Intl.DisplayNames(locale, { type: 'currency' })
  const number = (value: number | bigint, precision = 0) => fmt.number(
    typeof value === 'number' && Math.abs(value) < 0.5 * 10 ** -precision ? 0 : value,
    { minimumFractionDigits: precision, maximumFractionDigits: precision },
  )

  function signed(value: number, digits = 1) {
    const magnitude = number(Math.abs(value), digits)
    return fmt.ltr((magnitude === number(0, digits) ? '' : value < 0 ? '−' : '+') + magnitude)
  }

  // Reuse currency placement but round the six-decimal amount as an integer.
  // A large customer count times a price can exceed Number's exact range.
  const patterns = new Map<string, Intl.NumberFormatPart[]>()
  function money(amount: bigint, currency: 'USD' | 'EUR', showSign = false, precision: 0 | 2 = 2) {
    const absolute = amount < 0n ? -amount : amount
    const sign = amount < 0n ? '−' : amount > 0n && showSign ? '+' : ''
    const cent = dollar / 100n
    const tiny = absolute > 0n && absolute < cent
    const cents = tiny ? 1n : (absolute + cent / 2n) / cent
    const coarse = precision === 0 && absolute >= dollar
    const value = coarse ? number((absolute + dollar / 2n) / dollar) : fmt.fixed({
      whole: cents / 100n, fraction: String(cents % 100n).padStart(2, '0'), sign: '',
    }, 'decimal', true)
    let pattern = patterns.get(currency)
    if (!pattern) {
      pattern = new Intl.NumberFormat(locale, {
        style: 'currency', currency, maximumFractionDigits: 0,
      }).formatToParts(1)
      patterns.set(currency, pattern)
    }
    const display = pattern.map(p => p.type === 'integer' ? value : p.value).join('')
    return fmt.ltr(sign + (tiny ? '<' : '') + display)
  }

  const percentPattern = new Intl.NumberFormat(locale, { style: 'percent' }).formatToParts(0.01)
  function percent(value: number, digits = 1, withSign = false) {
    const magnitude = number(Math.abs(value), digits)
    // Keep the sign outside the localized percentage, including a leading percent symbol.
    const sign = magnitude === number(0, digits) ? '' : value < 0 ? (withSign ? '−' : '-') : withSign ? '+' : ''
    return fmt.ltr(sign + percentPattern.map(part => part.type === 'integer' ? magnitude : part.value).join(''))
  }

  function percentInput(value: number) {
    return percent(value, String(value).split('.').at(1)?.length ?? 0)
  }

  function fundedPercent(fraction: number) {
    if (fraction > 0 && fraction < 0.0005) return '<' + percent(0.1)
    if (fraction < 1 && fraction >= 0.9995) return '>' + percent(99.9)
    return percent(100 * fraction)
  }

  return {
    number, signed, percent, percentInput, fundedPercent,
    usd: (amount: bigint, showSign = false, digits: 0 | 2 = 2) => money(amount, 'USD', showSign, digits),
    euro: (amount: bigint) => money(amount, 'EUR'),
    amount: (value: bigint) => money(value, 'USD', false, value % dollar ? 2 : 0),
    prettyDate: (date: string) => fmt.date(new Date(date), { day: 'numeric', month: 'short', year: 'numeric' }),
    windowDate: (date: string) => fmt.date(new Date(date), {
      day: 'numeric', month: locale === 'de-DE' ? 'numeric' : 'short', year: 'numeric',
    }),
    metricAmount: (value: number, metric: Metric) => number(value, metric === 'months' || Math.abs(value) < 1000 ? 2 : 0),
    rate: (value: number) => number(value, value < 0.01 ? 7 : value < 0.1 ? 6 : 4),
    currencyName: (code: Currency) => names.of(code) ?? code,
    formatInput: (value: Parameters<typeof formatInput>[0]) => formatInput(value, locale),
  }
}

export const { usd, fundedPercent, prettyDate } = sandboxFormatters(english)
export { parseAmount } from './input'
