import { returnParts } from '../divisions/engine'
import { assetParts, countdownParts, formatPrice } from '../utils/format'
import type { Locale, Translate } from './index'

type Raw = string | null | undefined

export function createFormatters(locale: Locale, t: Translate) {
  const numbers = new Map<string, Intl.NumberFormat>()
  const dates = new Map<string, Intl.DateTimeFormat>()
  let alternatives: Intl.ListFormat | undefined
  const english = locale === 'en' || locale === 'en-XA'

  function numberFormat(options: Intl.NumberFormatOptions) {
    const key = JSON.stringify(options)
    let formatter = numbers.get(key)
    if (!formatter) {
      formatter = new Intl.NumberFormat(english ? 'en-US' : locale, options)
      numbers.set(key, formatter)
    }
    return formatter
  }

  function number(value: number | bigint, options: Intl.NumberFormatOptions = {}) {
    return numberFormat(options).format(value)
  }

  function or(items: string[]) {
    alternatives ??= new Intl.ListFormat(english ? 'en-US' : locale, { type: 'disjunction' })
    return alternatives.format(items)
  }

  function dateFormat(options: Intl.DateTimeFormatOptions = {}, profile: 'en-GB' | 'en-US' = 'en-GB') {
    const key = profile + JSON.stringify(options)
    let formatter = dates.get(key)
    if (!formatter) {
      formatter = new Intl.DateTimeFormat(english ? profile : locale, { timeZone: 'UTC', ...options })
      dates.set(key, formatter)
    }
    return formatter
  }

  function date(value: Date, options: Intl.DateTimeFormatOptions = {}, profile?: 'en-GB' | 'en-US') {
    return dateFormat(options, profile).format(value)
  }

  function dateParts(value: Date, options: Intl.DateTimeFormatOptions) {
    return dateFormat(options).formatToParts(value)
  }

  // Use a signed sample only for the locale's punctuation, sign and percent placement.
  // Both digit groups come from the already rounded value, including signed sub-cents.
  function fixed(
    { whole, fraction, sign }: { whole: bigint; fraction: string; sign: string },
    style: 'decimal' | 'percent',
    useGrouping = false,
  ) {
    const pattern = numberFormat({
      style,
      signDisplay: sign ? 'always' : 'auto',
      minimumFractionDigits: fraction.length,
      maximumFractionDigits: fraction.length,
    })
    return pattern.formatToParts(sign === '-' ? -1 : 1).map(part => {
      if (part.type === 'integer') return number(whole, { useGrouping })
      if (part.type === 'fraction') return number(BigInt(fraction), { useGrouping: false, minimumIntegerDigits: fraction.length })
      return part.value
    }).join('')
  }

  // Preserve toFixed rounding (including negative results that round to zero).
  function decimal(value: number, digits = 0) {
    if (!Number.isFinite(value)) return '—'
    if (Math.abs(value) >= 1e21) return number(value, { useGrouping: false })
    const [whole, fraction = ''] = Math.abs(value).toFixed(digits).split('.')
    return fixed({ whole: BigInt(whole), fraction, sign: value < 0 ? '-' : '' }, 'decimal')
  }

  // The RTL preview keeps signs, compact suffixes and currency codes in
  // reading order inside prose. Never use these strings for wire data.
  const ltr = (value: string) => locale === 'ar-XB' ? '\u2066' + value + '\u2069' : value

  function assets(value: Raw, signed: boolean, compact: boolean, symbol = 'USDG') {
    const parts = assetParts(value, signed, compact)
    if (!parts) return '—'
    const amount = fixed(parts, 'decimal', !parts.suffix)
    const display = parts.suffix === 'K' ? t('formats.thousands', { amount })
      : parts.suffix === 'M' ? t('formats.millions', { amount })
        : parts.suffix === 'B' ? t('formats.billions', { amount }) : amount
    return ltr(symbol ? `${display} ${symbol}` : display)
  }

  function percent(points: number, digits = 2, signed = false) {
    if (!Number.isFinite(points)) return '—'
    const sign = points < 0 ? '-' : signed && points > 0 ? '+' : ''
    const magnitude = Math.abs(points)
    const [whole, fraction = ''] = magnitude.toFixed(digits).split('.')
    return ltr(fixed({ whole: BigInt(magnitude >= 1e21 ? magnitude : whole), fraction, sign }, 'percent'))
  }

  function formatReturn(pnl: string, capital: string) {
    const parts = returnParts(pnl, capital)
    return parts ? fixed(parts, 'percent') : '—'
  }

  function formatUtc(value: Raw, withSeconds = false) {
    const time = value ? Date.parse(value) : NaN
    if (!Number.isFinite(time)) return t('formats.unavailable')
    return date(new Date(time), {
      day: 'numeric', month: 'short', year: 'numeric',
      hourCycle: 'h23', hour: '2-digit', minute: '2-digit', second: withSeconds ? '2-digit' : undefined, timeZoneName: 'short',
    })
  }

  function formatTimeAgo(value: Raw, nowMs = Date.now()) {
    const time = value ? Date.parse(value) : NaN
    if (!Number.isFinite(time)) return '—'
    const seconds = Math.max(0, Math.floor((nowMs - time) / 1000))
    if (seconds < 5) return t('formats.justNow')
    if (seconds < 60) return t('formats.secondsAgo', { count: seconds })
    if (seconds < 3600) return t('formats.minutesAgo', { count: Math.floor(seconds / 60) })
    if (seconds < 86_400) return t('formats.hoursAgo', { count: Math.floor(seconds / 3600) })
    if (seconds < 30 * 86_400) return t('formats.daysAgo', { count: Math.floor(seconds / 86_400) })
    return date(new Date(time), { day: 'numeric', month: 'short' })
  }

  return {
    number, date, dateParts, or, percent, fixed, decimal, ltr, formatReturn, formatTimeAgo,
    numberParts: (value: number, options: Intl.NumberFormatOptions) => numberFormat(options).formatToParts(value),
    block: (value: Raw) => value && /^\d+$/.test(value) ? number(BigInt(value)) : '—',
    // Source release dates have no time of day. Preserve ISO in English and
    // use an explicit UTC anchor so they cannot move with the viewer's zone.
    calendarDay(iso: string) {
      if (english || !/^\d{4}-\d{2}-\d{2}$/.test(iso)) return iso
      const day = new Date(iso + 'T00:00:00Z')
      if (!Number.isFinite(day.getTime()) || !day.toISOString().startsWith(iso)) return iso
      return date(day, { year: 'numeric', month: 'short', day: 'numeric', calendar: 'gregory' })
    },
    formatCountdown(target: string, now: number) {
      const { days, hours, minutes, finalSeconds } = countdownParts(target, now)
      const padded = (value: number) => number(value, { minimumIntegerDigits: 2 })
      return t('shared.timer.countdown', {
        days: number(days, { useGrouping: false }),
        hours: padded(hours), minutes: padded(minutes), seconds: padded(finalSeconds),
      })
    },
    formatUtc: (value: Raw) => formatUtc(value),
    formatUtcWithSeconds: (value: Raw) => formatUtc(value, true),
    formatTimeSecondsUtc: (value: Raw) => {
      const ms = value ? Date.parse(value) : NaN
      return Number.isFinite(ms) ? date(new Date(ms), { hourCycle: 'h23', hour: '2-digit', minute: '2-digit', second: '2-digit' }) : '—'
    },
    formatAssets: (value: Raw, symbol?: string) => assets(value, false, false, symbol),
    formatCompactAssets: (value: Raw, symbol?: string) => assets(value, false, true, symbol),
    formatSignedAssets: (value: Raw, symbol?: string) => assets(value, true, false, symbol),
    formatSignedCompactAssets: (value: Raw, symbol?: string) => assets(value, true, true, symbol),
    formatPrice: (value: Raw) => formatPrice(value, number),
    formatRoi: (bps: number | null | undefined) => bps == null ? '—' : percent(bps / 100, 2, true),
  }
}
