import type { ProtocolParameterUnit } from '../api/protocol'
import type { Messages } from '../i18n/analytics'
import { assetParts, formatAssets, formatCompactAssets } from './format.ts'

const COMPACT_ASSET_THRESHOLD = 100_000_000_000n // 100,000 USDG in 1e6 units
const WAD_SCALE = 1_000_000_000_000_000_000n

function wadParts(value: bigint) {
  const hundredths = (value * 10_000n + WAD_SCALE / 2n) / WAD_SCALE
  return { whole: hundredths / 100n, fraction: (hundredths % 100n).toString().padStart(2, '0'), sign: '' }
}

// The CLI and card renderer import this module without a React runtime.
// Their source-language output stays independent of the browser preference.
export function formatProtocolParamValue(
  raw: string | null | undefined,
  unit: ProtocolParameterUnit,
  i18n?: Messages,
): string {
  const unavailable = () => i18n?.t('analytics.unit.unavailable') ?? 'Unavailable'
  const trimmed = raw?.trim()
  if (!trimmed || !/^\d+$/.test(trimmed)) return unavailable()
  const fmt = i18n?.fmt
  switch (unit) {
    case 'bps': {
      const bps = Number(trimmed)
      if (!Number.isSafeInteger(bps)) return unavailable()
      if (i18n) {
        return i18n.t('analytics.parameter.bps', {
          percent: i18n.fmt.percent(bps / 100), points: i18n.fmt.number(bps),
        })
      }
      return `${(bps / 100).toFixed(2)}% (${bps.toLocaleString('en-US')} bps)`
    }
    case 'wad': {
      const parts = wadParts(BigInt(trimmed))
      return fmt ? fmt.fixed(parts, 'percent') : `${parts.whole.toString()}.${parts.fraction}%`
    }
    case 'assets': {
      return BigInt(trimmed) >= COMPACT_ASSET_THRESHOLD
        ? (fmt?.formatCompactAssets ?? formatCompactAssets)(trimmed)
        : (fmt?.formatAssets ?? formatAssets)(trimmed)
    }
    case 'seconds': {
      const total = Number(trimmed)
      if (!Number.isSafeInteger(total)) return unavailable()
      const duration = (key: 'days' | 'hours' | 'minutes' | 'seconds', n: number) =>
        fmt ? fmt.unit(key, n) : String(n) + key[0]
      if (total < 60) return duration('seconds', total)
      if (total % 86_400 === 0) {
        const days = duration('days', total / 86_400)
        const hours = duration('hours', total / 3_600)
        return i18n ? i18n.t('analytics.parameter.days', { days, hours }) : `${days} (${hours})`
      }
      if (total % 3_600 === 0) return duration('hours', total / 3_600)
      const minutes = duration('minutes', Math.floor(total / 60))
      return total % 60 === 0 ? minutes : minutes + ' ' + duration('seconds', total % 60)
    }
    case 'count': {
      const count = BigInt(trimmed)
      return fmt ? fmt.number(count) : count.toLocaleString('en-US')
    }
  }
}

// Compare rounded components, not localized labels. Surface the exact
// difference when a change would disappear, including a nonzero value
// that rounds to zero. The same decision applies to every locale and card.
export function protocolComparison(
  previous: string | null,
  current: string | null,
  unit: ProtocolParameterUnit,
  i18n?: Messages,
) {
  const oldValue = formatProtocolParamValue(previous, unit, i18n)
  const newValue = formatProtocolParamValue(current, unit, i18n)
  if ((unit !== 'assets' && unit !== 'wad') || previous === current ||
      !previous || !current || !/^\d+$/.test(previous.trim()) || !/^\d+$/.test(current.trim())) {
    return { oldValue, newValue }
  }

  function rounded(raw: string) {
    const value = BigInt(raw)
    if (unit === 'wad') return { ...wadParts(value), suffix: '' }
    return assetParts(value.toString(), false, value >= COMPACT_ASSET_THRESHOLD)
  }

  const before = rounded(previous)
  const after = rounded(current)
  if (!before || !after) return { oldValue, newValue }
  const hidden = (parts: typeof before, raw: string) =>
    !parts.suffix && parts.whole === 0n && parts.fraction === '00' && BigInt(raw) !== 0n
  const same = before.whole === after.whole && before.fraction === after.fraction && before.suffix === after.suffix
  if (!same && !hidden(before, previous) && !hidden(after, current)) return { oldValue, newValue }

  const exact = (raw: string) => {
    const decimals = unit === 'assets' ? 6 : 16
    const digits = BigInt(raw).toString().padStart(decimals + 1, '0')
    const whole = BigInt(digits.slice(0, -decimals))
    const fraction = digits.slice(-decimals).replace(/0+$/, '').padEnd(2, '0')
    if (i18n) {
      return i18n.fmt.fixed({ whole, fraction, sign: '' }, unit === 'assets' ? 'decimal' : 'percent', true)
        + (unit === 'assets' ? ' ' + i18n.assetSymbol : '')
    }
    return whole.toLocaleString('en-US') + '.' + fraction + (unit === 'assets' ? ' USDG' : '%')
  }
  return { oldValue: exact(previous), newValue: exact(current) }
}
