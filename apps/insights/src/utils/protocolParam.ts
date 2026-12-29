import type { ProtocolParameterUnit } from '../api/protocol'
import { formatAssets, formatCompactAssets } from './format.ts'

const COMPACT_ASSET_THRESHOLD = 100_000_000_000n // 100,000 USDG in 1e6 units
const WAD_SCALE = 1_000_000_000_000_000_000n

export function formatProtocolParamValue(
  raw: string | null | undefined,
  unit: ProtocolParameterUnit,
): string {
  if (raw == null) return 'Unavailable'
  const trimmed = raw.trim()
  if (trimmed === '' || !/^\d+$/.test(trimmed)) return 'Unavailable'

  switch (unit) {
    case 'bps': {
      const bps = Number(trimmed)
      if (!Number.isSafeInteger(bps)) return 'Unavailable'
      const pct = (bps / 100).toFixed(2)
      const formattedBps = bps.toLocaleString('en-US')
      return `${pct}% (${formattedBps} bps)`
    }
    case 'wad': {
      const wad = BigInt(trimmed)
      const hundredthsPct = (wad * 10_000n + WAD_SCALE / 2n) / WAD_SCALE
      const whole = hundredthsPct / 100n
      const frac = hundredthsPct % 100n
      return `${whole.toString()}.${frac.toString().padStart(2, '0')}%`
    }
    case 'assets': {
      const units = BigInt(trimmed)
      return units >= COMPACT_ASSET_THRESHOLD
        ? formatCompactAssets(trimmed)
        : formatAssets(trimmed)
    }
    case 'seconds': {
      const total = Number(trimmed)
      if (!Number.isSafeInteger(total)) return 'Unavailable'
      if (total < 60) return `${String(total)}s`
      if (total % 86_400 === 0) {
        const days = total / 86_400
        const hours = total / 3_600
        return `${String(days)}d (${String(hours)}h)`
      }
      if (total % 3_600 === 0) {
        return `${String(total / 3_600)}h`
      }
      if (total % 60 === 0) {
        return `${String(total / 60)}m`
      }
      const mins = Math.floor(total / 60)
      const secs = total % 60
      return `${String(mins)}m ${String(secs)}s`
    }
    case 'count': {
      const count = Number(trimmed)
      if (!Number.isSafeInteger(count)) return 'Unavailable'
      return count.toLocaleString('en-US')
    }
  }
}

// Comparing two rounded values can make a genuine drift look unchanged.
// Keep the usual short labels unless finer units are necessary to see the change.
export function protocolComparison(previous: string | null, current: string | null, unit: ProtocolParameterUnit) {
  const oldValue = formatProtocolParamValue(previous, unit)
  const newValue = formatProtocolParamValue(current, unit)
  if (previous == null || current == null || oldValue === 'Unavailable' || newValue === 'Unavailable' ||
    (unit !== 'assets' && unit !== 'wad') || previous === current) return { oldValue, newValue }

  const roundedToZero = (raw: string, value: string) => value.startsWith('0.00') && BigInt(raw) !== 0n
  if (oldValue !== newValue && !roundedToZero(previous, oldValue) && !roundedToZero(current, newValue)) {
    return { oldValue, newValue }
  }
  const exact = (raw: string) => {
    const decimals = unit === 'assets' ? 6 : 16
    const digits = BigInt(raw).toString().padStart(decimals + 1, '0')
    const whole = BigInt(digits.slice(0, -decimals)).toLocaleString('en-US')
    const fraction = digits.slice(-decimals).replace(/0+$/, '').padEnd(2, '0')
    return whole + '.' + fraction + (unit === 'assets' ? ' USDG' : '%')
  }
  return { oldValue: exact(previous), newValue: exact(current) }
}
