import type { Translate, english } from '..'
import type messages from './en.json'
import { tradeAmountParts } from '../../utils/tradeBreakdown'
import { classifyLiquidationBuffer, describeDirectionalBias } from '../../utils/positionFormat'

type Raw = string | null | undefined
type Metric = number | null | undefined
type Translator = Translate<keyof typeof messages>
const valid = (value: Metric): value is number => value != null && Number.isFinite(value)
const nonnegative = (value: Metric): value is number => valid(value) && value >= 0

export function analyticsFormatters(fmt: typeof english.fmt, t: Translator, assetSymbol: string) {
  const { fixed, number, decimal, percent } = fmt
  const unavailable = () => t('analytics.unit.unavailable')
  const bps = (value: Metric, signed = false, digits = 2) => valid(value) ? percent(value / 100, digits, signed) : '—'
  const unit = (key: 'days' | 'hours' | 'minutes' | 'seconds', value: number, useGrouping = false) =>
    t(`analytics.unit.${key}`, { value: number(value, { useGrouping }) })

  function duration(seconds: number, mode: 'compact' | 'uptime' | 'age' | 'elapsed') {
    const days = Math.floor(seconds / 86400)
    const hours = Math.floor(seconds / 3600)
    const mins = Math.floor(seconds / 60)
    if (mode === 'age' && hours >= 48) return unit('days', days)
    const keepZero = mode === 'uptime'
    if (days && (mode === 'compact' || keepZero)) {
      return unit('days', days) + (hours % 24 || keepZero ? ' ' + unit('hours', hours % 24) : '')
    }
    if (hours) return unit('hours', hours) + (mins % 60 || keepZero ? ' ' + unit('minutes', mins % 60) : '')
    if (mins) return unit('minutes', mins) + (seconds % 60 && (mode === 'age' || mode === 'elapsed') ? ' ' + unit('seconds', seconds % 60) : '')
    return unit('seconds', seconds)
  }

  function formatRunwayHours(hours: Metric) {
    if (!nonnegative(hours)) return t('analytics.unit.noBurn')
    if (hours < 24) return unit('hours', hours)
    const days = Math.floor(hours / 24)
    return unit('days', days, true) + (days < 7 && hours % 24 ? ' ' + unit('hours', hours % 24) : '')
  }

  // Never coerce a scaled balance to a JS number. Shares and prices truncate
  // at their display precision. Gas amounts round to the nearest displayed unit.
  function scaled(raw: bigint, decimals: number, digits: number, round = false) {
    const magnitude = raw < 0n ? -raw : raw
    const scale = 10n ** BigInt(decimals)
    const granularity = 10n ** BigInt(digits)
    const value = (magnitude * granularity + (round ? scale / 2n : 0n)) / scale
    const fraction = digits ? (value % granularity).toString().padStart(digits, '0') : ''
    return fixed({ whole: value / granularity, fraction, sign: raw < 0n ? '-' : '' }, 'decimal', true)
  }

  function eth(raw: Raw, digits = 4, showTiny = false) {
    const text = raw?.trim()
    if (!text || !/^\d+$/.test(text)) return unavailable()
    const value = BigInt(text)
    if (showTiny && value > 0n && value * 10n ** BigInt(digits) < 5n * 10n ** 17n) {
      return '< ' + scaled(1n, digits, digits) + ' ETH'
    }
    return scaled(value, 18, digits, true) + ' ETH'
  }

  function formatTradeAssets(value: bigint, signed = false, exact = false, symbol = assetSymbol) {
    const { sign, tiny, whole, fraction } = tradeAmountParts(value, signed, exact)
    const amount = fixed({ whole, fraction, sign: '' }, 'decimal', true)
    return fmt.ltr(sign + (tiny ? '<' : '') + amount + (symbol ? ' ' + symbol : ''))
  }

  function receiptParts(value: bigint, signed: boolean, symbol: string) {
    const { sign, whole, fraction } = tradeAmountParts(value, signed, true)
    return {
      primary: sign + fixed({ whole, fraction: fraction.slice(0, 2), sign: '' }, 'decimal', true),
      subCents: number(BigInt(fraction.slice(2)), { useGrouping: false, minimumIntegerDigits: 4 }),
      unit: ' ' + symbol,
    }
  }

  function liquidationBuffer(value: Metric) {
    const { tone } = classifyLiquidationBuffer(value)
    const label = tone === 'negative' ? t('analytics.risk.critical')
      : tone === 'warning' ? t('analytics.risk.tight') : tone === 'positive' ? t('analytics.risk.safe') : unavailable()
    return { tone, label, text: bps(value) }
  }

  function directionalBias(value: Metric) {
    const { tone } = describeDirectionalBias(value)
    const label = tone === 'positive' ? t('analytics.bias.long') : tone === 'negative' ? t('analytics.bias.short')
      : valid(value) ? t('analytics.bias.balanced') : t('analytics.bias.none')
    return { label, tone }
  }

  function multiple(value: Metric, leverage: boolean) {
    if (!valid(value) || (leverage && value <= 0)) return '—'
    const ratio = value / 100
    const digits = leverage ? (ratio >= 100 ? 0 : ratio < 10 ? 2 : 1) : ratio >= 100 ? 1 : 2
    return decimal(ratio, digits) + '×'
  }

  return {
    ...fmt,
    formatAssets: (value: Raw, symbol = assetSymbol) => fmt.formatAssets(value, symbol),
    formatCompactAssets: (value: Raw, symbol = assetSymbol) => fmt.formatCompactAssets(value, symbol),
    formatSignedAssets: (value: Raw, symbol = assetSymbol) => fmt.formatSignedAssets(value, symbol),
    formatSignedCompactAssets: (value: Raw, symbol = assetSymbol) => fmt.formatSignedCompactAssets(value, symbol),
    unit, scaled, formatRunwayHours, formatTradeAssets, receiptParts,
    positionReturn(points: number) {
      // Retain the share renderer’s extra precision for tiny non-zero returns.
      const magnitude = Math.abs(points)
      const sign = points < 0 ? '−' : points > 0 ? '+' : ''
      if (magnitude > 0 && magnitude < 0.0005) return fmt.ltr(sign + '<' + percent(0.001, 3))
      return fmt.ltr(sign + percent(magnitude, magnitude > 0 && magnitude < 0.005 ? 3 : 2))
    },
    classifyLiquidationBuffer: liquidationBuffer,
    describeDirectionalBias: directionalBias,
    formatRateBps: bps,
    formatBpsPercent: bps,
    formatPositionBpsPercent: bps,
    formatPoolBpsPercent: (value: Metric, digits = 1) => bps(value, false, digits),
    formatTakeRateBpsX100: (value: Metric) => valid(value)
      ? t('analytics.unit.bps', { value: decimal(value / 100, 2) }) : '—',
    formatEthWei: (raw: Raw) => eth(raw),
    formatSponsoredEthWei: (raw: Raw, digits = 4) => eth(raw, digits, true),
    formatVaultShares: (raw: Raw, decimals = 9) => raw && /^\d+$/.test(raw)
      ? t('analytics.unit.shares', { value: scaled(BigInt(raw), decimals, 2) }) : unavailable(),
    formatPlxyQuantity: (raw: Raw) => raw && /^\d+$/.test(raw) ? scaled(BigInt(raw), 18, 2) + ' PLXY' : unavailable(),
    formatSharePriceWad: (raw: Raw, symbol = assetSymbol) => raw && /^-?\d+$/.test(raw)
      ? scaled(BigInt(raw), 18, 4) + ' ' + symbol : '—',
    formatLeverageX100: (raw: Metric) => multiple(raw, true),
    formatTurnoverX100: (raw: Metric) => multiple(raw, false),
    formatDurationCompact: (s: Metric) => nonnegative(s) ? duration(Math.floor(s), 'compact') : '—',
    formatDurationSeconds: (s: Metric) => nonnegative(s) ? duration(Math.round(s), 'elapsed') : unavailable(),
    formatUptimeSeconds: (s: Metric) => nonnegative(s) ? duration(Math.floor(s), 'uptime') : '—',
    formatAgeDuration: (s: Metric) => nonnegative(s)
      ? t('analytics.unit.ago', { duration: duration(Math.floor(s), 'age') }) : '—',
    formatLatencyMs: (ms: Metric) => !nonnegative(ms) ? '—'
      : ms >= 1000 ? t('analytics.unit.seconds', { value: decimal(ms / 1000, 2) }) : decimal(Math.round(ms)) + ' ms',
    formatBytes(raw: Raw | number) {
      const bytes = Number(raw)
      if (raw == null || !nonnegative(bytes)) return '—'
      if (bytes >= 1024 ** 3) return decimal(bytes / 1024 ** 3, 2) + ' GiB'
      if (bytes >= 1024 ** 2) return decimal(bytes / 1024 ** 2, 1) + ' MiB'
      if (bytes >= 1024) return decimal(bytes / 1024, 1) + ' KiB'
      return decimal(Math.round(bytes)) + ' B'
    },
    formatCapShare: (pct: number) => pct > 0 && pct < 1 ? '<' + percent(1, 0) : percent(Math.max(0, Math.round(pct)), 0),
    formatBasketImpactBps(value: number) {
      const clamped = Math.max(0, value)
      const tiny = clamped > 0 && clamped < 0.01
      const amount = (tiny ? '<±' : '±') + decimal(tiny ? 0.01 : clamped, clamped < 10 ? 2 : 1)
      return t('analytics.unit.bps', { value: amount })
    },
  }
}
