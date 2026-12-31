import type { LiquidityNetworkMeta } from '../api/liquidity'
import type { Messages } from '../i18n/sharing'
import { assetParts, shortAddress } from '../utils/format.ts'
import type { Network, TradingSummaryShareCardData } from './types'

export const NA = 'Unavailable'

export function tradingWindow(data: TradingSummaryShareCardData) {
  return data.window
}

export function networkInfo(network?: Partial<LiquidityNetworkMeta>): Network {
  const id = network?.chainId
  return {
    networkName: id === 42161 ? 'Arbitrum One' : id === 421614 ? 'Arbitrum Sepolia' : id ? `Chain ${String(id)}` : 'Arbitrum',
    assetSymbol: network?.settlementAssetSymbol,
    releaseVersion: network?.releaseVersion,
  }
}

export function traderName(account: string, username?: string | null) {
  const name = typeof username === 'string' ? username.trim().replace(/^@+/, '') : ''
  return name ? '@' + name : shortAddress(account.toLowerCase())
}

export function amount(raw: string | null | undefined, symbol = 'USDG', signed = false, compact = false) {
  const parts = assetParts(raw, true, compact)
  if (!parts) return NA
  const { sign, whole, fraction, suffix } = parts
  const prefix = sign === '-' ? '−' : signed ? sign : ''
  return prefix + whole.toLocaleString('en-US', { useGrouping: !suffix }) + '.' + fraction + suffix + ' ' + symbol
}

export function ratioPercent(pnl?: string | null, base?: string | null) {
  if (!pnl || !base || !/^-?\d+$/.test(pnl) || !/^\d+$/.test(base) || Number(base) <= 0) return null
  const result = Number(pnl) / Number(base) * 100
  return Number.isFinite(result) ? result : null
}

export function percent(value?: number | null, signed = true) {
  if (value == null || !Number.isFinite(value)) return NA
  const abs = Math.abs(value)
  const sign = value < 0 ? '−' : signed && value > 0 ? '+' : ''
  const magnitude = abs > 0 && abs < .0005 ? '<0.001' : abs.toFixed(abs > 0 && abs < .005 ? 3 : 2)
  return `${sign}${magnitude}%`
}

export function bpsPercent(bps?: number | null, signed = false) {
  return bps == null ? NA : percent(bps / 100, signed)
}

interface Lifecycle { netPnlAssets: string; peakMarginAssets?: string | null; roiBps?: number | null }

export function lifecyclePoints(data: Lifecycle) {
  // Prefer the published ROI. Recover precision if it rounded a move to zero.
  if (data.roiBps != null && data.roiBps !== 0) return data.roiBps / 100
  return ratioPercent(data.netPnlAssets, data.peakMarginAssets) ?? (data.roiBps == null ? null : data.roiBps / 100)
}

export function lifecycleReturn(data: Lifecycle) {
  return percent(lifecyclePoints(data))
}

// The API stores the inverse leg as an eight-decimal integer.
export function displayPrice(raw?: string | null) {
  if (!raw || !/^\d+(\.\d+)?$/.test(raw)) return null
  const value = raw.includes('.') ? Number(raw) : (200_000_000 - Number(raw)) / 1e8
  return value > 0 && value < 2 ? value : null
}

export function price(raw?: string | null) {
  return displayPrice(raw)?.toLocaleString('en-US', { minimumFractionDigits: 4, maximumFractionDigits: 5 }) ?? NA
}

// The browser supplies the selected route's formatters. Worker and CLI callers
// have no locale provider and keep the original English publishing profile.
export function cardNumbers(i18n?: Messages) {
  const fmt = i18n?.fmt
  const na = fmt ? '—' : NA
  function assets(raw: string | null | undefined, symbol?: string, signed = false, compact = false) {
    if (!fmt) return amount(raw, symbol, signed, compact)
    // Keep sub-cent precision even on unsigned notionals and balances.
    const format = compact ? fmt.formatSignedCompactAssets : fmt.formatSignedAssets
    const value = format(raw, symbol).replace(/^-/, '−')
    return signed ? value : value.replace(/^\+/, '')
  }
  function rate(points: number | null | undefined, signed = true) {
    if (!fmt) return percent(points, signed)
    if (points == null || !Number.isFinite(points)) return na
    const value = fmt.positionReturn(points)
    return signed ? value : value.replace(/^\+/, '')
  }
  function mark(raw?: string | null) {
    if (!fmt) return price(raw)
    const value = displayPrice(raw)
    return value == null ? na : fmt.number(value, { minimumFractionDigits: 4, maximumFractionDigits: 5 })
  }
  return {
    na, assets, rate, mark,
    bps: (value?: number | null, signed = false) => value == null ? na : rate(value / 100, signed),
    decimal: (value: number, digits: number) => fmt ? fmt.decimal(value, digits) : value.toFixed(digits),
  }
}
