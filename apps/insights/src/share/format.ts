import type { LiquidityNetworkMeta } from '../api/liquidity'
import { formatSignedAssets, formatSignedCompactAssets, shortAddress } from '../utils/format.ts'
import type { Network, TradingSummaryShareCardData } from './types'

export const NA = 'Unavailable'

export function tradingWindow(data: TradingSummaryShareCardData) {
  return data.window ?? (/7d|weekly/i.test(data.periodLabel) ? '7d' : '24h')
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
  const formatted = (compact ? formatSignedCompactAssets : formatSignedAssets)(raw)
  if (formatted === '—') return NA
  const digits = formatted.replace(/^-/, '−').replace(/ USDG$/, '')
  return (signed ? digits : digits.replace(/^\+/, '')) + ' ' + symbol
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

export function lifecycleReturn(data: { netPnlAssets: string; peakMarginAssets?: string | null; roiBps?: number | null }) {
  // Prefer the published ROI. Recover precision if it rounded a move to zero.
  if (data.roiBps != null && data.roiBps !== 0) return bpsPercent(data.roiBps, true)
  const exact = ratioPercent(data.netPnlAssets, data.peakMarginAssets)
  return exact == null ? bpsPercent(data.roiBps, true) : percent(exact)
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
