import { amount, bpsPercent, NA, tradingWindow } from './format.ts'
import { INK, LONG, PEACH, PLUM, SHORT, SUBTLE, WARNING, fit } from './frame.ts'
import { join, timestamp, type Artwork, type CardLayout } from './layout.ts'
import type { LiquidityEfficiencyShareCardData, TradingSummaryShareCardData } from './types'

function multiple(value?: number | null) {
  return value == null || !Number.isFinite(value) ? NA : value.toFixed(2) + '×'
}

function turnover(data: LiquidityEfficiencyShareCardData, layout: CardLayout): Artwork {
  const { accent, heading, highlights, label, pair } = layout
  const stamp = timestamp(data, data.observedAt)
  const value = multiple(data.turnover24hX100 == null ? null : data.turnover24hX100 / 100)
  const yield7d = bpsPercent(data.annualizedFeeYield7dBps)
  const title = 'Pool turnover · 24h'
  const fee = '7d fee yield, annualized'
  // The pool API supplies 28 six-hour buckets, including the current one.
  // Keep the entire week on the x axis, even if some observations are missing.
  const history = data.turnoverSeries ?? []
  const observed = Date.parse(data.observedAt ?? '')
  const interval = 6 * 3_600_000
  const span = 28 * interval
  const end = Number.isFinite(observed) ? (Math.floor(observed / interval) + 1) * interval : history.at(-1)?.end ?? 0
  const start = end - span
  const series = history.filter(point => point.start >= start && point.end <= end)
  const peak = series.length ? Math.max(...series.map(point => point.value)) : null
  let bars = ''
  // A pair of wide bars can read as the metric comparison above the chart.
  if (peak != null && peak > 0 && series.length >= 4) {
    bars = `<g data-chart="turnover">${series.map(bucket => {
      const height = 65 * bucket.value / peak
      const x = 60 + (bucket.start - start) / span * 1080
      const width = (bucket.end - bucket.start) / span * 1080
      return `<rect x="${String(x)}" y="${String(493 - height)}" width="${String(width * (highlights ? .87 : .94))}" height="${String(height)}" fill="${highlights ? PLUM : PEACH}"/>`
    }).join('')}</g>`
  }
  const avg = data.turnover7dAvgDailyX100
  const average = avg == null ? '' : '7d daily avg ' + multiple(avg / 100)
  const high = peak == null ? '' : 'Peak daily rate ' + multiple(peak)
  const leftSize = fit(value, 118, 493)
  const rightSize = fit(yield7d, 106, 525)
  const y = bars ? (highlights ? 339 : 344) : 381
  return {
    section: 'Liquidity', stamp,
    body: heading(title, { y: highlights ? 218 : 229 }) +
      label(value, 60, y, leftSize, value === NA ? SUBTLE : accent) +
      label(yield7d, 1140, y, rightSize, yield7d === NA ? SUBTLE : INK, 'end') +
      pair('24h volume / pool', fee, y + 61, 43, SUBTLE, SUBTLE) + bars +
      pair(average, high, 565, 42, SUBTLE, SUBTLE),
    text: join(title + ' ' + value, fee + ' ' + yield7d, average, high, stamp),
  }
}

function split(rawLeft?: string | null, rawRight?: string | null) {
  if (!rawLeft || !rawRight || !/^\d+$/.test(rawLeft) || !/^\d+$/.test(rawRight)) return null
  const total = Number(rawLeft) + Number(rawRight)
  if (total === 0 || !Number.isFinite(total)) return null
  return Number(rawLeft) / total
}

function proportion(ratio: number) {
  if (ratio > 0 && ratio < .0005) return '<0.1%'
  if (ratio < 1 && ratio > .9995) return '>99.9%'
  return (ratio * 100).toFixed(1).replace(/\.0$/, '') + '%'
}

function distribution(
  { line, pair, highlights }: CardLayout, ratio: number | null, y: number,
  left: string, right: string, empty: string, a: string, b: string,
) {
  if (ratio == null) return { svg: line(empty, y, 44), text: empty }
  const l = left + ' ' + proportion(ratio)
  const r = right + ' ' + proportion(1 - ratio)
  const leftWidth = ratio * 1080
  const gap = Math.min(5, leftWidth / 2, (1080 - leftWidth) / 2)
  // A thin outline separates both pale series from the orange canvas.
  const outline = highlights ? `<path d="M-3 -3h1086v27H-3Z" fill="${PLUM}"/>` : ''
  const top = y + (highlights ? 32 : 22)
  return {
    text: join(l, r),
    svg: pair(l, r, y, 45, a, b) +
      `<g data-chart="${left}" transform="translate(60 ${String(top)})">${outline}
        <rect width="${String(leftWidth - gap)}" height="21" fill="${a}"/>
        <rect x="${String(leftWidth + gap)}" width="${String(1080 - leftWidth - gap)}" height="21" fill="${b}"/>
      </g>`,
  }
}

export function poolArtwork(data: LiquidityEfficiencyShareCardData, layout: CardLayout): Artwork {
  const { figure, heading, highlights, label } = layout
  if (data.view !== 'utilization') return turnover(data, layout)
  const stamp = timestamp(data, data.observedAt)
  const title = 'Open interest / pool value'
  const value = bpsPercent(data.grossOiToPoolBps)
  const oi = distribution(layout, split(data.currentLongOiAssets, data.currentShortOiAssets), 416, 'Long', 'Short',
    data.currentGrossOiAssets === '0' ? 'No open interest' : 'Market split unavailable', LONG, SHORT)
  const pool = distribution(layout, split(data.seniorTvlAssets, data.juniorTvlAssets), 537, 'Senior', 'Junior',
    data.poolTvlAssets === '0' ? 'No pool deposits' : 'Pool split unavailable', WARNING, PEACH)
  const gross = amount(data.currentGrossOiAssets, data.assetSymbol, false, true)
  const detail = gross !== NA ? 'Gross ' + gross : ''
  return {
    section: 'Liquidity', stamp,
    body: heading(title, { y: highlights ? 218 : 229 }) + figure(value, INK, 303, 108, 590) +
      label(detail, 1140, 326, fit(detail, 42, 470), SUBTLE, 'end', 500) + oi.svg + pool.svg,
    text: join(title + ' ' + value, detail, oi.text, pool.text, stamp),
  }
}

export function tradingArtwork(data: TradingSummaryShareCardData, { figure, heading, highlights, line }: CardLayout): Artwork {
  const stamp = timestamp(data, data.observedAt)
  const window = tradingWindow(data)
  const title = 'PLXY notional volume · ' + window
  const value = data.headlineValueOverride ?? amount(data.headlineMetricAssets, data.assetSymbol, false, true)
  const fills = data.executedFills == null ? '' : data.executedFills.toLocaleString('en-US') + ' fills'
  const traders = data.activeTraders == null ? '' : data.activeTraders.toLocaleString('en-US') + ' active accounts'
  const rate = data.fillRateBps != null ? bpsPercent(data.fillRateBps) + ' fill rate' : ''
  const fees = data.feesAssets == null ? '' : amount(data.feesAssets, data.assetSymbol, false, true) + ' fees'
  const take = data.takeRateBpsX100 == null ? '' : (data.takeRateBpsX100 / 100).toFixed(2) + ' bps take rate'
  const current = data.currentOiAssets == null ? '' : 'Current open interest ' + amount(data.currentOiAssets, data.assetSymbol, false, true)
  const metrics = fills || rate ? join(fills, rate || traders) : join(fees, take) || traders
  const context = current || (rate ? traders : '')
  return {
    section: 'Execution', stamp,
    body: heading(title, { y: highlights ? 224 : 229 }) + figure(value, PEACH, 350) + line(metrics, highlights ? 495 : 481, 52, INK) + line(context, 563, 44),
    text: join(title + ' ' + value, fills, rate, traders, fees, take, current, stamp),
  }
}
