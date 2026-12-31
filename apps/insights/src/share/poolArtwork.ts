import { INK, LONG, PEACH, PLUM, SHORT, SUBTLE, WARNING, fit } from './frame.ts'
import { join, type Artwork, type CardLayout } from './layout.ts'
import type { LiquidityEfficiencyShareCardData, TradingSummaryShareCardData } from './types'

function turnover(data: LiquidityEfficiencyShareCardData, layout: CardLayout): Artwork {
  const { accent, heading, highlights, label, pair, numbers, copy, i18n } = layout
  const multiple = (n: number) => Number.isFinite(n) ? numbers.decimal(n, 2) + '×' : numbers.na
  const { stamp, source } = layout.stamp(data, data.observedAt)
  const value = data.turnover24hX100 == null ? numbers.na : multiple(data.turnover24hX100 / 100)
  const yield7d = numbers.bps(data.annualizedFeeYield7dBps)
  const title = copy('sharing.card.turnover')
  const fee = copy('sharing.card.yield')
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
  const average = avg == null ? '' : i18n?.t('sharing.average', { value: multiple(avg / 100) }) ?? '7d daily avg ' + multiple(avg / 100)
  const high = peak == null ? '' : i18n?.t('sharing.card.peak', { value: multiple(peak) }) ?? 'Peak daily rate ' + multiple(peak)
  const leftSize = fit(value, 118, 493)
  const rightSize = fit(yield7d, 106, 525)
  const y = bars ? (highlights ? 339 : 344) : 381
  return {
    section: i18n?.t('analytics.liquidity') ?? 'Liquidity', stamp,
    body: heading(title, { y: highlights ? 218 : 229 }) +
      label(value, 60, y, leftSize, value === numbers.na ? SUBTLE : accent) +
      label(yield7d, 1140, y, rightSize, yield7d === numbers.na ? SUBTLE : INK, 'end') +
      pair(copy('sharing.card.volumePool'), fee, y + 61, 43, SUBTLE, SUBTLE) + bars +
      pair(average, high, 565, 42, SUBTLE, SUBTLE),
    text: join(i18n?.t('sharing.turnover24', { turnover: value }) ?? title + ' ' + value,
      i18n?.t('sharing.yield', { yield: yield7d }) ?? fee + ' ' + yield7d, average, high, source),
  }
}

function split(rawLeft?: string | null, rawRight?: string | null) {
  if (!rawLeft || !rawRight || !/^\d+$/.test(rawLeft) || !/^\d+$/.test(rawRight)) return null
  const total = Number(rawLeft) + Number(rawRight)
  if (total === 0 || !Number.isFinite(total)) return null
  return Number(rawLeft) / total
}

function proportion(ratio: number, { i18n }: CardLayout) {
  const format = (n: number) => i18n?.fmt.percent(n, Number.isInteger(n) ? 0 : 1) ?? String(n) + '%'
  if (ratio > 0 && ratio < .0005) return '<' + format(.1)
  if (ratio < 1 && ratio > .9995) return '>' + format(99.9)
  return format(Number((ratio * 100).toFixed(1)))
}

function distribution(
  layout: CardLayout, ratio: number | null, y: number,
  left: string, right: string, empty: string, a: string, b: string,
) {
  const { line, pair, highlights, i18n } = layout
  if (ratio == null) return { svg: line(empty, y, 44), text: empty }
  const l = (i18n?.code(left) ?? left) + ' ' + proportion(ratio, layout)
  const r = (i18n?.code(right) ?? right) + ' ' + proportion(1 - ratio, layout)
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
  const { figure, heading, highlights, label, numbers, copy, i18n } = layout
  if (data.view !== 'utilization') return turnover(data, layout)
  const { stamp, source } = layout.stamp(data, data.observedAt)
  const title = copy('sharing.card.utilization')
  const value = numbers.bps(data.grossOiToPoolBps)
  const oi = distribution(layout, split(data.currentLongOiAssets, data.currentShortOiAssets), 416, 'Long', 'Short',
    copy(data.currentGrossOiAssets === '0' ? 'sharing.card.noInterest' : 'sharing.card.noSplit'), LONG, SHORT)
  const pool = distribution(layout, split(data.seniorTvlAssets, data.juniorTvlAssets), 537, 'Senior', 'Junior',
    copy(data.poolTvlAssets === '0' ? 'sharing.card.noDeposits' : 'sharing.card.noPoolSplit'), WARNING, PEACH)
  const gross = numbers.assets(data.currentGrossOiAssets, data.assetSymbol, false, true)
  const detail = gross === numbers.na ? '' : i18n?.t('sharing.card.gross', { value: gross }) ?? 'Gross ' + gross
  const poolValue = data.poolTvlAssets != null && i18n?.t('sharing.pool', {
    amount: numbers.assets(data.poolTvlAssets, data.assetSymbol, false, true),
  })
  return {
    section: i18n?.t('analytics.liquidity') ?? 'Liquidity', stamp,
    body: heading(title, { y: highlights ? 218 : 229 }) + figure(value, INK, 303, 108, 590) +
      label(detail, 1140, 326, fit(detail, 42, 470), SUBTLE, 'end', 500) + oi.svg + pool.svg,
    text: join(i18n?.t('sharing.gross', { ratio: value }) ?? title + ' ' + value, detail, oi.text, poolValue, pool.text, source),
  }
}

export function tradingArtwork(data: TradingSummaryShareCardData, layout: CardLayout): Artwork {
  const { figure, heading, highlights, line, numbers, i18n } = layout
  const { stamp, source } = layout.stamp(data, data.observedAt)
  const amount = (raw?: string | null) => numbers.assets(raw, data.assetSymbol, false, true)
  const window = i18n?.window(data.window) ?? data.window
  const title = i18n?.t('sharing.card.volume', { window }) ?? 'PLXY notional volume · ' + window
  const value = data.headlineValueOverride ?? amount(data.headlineMetricAssets)
  const fills = data.executedFills == null ? '' : i18n?.t('sharing.fills', { count: data.executedFills })
    ?? data.executedFills.toLocaleString('en-US') + ' fills'
  const traders = data.activeTraders == null ? '' : i18n?.t('sharing.accounts', { count: data.activeTraders })
    ?? data.activeTraders.toLocaleString('en-US') + ' active accounts'
  const rate = data.fillRateBps == null ? '' : i18n?.t('sharing.fillRate', { rate: numbers.bps(data.fillRateBps) })
    ?? numbers.bps(data.fillRateBps) + ' fill rate'
  const fees = data.feesAssets == null ? '' : i18n?.t('sharing.fees', { amount: amount(data.feesAssets) })
    ?? amount(data.feesAssets) + ' fees'
  const take = data.takeRateBpsX100 == null ? '' : i18n?.t('sharing.take', { rate: i18n.fmt.formatTakeRateBpsX100(data.takeRateBpsX100) })
    ?? (data.takeRateBpsX100 / 100).toFixed(2) + ' bps take rate'
  const current = data.currentOiAssets == null ? '' : i18n?.t('sharing.interest', { amount: amount(data.currentOiAssets) })
    ?? 'Current open interest ' + amount(data.currentOiAssets)
  const metrics = fills || rate ? join(fills, rate || traders) : join(fees, take) || traders
  const context = current || (rate ? traders : '')
  return {
    section: i18n?.t('analytics.execution') ?? 'Execution', stamp,
    body: heading(title, { y: highlights ? 224 : 229 }) + figure(value, PEACH, 350) + line(metrics, highlights ? 495 : 481, 52, INK) + line(context, 563, 44),
    text: join(i18n?.t('sharing.volume', { window, volume: value }) ?? title + ' ' + value, fills, rate, traders, fees, take, current, source),
  }
}
