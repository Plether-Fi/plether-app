import { bpsPercent, displayPrice, NA, price } from './format.ts'
import { fit, GREEN, INK, PLUM, RED, signedColor, SUBTLE, WARNING } from './frame.ts'
import { join, timestamp, type Artwork, type CardLayout } from './layout.ts'
import type { OraclePriceShareCardData } from './types'

function trace(data: OraclePriceShareCardData, color: string) {
  if (!Array.isArray(data.priceHistory24h)) return ''
  const points = data.priceHistory24h.flatMap(point => {
    const raw = point.timestamp
    const time = typeof raw === 'number' || /^\d+$/.test(raw)
      ? Number(raw) * (Number(raw) > 1e11 ? 1 : 1000) : Date.parse(raw)
    const value = displayPrice(point.basketPrice)
    return Number.isFinite(time) && value != null ? [{ time, value }] : []
  }).sort((a, b) => a.time - b.time)
  if (points.length < 2) return ''
  const span = points[points.length - 1].time - points[0].time
  if (!span) return ''
  const high = Math.max(...points.map(p => p.value))
  const low = Math.min(...points.map(p => p.value))
  const coords = points.map(p => {
    const x = 60 + (p.time - points[0].time) * 1080 / span
    const y = high === low ? 522 : 474 + (high - p.value) / (high - low) * 94
    return `${x.toFixed(2)},${y.toFixed(2)}`
  })
  return `<polyline data-chart="oracle-24h" points="${coords.join(' ')}" fill="none" stroke="${color}" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/>`
}

function deltaText(bps?: number | null) {
  if (bps == null || !Number.isFinite(bps)) return NA
  const sign = bps < 0 ? '−' : bps > 0 ? '+' : ''
  const abs = Math.abs(bps)
  return sign + (abs > 0 && abs < .05 ? '<0.05' : abs.toFixed(1)) + ' bps'
}

export function oracleArtwork(data: OraclePriceShareCardData, layout: CardLayout): Artwork {
  const { figure, heading, highlights, label, line, pair } = layout
  const section = 'Oracle'
  const stamp = timestamp(data, data.observedAt)
  const value = price(data.basketPrice)
  const status = data.regime
  const statusColor = { positive: GREEN, negative: RED, warning: WARNING, neutral: SUBTLE }[data.statusTone]
  if (data.view === 'health') {
    const title = 'PLXY feed health'
    const admission = bpsPercent(data.admissionRateBps) + ' admitted · 24h'
    const published = data.publishedAt ? 'Last publish ' + timestamp({ networkName: '' }, data.publishedAt) : 'Last publish unavailable'
    const detail = data.admissionRateBps == null ? '24h admission rate unavailable' : admission
    return {
      section, stamp, body: heading(title, { y: highlights ? 224 : 229 }) + figure(status, statusColor) +
        line(detail, highlights ? 501 : 487, 51, INK) + line(published, 562, 43),
      text: join(title, status, detail, published, 'Observed ' + stamp),
    }
  }
  const change = bpsPercent(data.change24hBps, true)
  const moveColor = change === NA ? SUBTLE : signedColor(Number(data.change24hBps))
  if (data.view === 'update') {
    const title = 'PLXY update #' + String(data.updateId)
    const delta = deltaText(data.displayDeltaBps)
    const color = delta === NA ? SUBTLE : signedColor(Number(data.displayDeltaBps))
    const baseline = highlights ? 558 : 565
    return {
      section, stamp, body: heading(title, { tag: status, tagColor: statusColor, y: highlights ? 219 : 229 }) + figure(value, INK, 330, 135) +
        pair('Vs. prior update', '24h change', 465, 44, SUBTLE, SUBTLE) +
        label(delta, 60, baseline, fit(delta, 77, 530), color) +
        label(change, 1140, baseline, fit(change, 77, 510), moveColor, 'end', 700, delta + change),
      text: join(title, status, 'Price ' + value, delta + ' vs. prior update', '24h change ' + change, stamp),
    }
  }
  const title = 'PLXY price movement'
  const metric = 'Mark price'
  const chart = trace(data, highlights ? PLUM : moveColor)
  const y = chart ? 358 : 416
  return {
    section, stamp, body: heading(title, { tag: status, tagColor: statusColor, y: highlights ? 219 : 229 }) +
      label(value, 60, y, fit(value, 115, 490)) + label(change, 1140, y, fit(change, 115, 535), moveColor, 'end') +
      pair(metric, '24h change', y + 65, 45, SUBTLE, SUBTLE) + chart,
    text: join('PLXY mark price ' + value, status, '24h change ' + change, 'Observed ' + stamp),
  }
}
