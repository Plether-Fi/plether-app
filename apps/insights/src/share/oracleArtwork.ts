import { displayPrice } from './format.ts'
import { fit, GREEN, INK, PLUM, RED, signedColor, SUBTLE, WARNING } from './frame.ts'
import { join, type Artwork, type CardLayout } from './layout.ts'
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

function deltaText(bps: number | null | undefined, { i18n, numbers }: CardLayout) {
  if (bps == null || !Number.isFinite(bps)) return numbers.na
  const sign = bps < 0 ? '−' : bps > 0 ? '+' : ''
  const abs = Math.abs(bps)
  const value = sign + (abs > 0 && abs < .05 ? '<' + numbers.decimal(.05, 2) : numbers.decimal(abs, 1))
  return i18n?.t('analytics.unit.bps', { value }) ?? value + ' bps'
}

function feedStatus(data: OraclePriceShareCardData, { i18n }: CardLayout) {
  if (!i18n) return data.regime
  if (data.frozen) return i18n.t(data.statusCode === 'stale' ? 'sharing.staleFrozen' : 'analytics.frozen')
  if (data.view === 'update') {
    if (data.statusCode === 'warning') return i18n.t('sharing.spreadWarning')
    if (data.statusCode === 'degraded') return i18n.t('sharing.guardAlert')
  }
  return i18n.code(data.regime)
}

export function oracleArtwork(data: OraclePriceShareCardData, layout: CardLayout): Artwork {
  const { figure, heading, highlights, label, line, pair, numbers, copy, i18n } = layout
  const section = i18n?.t('analytics.oracle') ?? 'Oracle'
  const { stamp, source, dateTime } = layout.stamp(data, data.observedAt)
  const observed = i18n ? join(data.networkName, dateTime && i18n.t('sharing.card.observed', { time: dateTime }))
    : 'Observed ' + stamp
  const value = numbers.mark(data.basketPrice)
  const status = feedStatus(data, layout)
  const statusColor = { positive: GREEN, negative: RED, warning: WARNING, neutral: SUBTLE }[data.statusTone]
  if (data.view === 'health') {
    const title = copy('sharing.card.health')
    const rate = numbers.bps(data.admissionRateBps)
    const { stamp: time } = layout.stamp({ networkName: '' }, data.publishedAt)
    const published = time ? i18n?.t('sharing.card.lastPublish', { time }) ?? 'Last publish ' + time : copy('sharing.card.publishUnavailable')
    const detail = rate === numbers.na ? copy('sharing.card.admissionUnavailable')
      : i18n?.t('sharing.admission', { rate }) ?? rate + ' admitted · 24h'
    return {
      section, stamp, body: heading(title, { y: highlights ? 224 : 229 }) + figure(status, statusColor) +
        line(detail, highlights ? 501 : 487, 51, INK) + line(published, 562, 43),
      text: join(title, status, detail, time && i18n ? i18n.t('sharing.published', { time }) : published, observed),
    }
  }
  const change = numbers.bps(data.change24hBps, true)
  const moveColor = change === numbers.na ? SUBTLE : signedColor(Number(data.change24hBps))
  const changeLabel = copy('sharing.card.priceChange')
  const changeText = i18n?.t('sharing.priceChange', { change }) ?? changeLabel + ' ' + change
  const mark = i18n?.t('sharing.markPrice', { price: value })
  if (data.view === 'update') {
    const title = i18n?.t('sharing.update', { id: data.updateId }) ?? 'PLXY update #' + String(data.updateId)
    const delta = deltaText(data.displayDeltaBps, layout)
    const color = delta === numbers.na ? SUBTLE : signedColor(Number(data.displayDeltaBps))
    const baseline = highlights ? 558 : 565
    return {
      section, stamp, body: heading(title, { tag: status, tagColor: statusColor, y: highlights ? 219 : 229 }) + figure(value, INK, 330, 135) +
        pair(copy('sharing.card.previous'), changeLabel, 465, 44, SUBTLE, SUBTLE) +
        label(delta, 60, baseline, fit(delta, 77, 530), color) +
        label(change, 1140, baseline, fit(change, 77, 510), moveColor, 'end', 700, delta + change),
      text: join(title, status, mark ?? 'Price ' + value, i18n?.t('sharing.previous', { delta }) ?? delta + ' vs. prior update', changeText, source),
    }
  }
  const title = copy('sharing.card.price')
  const chart = trace(data, highlights ? PLUM : moveColor)
  const y = chart ? 358 : 416
  return {
    section, stamp, body: heading(title, { tag: status, tagColor: statusColor, y: highlights ? 219 : 229 }) +
      label(value, 60, y, fit(value, 115, 490)) + label(change, 1140, y, fit(change, 115, 535), moveColor, 'end') +
      pair(copy('sharing.card.mark'), changeLabel, y + 65, 45, SUBTLE, SUBTLE) + chart,
    text: join(mark ?? 'PLXY mark price ' + value, status, changeText, observed),
  }
}
