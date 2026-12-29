import { indexCurrencies } from '../hedge/reference.ts'
import type { PeerEvaluationInput } from './math.ts'
import type { MacroCurrencyMoves, MacroSeriesContext, MacroWindowFile, MacroWindowMetrics } from './types.ts'

export type CurrencyArchive = Partial<Record<string, MacroCurrencyMoves & { inputDigest: string }>>

// Bind each optional breakdown to the exact archive revision. Historical
// reconstructions must match the basket down to its last integer unit.
// Published ticks can differ from minute closes and are labelled separately.
function verifiedMoves(archive: CurrencyArchive | undefined, window: MacroWindowFile | null) {
  if (!window || !archive) return
  const prefix = window.windowPart === 'press_conference' ? 'presser-' : ''
  const data = archive[window.slug + '/' + prefix + String(window.revision)]
  if (data?.inputDigest !== window.inputDigest) return
  const { start, changes } = data
  const cap = Number(window.displayPriceCap)
  const matches = (offset: number, price: number) => {
    const candle = window.candles.find(point => point.offsetMinutes === offset)
    return candle?.priceComplete && price > 0 && price < cap &&
      (window.sourceType === 'published_candles' || price === cap - Number(candle.rawClosePrice))
  }
  if (!Number.isSafeInteger(start) || !matches(0, start)) throw new Error('Invalid FX baseline for ' + window.slug)
  for (const [offset, legs] of Object.entries(changes)) {
    if (!legs || Object.keys(legs).length !== indexCurrencies.length ||
        !indexCurrencies.every(code => Number.isSafeInteger(legs[code]) && Math.abs(legs[code]) < cap) ||
        !matches(Number(offset), start + indexCurrencies.reduce((sum, code) => sum + legs[code], 0))) {
      throw new Error('Invalid FX contributions for ' + window.slug + ' at ' + offset)
    }
  }
  return { start, changes }
}

export function seriesContext(
  peer: PeerEvaluationInput,
  currencies: CurrencyArchive | undefined,
  conference?: { window: MacroWindowFile; metrics: MacroWindowMetrics },
  session?: { window: MacroWindowFile; metrics: MacroWindowMetrics },
): MacroSeriesContext {
  const { event } = peer
  const { metrics, window } = session ?? peer
  const context: MacroSeriesContext = {
    actual: event.values.firstActual?.scaledInt ?? null,
    forecast: peer.surprise.direction === 'unclassified' ? null : event.values.consensus?.scaledInt ?? null,
    details: event.values.secondaryContext,
    report: event.values.report,
    currencies: verifiedMoves(currencies, peer.window),
  }
  // Session changes always span its first and last completed closes, even
  // when a separately timed announcement also has a pre-decision close.
  if (metrics?.mode === 'raw_plxy' && event.sessionWindow && window &&
      window.windowStart * 1000 === Date.parse(event.sessionWindow.startAt) &&
      window.windowEnd * 1000 === Date.parse(event.sessionWindow.endAt) &&
      !metrics.missingOffsets.length && metrics.points.length > 1 &&
      metrics.points.every(point => point.priceComplete && !point.provisional && point.displayClose > 0)) {
    const closes = metrics.points.map(point => point.displayClose)
    const first = closes[0]
    const last = closes.length - 1
    context.session = {
      currencies: session && verifiedMoves(currencies, window),
      firstClose: metrics.points[0].utcEndIso,
      lastClose: metrics.points[last].utcEndIso,
      returnPct: 100 * (closes[last] - first) / first,
      rangePct: 100 * (Math.max(...closes) - Math.min(...closes)) / first,
      minutesBetween: last,
    }
  }
  if (conference && event.pressConferenceWindow && conference.metrics.return60m.eligibleForAggregate &&
      conference.metrics.return60m.returnPct != null && !conference.metrics.return60m.hasInteriorGap) {
    context.conference = {
      scheduledAt: event.pressConferenceWindow.scheduledAt,
      return60mPct: conference.metrics.return60m.returnPct,
      evidenceLabel: conference.metrics.evidenceLabel,
      currencies: verifiedMoves(currencies, conference.window),
    }
  }
  return context
}
