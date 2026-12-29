import type { MacroWindowFile } from './types.ts'

// Align a new decision revision to the official publication minute, retaining
// the raw source digest. Candle timestamps mark the START of a minute, so
// the offset-zero reference is the candle that ended when the news broke.
export function alignBojSession(session: MacroWindowFile, at: string, revision: number): MacroWindowFile | null {
  const t = Date.parse(at) / 1000
  const windowStart = t - 16 * 60
  const windowEnd = t + 60 * 60
  if (session.effectiveAt !== null || session.windowPart === 'press_conference' ||
      !Number.isSafeInteger(revision) || revision <= session.revision || !Number.isInteger(t / 60) ||
      session.windowStart > windowStart || session.windowEnd < windowEnd ||
      session.finalizedThrough == null || session.finalizedThrough < windowEnd) return null
  const candles = session.candles
    .filter(c => c.timestamp >= windowStart && c.timestamp < windowEnd)
    .map(c => ({ ...c, offsetMinutes: (c.timestamp + 60 - t) / 60 }))
  if (candles.length !== 76 || candles.some((c, i) => c.offsetMinutes !== i - 15 || !c.priceComplete) ||
      session.missingOffsets.some(offset => {
        const timestamp = session.windowStart + offset * 60
        return timestamp >= windowStart && timestamp < windowEnd
      })) return null
  return { ...session, revision, effectiveAt: at, windowStart, windowEnd, finalizedThrough: windowEnd,
    candles, missingOffsets: [] }
}
