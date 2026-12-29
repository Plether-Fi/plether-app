import { percent } from './percent.ts'
import type {
  MacroBucketQuality,
  MacroCatalyst,
  MacroCatalystKey,
  MacroCohortComparison,
  MacroCohortHorizonMonths,
  MacroDisplayPoint,
  MacroEarlyExcursion,
  MacroEventPhase,
  MacroEventRecord,
  MacroFeaturedDiscovery,
  MacroHorizon,
  MacroHorizonReturn,
  MacroHubSeriesSummary,
  MacroIndicativeLeverageScale,
  MacroIndicativeLeverageTier,
  MacroMinuteCandle,
  MacroPointwiseBandPoint,
  MacroPolicyAction,
  MacroRangeBasis,
  MacroRankSummary,
  MacroScenarioRow,
  MacroSeriesReleaseRow,
  MacroStatementPresserOutcome,
  MacroStatementPresserReversal,
  MacroStatementPresserStats,
  MacroSurpriseClassification,
  MacroSurpriseDirection,
  MacroWindowFile,
  MacroWindowMetrics,
  MacroWindowMode,
  MacroWindowSourceType,
} from './types.ts'

export const CALCULATION_VERSION = 'macro-calc-v1'
export const CLASSIFIER_VERSION = 'macro-classify-v1'
export const PLXY_PRICE_SCALE = 1e8
export const WINDOW_PRE_SECONDS = 960 // 16 minutes -> offsets -15..0
export const WINDOW_POST_SECONDS = 3600 // 60 minutes -> offsets +1..+60
export const WINDOW_POST_SECONDS_90M = 5400 // 90 minutes -> offsets +1..+90
export const EXPECTED_WINDOW_BUCKETS = 76
export const EXPECTED_WINDOW_BUCKETS_90M = 106
export const REVERSAL_NOISE_FLOOR_PCT = 0.05 // 5 bps dead-zone
export const ALL_MACRO_CATALYST_KEYS: readonly MacroCatalystKey[] = [
  'nfp',
  'cpi',
  'ppi',
  'pce',
  'gdp',
  'fomc',
  'ecb',
  'boj',
] as const
export const INDICATIVE_LEVERAGE_TIERS = [50, 150, 333] as const
export const INDICATIVE_LEVERAGE_DISCLOSURE =
  'Indicative gross sensitivity (raw-notional leverage: |R| × L × D₀ / (2 − D₀)) before fees, carry, VPI, spread and earlier maintenance liquidation — not a filled trade.'

/**
 * Plether computes contract notional from raw basket price (cap - D0, where cap = 2 for dxy-v1)
 * while P&L uses displayed price changes (Dk - D0). This returns D0 / (cap - D0).
 */
export function computePletherNotionalScaleFactor(
  referenceDisplayClose: number | null,
  displayCap = 2,
): number | null {
  if (
    referenceDisplayClose == null ||
    !Number.isFinite(referenceDisplayClose) ||
    referenceDisplayClose <= 0 ||
    !Number.isFinite(displayCap) ||
    displayCap <= referenceDisplayClose
  ) {
    return null
  }
  return referenceDisplayClose / (displayCap - referenceDisplayClose)
}

export function computeIndicativeGrossSensitivityPct(
  returnPct: number | null,
  leverage: number,
  referenceDisplayClose: number | null,
  displayCap = 2,
): number | null {
  if (returnPct == null || !Number.isFinite(returnPct)) return null
  const scaleFactor = computePletherNotionalScaleFactor(referenceDisplayClose, displayCap)
  if (scaleFactor == null) return null
  return Math.abs(returnPct) * leverage * scaleFactor
}

export const SAMPLE_SMALL_MAX = 4
export const SAMPLE_MEDIAN_MIN = 5
export const SAMPLE_BAND_AND_RANK_MIN = 6

export function parseBigIntStrict(raw: string): bigint | null {
  if (typeof raw !== 'string' || !/^-?\d+$/.test(raw.trim())) return null
  try {
    return BigInt(raw.trim())
  } catch {
    return null
  }
}

/**
 * Computes linear-interpolated percentile p in [0, 1] at index (n - 1) * p
 * on a sorted ascending copy of values.
 */
export function linearPercentile(values: readonly number[], p: number): number | null {
  if (values.length === 0 || !Number.isFinite(p) || p < 0 || p > 1) return null
  const sorted = [...values].sort((a, b) => a - b)
  if (sorted.length === 1) return sorted[0]
  const index = (sorted.length - 1) * p
  const lower = Math.floor(index)
  const upper = Math.ceil(index)
  if (lower === upper) return sorted[lower]
  const weight = index - lower
  return sorted[lower] + (sorted[upper] - sorted[lower]) * weight
}

export function median(values: readonly number[]): number | null {
  return linearPercentile(values, 0.5)
}

export function formatScaledValue(
  scaledInt: number | null | undefined,
  catalyst: Pick<MacroCatalyst, 'decimalScale' | 'unitShort' | 'valueDisplayMode'>,
  options: { signed?: boolean; asDelta?: boolean } = {},
): string | null {
  if (scaledInt == null || !Number.isSafeInteger(scaledInt)) return null
  if (catalyst.valueDisplayMode === 'rate_pct_from_bps') {
    if (options.asDelta) {
      const prefix = scaledInt > 0 ? '+' : scaledInt < 0 ? '−' : ''
      return `${prefix}${Math.abs(scaledInt).toLocaleString('en-US')} bps`
    }
    const prefix = scaledInt < 0 ? '−' : ''
    const pct = (Math.abs(scaledInt) / 100).toFixed(2)
    return `${prefix}${pct}%`
  }
  const signed = options.signed ?? true
  const prefix = scaledInt > 0 && signed ? '+' : scaledInt < 0 ? '−' : ''
  const abs = Math.abs(scaledInt)
  if (catalyst.decimalScale <= 0) {
    return `${prefix}${abs.toLocaleString('en-US')}${catalyst.unitShort}`
  }
  const factor = 10 ** catalyst.decimalScale
  const formatted = (abs / factor).toFixed(catalyst.decimalScale)
  const unit = options.asDelta && catalyst.unitShort === '%' ? ' pp' : catalyst.unitShort
  return `${prefix}${formatted}${unit}`
}

function describeMove(value: number, ending = false) {
  if (value === 0) return ending ? 'finished flat' : 'was flat'
  const verb = ending
    ? value > 0 ? 'was up' : 'was down'
    : value > 0 ? 'rose' : 'fell'
  return verb + ' ' + percent(value).replace('<', 'less than ')
}

export function formatSignedPct(value: number | null | undefined, digits = 2): string {
  if (value == null || !Number.isFinite(value)) return '—'
  if (Object.is(value, -0) || Math.abs(value) < 0.5 * 10 ** -digits) {
    return `${(0).toFixed(digits)}%`
  }
  const prefix = value > 0 ? '+' : '−'
  return `${prefix}${Math.abs(value).toFixed(digits)}%`
}

export function formatUnsignedPct(value: number | null | undefined, digits = 2): string {
  if (value == null || !Number.isFinite(value)) return '—'
  return `${Math.abs(value).toFixed(digits)}%`
}

export function formatOrdinal(n: number): string {
  const mod100 = n % 100
  if (mod100 >= 11 && mod100 <= 13) return `${String(n)}th`
  const mod10 = n % 10
  if (mod10 === 1) return `${String(n)}st`
  if (mod10 === 2) return `${String(n)}nd`
  if (mod10 === 3) return `${String(n)}rd`
  return `${String(n)}th`
}

export function formatReferencePeriod(period: string, style: 'long' | 'short' = 'long'): string {
  if (/^\d{4}-Q[1-4]$/.test(period)) return period.slice(5) + ' ' + period.slice(0, 4)
  const match = /^(\d{4})-(\d{2})$/.exec(period)
  if (!match) return period
  const year = Number(match[1])
  const monthIdx = Number(match[2]) - 1
  const months = [
    'January', 'February', 'March', 'April', 'May', 'June',
    'July', 'August', 'September', 'October', 'November', 'December',
  ]
  const monthName = months[monthIdx]
  if (!monthName) return period
  return (style === 'short' ? monthName.slice(0, 3) : monthName) + ' ' + String(year)
}

/**
 * Converts a local US Eastern wall-clock date/time (e.g. "2026-03-11", 8, 30)
 * to an exact UTC ISO string using IANA America/New_York DST rules.
 */
export function easternWallTimeToUtcIso(
  isoDate: string,
  hour = 8,
  minute = 30,
): string | null {
  const match = /^(\d{4})-(\d{2})-(\d{2})$/.exec(isoDate.trim())
  if (!match) return null
  const year = Number(match[1])
  const month = Number(match[2])
  const day = Number(match[3])
  if (month < 1 || month > 12 || day < 1 || day > 31) return null

  // Start with EST (UTC-5) and EDT (UTC-4) candidates and verify via Intl America/New_York
  const formatter = new Intl.DateTimeFormat('en-US', {
    timeZone: 'America/New_York',
    year: 'numeric',
    month: '2-digit',
    day: '2-digit',
    hour: '2-digit',
    minute: '2-digit',
    hourCycle: 'h23',
  })

  for (const offsetHours of [5, 4]) {
    const candidate = new Date(Date.UTC(year, month - 1, day, hour + offsetHours, minute, 0, 0))
    const parts = Object.fromEntries(
      formatter
        .formatToParts(candidate)
        .filter((part) => part.type !== 'literal')
        .map((part) => [part.type, Number(part.value)]),
    )
    if (
      parts.year === year &&
      parts.month === month &&
      parts.day === day &&
      parts.hour === hour &&
      parts.minute === minute
    ) {
      return candidate.toISOString().replace('.000Z', 'Z')
    }
  }
  return null
}

export function isMinuteAlignedIso(iso: string | null | undefined): boolean {
  if (!iso) return false
  const ms = Date.parse(iso)
  if (!Number.isFinite(ms)) return false
  return ms % 60_000 === 0
}

export function derivePolicyAction(
  event: Pick<MacroEventRecord, 'values' | 'policyAction'>,
  catalyst: Pick<MacroCatalyst, 'category'>,
): MacroPolicyAction | null {
  if (catalyst.category !== 'central_bank') return null
  const actual = event.values.firstActual
  const prev = event.values.previousAsKnown
  if (actual && prev) {
    if (actual.scaledInt > prev.scaledInt) return 'hike'
    if (actual.scaledInt < prev.scaledInt) return 'cut'
    return 'hold'
  }
  return event.policyAction ?? null
}

export function resolveEventPhase(
  event: Pick<
    MacroEventRecord,
    'effectiveAt' | 'schedulingStatus' | 'activeWindowRevision' | 'timingPrecision' | 'sessionWindow'
  >,
  nowMs: number,
  windowPostMinutes: 60 | 90 = 60,
): MacroEventPhase {
  if (event.schedulingStatus === 'cancelled') return 'recap'
  if (event.schedulingStatus === 'delayed') return 'upcoming'

  if (!event.effectiveAt) {
    if (event.timingPrecision === 'day_only' && event.sessionWindow) {
      const startMs = Date.parse(event.sessionWindow.startAt)
      const endMs = Date.parse(event.sessionWindow.endAt)
      if (Number.isFinite(startMs) && Number.isFinite(endMs)) {
        if (nowMs < startMs) return 'upcoming'
        if (nowMs < endMs) return 'live_reaction'
        return 'recap'
      }
    }
    return 'upcoming'
  }

  const effectiveMs = Date.parse(event.effectiveAt)
  if (!Number.isFinite(effectiveMs)) return 'upcoming'
  const postSeconds = windowPostMinutes * 60
  if (event.activeWindowRevision !== null && nowMs >= effectiveMs + postSeconds * 1000) {
    return 'recap'
  }
  const diffSec = (nowMs - effectiveMs) / 1000
  if (diffSec < -900) return 'upcoming'
  if (diffSec < 0) return 'live_waiting'
  if (diffSec < postSeconds) return 'live_reaction'
  return 'recap'
}

export function classifySurprise(
  event: Pick<MacroEventRecord, 'effectiveAt' | 'sessionWindow' | 'values'>,
  catalyst: MacroCatalyst,
): MacroSurpriseClassification {
  const actual = event.values.firstActual
  const consensus = event.values.consensus
  const formattedActual = formatScaledValue(actual?.scaledInt, catalyst)
  const formattedConsensus = formatScaledValue(consensus?.scaledInt, catalyst)

  if (!actual || !consensus) {
    return {
      direction: 'unclassified',
      label: 'Unclassified',
      deltaScaledInt: null,
      formattedActual,
      formattedConsensus,
      formattedDelta: null,
      classifierVersion: CLASSIFIER_VERSION,
    }
  }

  // Require pre-release consensus proof before T (or sessionWindow.startAt for day_only events)
  const cutoffIso = event.effectiveAt ?? event.sessionWindow?.startAt ?? null
  if (cutoffIso) {
    const cutoffMs = Date.parse(cutoffIso)
    const vintageMs = Date.parse(consensus.vintageAt)
    if (!Number.isFinite(vintageMs) || !Number.isFinite(cutoffMs) || vintageMs >= cutoffMs) {
      return {
        direction: 'unclassified',
        label: 'Unclassified',
        deltaScaledInt: null,
        formattedActual,
        formattedConsensus,
        formattedDelta: null,
        classifierVersion: CLASSIFIER_VERSION,
      }
    }
  }

  const delta = actual.scaledInt - consensus.scaledInt
  const direction: MacroSurpriseDirection =
    delta > 0 ? 'positive' : delta < 0 ? 'negative' : 'zero'
  const label =
    direction === 'positive'
      ? catalyst.surpriseLabels.positive
      : direction === 'negative'
        ? catalyst.surpriseLabels.negative
        : catalyst.surpriseLabels.zero

  return {
    direction,
    label,
    deltaScaledInt: delta,
    formattedActual,
    formattedConsensus,
    formattedDelta: formatScaledValue(delta, catalyst, { signed: true, asDelta: true }),
    classifierVersion: CLASSIFIER_VERSION,
  }
}

export function describeEvidenceQuality(
  sourceType: MacroWindowSourceType,
  quality: MacroBucketQuality | 'unavailable',
): { label: string; disclosure: string | null } {
  if (quality === 'unavailable') {
    return {
      label: 'Price data unavailable',
      disclosure: 'No finalized PLXY basket price path is available for this release.',
    }
  }
  if (sourceType === 'pyth_reconstructed') {
    return {
      label: 'Reconstructed PLXY · minute closes',
      disclosure: 'Reconstructed from historical 6-feed Pyth minute closes; reference prices are distinct from contract fills.',
    }
  }
  if (quality === 'observed') {
    return {
      label: 'Observed Pyth basket',
      disclosure: 'Derived from observed 6-feed Pyth basket reference ticks; reference prices are distinct from contract fills.',
    }
  }
  if (quality === 'mixed') {
    return {
      label: 'Sampled history',
      disclosure: 'Mixed observed and legacy sampled buckets; treated conservatively as sampled minute closes. Legacy sampling may carry a component feed forward up to 5 minutes.',
    }
  }
  return {
    label: 'Sampled history',
    disclosure: 'Legacy sampled minute closes; component legs may carry forward up to 5 minutes. Reference prices are distinct from contract fills.',
  }
}

export function describeRangeBasis(basis: MacroRangeBasis): string {
  switch (basis) {
    case 'observed_ohlc':
      return 'Observed intraminute OHLC'
    case 'sampled_closes':
      return 'Sampled minute closes'
    case 'reconstructed_closes':
      return 'Reconstructed minute closes'
    default:
      return 'Unavailable'
  }
}

function summarizeAggregateQuality(
  candles: readonly MacroMinuteCandle[],
): MacroBucketQuality | 'unavailable' {
  const valid = candles.filter((c) => c.priceComplete && c.sampleCount > 0)
  if (valid.length === 0) return 'unavailable'
  let hasObserved = false
  let hasSampled = false
  for (const c of valid) {
    if (c.quality === 'mixed') return 'mixed'
    if (c.quality === 'observed') hasObserved = true
    else hasSampled = true
  }
  if (hasObserved && hasSampled) return 'mixed'
  return hasObserved ? 'observed' : 'legacy_sampled'
}

export function buildIndicativeLeverageScale(
  horizon: MacroHorizon,
  returnPct: number | null,
  excursion: MacroEarlyExcursion,
  referenceDisplayClose: number | null = null,
  displayCap = 2,
): MacroIndicativeLeverageScale {
  const favorableDirection: MacroIndicativeLeverageScale['favorableDirection'] =
    returnPct == null || !Number.isFinite(returnPct)
      ? 'unavailable'
      : returnPct > 0
        ? 'long_usd'
        : returnPct < 0
          ? 'short_usd'
          : 'flat'

  let adverseExcursionPct: number | null = null
  let adverseExcursionLabel = 'First 5m adverse excursion'
  if (excursion.complete) {
    if (favorableDirection === 'long_usd') {
      adverseExcursionPct = excursion.downsideLongUsdPct
      adverseExcursionLabel = 'First 5m downside vs long USD'
    } else if (favorableDirection === 'short_usd') {
      adverseExcursionPct = excursion.upsideShortUsdPct
      adverseExcursionLabel = 'First 5m upside vs short USD'
    } else if (favorableDirection === 'flat') {
      if (excursion.downsideLongUsdPct != null && excursion.upsideShortUsdPct != null) {
        adverseExcursionPct = Math.max(excursion.downsideLongUsdPct, excursion.upsideShortUsdPct)
      }
      adverseExcursionLabel = 'First 5m max excursion'
    }
  }

  const notionalScaleFactor = computePletherNotionalScaleFactor(referenceDisplayClose, displayCap)
  const tiers: MacroIndicativeLeverageTier[] = INDICATIVE_LEVERAGE_TIERS.map((leverage) => ({
    leverage,
    indicativeGrossMovePct: computeIndicativeGrossSensitivityPct(
      returnPct,
      leverage,
      referenceDisplayClose,
      displayCap,
    ),
  }))

  return {
    horizon,
    favorableDirection,
    returnPct,
    referenceDisplayClose,
    notionalScaleFactor,
    adverseExcursionPct,
    adverseExcursionLabel,
    excursionBasis: excursion.basis,
    tiers,
    disclosure: INDICATIVE_LEVERAGE_DISCLOSURE,
  }
}

export interface ComputeWindowMetricsInput {
  effectiveAt: string | null
  displayPriceCap: string
  sourceType: MacroWindowSourceType
  finalizedCandles: readonly MacroMinuteCandle[]
  currentMinute?: MacroMinuteCandle | null
  asOfIso?: string | null
  windowPostMinutes?: 60 | 90
  supportsStatementPresserReversal?: boolean
  mode?: MacroWindowMode
  windowStart?: number | null
  windowEnd?: number | null
}

function signOf(value: number): -1 | 0 | 1 {
  if (value > 0) return 1
  if (value < 0) return -1
  return 0
}

/**
 * Pure Statement (+15m) vs. Press Conference (+30m -> +90m) Reversal calculator for FOMC & ECB.
 * Applies a 0.05% (5 bps) dead-zone noise floor and requires active opposite presser movement
 * before attributing a reversal to the press conference.
 */
export function computeStatementPresserReversal(params: {
  d0: bigint | null
  d15: bigint | null
  d30: bigint | null
  d90: bigint | null
  hasInteriorGap: boolean
  noiseFloorPct?: number
}): MacroStatementPresserReversal {
  const eps = params.noiseFloorPct ?? REVERSAL_NOISE_FLOOR_PCT
  const { d0, d15, d30, d90, hasInteriorGap } = params

  const statementReturn15mPct =
    d0 != null && d0 > 0n && d15 != null && d15 > 0n
      ? (100 * Number(d15 - d0)) / Number(d0)
      : null
  const prePresserDriftPct =
    d15 != null && d15 > 0n && d30 != null && d30 > 0n
      ? (100 * Number(d30 - d15)) / Number(d15)
      : null
  const presserReturnPct =
    d30 != null && d30 > 0n && d90 != null && d90 > 0n
      ? (100 * Number(d90 - d30)) / Number(d30)
      : null
  const totalReturn90mPct =
    d0 != null && d0 > 0n && d90 != null && d90 > 0n
      ? (100 * Number(d90 - d0)) / Number(d0)
      : null

  if (
    statementReturn15mPct === null ||
    presserReturnPct === null ||
    totalReturn90mPct === null
  ) {
    return {
      noiseFloorPct: eps,
      statementReturn15mPct,
      prePresserDriftPct,
      presserReturnPct,
      totalReturn90mPct,
      outcome: 'insufficient_data',
      complete: false,
      hasInteriorGap,
      eligibleForAggregate: false,
      summaryText: null,
    }
  }

  const stmtSign = signOf(statementReturn15mPct)
  const presserSign = signOf(presserReturnPct)
  const totalSign = signOf(totalReturn90mPct)
  const stmtAbs = Math.abs(statementReturn15mPct)
  const presserAbs = Math.abs(presserReturnPct)
  const totalAbs = Math.abs(totalReturn90mPct)

  let outcome: MacroStatementPresserOutcome
  if (stmtAbs < eps) {
    outcome = 'flat_statement'
  } else if (
    totalSign === -stmtSign &&
    totalAbs >= eps &&
    !(presserAbs >= eps && presserSign === -stmtSign)
  ) {
    outcome = 'pre_presser_reversal'
  } else if (presserAbs < eps) {
    outcome = 'flat_presser'
  } else if (presserSign === -stmtSign && totalSign === -stmtSign && totalAbs >= eps) {
    outcome = 'full_reversal'
  } else if (presserSign === -stmtSign) {
    outcome = 'fade'
  } else if (presserSign === stmtSign && totalSign === stmtSign) {
    outcome = 'continuation'
  } else {
    outcome = 'pre_presser_reversal'
  }

  const complete = !hasInteriorGap
  const outcomePhrase: Record<MacroStatementPresserOutcome, string> = {
    full_reversal: `a full press-conference reversal to ${percent(totalReturn90mPct, 3, true)} by +90m`,
    fade: `a partial fade to ${percent(totalReturn90mPct, 3, true)} by +90m`,
    continuation: `a continuation to ${percent(totalReturn90mPct, 3, true)} by +90m`,
    pre_presser_reversal: `already reversed before the +30m press conference, finishing ${percent(totalReturn90mPct, 3, true)} by +90m`,
    flat_statement: `statement reaction stayed within the ${eps.toFixed(2)}% noise floor (${percent(totalReturn90mPct, 3, true)} by +90m)`,
    flat_presser: `press conference stayed within the ${eps.toFixed(2)}% noise floor (${percent(totalReturn90mPct, 3, true)} by +90m)`,
    insufficient_data: 'insufficient data',
  }

  const summaryText =
    outcome === 'flat_statement'
      ? `PLXY moved ${percent(statementReturn15mPct, 3, true)} by +15m (${outcomePhrase[outcome]}).`
      : `PLXY ${describeMove(statementReturn15mPct)} by +15m on the statement, then ${describeMove(presserReturnPct)} during the press conference (+30m → +90m) — ${outcomePhrase[outcome]}.`

  return {
    noiseFloorPct: eps,
    statementReturn15mPct,
    prePresserDriftPct,
    presserReturnPct,
    totalReturn90mPct,
    outcome,
    complete,
    hasInteriorGap,
    eligibleForAggregate: complete,
    summaryText,
  }
}

/**
 * Pure, lossless calculation of normalized PLXY path, +15m/+60m/+90m horizon returns,
 * first-5m excursions (both observed OHLC and closes-only), indicative linear leverage scale,
 * Statement vs. Press Conference Reversal (FOMC/ECB), day_only raw PLXY session mode (BoJ),
 * and factual takeaway.
 */
export function computeWindowMetrics(input: ComputeWindowMetricsInput): MacroWindowMetrics {
  const cap = parseBigIntStrict(input.displayPriceCap)
  const windowPostMinutes: 60 | 90 = input.windowPostMinutes === 90 ? 90 : 60
  const maxPostOffset = windowPostMinutes
  const effectiveMs = input.effectiveAt ? Date.parse(input.effectiveAt) : Number.NaN
  const effectiveSec = Number.isFinite(effectiveMs) ? Math.floor(effectiveMs / 1000) : NaN
  const isRawSessionMode = input.mode === 'raw_plxy' || input.effectiveAt === null

  const makeEmptyHorizon = (horizon: MacroHorizon, endOffset: number): MacroHorizonReturn => ({
    horizon,
    returnPct: null,
    endDisplayClose: null,
    complete: false,
    hasInteriorGap: false,
    missingOffsets: Array.from({ length: endOffset + 1 }, (_, i) => i),
    eligibleForAggregate: false,
  })

  const emptyExcursion: MacroEarlyExcursion = {
    basis: 'unavailable',
    basisLabel: describeRangeBasis('unavailable'),
    complete: false,
    downsideLongUsdPct: null,
    upsideShortUsdPct: null,
    rangeWidthPct: null,
    missingOffsets: [0, 1, 2, 3, 4, 5],
  }

  // Day-only / raw PLXY session mode (e.g. BoJ unscheduled 02:30–04:30 UTC decision window):
  // renders absolute displayed PLXY without fabricating relative returns or minute offsets.
  if (isRawSessionMode) {
    if (cap == null || cap <= 0n) {
      return {
        calculationVersion: CALCULATION_VERSION,
        mode: 'raw_plxy',
        windowPostMinutes,
        referenceDisplayClose: null,
        referenceValid: false,
        sourceType: input.sourceType,
        aggregateQuality: 'unavailable',
        evidenceLabel: 'Price data unavailable',
        evidenceDisclosure: 'Invalid basket cap for session window.',
        fullOverlayComplete: false,
        missingOffsets: [],
        points: [],
        return15m: makeEmptyHorizon('15m', 15),
        return60m: makeEmptyHorizon('60m', 60),
        return90m: windowPostMinutes === 90 ? makeEmptyHorizon('90m', 90) : null,
        earlyExcursion: emptyExcursion,
        earlyExcursionCloses: emptyExcursion,
        leverage15m: buildIndicativeLeverageScale('15m', null, emptyExcursion),
        leverage60m: buildIndicativeLeverageScale('60m', null, emptyExcursion),
        leverage90m:
          windowPostMinutes === 90 ? buildIndicativeLeverageScale('90m', null, emptyExcursion) : null,
        statementPresserReversal: null,
        tradeCountInHour: null,
        takeaway: null,
      }
    }

    const validCandles = input.finalizedCandles
      .filter((c) => c.priceComplete && c.sampleCount > 0 && c.timestamp % 60 === 0)
      .sort((a, b) => a.timestamp - b.timestamp)
    const startTs = input.windowStart ?? validCandles.at(0)?.timestamp ?? 0
    const endTs =
      input.windowEnd ??
      (validCandles.length > 0 ? validCandles[validCandles.length - 1].timestamp + 60 : startTs)

    const byTs = new Map<number, MacroMinuteCandle>()
    for (const c of validCandles) {
      if (c.timestamp < startTs || c.timestamp >= endTs) continue
      byTs.set(c.timestamp, c)
    }

    const points: MacroDisplayPoint[] = []
    const missingOffsets: number[] = []
    const finalizedValidCandles: MacroMinuteCandle[] = []
    for (let ts = startTs; ts < endTs; ts += 60) {
      const idx = Math.round((ts - startTs) / 60)
      const c = byTs.get(ts)
      if (!c) {
        missingOffsets.push(idx)
        continue
      }
      const rawOpen = parseBigIntStrict(c.rawOpenPrice)
      const rawHigh = parseBigIntStrict(c.rawHighPrice)
      const rawLow = parseBigIntStrict(c.rawLowPrice)
      const rawClose = parseBigIntStrict(c.rawClosePrice)
      if (
        rawOpen == null || rawHigh == null || rawLow == null || rawClose == null ||
        rawOpen <= 0n || rawHigh <= 0n || rawLow <= 0n || rawClose <= 0n ||
        rawOpen >= cap || rawHigh >= cap || rawLow >= cap || rawClose >= cap
      ) {
        missingOffsets.push(idx)
        continue
      }
      const dOpen = cap - rawOpen
      const dHigh = cap - rawLow
      const dLow = cap - rawHigh
      const dClose = cap - rawClose
      if (dClose <= 0n || dHigh < dLow) {
        missingOffsets.push(idx)
        continue
      }
      finalizedValidCandles.push(c)
      const bucketEnd = ts + 60
      points.push({
        offsetMinutes: idx,
        timestamp: ts,
        endTimestamp: bucketEnd,
        utcEndIso: new Date(bucketEnd * 1000).toISOString().replace('.000Z', 'Z'),
        displayOpen: Number(dOpen) / PLXY_PRICE_SCALE,
        displayHigh: Number(dHigh) / PLXY_PRICE_SCALE,
        displayLow: Number(dLow) / PLXY_PRICE_SCALE,
        displayClose: Number(dClose) / PLXY_PRICE_SCALE,
        returnPct: null,
        quality: c.quality,
        sampleCount: c.sampleCount,
        priceComplete: true,
        provisional: false,
      })
    }

    const aggregateQuality = summarizeAggregateQuality(finalizedValidCandles)
    const evidence = describeEvidenceQuality(input.sourceType, aggregateQuality)
    return {
      calculationVersion: CALCULATION_VERSION,
      mode: 'raw_plxy',
      windowPostMinutes,
      referenceDisplayClose: null,
      referenceValid: false,
      sourceType: input.sourceType,
      aggregateQuality,
      evidenceLabel: evidence.label,
      evidenceDisclosure: evidence.disclosure,
      fullOverlayComplete: false,
      missingOffsets,
      points,
      return15m: makeEmptyHorizon('15m', 15),
      return60m: makeEmptyHorizon('60m', 60),
      return90m: windowPostMinutes === 90 ? makeEmptyHorizon('90m', 90) : null,
      earlyExcursion: emptyExcursion,
      earlyExcursionCloses: emptyExcursion,
      leverage15m: buildIndicativeLeverageScale('15m', null, emptyExcursion),
      leverage60m: buildIndicativeLeverageScale('60m', null, emptyExcursion),
      leverage90m:
        windowPostMinutes === 90 ? buildIndicativeLeverageScale('90m', null, emptyExcursion) : null,
      statementPresserReversal: null,
      tradeCountInHour: null,
      takeaway: null,
    }
  }

  if (cap == null || cap <= 0n || !Number.isFinite(effectiveSec)) {
    const expectedBuckets = 16 + maxPostOffset
    return {
      calculationVersion: CALCULATION_VERSION,
      mode: 'relative',
      windowPostMinutes,
      referenceDisplayClose: null,
      referenceValid: false,
      sourceType: input.sourceType,
      aggregateQuality: 'unavailable',
      evidenceLabel: 'Price data unavailable',
      evidenceDisclosure: 'Invalid basket cap or release timestamp.',
      fullOverlayComplete: false,
      missingOffsets: Array.from({ length: expectedBuckets }, (_, i) => i - 15),
      points: [],
      return15m: makeEmptyHorizon('15m', 15),
      return60m: makeEmptyHorizon('60m', 60),
      return90m: windowPostMinutes === 90 ? makeEmptyHorizon('90m', 90) : null,
      earlyExcursion: emptyExcursion,
      earlyExcursionCloses: emptyExcursion,
      leverage15m: buildIndicativeLeverageScale('15m', null, emptyExcursion),
      leverage60m: buildIndicativeLeverageScale('60m', null, emptyExcursion),
      leverage90m:
        windowPostMinutes === 90 ? buildIndicativeLeverageScale('90m', null, emptyExcursion) : null,
      statementPresserReversal: null,
      tradeCountInHour: null,
      takeaway: null,
    }
  }

  // Deduplicate and index finalized candles by exact minute offset in [-15..+maxPostOffset]
  interface NormalizedBucket {
    candle: MacroMinuteCandle
    offset: number
    dOpen: bigint
    dHigh: bigint
    dLow: bigint
    dClose: bigint
  }

  const byOffset = new Map<number, NormalizedBucket>()
  for (const c of input.finalizedCandles) {
    if (!c.priceComplete || c.sampleCount <= 0) continue
    if (c.timestamp % 60 !== 0) continue
    const offset = Math.round((c.timestamp + 60 - effectiveSec) / 60)
    if (offset < -15 || offset > maxPostOffset) continue

    const rawOpen = parseBigIntStrict(c.rawOpenPrice)
    const rawHigh = parseBigIntStrict(c.rawHighPrice)
    const rawLow = parseBigIntStrict(c.rawLowPrice)
    const rawClose = parseBigIntStrict(c.rawClosePrice)
    if (
      rawOpen == null || rawHigh == null || rawLow == null || rawClose == null ||
      rawOpen <= 0n || rawHigh <= 0n || rawLow <= 0n || rawClose <= 0n ||
      rawOpen >= cap || rawHigh >= cap || rawLow >= cap || rawClose >= cap
    ) {
      continue
    }

    // Invert raw oracle price into displayed PLXY and swap high/low
    const dOpen = cap - rawOpen
    const dHigh = cap - rawLow
    const dLow = cap - rawHigh
    const dClose = cap - rawClose
    if (dClose <= 0n || dHigh < dLow) continue

    byOffset.set(offset, { candle: c, offset, dOpen, dHigh, dLow, dClose })
  }

  const refBucket = byOffset.get(0) ?? null
  const referenceValid = refBucket !== null && refBucket.dClose > 0n
  const refD0 = referenceValid ? refBucket.dClose : null
  const referenceDisplayClose = refD0 !== null ? Number(refD0) / PLXY_PRICE_SCALE : null

  function computeReturnPct(dClose: bigint): number | null {
    if (refD0 == null || refD0 <= 0n) return null
    return (100 * Number(dClose - refD0)) / Number(refD0)
  }

  const points: MacroDisplayPoint[] = []
  const missingOffsets: number[] = []
  const finalizedValidCandles: MacroMinuteCandle[] = []

  for (let offset = -15; offset <= maxPostOffset; offset += 1) {
    const bucket = byOffset.get(offset)
    if (!bucket) {
      missingOffsets.push(offset)
      continue
    }
    finalizedValidCandles.push(bucket.candle)
    const endTs = bucket.candle.timestamp + 60
    points.push({
      offsetMinutes: offset,
      timestamp: bucket.candle.timestamp,
      endTimestamp: endTs,
      utcEndIso: new Date(endTs * 1000).toISOString().replace('.000Z', 'Z'),
      displayOpen: Number(bucket.dOpen) / PLXY_PRICE_SCALE,
      displayHigh: Number(bucket.dHigh) / PLXY_PRICE_SCALE,
      displayLow: Number(bucket.dLow) / PLXY_PRICE_SCALE,
      displayClose: Number(bucket.dClose) / PLXY_PRICE_SCALE,
      returnPct: computeReturnPct(bucket.dClose),
      quality: bucket.candle.quality,
      sampleCount: bucket.candle.sampleCount,
      priceComplete: bucket.candle.priceComplete,
      provisional: false,
    })
  }

  // Append provisional currentMinute separately if valid and not already finalized
  if (input.currentMinute && input.currentMinute.sampleCount > 0 && input.currentMinute.timestamp % 60 === 0) {
    const cm = input.currentMinute
    const cmOffset = Math.round((cm.timestamp + 60 - effectiveSec) / 60)
    if (cmOffset >= -15 && cmOffset <= maxPostOffset && !byOffset.has(cmOffset)) {
      const rawOpen = parseBigIntStrict(cm.rawOpenPrice)
      const rawHigh = parseBigIntStrict(cm.rawHighPrice)
      const rawLow = parseBigIntStrict(cm.rawLowPrice)
      const rawClose = parseBigIntStrict(cm.rawClosePrice)
      if (
        rawOpen != null && rawHigh != null && rawLow != null && rawClose != null &&
        rawOpen > 0n && rawHigh > 0n && rawLow > 0n && rawClose > 0n &&
        rawOpen < cap && rawHigh < cap && rawLow < cap && rawClose < cap
      ) {
        const dOpen = cap - rawOpen
        const dHigh = cap - rawLow
        const dLow = cap - rawHigh
        const dClose = cap - rawClose
        if (dClose > 0n && dHigh >= dLow) {
          // Plot provisional point at elapsed time within the minute, NEVER as a future close
          const asOfSec = input.asOfIso ? Math.floor(Date.parse(input.asOfIso) / 1000) : NaN
          const elapsedEndSec =
            Number.isFinite(asOfSec) && asOfSec >= cm.timestamp && asOfSec <= cm.timestamp + 60
              ? asOfSec
              : cm.timestamp + 30
          const elapsedOffset = (elapsedEndSec - effectiveSec) / 60
          points.push({
            offsetMinutes: elapsedOffset,
            timestamp: cm.timestamp,
            endTimestamp: elapsedEndSec,
            utcEndIso: new Date(elapsedEndSec * 1000).toISOString().replace('.000Z', 'Z'),
            displayOpen: Number(dOpen) / PLXY_PRICE_SCALE,
            displayHigh: Number(dHigh) / PLXY_PRICE_SCALE,
            displayLow: Number(dLow) / PLXY_PRICE_SCALE,
            displayClose: Number(dClose) / PLXY_PRICE_SCALE,
            returnPct: computeReturnPct(dClose),
            quality: cm.quality,
            sampleCount: cm.sampleCount,
            priceComplete: false,
            provisional: true,
          })
        }
      }
    }
  }

  function evaluateHorizon(horizon: MacroHorizon, endOffset: 15 | 60 | 90): MacroHorizonReturn {
    const missingInHorizon: number[] = []
    for (let k = 0; k <= endOffset; k += 1) {
      if (!byOffset.has(k)) missingInHorizon.push(k)
    }
    const endBucket = byOffset.get(endOffset) ?? null
    if (!referenceValid || !endBucket) {
      return {
        horizon,
        returnPct: null,
        endDisplayClose: endBucket ? Number(endBucket.dClose) / PLXY_PRICE_SCALE : null,
        complete: false,
        hasInteriorGap: false,
        missingOffsets: missingInHorizon,
        eligibleForAggregate: false,
      }
    }
    const returnPct = computeReturnPct(endBucket.dClose)
    const hasInteriorGap = missingInHorizon.length > 0
    const complete = !hasInteriorGap
    return {
      horizon,
      returnPct,
      endDisplayClose: Number(endBucket.dClose) / PLXY_PRICE_SCALE,
      complete,
      hasInteriorGap,
      missingOffsets: missingInHorizon,
      eligibleForAggregate: complete && returnPct !== null,
    }
  }

  const return15m = evaluateHorizon('15m', 15)
  const return60m = evaluateHorizon('60m', 60)
  const return90m = windowPostMinutes === 90 ? evaluateHorizon('90m', 90) : null

  // First 5 complete minutes (+1..+5) relative to reference D0
  const missingFirst5: number[] = []
  if (!referenceValid) missingFirst5.push(0)
  const first5Buckets: NormalizedBucket[] = []
  for (let k = 1; k <= 5; k += 1) {
    const b = byOffset.get(k)
    if (!b) missingFirst5.push(k)
    else first5Buckets.push(b)
  }

  const first5Complete = refD0 !== null && first5Buckets.length === 5

  const closesBasis: MacroRangeBasis = !first5Complete
    ? 'unavailable'
    : input.sourceType === 'pyth_reconstructed'
      ? 'reconstructed_closes'
      : 'sampled_closes'

  let earlyExcursionCloses: MacroEarlyExcursion
  if (first5Buckets.length === 5 && refD0 !== null) {
    let minClose = refD0
    let maxClose = refD0
    for (const b of first5Buckets) {
      if (b.dClose < minClose) minClose = b.dClose
      if (b.dClose > maxClose) maxClose = b.dClose
    }
    const downside = (100 * Number(refD0 - minClose)) / Number(refD0)
    const upside = (100 * Number(maxClose - refD0)) / Number(refD0)
    earlyExcursionCloses = {
      basis: closesBasis,
      basisLabel: describeRangeBasis(closesBasis),
      complete: true,
      downsideLongUsdPct: Math.max(0, downside),
      upsideShortUsdPct: Math.max(0, upside),
      rangeWidthPct: Math.max(0, downside) + Math.max(0, upside),
      missingOffsets: [],
    }
  } else {
    earlyExcursionCloses = {
      basis: 'unavailable',
      basisLabel: describeRangeBasis('unavailable'),
      complete: false,
      downsideLongUsdPct: null,
      upsideShortUsdPct: null,
      rangeWidthPct: null,
      missingOffsets: missingFirst5,
    }
  }

  let earlyExcursion: MacroEarlyExcursion
  if (
    refD0 !== null &&
    first5Buckets.length === 5 &&
    input.sourceType === 'published_candles' &&
    first5Buckets.every((b) => b.candle.quality === 'observed')
  ) {
    let minLow = refD0
    let maxHigh = refD0
    for (const b of first5Buckets) {
      if (b.dLow < minLow) minLow = b.dLow
      if (b.dHigh > maxHigh) maxHigh = b.dHigh
    }
    const downside = (100 * Number(refD0 - minLow)) / Number(refD0)
    const upside = (100 * Number(maxHigh - refD0)) / Number(refD0)
    earlyExcursion = {
      basis: 'observed_ohlc',
      basisLabel: describeRangeBasis('observed_ohlc'),
      complete: true,
      downsideLongUsdPct: Math.max(0, downside),
      upsideShortUsdPct: Math.max(0, upside),
      rangeWidthPct: Math.max(0, downside) + Math.max(0, upside),
      missingOffsets: [],
    }
  } else {
    earlyExcursion = earlyExcursionCloses
  }

  const aggregateQuality = summarizeAggregateQuality(finalizedValidCandles)
  const evidence = describeEvidenceQuality(input.sourceType, aggregateQuality)
  const fullOverlayComplete = missingOffsets.length === 0 && referenceValid

  // Sum trade counts in [T, T+60m) ONLY when every present bucket in +1..+60 has non-null tradeCount
  let tradeCountInHour: number | null = null
  const hourBuckets = Array.from({ length: 60 }, (_, idx) => byOffset.get(idx + 1)).filter(
    (b): b is NormalizedBucket => b !== undefined,
  )
  if (hourBuckets.length === 60 && hourBuckets.every((b) => b.candle.tradeCount !== null)) {
    tradeCountInHour = hourBuckets.reduce((sum, b) => sum + (b.candle.tradeCount ?? 0), 0)
  }

  const displayCap = Number(cap) / PLXY_PRICE_SCALE
  const leverage15m = buildIndicativeLeverageScale(
    '15m',
    return15m.returnPct,
    earlyExcursion,
    referenceDisplayClose,
    displayCap,
  )
  const leverage60m = buildIndicativeLeverageScale(
    '60m',
    return60m.returnPct,
    earlyExcursion,
    referenceDisplayClose,
    displayCap,
  )
  const leverage90m =
    return90m !== null
      ? buildIndicativeLeverageScale(
          '90m',
          return90m.returnPct,
          earlyExcursion,
          referenceDisplayClose,
          displayCap,
        )
      : null

  const statementPresserReversal =
    input.supportsStatementPresserReversal === true && windowPostMinutes === 90
      ? computeStatementPresserReversal({
          d0: refD0,
          d15: byOffset.get(15)?.dClose ?? null,
          d30: byOffset.get(30)?.dClose ?? null,
          d90: byOffset.get(90)?.dClose ?? null,
          hasInteriorGap: (return90m?.missingOffsets.length ?? 1) > 0,
        })
      : null

  const takeaway = buildFactualTakeaway({
    return15m,
    return60m,
    return90m,
    earlyExcursion,
    statementPresserReversal,
    evidenceLabel: evidence.label,
  })

  return {
    calculationVersion: CALCULATION_VERSION,
    mode: 'relative',
    windowPostMinutes,
    referenceDisplayClose,
    referenceValid,
    sourceType: input.sourceType,
    aggregateQuality,
    evidenceLabel: evidence.label,
    evidenceDisclosure: evidence.disclosure,
    fullOverlayComplete,
    missingOffsets,
    points,
    return15m,
    return60m,
    return90m,
    earlyExcursion,
    earlyExcursionCloses,
    leverage15m,
    leverage60m,
    leverage90m,
    statementPresserReversal,
    tradeCountInHour,
    takeaway,
  }
}

export function buildFactualTakeaway(input: {
  return15m: MacroHorizonReturn
  return60m: MacroHorizonReturn
  return90m?: MacroHorizonReturn | null
  earlyExcursion: MacroEarlyExcursion
  statementPresserReversal?: MacroStatementPresserReversal | null
  evidenceLabel: string
}): string | null {
  if (
    input.statementPresserReversal &&
    input.statementPresserReversal.outcome !== 'insufficient_data' &&
    input.statementPresserReversal.summaryText
  ) {
    const gapNote = input.statementPresserReversal.hasInteriorGap
      ? ' Includes interior minute gap.'
      : ''
    return `${input.statementPresserReversal.summaryText}${gapNote}`
  }

  const r15 = input.return15m.returnPct
  const secondary = input.return90m ?? input.return60m
  const secondaryLabel = input.return90m ? '+90m' : '+60m'
  const rSec = secondary.returnPct
  if (r15 == null && rSec == null) return null

  const parts: string[] = []
  if (r15 != null && rSec != null) {
    const rSecWord = describeMove(rSec, true)
    parts.push(`PLXY ${describeMove(r15)} by +15m and ${rSecWord} by ${secondaryLabel}`)
  } else if (r15 != null) {
    parts.push(`PLXY ${describeMove(r15)} by +15m (${secondaryLabel} pending or unavailable)`)
  } else if (rSec != null) {
    parts.push(`PLXY ${describeMove(rSec)} by ${secondaryLabel} (+15m unavailable)`)
  }

  if (input.earlyExcursion.complete && input.earlyExcursion.rangeWidthPct != null) {
    const basisLower =
      input.earlyExcursion.basisLabel.charAt(0).toLowerCase() +
      input.earlyExcursion.basisLabel.slice(1)
    parts.push(
      `with a ${percent(input.earlyExcursion.rangeWidthPct)} first-5m range (${basisLower})`,
    )
  }

  const gapNote =
    input.return15m.hasInteriorGap || secondary.hasInteriorGap
      ? ' Includes interior minute gap.'
      : ''

  return `${parts.join(', ')}.${gapNote}`
}

export interface PeerEvaluationInput {
  event: MacroEventRecord
  window: MacroWindowFile | null
  metrics: MacroWindowMetrics | null
  surprise: MacroSurpriseClassification
  expectedBasket: {
    seriesId: string
    configurationHash: string
    displayPriceCap: string
  }
}

export function evaluatePeerEligibility(
  peer: PeerEvaluationInput,
): {
  eligibleForPrice: boolean
  eligibleForSurprise: boolean
  eligibleForExcursion: boolean
  exclusionReasons: string[]
} {
  const reasons: string[] = []
  if (peer.event.schedulingStatus === 'cancelled') {
    reasons.push('cancelled_release')
  }
  const isUnscheduledSession =
    (peer.event.timingPrecision === 'day_only' || peer.event.timingPrecision === 'tentative') &&
    (!peer.event.effectiveAt || !isMinuteAlignedIso(peer.event.effectiveAt))
  if (isUnscheduledSession) {
    reasons.push('unscheduled_minute_window')
  } else if (!peer.event.effectiveAt || !isMinuteAlignedIso(peer.event.effectiveAt)) {
    reasons.push('off_minute_grid')
  }
  if (!peer.window || !peer.metrics) {
    reasons.push('missing_price_window')
  } else if (peer.metrics.mode === 'raw_plxy') {
    reasons.push('unscheduled_minute_window')
  } else {
    if (
      peer.window.seriesId !== peer.expectedBasket.seriesId ||
      peer.window.configurationHash !== peer.expectedBasket.configurationHash ||
      peer.window.displayPriceCap !== peer.expectedBasket.displayPriceCap
    ) {
      reasons.push('incompatible_basket_config')
    }
    if (!peer.metrics.referenceValid) {
      reasons.push('missing_reference_close')
    }
    if (!peer.metrics.return15m.eligibleForAggregate) {
      reasons.push('incomplete_15m_path')
    }
  }

  if (peer.surprise.direction === 'unclassified') {
    reasons.push(
      peer.event.values.consensus == null
        ? 'missing_consensus_proof'
        : peer.event.values.firstActual == null
          ? 'missing_actual'
          : 'invalid_consensus_vintage',
    )
  }

  const basketCompatible =
    peer.window?.seriesId === peer.expectedBasket.seriesId &&
    peer.window.configurationHash === peer.expectedBasket.configurationHash &&
    peer.window.displayPriceCap === peer.expectedBasket.displayPriceCap

  const scheduledValid =
    peer.event.schedulingStatus !== 'cancelled' &&
    isMinuteAlignedIso(peer.event.effectiveAt)

  const eligibleForPrice =
    scheduledValid &&
    basketCompatible &&
    peer.metrics?.return15m.eligibleForAggregate === true

  const eligibleForExcursion =
    scheduledValid &&
    basketCompatible &&
    peer.metrics?.earlyExcursionCloses.complete === true

  const eligibleForSurprise = eligibleForPrice && peer.surprise.direction !== 'unclassified'

  return {
    eligibleForPrice,
    eligibleForSurprise,
    eligibleForExcursion,
    exclusionReasons: [...new Set(reasons)],
  }
}

export interface BuildCohortComparisonOptions {
  excludeOverlaps?: boolean
  policyActionFilter?: MacroPolicyAction | null
  horizonMonths?: MacroCohortHorizonMonths
}

function computeStatementPresserStatsFromList(
  reversals: readonly MacroStatementPresserReversal[],
): MacroStatementPresserStats {
  let fullReversalCount = 0
  let fadeCount = 0
  let continuationCount = 0
  let prePresserReversalCount = 0
  let flatStatementCount = 0
  let flatPresserCount = 0
  for (const rev of reversals) {
    switch (rev.outcome) {
      case 'full_reversal':
        fullReversalCount += 1
        break
      case 'fade':
        fadeCount += 1
        break
      case 'continuation':
        continuationCount += 1
        break
      case 'pre_presser_reversal':
        prePresserReversalCount += 1
        break
      case 'flat_statement':
        flatStatementCount += 1
        break
      case 'flat_presser':
        flatPresserCount += 1
        break
      default:
        break
    }
  }
  const directionalStatementCount = reversals.length - flatStatementCount
  return {
    noiseFloorPct: REVERSAL_NOISE_FLOOR_PCT,
    eligibleCount: reversals.length,
    directionalStatementCount,
    fullReversalCount,
    fadeCount,
    continuationCount,
    prePresserReversalCount,
    flatStatementCount,
    flatPresserCount,
    fullReversalPct:
      directionalStatementCount >= SAMPLE_MEDIAN_MIN
        ? (100 * fullReversalCount) / directionalStatementCount
        : null,
    anyOppositePresserPct:
      directionalStatementCount >= SAMPLE_MEDIAN_MIN
        ? (100 * (fullReversalCount + fadeCount)) / directionalStatementCount
        : null,
    smallSample: directionalStatementCount > 0 && directionalStatementCount <= SAMPLE_SMALL_MAX,
  }
}

export function formatStatementPresserOutcomeLabel(
  outcome: MacroStatementPresserOutcome,
): string {
  switch (outcome) {
    case 'full_reversal':
      return 'Full reversal'
    case 'fade':
      return 'Partial fade'
    case 'continuation':
      return 'Continuation'
    case 'pre_presser_reversal':
      return 'Pre-presser reversal'
    case 'flat_statement':
      return 'Flat statement'
    case 'flat_presser':
      return 'Flat presser'
    case 'insufficient_data':
      return 'Insufficient data'
  }
}

export function subtractUtcMonthsMs(anchorMs: number, months: number): number {
  const d = new Date(anchorMs)
  return Date.UTC(
    d.getUTCFullYear(),
    d.getUTCMonth() - months,
    d.getUTCDate(),
    d.getUTCHours(),
    d.getUTCMinutes(),
    d.getUTCSeconds(),
  )
}

export interface BuildCohortFromRowsOptions extends BuildCohortComparisonOptions {
  fallbackReferenceDisplayClose?: number | null
}

/**
 * Pure client-side cohort recomputation over prebuilt MacroSeriesReleaseRow records.
 * Used by interactive UI filters (`Exclude overlaps`, central-bank `Hike / Hold / Cut`)
 * so counts, hit bars, medians, pointwise bands, and Statement-vs-Presser stats stay
 * 100% faithful to buildCohortComparison().
 */
export function buildCohortComparisonFromRows(
  catalyst: MacroCatalyst,
  rows: readonly MacroSeriesReleaseRow[],
  options: BuildCohortFromRowsOptions = {},
): MacroCohortComparison {
  const overlapCount = rows.filter((r) => r.overlappingReleases.length > 0).length
  const filteredRows = rows.filter((r) => {
    if (options.excludeOverlaps && r.overlappingReleases.length > 0) return false
    if (options.policyActionFilter && r.policyAction !== options.policyActionFilter) return false
    return true
  })

  const priceEligible = filteredRows.filter((r) => r.eligibleForPrice)
  const surpriseEligible = filteredRows.filter((r) => r.eligibleForSurprise)
  const excursionEligible = filteredRows.filter((r) => r.eligibleForExcursion)
  const completeOverlayRows = filteredRows.filter(
    (r) => r.eligibleForPrice && r.fullOverlayComplete,
  )

  let cohortRangeBasis: MacroRangeBasis = 'unavailable'
  if (excursionEligible.length > 0) {
    if (excursionEligible.every((r) => r.rangeBasis === 'observed_ohlc')) {
      cohortRangeBasis = 'observed_ohlc'
    } else if (excursionEligible.every((r) => r.rangeBasis === 'reconstructed_closes')) {
      cohortRangeBasis = 'reconstructed_closes'
    } else {
      cohortRangeBasis = 'sampled_closes'
    }
  }

  const abs15mMoves = priceEligible
    .map((r) => r.return15mPct)
    .filter((v): v is number => v != null && Number.isFinite(v))
    .map((v) => Math.abs(v))

  const first5mRanges = excursionEligible
    .map((r) => r.first5mRangePct)
    .filter((v): v is number => v != null && Number.isFinite(v))

  const eligibleDates = priceEligible
    .map((r) => r.effectiveAt)
    .filter((d): d is string => d !== null)
    .sort()

  const dateRange =
    eligibleDates.length > 0
      ? { start: eligibleDates[0], end: eligibleDates[eligibleDates.length - 1] }
      : null

  const scenarioDirections: Exclude<MacroSurpriseDirection, 'unclassified'>[] = [
    'positive',
    'zero',
    'negative',
  ]

  const scenarios: MacroScenarioRow[] = scenarioDirections.map((direction) => {
    const label = catalyst.surpriseLabels[direction]
    const matches = surpriseEligible.filter((r) => r.surprise.direction === direction)
    const returns = matches.flatMap((r) => {
      if (r.return15mPct == null || !Number.isFinite(r.return15mPct)) return []
      return [
        {
          slug: r.slug,
          effectiveAt: r.effectiveAt,
          return15mPct: r.return15mPct,
          downsideLongUsdPct: r.eligibleForExcursion ? r.first5mDownsideLongPct : null,
          upsideShortUsdPct: r.eligibleForExcursion ? r.first5mUpsideShortPct : null,
        },
      ]
    })

    let usdUpCount = 0
    let usdDownCount = 0
    let usdFlatCount = 0
    for (const item of returns) {
      if (item.return15mPct > 0) usdUpCount += 1
      else if (item.return15mPct < 0) usdDownCount += 1
      else usdFlatCount += 1
    }

    const matchingCount = matches.length
    const eligibleReturnCount = returns.length
    const smallSample = eligibleReturnCount > 0 && eligibleReturnCount <= SAMPLE_SMALL_MAX

    let summaryText: string
    const releaseWord = eligibleReturnCount === 1 ? 'release' : 'releases'
    if (eligibleReturnCount === 0) {
      summaryText = 'No matching history'
    } else if (usdFlatCount === eligibleReturnCount) {
      summaryText = `USD was flat in ${String(usdFlatCount)} of ${String(eligibleReturnCount)} ${releaseWord}`
    } else if (usdUpCount === 0 && usdDownCount > 0) {
      summaryText = `USD fell in ${String(usdDownCount)} of ${String(eligibleReturnCount)} ${releaseWord}`
      if (usdFlatCount > 0) {
        summaryText += ` (${String(usdFlatCount)} flat)`
      }
    } else {
      summaryText = `USD rose in ${String(usdUpCount)} of ${String(eligibleReturnCount)} ${releaseWord}`
      if (usdFlatCount > 0) {
        summaryText += ` (${String(usdFlatCount)} flat)`
      }
    }

    const returnValues = returns.map((item) => item.return15mPct)
    const median15mPct = eligibleReturnCount >= SAMPLE_MEDIAN_MIN ? median(returnValues) : null
    const min15mPct = eligibleReturnCount >= SAMPLE_MEDIAN_MIN ? Math.min(...returnValues) : null
    const max15mPct = eligibleReturnCount >= SAMPLE_MEDIAN_MIN ? Math.max(...returnValues) : null

    const downsideValues = matches
      .filter((r) => r.eligibleForExcursion)
      .map((r) => r.first5mDownsideLongPct)
      .filter((v): v is number => v != null && Number.isFinite(v))
    const upsideValues = matches
      .filter((r) => r.eligibleForExcursion)
      .map((r) => r.first5mUpsideShortPct)
      .filter((v): v is number => v != null && Number.isFinite(v))

    const hasRowExcursion = downsideValues.length > 0 || upsideValues.length > 0

    return {
      direction,
      label,
      matchingCount,
      eligibleReturnCount,
      usdUpCount,
      usdDownCount,
      usdFlatCount,
      summaryText,
      smallSample,
      median15mPct,
      min15mPct,
      max15mPct,
      individual15mReturns: returns,
      excursionBasis: hasRowExcursion ? cohortRangeBasis : 'unavailable',
      excursionBasisLabel: describeRangeBasis(hasRowExcursion ? cohortRangeBasis : 'unavailable'),
      medianDownsideLongPct:
        downsideValues.length >= SAMPLE_MEDIAN_MIN ? median(downsideValues) : null,
      medianUpsideShortPct:
        upsideValues.length >= SAMPLE_MEDIAN_MIN ? median(upsideValues) : null,
      peerSlugs: matches.map((r) => r.slug),
    }
  })

  const maxBandOffset = catalyst.windowPostMinutes ?? 60
  const expectedBandBuckets = 16 + maxBandOffset
  let pointwiseBand: MacroPointwiseBandPoint[] | null = null
  if (completeOverlayRows.length >= SAMPLE_BAND_AND_RANK_MIN) {
    const band: MacroPointwiseBandPoint[] = []
    for (let offset = -15; offset <= maxBandOffset; offset += 1) {
      const vals: number[] = []
      for (const r of completeOverlayRows) {
        const pt = r.overlayPoints.find((p) => p.offsetMinutes === offset)
        if (pt?.returnPct != null && Number.isFinite(pt.returnPct)) {
          vals.push(pt.returnPct)
        }
      }
      if (vals.length === completeOverlayRows.length) {
        const med = linearPercentile(vals, 0.5)
        const p25 = linearPercentile(vals, 0.25)
        const p75 = linearPercentile(vals, 0.75)
        if (med !== null && p25 !== null && p75 !== null) {
          band.push({ offsetMinutes: offset, medianPct: med, p25Pct: p25, p75Pct: p75 })
        }
      }
    }
    if (band.length === expectedBandBuckets) {
      pointwiseBand = band
    }
  }

  let statementPresserStats: MacroStatementPresserStats | null = null
  if (catalyst.supportsStatementPresserReversal) {
    const eligibleReversals = priceEligible
      .map((r) => r.statementPresserReversal ?? null)
      .filter(
        (rev): rev is MacroStatementPresserReversal =>
          rev !== null && rev.eligibleForAggregate && rev.outcome !== 'insufficient_data',
      )
    statementPresserStats = computeStatementPresserStatsFromList(eligibleReversals)
  }

  const exclusions = filteredRows
    .filter((r) => !r.eligibleForPrice || !r.eligibleForSurprise)
    .map((r) => ({ slug: r.slug, reasons: r.exclusionReasons }))

  return {
    classifierVersion: CLASSIFIER_VERSION,
    calculationVersion: CALCULATION_VERSION,
    ...(options.horizonMonths !== undefined ? { horizonMonths: options.horizonMonths } : {}),
    totalPriors: filteredRows.length,
    eligiblePriceCount: priceEligible.length,
    eligibleSurpriseCount: surpriseEligible.length,
    eligibleExcursionCount: excursionEligible.length,
    completeOverlayCount: completeOverlayRows.length,
    excludedCount: filteredRows.length - priceEligible.length,
    overlapCount,
    dateRange,
    rangeBasis: cohortRangeBasis,
    rangeBasisLabel: describeRangeBasis(cohortRangeBasis),
    medianAbs15mPct: abs15mMoves.length >= SAMPLE_MEDIAN_MIN ? median(abs15mMoves) : null,
    medianFirst5mRangePct:
      first5mRanges.length >= SAMPLE_MEDIAN_MIN ? median(first5mRanges) : null,
    referenceDisplayClose: options.fallbackReferenceDisplayClose ?? null,
    scenarios,
    pointwiseBand,
    statementPresserStats,
    exclusions,
  }
}

export function buildCohortComparison(
  catalyst: MacroCatalyst,
  peers: readonly PeerEvaluationInput[],
  options: BuildCohortComparisonOptions = {},
): MacroCohortComparison {
  const overlapCount = peers.filter((p) => p.event.overlappingReleases.length > 0).length
  const filteredPeers = peers.filter((p) => {
    if (options.excludeOverlaps && p.event.overlappingReleases.length > 0) return false
    if (options.policyActionFilter) {
      const action = derivePolicyAction(p.event, catalyst)
      if (action !== options.policyActionFilter) return false
    }
    return true
  })

  const evaluated = filteredPeers.map((peer) => ({
    peer,
    eval: evaluatePeerEligibility(peer),
  }))

  const priceEligible = evaluated.filter((item) => item.eval.eligibleForPrice)
  const surpriseEligible = evaluated.filter((item) => item.eval.eligibleForSurprise)
  const excursionEligible = evaluated.filter((item) => item.eval.eligibleForExcursion)
  const completeOverlayPeers = evaluated.filter(
    (item) => item.eval.eligibleForPrice && item.peer.metrics?.fullOverlayComplete === true,
  )

  // Determine conservative cohort range basis: NEVER mix observed OHLC and sampled closes
  let cohortRangeBasis: MacroRangeBasis = 'unavailable'
  if (excursionEligible.length > 0) {
    const allObservedOhlc = excursionEligible.every(
      (item) => item.peer.metrics?.earlyExcursion.basis === 'observed_ohlc',
    )
    if (allObservedOhlc) {
      cohortRangeBasis = 'observed_ohlc'
    } else {
      const allReconstructed = excursionEligible.every(
        (item) => item.peer.metrics?.earlyExcursionCloses.basis === 'reconstructed_closes',
      )
      cohortRangeBasis = allReconstructed ? 'reconstructed_closes' : 'sampled_closes'
    }
  }

  const getCohortExcursion = (m: MacroWindowMetrics): MacroEarlyExcursion =>
    cohortRangeBasis === 'observed_ohlc' ? m.earlyExcursion : m.earlyExcursionCloses

  const abs15mMoves = priceEligible
    .map((item) => item.peer.metrics?.return15m.returnPct)
    .filter((v): v is number => v != null && Number.isFinite(v))
    .map((v) => Math.abs(v))

  const first5mRanges = excursionEligible
    .map((item) =>
      item.peer.metrics ? getCohortExcursion(item.peer.metrics).rangeWidthPct : null,
    )
    .filter((v): v is number => v != null && Number.isFinite(v))

  const eligibleDates = priceEligible
    .map((item) => item.peer.event.effectiveAt)
    .filter((d): d is string => d !== null)
    .sort()

  const dateRange =
    eligibleDates.length > 0
      ? { start: eligibleDates[0], end: eligibleDates[eligibleDates.length - 1] }
      : null

  const scenarioDirections: Exclude<MacroSurpriseDirection, 'unclassified'>[] = [
    'positive',
    'zero',
    'negative',
  ]

  const scenarios: MacroScenarioRow[] = scenarioDirections.map((direction) => {
    const label = catalyst.surpriseLabels[direction]
    const matches = surpriseEligible.filter((item) => item.peer.surprise.direction === direction)
    const returns = matches.flatMap((item) => {
      const return15mPct = item.peer.metrics?.return15m.returnPct
      if (return15mPct == null || !Number.isFinite(return15mPct)) return []
      const exc =
        item.eval.eligibleForExcursion && item.peer.metrics
          ? getCohortExcursion(item.peer.metrics)
          : null
      return [
        {
          slug: item.peer.event.slug,
          effectiveAt: item.peer.event.effectiveAt,
          return15mPct,
          downsideLongUsdPct: exc?.complete ? exc.downsideLongUsdPct : null,
          upsideShortUsdPct: exc?.complete ? exc.upsideShortUsdPct : null,
        },
      ]
    })

    let usdUpCount = 0
    let usdDownCount = 0
    let usdFlatCount = 0
    for (const r of returns) {
      if (r.return15mPct > 0) usdUpCount += 1
      else if (r.return15mPct < 0) usdDownCount += 1
      else usdFlatCount += 1
    }

    const matchingCount = matches.length
    const eligibleReturnCount = returns.length
    const smallSample = eligibleReturnCount > 0 && eligibleReturnCount <= SAMPLE_SMALL_MAX

    let summaryText: string
    const releaseWord = eligibleReturnCount === 1 ? 'release' : 'releases'
    if (eligibleReturnCount === 0) {
      summaryText = 'No matching history'
    } else if (usdFlatCount === eligibleReturnCount) {
      summaryText = `USD was flat in ${String(usdFlatCount)} of ${String(eligibleReturnCount)} ${releaseWord}`
    } else if (usdUpCount === 0 && usdDownCount > 0) {
      summaryText = `USD fell in ${String(usdDownCount)} of ${String(eligibleReturnCount)} ${releaseWord}`
      if (usdFlatCount > 0) {
        summaryText += ` (${String(usdFlatCount)} flat)`
      }
    } else {
      summaryText = `USD rose in ${String(usdUpCount)} of ${String(eligibleReturnCount)} ${releaseWord}`
      if (usdFlatCount > 0) {
        summaryText += ` (${String(usdFlatCount)} flat)`
      }
    }

    const returnValues = returns.map((r) => r.return15mPct)
    const median15mPct = eligibleReturnCount >= SAMPLE_MEDIAN_MIN ? median(returnValues) : null
    const min15mPct = eligibleReturnCount >= SAMPLE_MEDIAN_MIN ? Math.min(...returnValues) : null
    const max15mPct = eligibleReturnCount >= SAMPLE_MEDIAN_MIN ? Math.max(...returnValues) : null

    const rowExcursions = matches.flatMap((item) =>
      item.eval.eligibleForExcursion && item.peer.metrics
        ? [getCohortExcursion(item.peer.metrics)]
        : [],
    )

    const downsideValues = rowExcursions
      .map((e) => e.downsideLongUsdPct)
      .filter((v): v is number => v != null && Number.isFinite(v))
    const upsideValues = rowExcursions
      .map((e) => e.upsideShortUsdPct)
      .filter((v): v is number => v != null && Number.isFinite(v))

    return {
      direction,
      label,
      matchingCount,
      eligibleReturnCount,
      usdUpCount,
      usdDownCount,
      usdFlatCount,
      summaryText,
      smallSample,
      median15mPct,
      min15mPct,
      max15mPct,
      individual15mReturns: returns,
      excursionBasis: rowExcursions.length > 0 ? cohortRangeBasis : 'unavailable',
      excursionBasisLabel: describeRangeBasis(
        rowExcursions.length > 0 ? cohortRangeBasis : 'unavailable',
      ),
      medianDownsideLongPct:
        downsideValues.length >= SAMPLE_MEDIAN_MIN ? median(downsideValues) : null,
      medianUpsideShortPct:
        upsideValues.length >= SAMPLE_MEDIAN_MIN ? median(upsideValues) : null,
      peerSlugs: matches.map((item) => item.peer.event.slug),
    }
  })

  // Pointwise median & 25th–75th band ONLY when >= 6 complete comparable paths exist
  const maxBandOffset = catalyst.windowPostMinutes ?? 60
  const expectedBandBuckets = 16 + maxBandOffset
  let pointwiseBand: MacroPointwiseBandPoint[] | null = null
  if (completeOverlayPeers.length >= SAMPLE_BAND_AND_RANK_MIN) {
    const band: MacroPointwiseBandPoint[] = []
    for (let offset = -15; offset <= maxBandOffset; offset += 1) {
      const vals: number[] = []
      for (const item of completeOverlayPeers) {
        const pt = item.peer.metrics?.points.find(
          (p) => !p.provisional && p.offsetMinutes === offset,
        )
        if (pt?.returnPct != null && Number.isFinite(pt.returnPct)) {
          vals.push(pt.returnPct)
        }
      }
      if (vals.length === completeOverlayPeers.length) {
        const med = linearPercentile(vals, 0.5)
        const p25 = linearPercentile(vals, 0.25)
        const p75 = linearPercentile(vals, 0.75)
        if (med !== null && p25 !== null && p75 !== null) {
          band.push({ offsetMinutes: offset, medianPct: med, p25Pct: p25, p75Pct: p75 })
        }
      }
    }
    if (band.length === expectedBandBuckets) {
      pointwiseBand = band
    }
  }

  let statementPresserStats: MacroStatementPresserStats | null = null
  if (catalyst.supportsStatementPresserReversal) {
    const eligibleReversals = priceEligible
      .map((item) => item.peer.metrics?.statementPresserReversal ?? null)
      .filter(
        (rev): rev is MacroStatementPresserReversal =>
          rev !== null && rev.eligibleForAggregate && rev.outcome !== 'insufficient_data',
      )
    statementPresserStats = computeStatementPresserStatsFromList(eligibleReversals)
  }

  const exclusions = evaluated
    .filter((item) => !item.eval.eligibleForPrice || !item.eval.eligibleForSurprise)
    .map((item) => ({
      slug: item.peer.event.slug,
      reasons: item.eval.exclusionReasons,
    }))

  const peerRefPrices = priceEligible
    .map((item) => item.peer.metrics?.referenceDisplayClose)
    .filter((v): v is number => v != null && Number.isFinite(v) && v > 0)

  return {
    classifierVersion: CLASSIFIER_VERSION,
    calculationVersion: CALCULATION_VERSION,
    ...(options.horizonMonths !== undefined ? { horizonMonths: options.horizonMonths } : {}),
    totalPriors: evaluated.length,
    eligiblePriceCount: priceEligible.length,
    eligibleSurpriseCount: surpriseEligible.length,
    eligibleExcursionCount: excursionEligible.length,
    completeOverlayCount: completeOverlayPeers.length,
    excludedCount: evaluated.length - priceEligible.length,
    overlapCount,
    dateRange,
    rangeBasis: cohortRangeBasis,
    rangeBasisLabel: describeRangeBasis(cohortRangeBasis),
    medianAbs15mPct: abs15mMoves.length >= SAMPLE_MEDIAN_MIN ? median(abs15mMoves) : null,
    medianFirst5mRangePct:
      first5mRanges.length >= SAMPLE_MEDIAN_MIN ? median(first5mRanges) : null,
    referenceDisplayClose: peerRefPrices.length > 0 ? median(peerRefPrices) : null,
    scenarios,
    pointwiseBand,
    statementPresserStats,
    exclusions,
  }
}

export function computeAbs15mRank(
  currentReturn15mPct: number | null,
  eligiblePriorReturns15mPct: readonly number[],
): MacroRankSummary | null {
  if (currentReturn15mPct == null || !Number.isFinite(currentReturn15mPct)) return null
  if (eligiblePriorReturns15mPct.length < SAMPLE_BAND_AND_RANK_MIN) return null

  const currentAbs = Math.abs(currentReturn15mPct)
  let strictlyLarger = 0
  let ties = 0
  for (const val of eligiblePriorReturns15mPct) {
    const priorAbs = Math.abs(val)
    if (priorAbs > currentAbs) strictlyLarger += 1
    else if (priorAbs === currentAbs) ties += 1
  }
  const rank = 1 + strictlyLarger
  const total = eligiblePriorReturns15mPct.length + 1
  const tieText = ties > 0 ? ` (tied with ${String(ties)} prior)` : ''
  return {
    rank,
    total,
    ties,
    label: `${formatOrdinal(rank)} of ${String(total)} releases by absolute 15m move${tieText}`,
  }
}

const SPARKLINE_KEY_OFFSETS = new Set([-15, -10, -5, 0, 1, 2, 3, 5, 10, 15, 20, 30, 45, 60, 75, 90])

function buildCompactSparklinePoints(
  overlayPoints: readonly { offsetMinutes: number; returnPct: number | null }[],
  maxOffset: 60 | 90,
): { offsetMinutes: number; returnPct: number }[] {
  const valid = overlayPoints.filter(
    (pt): pt is { offsetMinutes: number; returnPct: number } =>
      pt.returnPct !== null && Number.isFinite(pt.returnPct) && pt.offsetMinutes <= maxOffset,
  )
  if (valid.length === 0) return []
  const lastOffset = valid[valid.length - 1].offsetMinutes
  return valid
    .filter(
      (pt) =>
        SPARKLINE_KEY_OFFSETS.has(pt.offsetMinutes) ||
        pt.offsetMinutes === lastOffset ||
        pt.offsetMinutes % 3 === 0,
    )
    .map((pt) => ({
      offsetMinutes: pt.offsetMinutes,
      returnPct: Math.round(pt.returnPct * 10_000) / 10_000,
    }))
}

const DISCOVERY_MONTH_NAMES = [
  'January',
  'February',
  'March',
  'April',
  'May',
  'June',
  'July',
  'August',
  'September',
  'October',
  'November',
  'December',
] as const

function discoverySubject(catalystKey: MacroCatalyst['key'], shortTitle: string): string {
  switch (catalystKey) {
    case 'fomc':
      return 'The Fed'
    case 'ecb':
      return 'The ECB'
    case 'boj':
      return 'The BoJ'
    case 'nfp':
      return 'US payrolls'
    case 'cpi':
      return 'US CPI'
    case 'ppi':
      return 'US PPI'
    default:
      return shortTitle
  }
}

function formatDiscoveryDateLabel(iso: string): string {
  const d = new Date(iso)
  if (Number.isNaN(d.getTime())) return iso.slice(0, 10)
  return `${DISCOVERY_MONTH_NAMES[d.getUTCMonth()]} ${String(d.getUTCDate())}`
}

function buildDiscoveryHeadline(
  catalyst: MacroCatalyst,
  surprise: MacroSurpriseClassification,
  r15m: number,
  r60m: number | null,
): string {
  const subject = discoverySubject(catalyst.key, catalyst.shortTitle)
  const actual = surprise.formattedActual
  const cons = surprise.formattedConsensus
  const isInflation = catalyst.key === 'cpi' || catalyst.key === 'ppi' || catalyst.key === 'pce'
  const isCentralBank = catalyst.category === 'central_bank'

  let lead = ''
  if (surprise.direction === 'zero') {
    lead = `${subject} met expectations.`
  } else if (surprise.direction === 'positive') {
    const pair = actual && cons ? ` (${actual} vs ${cons})` : ''
    lead = isInflation
      ? `${subject} printed hotter${pair}.`
      : isCentralBank
        ? `${subject} surprised higher${pair}.`
        : `${subject} beat consensus${pair}.`
  } else if (surprise.direction === 'negative') {
    const pair = actual && cons ? ` (${actual} vs ${cons})` : ''
    lead = isInflation
      ? `${subject} printed cooler${pair}.`
      : isCentralBank
        ? `${subject} surprised lower${pair}.`
        : `${subject} missed consensus${pair}.`
  } else if (actual) {
    lead = `${subject} printed ${actual}.`
  }

  const abs15 = Math.abs(r15m)
  const verb = r15m >= 0 ? 'jumped' : 'dropped'
  const mag15 = `${abs15.toFixed(2)}%`
  let reaction: string
  if (r60m !== null && abs15 >= 0.15 && r15m * r60m <= 0) {
    reaction = `The dollar ${verb} ${mag15} and gave it all back within an hour.`
  } else if (r60m !== null && Math.abs(r60m) <= abs15 * 0.55) {
    reaction = `The dollar ${verb} ${mag15}, then faded to ${formatSignedPct(r60m)} within an hour.`
  } else if (r60m !== null && Math.abs(r60m) >= abs15 * 1.25) {
    reaction = `The dollar ${verb} ${mag15} in 15 minutes and extended to ${formatSignedPct(r60m)} within an hour.`
  } else if (r60m !== null) {
    reaction = `The dollar ${verb} ${mag15} in 15 minutes and held ${formatSignedPct(r60m)} at 60m.`
  } else {
    reaction = `The dollar ${verb} ${mag15} in the first 15 minutes.`
  }

  return lead ? `${lead} ${reaction}` : reaction
}

/**
 * Deterministically selects the most compelling verified recent replay for the
 * above-the-fold Hub Discovery Spotlight, prioritizing full givebacks / reversals
 * on in-line or marquee prints, then largest recent verified PLXY moves.
 */
export function selectFeaturedDiscovery(
  evaluatedEvents: readonly PeerEvaluationInput[],
  catalystByKey: ReadonlyMap<MacroCatalyst['key'], MacroCatalyst>,
  asOfIso: string,
): MacroFeaturedDiscovery | null {
  const asOfMs = Date.parse(asOfIso)
  const sixtyDaysMs = 60 * 24 * 3600_000
  const thirtyDaysMs = 30 * 24 * 3600_000

  const eligible = evaluatedEvents.filter((item) => {
    if (item.event.activeWindowRevision === null || !item.event.effectiveAt) return false
    if (!item.metrics?.return15m.complete || item.metrics.return15m.returnPct === null) return false
    if (!evaluatePeerEligibility(item).eligibleForPrice) return false
    return catalystByKey.has(item.event.catalyst)
  })

  if (eligible.length === 0) return null

  const recentPool = eligible.filter((item) => {
    const t = Date.parse(item.event.effectiveAt ?? '')
    return Number.isFinite(t) && Number.isFinite(asOfMs) && asOfMs - t <= sixtyDaysMs
  })
  const pool = recentPool.length > 0 ? recentPool : eligible

  let best: { item: PeerEvaluationInput; score: number; effMs: number } | null = null
  for (const item of pool) {
    const metrics = item.metrics
    if (!metrics) continue
    const r15m = metrics.return15m.returnPct
    if (r15m === null) continue
    const abs15 = Math.abs(r15m)
    const r60m = metrics.return60m.complete ? metrics.return60m.returnPct : null
    const effMs = Date.parse(item.event.effectiveAt ?? '')

    let score = abs15 * 40
    if (r60m !== null && abs15 >= 0.2 && r15m * r60m <= 0) {
      score += 100
      if (item.surprise.direction === 'zero') {
        score += 40
      }
    } else if (metrics.statementPresserReversal?.outcome === 'full_reversal') {
      score += 90
    } else if (r60m !== null && abs15 >= 0.25 && Math.abs(r60m) <= abs15 * 0.45) {
      score += 60
    }
    if (Number.isFinite(effMs) && Number.isFinite(asOfMs) && asOfMs - effMs <= thirtyDaysMs) {
      score += 10
    }

    if (
      !best ||
      score > best.score ||
      (score === best.score && effMs > best.effMs) ||
      (score === best.score && effMs === best.effMs && item.event.slug < best.item.event.slug)
    ) {
      best = { item, score, effMs }
    }
  }

  if (!best) return null
  const winner = best.item
  const metrics = winner.metrics
  const effectiveAt = winner.event.effectiveAt
  const r15m = metrics?.return15m.returnPct ?? null
  const catalyst = catalystByKey.get(winner.event.catalyst)
  if (!metrics || !effectiveAt || r15m === null || !catalyst) return null

  const r1m =
    metrics.points.find((pt) => !pt.provisional && pt.offsetMinutes === 1)?.returnPct ?? null
  const r60m = metrics.return60m.complete ? metrics.return60m.returnPct : null
  const r90m = metrics.return90m?.complete ? metrics.return90m.returnPct : null
  const windowPostMinutes: 60 | 90 = catalyst.windowPostMinutes === 90 ? 90 : 60

  return {
    slug: winner.event.slug,
    catalyst: catalyst.key,
    catalystShortTitle: catalyst.shortTitle,
    effectiveAt,
    dateLabel: formatDiscoveryDateLabel(effectiveAt),
    headline: buildDiscoveryHeadline(catalyst, winner.surprise, r15m, r60m),
    return1mPct: r1m,
    return15mPct: r15m,
    return60mPct: r60m,
    ...(r90m !== null ? { return90mPct: r90m } : {}),
    windowPostMinutes,
    sparklinePoints: buildCompactSparklinePoints(
      metrics.points
        .filter((pt) => !pt.provisional)
        .map((pt) => ({ offsetMinutes: pt.offsetMinutes, returnPct: pt.returnPct })),
      60,
    ),
  }
}

export function buildHubSeriesSummary(
  catalystKey: MacroCatalyst['key'],
  cohort: MacroCohortComparison,
  releases: readonly MacroSeriesReleaseRow[],
  options?: {
    windowPostMinutes?: 60 | 90
    activeHorizonMonths?: MacroCohortHorizonMonths
  },
): MacroHubSeriesSummary {
  const latestWithPrice =
    releases.find((row) => row.eligibleForPrice && row.return15mPct !== null) ?? null
  const windowPostMinutes: 60 | 90 = options?.windowPostMinutes === 90 ? 90 : 60

  return {
    catalyst: catalystKey,
    comparableReleaseCount: cohort.eligiblePriceCount,
    ...(options?.activeHorizonMonths !== undefined
      ? { activeHorizonMonths: options.activeHorizonMonths }
      : {}),
    medianAbs15mPct: cohort.medianAbs15mPct,
    medianFirst5mRangePct: cohort.medianFirst5mRangePct,
    rangeBasis: cohort.rangeBasis,
    rangeBasisLabel: cohort.rangeBasisLabel,
    latestReplay: latestWithPrice
      ? {
          slug: latestWithPrice.slug,
          effectiveAt: latestWithPrice.effectiveAt,
          referencePeriod: latestWithPrice.referencePeriod,
          return15mPct: latestWithPrice.return15mPct,
          return60mPct: latestWithPrice.return60mPct,
          ...(latestWithPrice.return90mPct !== undefined
            ? { return90mPct: latestWithPrice.return90mPct }
            : {}),
          rangeWidthPct: latestWithPrice.first5mRangePct,
          surpriseLabel:
            latestWithPrice.surprise.direction === 'unclassified'
              ? null
              : latestWithPrice.surprise.label,
          windowPostMinutes,
          sparklinePoints: buildCompactSparklinePoints(
            latestWithPrice.overlayPoints,
            windowPostMinutes,
          ),
        }
      : null,
    sparseFallback:
      cohort.medianAbs15mPct === null && latestWithPrice
        ? {
            slug: latestWithPrice.slug,
            effectiveAt: latestWithPrice.effectiveAt,
            return15mPct: latestWithPrice.return15mPct,
            return60mPct: latestWithPrice.return60mPct,
            ...(latestWithPrice.return90mPct !== undefined
              ? { return90mPct: latestWithPrice.return90mPct }
              : {}),
            rangeWidthPct: latestWithPrice.first5mRangePct,
            rangeBasisLabel: describeRangeBasis(latestWithPrice.rangeBasis),
            evidenceLabel: latestWithPrice.evidenceLabel,
          }
        : null,
  }
}
