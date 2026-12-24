import {
  classifySurprise,
  computeAbs15mRank,
  computeIndicativeGrossSensitivityPct,
  computeWindowMetrics,
  formatReferencePeriod,
  formatScaledValue,
  formatSignedPct,
  formatStatementPresserOutcomeLabel,
  formatUnsignedPct,
  INDICATIVE_LEVERAGE_DISCLOSURE,
  parseBigIntStrict,
  PLXY_PRICE_SCALE,
  resolveEventPhase,
} from './math.ts'
import type {
  MacroCatalystKey,
  MacroEventMarker,
  MacroEventPhase,
  MacroEventSnapshot,
  MacroHorizon,
  MacroIndicativeLeverageScale,
  MacroLiveWindowPayload,
  MacroRankSummary,
  MacroScenarioRow,
  MacroSurpriseClassification,
  MacroWindowMetrics,
} from './types.ts'

export const STALE_PRICE_THRESHOLD_SECONDS = 120

export interface MacroEventViewModel {
  slug: string
  catalystKey: MacroCatalystKey
  catalystTitle: string
  catalystShortTitle: string
  referencePeriodLabel: string
  effectiveAt: string | null
  originalScheduledAt: string
  schedulingStatus: MacroEventSnapshot['event']['schedulingStatus']
  scheduleNotice: string | null
  contentRevision: number
  publicationId: string
  asOfIso: string
  phase: MacroEventPhase
  isLiveWindow: boolean
  isPriceStale: boolean
  newestBucketStartSec: number | null
  finalizedThroughSec: number | null
  awaitingOfficialResult: boolean
  finalizingPrices: boolean
  previousText: string | null
  consensusText: string | null
  firstActualText: string | null
  surprise: MacroSurpriseClassification
  metrics: MacroWindowMetrics | null
  rank15m: MacroRankSummary | null
  scenarios: MacroScenarioRow[]
  matchedScenario: MacroScenarioRow | null
  evidenceLabel: string
  evidenceDisclosure: string | null
  canExportMatrix: boolean
  canExportRecap15m: boolean
  canExportRecap60m: boolean
  canExportRecap90m?: boolean
  markers?: MacroEventMarker[]
  exportDisabledReason: string | null
  canonicalPath: string
}

export interface BuildEventViewModelOptions {
  snapshot: MacroEventSnapshot
  liveWindow?: MacroLiveWindowPayload | null
  nowMs: number
  exportsEnabled?: boolean
}

/**
 * Single immutable view-model builder shared by MacroEventPage, ShareCardModal,
 * `npm run macro:card`, and Worker OG rendering so every number matches across surfaces.
 */
export function buildMacroEventViewModel(options: BuildEventViewModelOptions): MacroEventViewModel {
  const { snapshot, liveWindow, nowMs } = options
  const exportsEnabled = options.exportsEnabled ?? true
  const { event, catalyst } = snapshot
  const windowPostMinutes: 60 | 90 = catalyst.windowPostMinutes === 90 ? 90 : 60
  const phase = resolveEventPhase(event, nowMs, windowPostMinutes)
  const isLiveWindow = phase === 'live_waiting' || phase === 'live_reaction'

  const effectiveMs = event.effectiveAt ? Date.parse(event.effectiveAt) : Number.NaN
  const nowSec = Math.floor(nowMs / 1000)

  // Prefer archived metrics when frozen, else compute from live window
  let metrics: MacroWindowMetrics | null = snapshot.archivedMetrics
  let newestBucketStartSec: number | null = null
  let finalizedThroughSec: number | null = snapshot.archivedWindow?.finalizedThrough ?? null
  let asOfIso = snapshot.asOf

  if (!metrics && liveWindow) {
    metrics = computeWindowMetrics({
      effectiveAt: liveWindow.effectiveAt,
      displayPriceCap: liveWindow.displayPriceCap,
      sourceType: liveWindow.sourceType,
      finalizedCandles: liveWindow.finalizedMinutes,
      currentMinute: liveWindow.currentMinute,
      asOfIso: liveWindow.asOf,
      windowPostMinutes,
      supportsStatementPresserReversal: catalyst.supportsStatementPresserReversal ?? false,
      mode: liveWindow.mode ?? (liveWindow.effectiveAt === null ? 'raw_plxy' : 'relative'),
      windowStart: liveWindow.windowStart ?? null,
      windowEnd: liveWindow.windowEnd ?? null,
    })
    asOfIso = liveWindow.asOf
    finalizedThroughSec = liveWindow.finalizedThrough
    const lastFinalized = liveWindow.finalizedMinutes.at(-1)?.timestamp ?? null
    const currentTs = liveWindow.currentMinute?.timestamp ?? null
    newestBucketStartSec =
      currentTs != null && (lastFinalized == null || currentTs > lastFinalized)
        ? currentTs
        : lastFinalized
  } else if (snapshot.archivedWindow) {
    newestBucketStartSec = snapshot.archivedWindow.candles.at(-1)?.timestamp ?? null
  }

  // "Price delayed" when newest valid bucket start is > 120s behind server clock during live tracking
  const serverClockSec =
    liveWindow?.asOf && Number.isFinite(Date.parse(liveWindow.asOf))
      ? Math.floor(Date.parse(liveWindow.asOf) / 1000)
      : nowSec
  const isPriceStale =
    isLiveWindow &&
    event.liveEnabled &&
    newestBucketStartSec !== null &&
    serverClockSec - newestBucketStartSec > STALE_PRICE_THRESHOLD_SECONDS

  const surprise = classifySurprise(event, catalyst)
  const matchedScenario =
    surprise.direction !== 'unclassified'
      ? (snapshot.cohort.scenarios.find((row) => row.direction === surprise.direction) ?? null)
      : null

  const eligiblePriorReturns = snapshot.peers.flatMap((p) =>
    p.eligibleForPrice && p.return15mPct !== null ? [p.return15mPct] : [],
  )

  const rank15m =
    metrics?.return15m.eligibleForAggregate
      ? computeAbs15mRank(metrics.return15m.returnPct, eligiblePriorReturns)
      : snapshot.rank15m

  const postRelease =
    Number.isFinite(effectiveMs) &&
    event.schedulingStatus !== 'delayed' &&
    event.schedulingStatus !== 'cancelled' &&
    nowMs >= effectiveMs

  const awaitingOfficialResult = postRelease && event.values.firstActual === null
  const finalizingPrices =
    postRelease &&
    (!metrics ||
      (nowMs >= effectiveMs + 15 * 60_000 && !metrics.return15m.complete) ||
      (nowMs >= effectiveMs + 60 * 60_000 && !metrics.return60m.complete))

  const previousText = formatScaledValue(event.values.previousAsKnown?.scaledInt, catalyst)
  const consensusText = formatScaledValue(event.values.consensus?.scaledInt, catalyst)
  const firstActualText = formatScaledValue(event.values.firstActual?.scaledInt, catalyst)

  let exportDisabledReason: string | null = null
  if (!exportsEnabled) {
    exportDisabledReason = 'Social card exports are temporarily disabled.'
  } else if (isPriceStale) {
    exportDisabledReason = 'Price feed is delayed — export disabled until fresh finalized candles arrive.'
  } else if (event.schedulingStatus === 'delayed' || event.schedulingStatus === 'cancelled') {
    exportDisabledReason = 'Event schedule is suspended — share the canonical status link instead.'
  }

  const canExportMatrix =
    exportDisabledReason === null &&
    phase === 'upcoming' &&
    event.values.consensus !== null

  const canExportRecap15m =
    exportDisabledReason === null &&
    metrics !== null &&
    metrics.return15m.complete &&
    metrics.return15m.returnPct !== null

  const canExportRecap60m =
    exportDisabledReason === null &&
    metrics !== null &&
    metrics.return60m.complete &&
    metrics.return60m.returnPct !== null

  const canExportRecap90m =
    exportDisabledReason === null &&
    metrics?.return90m?.complete === true &&
    metrics.return90m.returnPct !== null

  const markers: MacroEventMarker[] =
    event.markers && event.markers.length > 0
      ? event.markers
      : catalyst.supportsStatementPresserReversal
        ? [{ offsetMinutes: 30, atIso: '', kind: 'press_conference', label: 'Presser (+30m)' }]
        : []

  return {
    slug: event.slug,
    catalystKey: catalyst.key,
    catalystTitle: catalyst.title,
    catalystShortTitle: catalyst.shortTitle,
    referencePeriodLabel: formatReferencePeriod(event.referencePeriod),
    effectiveAt: event.effectiveAt,
    originalScheduledAt: event.originalScheduledAt,
    schedulingStatus: event.schedulingStatus,
    scheduleNotice: event.scheduleNotice,
    contentRevision: event.contentRevision,
    publicationId: liveWindow?.publicationId ?? snapshot.publicationId,
    asOfIso,
    phase,
    isLiveWindow,
    isPriceStale,
    newestBucketStartSec,
    finalizedThroughSec,
    awaitingOfficialResult,
    finalizingPrices,
    previousText,
    consensusText,
    firstActualText,
    surprise,
    metrics,
    rank15m,
    scenarios: snapshot.cohort.scenarios,
    matchedScenario,
    evidenceLabel: metrics?.evidenceLabel ?? snapshot.cohort.rangeBasisLabel,
    evidenceDisclosure: metrics?.evidenceDisclosure ?? null,
    canExportMatrix,
    canExportRecap15m,
    canExportRecap60m,
    canExportRecap90m,
    markers,
    exportDisabledReason,
    canonicalPath: `/macro/${event.slug}`,
  }
}

export interface MacroMatrixCardPayload {
  kind: 'macro_matrix'
  slug: string
  catalystKey: MacroCatalystKey
  catalystTitle: string
  referencePeriodLabel: string
  effectiveAt: string | null
  contentRevision: number
  networkName: string
  consensusText: string | null
  previousText: string | null
  scheduleOnly: boolean
  scenarios: {
    direction: 'positive' | 'zero' | 'negative'
    label: string
    matchingCount: number
    summaryText: string
    moveText: string
    smallSample: boolean
  }[]
  leverageStrip: {
    leverage: 50 | 150 | 333
    grossMoveText: string
  }[]
  adverseExcursionText: string
  leverageDisclosure: string
  evidenceLabel: string
  asOfIso: string
  canonicalUrl: string
}

export interface MacroRecapCardPayload {
  kind: 'macro_recap'
  slug: string
  catalystKey: MacroCatalystKey
  catalystTitle: string
  referencePeriodLabel: string
  effectiveAt: string | null
  contentRevision: number
  horizon: MacroHorizon
  priceOnly: boolean
  networkName: string
  firstActualText: string | null
  consensusText: string | null
  surpriseLabel: string | null
  surpriseDirection: MacroSurpriseClassification['direction']
  returnPct: number
  returnText: string
  secondaryHorizonLabel: string | null
  rankLabel: string | null
  earlyMovementFact: string
  reversalOutcomeLabel?: string | null
  reversalFact?: string | null
  markers?: { offsetMinutes: number; label: string }[]
  leverageScale: MacroIndicativeLeverageScale
  chartPoints: { offsetMinutes: number; returnPct: number | null }[]
  evidenceLabel: string
  asOfIso: string
  canonicalUrl: string
}

export function buildMacroMatrixCardPayload(
  vm: MacroEventViewModel,
  snapshot: MacroEventSnapshot,
  networkName: string,
  pageOrigin: string,
): MacroMatrixCardPayload {
  const hasMatches = vm.scenarios.some((row) => row.eligibleReturnCount > 0)
  const cohortMedianAbs = snapshot.cohort.medianAbs15mPct
  const cohortMedianRange = snapshot.cohort.medianFirst5mRangePct

  const cohortRefD0 = snapshot.cohort.referenceDisplayClose
  const capBig = parseBigIntStrict(snapshot.archivedWindow?.displayPriceCap ?? '200000000')
  const displayCap = capBig != null && capBig > 0n ? Number(capBig) / PLXY_PRICE_SCALE : 2

  const leverageStrip = ([50, 150, 333] as const).map((leverage) => {
    const gross = computeIndicativeGrossSensitivityPct(cohortMedianAbs, leverage, cohortRefD0, displayCap)
    return {
      leverage,
      grossMoveText: gross != null ? `${gross.toFixed(1)}%` : '—',
    }
  })

  return {
    kind: 'macro_matrix',
    slug: vm.slug,
    catalystKey: vm.catalystKey,
    catalystTitle: vm.catalystTitle,
    referencePeriodLabel: vm.referencePeriodLabel,
    effectiveAt: vm.effectiveAt,
    contentRevision: vm.contentRevision,
    networkName,
    consensusText: vm.consensusText,
    previousText: vm.previousText,
    scheduleOnly: !hasMatches,
    scenarios: vm.scenarios.map((row) => {
      let moveText = '—'
      if (row.eligibleReturnCount === 0) {
        moveText = 'No matching history'
      } else if (row.smallSample) {
        moveText = row.individual15mReturns
          .slice(0, 3)
          .map((r) => formatSignedPct(r.return15mPct))
          .join(', ')
      } else if (row.median15mPct !== null) {
        moveText = `${formatSignedPct(row.median15mPct)} med`
      }
      return {
        direction: row.direction,
        label: row.label,
        matchingCount: row.eligibleReturnCount,
        summaryText: row.summaryText,
        moveText,
        smallSample: row.smallSample,
      }
    }),
    leverageStrip,
    adverseExcursionText:
      cohortMedianRange != null
        ? `${formatUnsignedPct(cohortMedianRange)} med 5m range (${snapshot.cohort.rangeBasisLabel})`
        : `5m range: ${snapshot.cohort.rangeBasisLabel}`,
    leverageDisclosure: INDICATIVE_LEVERAGE_DISCLOSURE,
    evidenceLabel:
      snapshot.cohort.eligiblePriceCount > 0
        ? `${String(snapshot.cohort.eligiblePriceCount)} prior print${snapshot.cohort.eligiblePriceCount === 1 ? '' : 's'} · ${snapshot.cohort.rangeBasisLabel}`
        : 'Schedule preview · history pending',
    asOfIso: vm.asOfIso,
    canonicalUrl: `${pageOrigin}${vm.canonicalPath}`,
  }
}

export function buildMacroRecapCardPayload(
  vm: MacroEventViewModel,
  horizon: MacroHorizon,
  networkName: string,
  pageOrigin: string,
  options?: { forcePriceOnly?: boolean },
): MacroRecapCardPayload | null {
  const metrics = vm.metrics
  if (!metrics) return null
  const horizonMetrics =
    horizon === '15m'
      ? metrics.return15m
      : horizon === '90m'
        ? (metrics.return90m ?? null)
        : metrics.return60m
  if (!horizonMetrics?.complete || horizonMetrics.returnPct === null) return null

  const maxOffset = horizon === '15m' ? 15 : horizon === '90m' ? 90 : 60
  const chartPoints = metrics.points
    .filter((pt) => !pt.provisional && pt.offsetMinutes >= -15 && pt.offsetMinutes <= maxOffset)
    .map((pt) => ({ offsetMinutes: pt.offsetMinutes, returnPct: pt.returnPct }))

  const leverageScale =
    horizon === '15m'
      ? metrics.leverage15m
      : horizon === '90m'
        ? (metrics.leverage90m ?? metrics.leverage60m)
        : metrics.leverage60m

  const priceOnly = options?.forcePriceOnly === true || vm.firstActualText === null
  const earlyMovementFact =
    metrics.earlyExcursion.complete && metrics.earlyExcursion.rangeWidthPct !== null
      ? `First 5m range ${formatUnsignedPct(metrics.earlyExcursion.rangeWidthPct)} (Long adverse ${formatUnsignedPct(metrics.earlyExcursion.downsideLongUsdPct)} / Short adverse ${formatUnsignedPct(metrics.earlyExcursion.upsideShortUsdPct)} · ${metrics.earlyExcursion.basisLabel})`
      : 'First 5m excursion unavailable'

  const secondaryHorizonLabel =
    (horizon === '60m' || horizon === '90m') && metrics.return15m.returnPct !== null
      ? `+15m ${formatSignedPct(metrics.return15m.returnPct)}`
      : horizon === '15m' && metrics.return90m?.complete && metrics.return90m.returnPct !== null
        ? `+90m ${formatSignedPct(metrics.return90m.returnPct)}`
        : horizon === '15m' && metrics.return60m.complete && metrics.return60m.returnPct !== null
          ? `+60m ${formatSignedPct(metrics.return60m.returnPct)}`
          : null

  const rev = metrics.statementPresserReversal ?? null
  const includeReversal =
    horizon === '90m' &&
    rev !== null &&
    rev.outcome !== 'insufficient_data' &&
    rev.statementReturn15mPct !== null &&
    rev.presserReturnPct !== null
  const reversalOutcomeLabel = includeReversal
    ? formatStatementPresserOutcomeLabel(rev.outcome)
    : null
  const reversalFact = includeReversal
    ? `Statement +15m ${formatSignedPct(rev.statementReturn15mPct)} · Presser (+30m→+90m) ${formatSignedPct(rev.presserReturnPct)} · ${reversalOutcomeLabel ?? ''}`
    : null
  const cardMarkers = (vm.markers ?? [])
    .filter((m) => m.offsetMinutes > -15 && m.offsetMinutes <= maxOffset && m.offsetMinutes !== 0)
    .map((m) => ({ offsetMinutes: m.offsetMinutes, label: m.label }))

  return {
    kind: 'macro_recap',
    slug: vm.slug,
    catalystKey: vm.catalystKey,
    catalystTitle: vm.catalystTitle,
    referencePeriodLabel: vm.referencePeriodLabel,
    effectiveAt: vm.effectiveAt,
    contentRevision: vm.contentRevision,
    horizon,
    priceOnly,
    networkName,
    firstActualText: vm.firstActualText,
    consensusText: vm.consensusText,
    surpriseLabel: priceOnly || vm.surprise.direction === 'unclassified' ? null : vm.surprise.label,
    surpriseDirection: priceOnly ? 'unclassified' : vm.surprise.direction,
    returnPct: horizonMetrics.returnPct,
    returnText: formatSignedPct(horizonMetrics.returnPct),
    secondaryHorizonLabel,
    rankLabel: vm.rank15m?.label ?? null,
    earlyMovementFact,
    ...(reversalOutcomeLabel ? { reversalOutcomeLabel } : {}),
    ...(reversalFact ? { reversalFact } : {}),
    ...(cardMarkers.length > 0 ? { markers: cardMarkers } : {}),
    leverageScale,
    chartPoints,
    evidenceLabel: metrics.evidenceLabel,
    asOfIso: vm.asOfIso,
    canonicalUrl: `${pageOrigin}${vm.canonicalPath}`,
  }
}
