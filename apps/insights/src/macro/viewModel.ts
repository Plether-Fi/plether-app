import {
  classifySurprise,
  computeAbs15mRank,
  computeWindowMetrics,
  formatReferencePeriod,
  formatScaledValue,
  formatStatementPresserOutcomeLabel,
  resolveEventPhase,
  SAMPLE_MEDIAN_MIN,
} from './math.ts'
import { macroCardReturnText } from './macroCardSvg.js'
import type { GdpEstimate, JointRelease } from './bea.ts'
import type { MacroCardStory } from './shareStories.ts'
import type {
  MacroCatalystKey,
  MacroEventMarker,
  MacroEventPhase,
  MacroEventSnapshot,
  MacroHorizon,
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
  exportDisabledReason: 'disabled' | 'stale' | 'suspended' | null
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

  let exportDisabledReason: MacroEventViewModel['exportDisabledReason'] = null
  if (!exportsEnabled) {
    exportDisabledReason = 'disabled'
  } else if (isPriceStale) {
    exportDisabledReason = 'stale'
  } else if (event.schedulingStatus === 'delayed' || event.schedulingStatus === 'cancelled') {
    exportDisabledReason = 'suspended'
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

interface ReleaseCard {
  story?: MacroCardStory
  facts?: {
    at: string
    referencePeriod: string
    companion?: JointRelease
    gdpEstimate?: GdpEstimate
    otherOverlap?: boolean
    actual?: number
    forecast?: number
    delta: number | null
    direction: MacroSurpriseClassification['direction']
  }
  slug: string
  catalystKey: MacroCatalystKey
  catalystTitle: string
  referencePeriodLabel: string
  effectiveAt: string | null
  contentRevision: number
  networkName: string
  asOfIso: string
  canonicalUrl: string
}

// Keep the published matrix variant name for existing CLI and export links.
// The card itself describes one historical magnitude, never a forecast.
export interface MacroMatrixCardPayload extends ReleaseCard {
  kind: 'macro_matrix'
  scheduleOnly: boolean
  reactionUnavailable?: boolean
  medianAbs15mPct: number | null
  eligiblePriceCount: number
  sessionWindow: MacroEventSnapshot['event']['sessionWindow']
  schedulingStatus: MacroEventViewModel['schedulingStatus']
}

export interface MacroRecapCardPayload extends ReleaseCard {
  kind: 'macro_recap'
  horizon: MacroHorizon
  priceOnly: boolean
  returnPct: number
  returnText: string
  // Retained for the publisher's verification of the frozen release.
  firstActualText: string | null
  reversalOutcomeLabel?: string
}

function releaseCard(vm: MacroEventViewModel, networkName: string, pageOrigin: string): ReleaseCard {
  return {
    slug: vm.slug,
    catalystKey: vm.catalystKey,
    catalystTitle: vm.catalystTitle,
    referencePeriodLabel: vm.referencePeriodLabel,
    effectiveAt: vm.effectiveAt,
    contentRevision: vm.contentRevision,
    networkName,
    asOfIso: vm.asOfIso,
    canonicalUrl: pageOrigin + vm.canonicalPath,
  }
}

export function buildMacroMatrixCardPayload(
  vm: MacroEventViewModel,
  snapshot: MacroEventSnapshot,
  networkName: string,
  pageOrigin: string,
): MacroMatrixCardPayload {
  const { eligiblePriceCount, medianAbs15mPct } = snapshot.cohort
  const usable = eligiblePriceCount >= SAMPLE_MEDIAN_MIN && medianAbs15mPct != null && Number.isFinite(medianAbs15mPct)
  return {
    ...releaseCard(vm, networkName, pageOrigin),
    kind: 'macro_matrix',
    scheduleOnly: !usable,
    medianAbs15mPct: usable ? medianAbs15mPct : null,
    eligiblePriceCount,
    sessionWindow: snapshot.event.sessionWindow,
    schedulingStatus: vm.schedulingStatus,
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
  const checkpoint = horizon === '15m' ? metrics.return15m : horizon === '90m' ? metrics.return90m : metrics.return60m
  if (!checkpoint?.complete || checkpoint.returnPct === null || !Number.isFinite(checkpoint.returnPct)) return null

  const rev = metrics.statementPresserReversal
  const reversal = horizon === '90m' && rev && rev.outcome !== 'insufficient_data' &&
    rev.statementReturn15mPct != null && rev.presserReturnPct != null
  const { returnPct } = checkpoint
  return {
    ...releaseCard(vm, networkName, pageOrigin),
    kind: 'macro_recap',
    horizon,
    priceOnly: options?.forcePriceOnly === true || vm.firstActualText === null,
    firstActualText: vm.firstActualText,
    returnPct,
    returnText: macroCardReturnText(returnPct),
    ...(reversal ? { reversalOutcomeLabel: formatStatementPresserOutcomeLabel(rev.outcome) } : {}),
  }
}
