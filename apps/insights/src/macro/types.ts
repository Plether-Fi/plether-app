export type MacroCatalystKey = 'nfp' | 'cpi' | 'ppi' | 'pce' | 'gdp' | 'fomc' | 'ecb' | 'boj'
export type MacroCurrency = 'USD' | 'EUR' | 'JPY'
export type MacroCatalystCategory = 'data_release' | 'central_bank'
export type MacroImportance = 'tier1' | 'tier2'
export type MacroValueDisplayMode = 'signed_change' | 'rate_pct_from_bps'
export type MacroExpectationMethod = 'economist_survey' | 'cme_fedwatch' | 'ois_modal'
export type MacroTimingPrecision = 'confirmed_minute' | 'tentative' | 'day_only'
export type MacroPolicyAction = 'hike' | 'hold' | 'cut'
export type MacroWindowPart = 'decision' | 'press_conference'
export type MacroWindowMode = 'relative' | 'raw_plxy'
export type MacroNetworkTarget = 'mainnet' | 'sepolia'
export type MacroEventNetworkScope = MacroNetworkTarget | 'all'

export type MacroSchedulingStatus =
  | 'scheduled'
  | 'released'
  | 'delayed'
  | 'rescheduled'
  | 'cancelled'

export type MacroSurpriseDirection = 'positive' | 'zero' | 'negative' | 'unclassified'
export type MacroBucketQuality = 'observed' | 'legacy_sampled' | 'mixed'
export type MacroWindowSourceType = 'published_candles' | 'pyth_reconstructed'
export type MacroRangeBasis = 'observed_ohlc' | 'sampled_closes' | 'reconstructed_closes' | 'unavailable'
export type MacroEventPhase = 'upcoming' | 'live_waiting' | 'live_reaction' | 'recap'
export type MacroHorizon = '15m' | '60m' | '90m'
export type MacroCohortHorizonKey = '12m' | '24m' | '36m'
export type MacroCohortHorizonMonths = 12 | 24 | 36
export type MacroEventMarkerKind = 'press_conference' | 'statement' | 'overlap'
export type MacroStatementPresserOutcome =
  | 'full_reversal'
  | 'fade'
  | 'continuation'
  | 'pre_presser_reversal'
  | 'flat_statement'
  | 'flat_presser'
  | 'insufficient_data'

export interface MacroSourceLink {
  label: string
  url: string
}

export interface MacroCatalystBrief {
  whatItMeasures: string
  whyItMovesUsd: string
  whipsawLead?: string
  whipsawDrivers: string
  companionReleases: string[]
}

export interface MacroCatalyst {
  key: MacroCatalystKey
  title: string
  shortTitle: string
  currency: MacroCurrency
  category?: MacroCatalystCategory
  importance?: MacroImportance
  valueDisplayMode?: MacroValueDisplayMode
  windowPostMinutes?: 60 | 90
  secondaryHorizon?: '60m' | '90m'
  defaultCohortMonths?: MacroCohortHorizonMonths
  expectationMethod?: MacroExpectationMethod
  supportsStatementPresserReversal?: boolean
  reporter: string
  seriesDefinition: string
  reportingUnit: string
  unitShort: string
  decimalScale: number
  comparisonRuleVersion: string
  officialScheduleUrl: string
  archiveUrl: string
  surpriseLabels: {
    positive: string
    zero: string
    negative: string
  }
  consensusPolicy: string
  eventBrief?: MacroCatalystBrief
}

export interface MacroCatalystsCatalog {
  schemaVersion: 1
  reservedSlugs: string[]
  catalysts: MacroCatalyst[]
}

export interface MacroReleaseValue {
  scaledInt: number
  sourceLabel: string
  sourceUrl: string
  publishedAt: string | null
  capturedAt: string
}

export interface MacroConsensusValue extends MacroReleaseValue {
  pollDefinition: string
  vintageAt: string
  lockedAt: string | null
  expectationMethod?: MacroExpectationMethod
}

export interface MacroActualValue extends MacroReleaseValue {
  verifiedAt: string
  correctionReason?: string | null
}

export interface MacroEconomicRevision {
  scaledInt: number
  revisedAt: string
  note: string
  sourceLabel: string
  sourceUrl: string
}

export interface MacroEditorialCorrection {
  revision: number
  previousRevision: number
  correctedAt: string
  reason: string
  summary: string
  previousActualScaledInt?: number | null
  correctedActualScaledInt?: number | null
}

export interface MacroSecondaryContextItem {
  label: string
  value: string
  sourceLabel: string
  sourceUrl: string
}

export interface MacroEventValues {
  report?: import('./report').ReleaseReport
  previousAsKnown: MacroReleaseValue | null
  consensus: MacroConsensusValue | null
  firstActual: MacroActualValue | null
  revisions: MacroEconomicRevision[]
  corrections: MacroEditorialCorrection[]
  secondaryContext: MacroSecondaryContextItem[]
}

export interface MacroScheduleChange {
  changedAt: string
  previousEffectiveAt: string | null
  newEffectiveAt: string | null
  status: MacroSchedulingStatus
  reason: string
  sourceUrl: string
}

export interface MacroSessionWindow {
  startAt: string
  endAt: string
  label: string
  // Retain the original Tokyo session when promoting a verified decision.
  archiveRevision?: number
}

export interface MacroPressConferenceWindow {
  scheduledAt: string
  startAt: string
  endAt: string
  label: string
}

export interface MacroEventMarker {
  offsetMinutes: number
  atIso: string
  kind: MacroEventMarkerKind
  label: string
}

export interface MacroFrozenPeerRef {
  slug: string
  contentRevision: number
  windowRevision: number | null
  eligibleForPrice: boolean
  eligibleForSurprise: boolean
  eligibleForExcursion: boolean
  exclusionReasons: string[]
}

export interface MacroFrozenComparisonSet {
  classifierVersion: string
  calculationVersion: string
  consensusCutoffAt: string | null
  peers: MacroFrozenPeerRef[]
}

export interface MacroEventRecord {
  gdpEstimate?: import('./bea').GdpEstimate
  sharedWindowSlug?: string
  slug: string
  catalyst: MacroCatalystKey
  referencePeriod: string
  originalScheduledAt: string
  effectiveAt: string | null
  timingPrecision?: MacroTimingPrecision
  sessionWindow?: MacroSessionWindow | null
  pressConferenceWindow?: MacroPressConferenceWindow | null
  activePressConferenceWindowRevision?: number | null
  projectionsScheduled?: boolean
  markers?: MacroEventMarker[]
  policyAction?: MacroPolicyAction | null
  schedulingStatus: MacroSchedulingStatus
  scheduleNotice: string | null
  scheduleHistory: MacroScheduleChange[]
  scheduleSource: MacroSourceLink
  checkedAt: string
  contentRevision: number
  supersededRevision: number | null
  published: boolean
  network: MacroEventNetworkScope
  liveEnabled: boolean
  overlappingReleases: string[]
  values: MacroEventValues
  // Keep the original period, time and headline inputs for corrected frozen peers.
  priorPrints?: {
    contentRevision: number
    referencePeriod?: string
    policyAction?: MacroPolicyAction | null
    effectiveAt: string | null
    overlappingReleases: string[]
    values: Pick<MacroEventValues, 'firstActual' | 'previousAsKnown' | 'consensus'>
  }[]
  activeWindowRevision: number | null
  frozenComparisonSet: MacroFrozenComparisonSet | null
}

export interface MacroExpectedBasket {
  seriesId: string
  configurationHash: string
  displayPriceCap: string
}

export interface MacroFeatureFlags {
  enabled: boolean
  liveEnabled: boolean
  exportsEnabled: boolean
}

export interface MacroEventsCatalog {
  schemaVersion: 1
  publicationId: string
  manifestRevision?: number
  asOf: string
  network: MacroNetworkTarget
  features: MacroFeatureFlags
  expectedBasket: MacroExpectedBasket
  cpiIndexes?: import('./report').CpiIndexes
  fomcBaseline?: import('./fomc').FomcPrior
  ecbBaseline?: import('./ecb').EcbPrior
  bojBaseline?: import('./boj').BojPrior
  events: MacroEventRecord[]
}

export interface MacroMinuteCandle {
  timestamp: number
  offsetMinutes: number
  rawOpenPrice: string
  rawHighPrice: string
  rawLowPrice: string
  rawClosePrice: string
  sampleCount: number
  quality: MacroBucketQuality
  revision: number
  priceComplete: boolean
  volumeComplete: boolean
  tradeCount: number | null
}

export interface MacroWindowFile {
  slug: string
  revision: number
  windowPart?: MacroWindowPart
  effectiveAt: string | null
  windowStart: number
  windowEnd: number
  intervalSeconds: 60
  chainId: number
  seriesId: string
  configurationHash: string
  displayPriceCap: string
  sourceType: MacroWindowSourceType
  datasetGeneration: number | null
  coverageStart: number | null
  coverageEnd: number | null
  finalizedThrough: number | null
  collectedAt: string
  inputCursors: number[]
  inputDigest: string
  calculationVersion: string
  candles: MacroMinuteCandle[]
  missingOffsets: number[]
}

export interface MacroDisplayPoint {
  offsetMinutes: number
  timestamp: number
  endTimestamp: number
  utcEndIso: string
  displayOpen: number
  displayHigh: number
  displayLow: number
  displayClose: number
  returnPct: number | null
  quality: MacroBucketQuality
  sampleCount: number
  priceComplete: boolean
  provisional: boolean
}

export interface MacroHorizonReturn {
  horizon: MacroHorizon
  returnPct: number | null
  endDisplayClose: number | null
  complete: boolean
  hasInteriorGap: boolean
  missingOffsets: number[]
  eligibleForAggregate: boolean
}

export interface MacroEarlyExcursion {
  basis: MacroRangeBasis
  basisLabel: string
  complete: boolean
  downsideLongUsdPct: number | null
  upsideShortUsdPct: number | null
  rangeWidthPct: number | null
  missingOffsets: number[]
}

export interface MacroIndicativeLeverageTier {
  leverage: 50 | 150 | 333
  indicativeGrossMovePct: number | null
}

export interface MacroIndicativeLeverageScale {
  horizon: MacroHorizon
  favorableDirection: 'long_usd' | 'short_usd' | 'flat' | 'unavailable'
  returnPct: number | null
  referenceDisplayClose: number | null
  notionalScaleFactor: number | null
  adverseExcursionPct: number | null
  adverseExcursionLabel: string
  excursionBasis: MacroRangeBasis
  tiers: MacroIndicativeLeverageTier[]
  disclosure: string
}

export interface MacroStatementPresserReversal {
  noiseFloorPct: number
  statementReturn15mPct: number | null
  prePresserDriftPct: number | null
  presserReturnPct: number | null
  totalReturn90mPct: number | null
  outcome: MacroStatementPresserOutcome
  complete: boolean
  hasInteriorGap: boolean
  eligibleForAggregate: boolean
  summaryText: string | null
}

export interface MacroStatementPresserStats {
  noiseFloorPct: number
  eligibleCount: number
  directionalStatementCount: number
  fullReversalCount: number
  fadeCount: number
  continuationCount: number
  prePresserReversalCount: number
  flatStatementCount: number
  flatPresserCount: number
  fullReversalPct: number | null
  anyOppositePresserPct: number | null
  smallSample: boolean
}

export interface MacroWindowMetrics {
  calculationVersion: string
  mode?: MacroWindowMode
  windowPostMinutes?: 60 | 90
  referenceDisplayClose: number | null
  referenceValid: boolean
  sourceType: MacroWindowSourceType
  aggregateQuality: MacroBucketQuality | 'unavailable'
  evidenceLabel: string
  evidenceDisclosure: string | null
  fullOverlayComplete: boolean
  missingOffsets: number[]
  points: MacroDisplayPoint[]
  return15m: MacroHorizonReturn
  return60m: MacroHorizonReturn
  return90m?: MacroHorizonReturn | null
  earlyExcursion: MacroEarlyExcursion
  earlyExcursionCloses: MacroEarlyExcursion
  leverage15m: MacroIndicativeLeverageScale
  leverage60m: MacroIndicativeLeverageScale
  leverage90m?: MacroIndicativeLeverageScale | null
  statementPresserReversal?: MacroStatementPresserReversal | null
  tradeCountInHour: number | null
  takeaway: string | null
}

export interface MacroSurpriseClassification {
  direction: MacroSurpriseDirection
  label: string
  deltaScaledInt: number | null
  formattedActual: string | null
  formattedConsensus: string | null
  formattedDelta: string | null
  classifierVersion: string
}

export interface MacroRankSummary {
  rank: number
  total: number
  ties: number
  label: string
}

export interface MacroScenarioRow {
  direction: Exclude<MacroSurpriseDirection, 'unclassified'>
  label: string
  matchingCount: number
  eligibleReturnCount: number
  usdUpCount: number
  usdDownCount: number
  usdFlatCount: number
  summaryText: string
  smallSample: boolean
  median15mPct: number | null
  min15mPct: number | null
  max15mPct: number | null
  individual15mReturns: {
    slug: string
    effectiveAt: string | null
    return15mPct: number
    downsideLongUsdPct: number | null
    upsideShortUsdPct: number | null
  }[]
  excursionBasis: MacroRangeBasis
  excursionBasisLabel: string
  medianDownsideLongPct: number | null
  medianUpsideShortPct: number | null
  peerSlugs: string[]
}

export interface MacroPointwiseBandPoint {
  offsetMinutes: number
  medianPct: number
  p25Pct: number
  p75Pct: number
}

export interface MacroCohortComparison {
  classifierVersion: string
  calculationVersion: string
  horizonMonths?: MacroCohortHorizonMonths
  totalPriors: number
  eligiblePriceCount: number
  eligibleSurpriseCount: number
  eligibleExcursionCount: number
  completeOverlayCount: number
  excludedCount: number
  overlapCount?: number
  dateRange: { start: string; end: string } | null
  rangeBasis: MacroRangeBasis
  rangeBasisLabel: string
  medianAbs15mPct: number | null
  medianFirst5mRangePct: number | null
  referenceDisplayClose: number | null
  scenarios: MacroScenarioRow[]
  pointwiseBand: MacroPointwiseBandPoint[] | null
  statementPresserStats?: MacroStatementPresserStats | null
  exclusions: { slug: string; reasons: string[] }[]
}

export interface MacroHorizonCohortEntry {
  horizonKey: MacroCohortHorizonKey
  months: MacroCohortHorizonMonths
  available: boolean
  eligiblePriceCount: number
  totalInventoriedInHorizon: number
  cohort: MacroCohortComparison
}

// Signed changes in PLXY display units (1e-8), relative to the same start.
// Only the series snapshot needs these. Frozen event peers keep their original shape.
export interface MacroCurrencyMoves {
  start: number
  changes: Partial<Record<string, Record<import('../hedge/reference').IndexCurrency, number>>>
}

export interface MacroSeriesContext {
  report?: import('./report').ReleaseReport
  jobsDay?: import('./report').JobsDay
  cpiAtRelease?: import('./report').CpiAtRelease
  actual: number | null
  forecast: number | null
  details: MacroSecondaryContextItem[]
  currencies?: MacroCurrencyMoves
  session?: {
    currencies?: MacroCurrencyMoves
    firstClose: string
    lastClose: string
    returnPct: number
    rangePct: number
    minutesBetween: number
  }
  conference?: {
    scheduledAt: string
    return60mPct: number
    evidenceLabel: string
    currencies?: MacroCurrencyMoves
  }
}

export interface MacroSeriesReleaseRow {
  companion?: import('./bea').JointRelease
  gdpEstimate?: import('./bea').GdpEstimate
  context?: MacroSeriesContext
  slug: string
  catalyst: MacroCatalystKey
  referencePeriod: string
  effectiveAt: string | null
  originalScheduledAt: string
  timingPrecision?: MacroTimingPrecision
  policyAction?: MacroPolicyAction | null
  schedulingStatus: MacroSchedulingStatus
  contentRevision: number
  activeWindowRevision: number | null
  overlappingReleases: string[]
  autoDetectedOverlaps?: string[]
  previousText: string | null
  consensusText: string | null
  firstActualText: string | null
  surprise: MacroSurpriseClassification
  return15mPct: number | null
  return15mHasGap: boolean
  return60mPct: number | null
  return60mHasGap: boolean
  return90mPct?: number | null
  return90mHasGap?: boolean
  statementPresserReversal?: MacroStatementPresserReversal | null
  first5mRangePct: number | null
  first5mDownsideLongPct: number | null
  first5mUpsideShortPct: number | null
  rangeBasis: MacroRangeBasis
  quality: MacroBucketQuality | 'unavailable'
  evidenceLabel: string
  overlayPoints: { offsetMinutes: number; returnPct: number | null }[]
  fullOverlayComplete: boolean
  eligibleForPrice: boolean
  eligibleForSurprise: boolean
  eligibleForExcursion: boolean
  exclusionReasons: string[]
}

export interface MacroHubSparklinePoint {
  offsetMinutes: number
  returnPct: number
}

export interface MacroHubLatestReplay {
  slug: string
  effectiveAt: string | null
  referencePeriod: string
  return15mPct: number | null
  return60mPct: number | null
  return90mPct?: number | null
  rangeWidthPct: number | null
  surpriseLabel: string | null
  windowPostMinutes: 60 | 90
  sparklinePoints: MacroHubSparklinePoint[]
}

export interface MacroHubSeriesSummary {
  catalyst: MacroCatalystKey
  comparableReleaseCount: number
  activeHorizonMonths?: MacroCohortHorizonMonths
  medianAbs15mPct: number | null
  medianFirst5mRangePct: number | null
  rangeBasis: MacroRangeBasis
  rangeBasisLabel: string
  latestReplay?: MacroHubLatestReplay | null
  sparseFallback: {
    slug: string
    effectiveAt: string | null
    return15mPct: number | null
    return60mPct: number | null
    return90mPct?: number | null
    rangeWidthPct: number | null
    rangeBasisLabel: string
    evidenceLabel: string
  } | null
}

export interface MacroManifestEventSummary {
  companion?: import('./bea').JointRelease
  gdpEstimate?: import('./bea').GdpEstimate
  slug: string
  catalyst: MacroCatalystKey
  referencePeriod: string
  originalScheduledAt: string
  effectiveAt: string | null
  timingPrecision?: MacroTimingPrecision
  windowPostMinutes?: 60 | 90
  sessionWindow?: MacroSessionWindow | null
  pressConferenceWindow?: MacroPressConferenceWindow | null
  activePressConferenceWindowRevision?: number | null
  policyAction?: MacroPolicyAction | null
  schedulingStatus: MacroSchedulingStatus
  scheduleNotice: string | null
  overlappingReleases?: string[]
  contentRevision: number
  activeWindowRevision: number | null
  liveEnabled: boolean
  hasConsensus: boolean
  hasFirstActual: boolean
  surpriseLabel: string | null
  return15mPct: number | null
  return60mPct: number | null
  return90mPct?: number | null
  evidenceLabel: string
  assetPath: string
  ogImagePath: string
  valuesSummary: {
    previousText: string | null
    consensusText: string | null
    firstActualText: string | null
  }
}

export interface MacroCoverageRow {
  slug: string
  catalyst: MacroCatalystKey
  referencePeriod: string
  effectiveAt: string | null
  schedulingStatus: MacroSchedulingStatus
  supportsPrice: boolean
  supportsSurprise: boolean
  supportsExcursion: boolean
  quality: MacroBucketQuality | 'unavailable'
  exclusionReasons: string[]
}

export interface MacroCoverageReport {
  generatedAt: string
  calculationVersion: string
  series: Partial<
    Record<
      MacroCatalystKey,
      {
        totalInventoried: number
        priceSupported: number
        surpriseSupported: number
        excursionSupported: number
        rows: MacroCoverageRow[]
      }
    >
  >
}

export interface MacroFeaturedDiscovery {
  slug: string
  catalyst: MacroCatalystKey
  catalystShortTitle: string
  effectiveAt: string
  dateLabel: string
  headline: string
  return1mPct: number | null
  return15mPct: number
  return60mPct: number | null
  return90mPct?: number | null
  windowPostMinutes: 60 | 90
  sparklinePoints: MacroHubSparklinePoint[]
}

export interface MacroManifest {
  schemaVersion: 1
  publicationId: string
  manifestRevision?: number
  asOf: string
  network: MacroNetworkTarget
  features: MacroFeatureFlags
  expectedBasket: MacroExpectedBasket
  reservedSlugs: string[]
  catalysts: MacroCatalyst[]
  events: MacroManifestEventSummary[]
  seriesAssets: Partial<Record<MacroCatalystKey, string>>
  hubSummaries: Partial<Record<MacroCatalystKey, MacroHubSeriesSummary>>
  featuredDiscovery?: MacroFeaturedDiscovery | null
  coverageSummary: Partial<
    Record<
      MacroCatalystKey,
      { total: number; price: number; surprise: number; excursion: number }
    >
  >
}

export interface MacroSeriesSnapshot {
  aiComparisons?: Record<string, import('./summary').MacroSummary>
  schemaVersion: 1
  cpiIndexes?: import('./report').CpiIndexes
  publicationId: string
  asOf: string
  catalyst: MacroCatalyst
  defaultHorizonMonths?: MacroCohortHorizonMonths
  hubSummary: MacroHubSeriesSummary
  cohort: MacroCohortComparison
  cohortsByHorizon?: Record<MacroCohortHorizonKey, MacroHorizonCohortEntry>
  releases: MacroSeriesReleaseRow[]
}

export interface MacroEventSnapshot {
  companion?: import('./bea').JointRelease
  aiSummary?: import('./summary').MacroSummary
  fomcPrior?: import('./fomc').FomcPrior
  ecbPrior?: import('./ecb').EcbPrior
  bojPrior?: import('./boj').BojPrior
  schemaVersion: 1
  jobsDay?: import('./report').JobsDay
  cpiAtRelease?: import('./report').CpiAtRelease
  reactionContext?: Pick<MacroSeriesContext, 'currencies' | 'session' | 'conference'>
  autoDetectedOverlaps?: string[]
  publicationId: string
  asOf: string
  network: MacroNetworkTarget
  catalyst: MacroCatalyst
  event: MacroEventRecord
  policyAction?: MacroPolicyAction | null
  surprise: MacroSurpriseClassification
  archivedWindow: MacroWindowFile | null
  archivedMetrics: MacroWindowMetrics | null
  archivedPressConferenceWindow?: MacroWindowFile | null
  archivedPressConferenceMetrics?: MacroWindowMetrics | null
  archivedSessionMetrics?: MacroWindowMetrics
  rank15m: MacroRankSummary | null
  cohort: MacroCohortComparison
  peers: MacroSeriesReleaseRow[]
  nextEventSlug: string | null
  previousEventSlug: string | null
}

export interface MacroLiveWindowPayload {
  slug: string
  windowPart?: MacroWindowPart
  mode?: MacroWindowMode
  effectiveAt: string | null
  windowStart?: number
  windowEnd?: number
  windowPostMinutes?: 60 | 90
  asOf: string
  publicationId: string
  seriesId: string
  configurationHash: string
  displayPriceCap: string
  datasetGeneration: number | null
  coverageStart: number | null
  coverageEnd: number | null
  finalizedThrough: number | null
  sourceType: MacroWindowSourceType
  archived: boolean
  finalizedMinutes: MacroMinuteCandle[]
  currentMinute: MacroMinuteCandle | null
  missingOffsets: number[]
}

export interface MacroLiveWindowResponse {
  data: MacroLiveWindowPayload
  meta?: {
    chainId?: number | null
    blockNumber?: number | null
  }
}
