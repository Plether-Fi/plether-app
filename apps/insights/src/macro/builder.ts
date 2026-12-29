import { createHash } from 'node:crypto'
import { asCompanion, windowSlug, type JointRelease } from './bea.ts'
import type { ReleaseReport } from './report.ts'
import { summaryFacts, type SummaryFacts } from './summaryFacts.ts'
import { compileSummaries, type SummaryArchive } from './summaryPublication.ts'
import {
  buildCohortComparison,
  buildHubSeriesSummary,
  CALCULATION_VERSION,
  classifySurprise,
  computeAbs15mRank,
  computeWindowMetrics,
  derivePolicyAction,
  evaluatePeerEligibility,
  formatScaledValue,
  selectFeaturedDiscovery,
  type PeerEvaluationInput,
} from './math.ts'
import { seriesContext, type CurrencyArchive } from './seriesContext.ts'
import { validateMacroCatalog, type MacroValidationIssue } from './validation.ts'
import type {
  MacroCatalyst,
  MacroCatalystKey,
  MacroCatalystsCatalog,
  MacroCohortHorizonKey,
  MacroCohortHorizonMonths,
  MacroCoverageReport,
  MacroCoverageRow,
  MacroEventRecord,
  MacroEventsCatalog,
  MacroEventSnapshot,
  MacroHorizonCohortEntry,
  MacroHubSeriesSummary,
  MacroManifest,
  MacroManifestEventSummary,
  MacroNetworkTarget,
  MacroSeriesReleaseRow,
  MacroSeriesSnapshot,
  MacroWindowFile,
  MacroWindowMetrics,
} from './types.ts'

export interface BuiltMacroArtifacts {
  manifest: MacroManifest
  seriesSnapshots: Partial<Record<MacroCatalystKey, MacroSeriesSnapshot>>
  eventSnapshots: Record<string, MacroEventSnapshot>
  files: Record<string, string>
  coverageReport: MacroCoverageReport
  sitemapXml: string
  issues: MacroValidationIssue[]
}

function shortDigest(content: string): string {
  return createHash('sha256').update(content).digest('hex').slice(0, 12)
}

function eventSortTime(event: MacroEventRecord): number {
  const effective = event.effectiveAt ? Date.parse(event.effectiveAt) : Number.NaN
  if (Number.isFinite(effective)) return effective
  const sessionStart = event.sessionWindow ? Date.parse(event.sessionWindow.startAt) : Number.NaN
  if (Number.isFinite(sessionStart)) return sessionStart
  return Date.parse(event.originalScheduledAt)
}

interface PolicyStatement<T> { publishedAt: string; sourceUrl: string; topics: T }
interface PolicyPrior<T, P> { statement?: PolicyStatement<T>; projections?: P; projectionSlug?: string }

// Statements advance at each decision, projections only at a forecast round.
// Clear the relevant comparison if a release is missing its verified report.
function policyPriors<T, P>(
  meetings: MacroEventRecord[], key: 'fomc' | 'ecb' | 'boj', baseline: PolicyPrior<T, P> | undefined,
  select: (report?: ReleaseReport) => (PolicyStatement<T> & { projections?: P }) | undefined,
) {
  const result = new Map<string, PolicyPrior<T, P>>()
  let prior: PolicyPrior<T, P> = baseline ?? {}
  for (const meeting of meetings) {
    if (meeting.catalyst !== key || (!meeting.effectiveAt && !meeting.sessionWindow) || meeting.schedulingStatus === 'cancelled') continue
    result.set(meeting.slug, prior)
    if (meeting.schedulingStatus !== 'released') continue
    const report = select(meeting.values.report)
    const refresh = !!report?.projections || meeting.projectionsScheduled
    prior = {
      statement: report && { publishedAt: report.publishedAt, sourceUrl: report.sourceUrl, topics: report.topics },
      projections: refresh ? report?.projections : prior.projections,
      projectionSlug: refresh ? (report?.projections ? meeting.slug : undefined) : prior.projectionSlug,
    }
  }
  return result
}

function subtractUtcMonthsMs(anchorMs: number, months: number): number {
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

function resolveEventWindowIntervalSec(
  event: MacroEventRecord,
  catalyst: MacroCatalyst | undefined,
): { startSec: number; endSec: number } | null {
  if (event.schedulingStatus === 'cancelled') return null
  if (event.effectiveAt) {
    const ms = Date.parse(event.effectiveAt)
    if (Number.isFinite(ms)) {
      const tSec = Math.floor(ms / 1000)
      const postSec = (catalyst?.windowPostMinutes ?? 60) * 60
      return { startSec: tSec - 960, endSec: tSec + postSec }
    }
  }
  if (event.sessionWindow) {
    const sMs = Date.parse(event.sessionWindow.startAt)
    const eMs = Date.parse(event.sessionWindow.endAt)
    if (Number.isFinite(sMs) && Number.isFinite(eMs) && eMs > sMs) {
      return { startSec: Math.floor(sMs / 1000), endSec: Math.floor(eMs / 1000) }
    }
  }
  return null
}

/**
 * Automatically detects overlapping [windowStart, windowEnd) intervals among published
 * catalog events (e.g., ECB at 12:15 UTC overlapping US CPI/PPI at 12:30 UTC), merging
 * them with manual external overlappingReleases without mutating the source records.
 */
export function detectIntraCatalogOverlaps(
  publishedEvents: readonly MacroEventRecord[],
  catalystByKey: ReadonlyMap<MacroCatalystKey, MacroCatalyst>,
): Map<string, { slugs: string[]; labels: string[] }> {
  const intervals = publishedEvents
    .map((event) => {
      const catalyst = catalystByKey.get(event.catalyst)
      const range = resolveEventWindowIntervalSec(event, catalyst)
      return range
        ? {
            event,
            label: `${catalyst?.shortTitle ?? event.catalyst.toUpperCase()} (${event.referencePeriod})`,
            ...range,
          }
        : null
    })
    .filter((entry): entry is NonNullable<typeof entry> => entry !== null)

  const result = new Map<string, { slugs: string[]; labels: string[] }>()
  for (let i = 0; i < intervals.length; i += 1) {
    const a = intervals[i]
    const slugs: string[] = []
    const labels: string[] = []
    for (let j = 0; j < intervals.length; j += 1) {
      if (i === j) continue
      const b = intervals[j]
      if (windowSlug(a.event) === windowSlug(b.event)) continue
      if (a.startSec < b.endSec && b.startSec < a.endSec) {
        slugs.push(b.event.slug)
        labels.push(b.label)
      }
    }
    if (slugs.length > 0) {
      result.set(a.event.slug, { slugs, labels })
    }
  }
  return result
}

function toSeriesReleaseRow(
  peer: PeerEvaluationInput,
  catalyst: MacroCatalyst,
  cohortBasis: MacroSeriesReleaseRow['rangeBasis'],
  autoDetectedOverlaps: string[],
): MacroSeriesReleaseRow {
  const eligibility = evaluatePeerEligibility(peer)
  const metrics = peer.metrics
  const excursion =
    metrics == null
      ? null
      : cohortBasis === 'observed_ohlc'
        ? metrics.earlyExcursion
        : metrics.earlyExcursionCloses

  return {
    slug: peer.event.slug,
    catalyst: peer.event.catalyst,
    gdpEstimate: peer.event.gdpEstimate,
    referencePeriod: peer.event.referencePeriod,
    effectiveAt: peer.event.effectiveAt,
    originalScheduledAt: peer.event.originalScheduledAt,
    timingPrecision: peer.event.timingPrecision ?? 'confirmed_minute',
    policyAction: derivePolicyAction(peer.event, catalyst),
    schedulingStatus: peer.event.schedulingStatus,
    contentRevision: peer.event.contentRevision,
    activeWindowRevision: peer.event.activeWindowRevision,
    overlappingReleases: peer.event.overlappingReleases,
    autoDetectedOverlaps,
    previousText: formatScaledValue(peer.event.values.previousAsKnown?.scaledInt, catalyst),
    consensusText: formatScaledValue(peer.event.values.consensus?.scaledInt, catalyst),
    firstActualText: formatScaledValue(peer.event.values.firstActual?.scaledInt, catalyst),
    surprise: peer.surprise,
    return15mPct: metrics?.return15m.returnPct ?? null,
    return15mHasGap: metrics?.return15m.hasInteriorGap ?? false,
    return60mPct: metrics?.return60m.returnPct ?? null,
    return60mHasGap: metrics?.return60m.hasInteriorGap ?? false,
    return90mPct: metrics?.return90m?.returnPct ?? null,
    return90mHasGap: metrics?.return90m?.hasInteriorGap ?? false,
    statementPresserReversal: metrics?.statementPresserReversal ?? null,
    first5mRangePct: excursion?.complete ? excursion.rangeWidthPct : null,
    first5mDownsideLongPct: excursion?.complete ? excursion.downsideLongUsdPct : null,
    first5mUpsideShortPct: excursion?.complete ? excursion.upsideShortUsdPct : null,
    rangeBasis: excursion?.basis ?? 'unavailable',
    quality: metrics?.aggregateQuality ?? 'unavailable',
    evidenceLabel: metrics?.evidenceLabel ?? 'Price data unavailable',
    overlayPoints:
      metrics?.points
        .filter((pt) => !pt.provisional)
        .map((pt) => ({ offsetMinutes: pt.offsetMinutes, returnPct: pt.returnPct })) ?? [],
    fullOverlayComplete: metrics?.fullOverlayComplete ?? false,
    eligibleForPrice: eligibility.eligibleForPrice,
    eligibleForSurprise: eligibility.eligibleForSurprise,
    eligibleForExcursion: eligibility.eligibleForExcursion,
    exclusionReasons: eligibility.exclusionReasons,
  }
}

export function buildMacroSitemapXml(
  origin: string,
  manifest: MacroManifest,
): string {
  const staticRoutes = [
    '/',
    '/execution',
    '/oracle',
    '/liquidity',
    '/treasury',
    '/protocol',
    '/keepers',
    '/trading-accounts',
    '/sponsored',
    '/infra',
    '/divisions',
    '/results',
    '/methodology',
  ]

  const macroRoutes: string[] =
    manifest.network === 'mainnet' && manifest.features.enabled
      ? [
          '/macro',
          '/macro/risk-scanner',
          '/macro/methodology',
          ...manifest.catalysts.map((c) => `/macro/${c.key}`),
          ...manifest.events.map((e) => `/macro/${e.slug}`),
        ]
      : []

  const allUrls = [...staticRoutes, ...macroRoutes].map(
    (route) => `  <url>\n    <loc>${origin}${route}</loc>\n  </url>`,
  )

  return `<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n${allUrls.join('\n')}\n</urlset>\n`
}

export interface BuildMacroOptions {
  summaries?: SummaryArchive
  currencyMoves?: CurrencyArchive
  targetNetwork?: MacroNetworkTarget
  siteOrigin?: string
  nowIso?: string
}

export function buildMacroArtifacts(
  catalystsCatalog: MacroCatalystsCatalog,
  eventsCatalog: MacroEventsCatalog,
  windowsByKey: ReadonlyMap<string, MacroWindowFile>,
  options: BuildMacroOptions = {},
): BuiltMacroArtifacts {
  const targetNetwork = options.targetNetwork ?? eventsCatalog.network
  const issues = validateMacroCatalog(catalystsCatalog, eventsCatalog, windowsByKey, {
    targetNetwork,
    nowIso: options.nowIso,
  })
  const errors = issues.filter((i) => i.severity === 'error')
  if (errors.length > 0) {
    const summary = errors.map((e) => `[${e.code}] ${e.path}: ${e.message}`).join('\n')
    throw new Error(`Macro catalog validation failed:\n${summary}`)
  }

  const catalystByKey = new Map<MacroCatalystKey, MacroCatalyst>(
    catalystsCatalog.catalysts.map((c) => [c.key, c]),
  )

  const rawPublishedEvents = eventsCatalog.events
    .filter((e) => e.published && (e.network === 'all' || e.network === targetNetwork))
    .sort((a, b) => eventSortTime(b) - eventSortTime(a))

  const companions = new Map<string, JointRelease>()
  for (const event of rawPublishedEvents) {
    if (!event.sharedWindowSlug) continue
    const owner = rawPublishedEvents.find(e => e.slug === event.sharedWindowSlug)
    const pce = owner && asCompanion(owner)
    const gdp = asCompanion(event)
    if (owner && pce && gdp) {
      companions.set(event.slug, pce)
      companions.set(owner.slug, gdp)
    }
  }

  // Auto-detect intra-catalog [windowStart, windowEnd) overlaps and union with manual external overlaps
  const autoOverlapsBySlug = detectIntraCatalogOverlaps(rawPublishedEvents, catalystByKey)
  const publishedEvents: MacroEventRecord[] = rawPublishedEvents.map((event) => {
    const auto = autoOverlapsBySlug.get(event.slug)
    const catalyst = catalystByKey.get(event.catalyst)
    const derivedAction = catalyst ? derivePolicyAction(event, catalyst) : null
    const mergedOverlaps = auto
      ? [...new Set([...event.overlappingReleases, ...auto.labels])]
      : event.overlappingReleases
    const policyAction = derivedAction ?? event.policyAction ?? null
    if (mergedOverlaps === event.overlappingReleases && policyAction === (event.policyAction ?? null)) {
      return event
    }
    return {
      ...event,
      overlappingReleases: mergedOverlaps,
      ...(policyAction !== null ? { policyAction } : {}),
    }
  })

  // Precompute metrics & surprise once per (event, windowRevision) so frozen comparisons resolve exact pinned revisions
  const eventBySlug = new Map<string, MacroEventRecord>(
    publishedEvents.map((e) => [e.slug, e]),
  )
  const payrolls = publishedEvents.filter(e => e.schedulingStatus === 'released' && e.values.report?.kind === 'nfp')
  // The newest published CPI may be for a different month. A later
  // same-month release belongs only in the retrospective series view.
  const cpiPrints = publishedEvents.flatMap(e => {
    const actual = e.values.firstActual
    return e.catalyst === 'cpi' && e.schedulingStatus === 'released' && actual?.publishedAt
      ? [{ slug: e.slug, referencePeriod: e.referencePeriod, publishedAt: actual.publishedAt, monthly: actual.scaledInt }]
      : []
  }).sort((a, b) => Date.parse(b.publishedAt) - Date.parse(a.publishedAt))
  const evalCache = new Map<string, PeerEvaluationInput>()
  const evaluateEventAtWindowRevision = (
    event: MacroEventRecord,
    catalyst: MacroCatalyst,
    windowRevision: number | null,
  ): PeerEvaluationInput => {
    const cacheKey = `${event.slug}:r${String(event.contentRevision)}@${windowRevision === null ? 'none' : String(windowRevision)}`
    const cached = evalCache.get(cacheKey)
    if (cached) return cached
    const win =
      windowRevision !== null
        ? (windowsByKey.get(`${windowSlug(event)}/${String(windowRevision)}`) ?? null)
        : null
    const isDayOnlyRaw = event.timingPrecision === 'day_only' && event.effectiveAt === null
    const metrics: MacroWindowMetrics | null = win
      ? computeWindowMetrics({
          effectiveAt: win.effectiveAt,
          displayPriceCap: win.displayPriceCap,
          sourceType: win.sourceType,
          finalizedCandles: win.candles,
          windowPostMinutes: catalyst.windowPostMinutes ?? 60,
          supportsStatementPresserReversal: catalyst.supportsStatementPresserReversal ?? false,
          mode: isDayOnlyRaw || win.effectiveAt === null ? 'raw_plxy' : 'relative',
          windowStart: win.windowStart,
          windowEnd: win.windowEnd,
        })
      : null
    const surprise = classifySurprise(event, catalyst)
    const eventAtRev: MacroEventRecord =
      event.activeWindowRevision === windowRevision
        ? event
        : { ...event, activeWindowRevision: windowRevision }
    const evaluated: PeerEvaluationInput = {
      event: eventAtRev,
      window: win,
      metrics,
      surprise,
      expectedBasket: eventsCatalog.expectedBasket,
    }
    evalCache.set(cacheKey, evaluated)
    return evaluated
  }

  const evalBySlug = new Map<string, PeerEvaluationInput>()
  for (const event of publishedEvents) {
    const catalyst = catalystByKey.get(event.catalyst)
    if (!catalyst) continue
    evalBySlug.set(
      event.slug,
      evaluateEventAtWindowRevision(event, catalyst, event.activeWindowRevision),
    )
  }

  // Keep the original absolute Tokyo session and the later press conference
  // separate from the decision-relative returns. Reuse them across snapshots.
  const sessions = new Map<string, { window: MacroWindowFile; metrics: MacroWindowMetrics }>()
  const conferences = new Map<string, { window: MacroWindowFile; metrics: MacroWindowMetrics }>()
  for (const event of publishedEvents) {
    const revision = event.sessionWindow?.archiveRevision
    const session = revision && windowsByKey.get(event.slug + '/' + String(revision))
    if (session) sessions.set(event.slug, { window: session, metrics: computeWindowMetrics({
      effectiveAt: null, displayPriceCap: session.displayPriceCap, sourceType: session.sourceType,
      finalizedCandles: session.candles, mode: 'raw_plxy', windowStart: session.windowStart, windowEnd: session.windowEnd,
    }) })
    if (!event.pressConferenceWindow || event.activePressConferenceWindowRevision == null) continue
    const window = windowsByKey.get(event.slug + '/presser-' + String(event.activePressConferenceWindowRevision))
    if (!window) continue
    const metrics = computeWindowMetrics({
      effectiveAt: event.pressConferenceWindow.scheduledAt,
      displayPriceCap: window.displayPriceCap,
      sourceType: window.sourceType,
      finalizedCandles: window.candles,
      windowPostMinutes: 60,
      supportsStatementPresserReversal: false,
      mode: 'relative',
      windowStart: window.windowStart,
      windowEnd: window.windowEnd,
    })
    conferences.set(event.slug, { window, metrics })
  }

  const files: Record<string, string> = {}
  // Sort chronologically ascending to resolve prev/next links cleanly across all published events
  const chronologicalAll = [...publishedEvents].sort((a, b) => eventSortTime(a) - eventSortTime(b))

  const fedPriors = policyPriors(chronologicalAll, 'fomc', eventsCatalog.fomcBaseline, r => r?.kind === 'fomc' ? r : undefined)
  const ecbPriors = policyPriors(chronologicalAll, 'ecb', eventsCatalog.ecbBaseline, r => r?.kind === 'ecb' ? r : undefined)
  const bojPriors = policyPriors(chronologicalAll, 'boj', eventsCatalog.bojBaseline, r => r?.kind === 'boj' ? r : undefined)

  const facts = new Map<string, SummaryFacts>()
  if (options.summaries) {
    for (const event of chronologicalAll) {
      const input = summaryFacts({
        event, fomcPrior: fedPriors.get(event.slug), ecbPrior: ecbPriors.get(event.slug), bojPrior: bojPriors.get(event.slug),
      })
      if (input) facts.set(event.slug, input)
    }
  }
  const summaries = compileSummaries(options.summaries, facts, eventsCatalog.asOf, issues)

  const seriesSnapshots: Partial<Record<MacroCatalystKey, MacroSeriesSnapshot>> = {}
  const seriesAssets: Partial<Record<MacroCatalystKey, string>> = {}
  const hubSummaries: Partial<Record<MacroCatalystKey, MacroHubSeriesSummary>> = {}
  const coverageSeries: MacroCoverageReport['series'] = {}
  const coverageSummary: MacroManifest['coverageSummary'] = {}

  const asOfMs = Date.parse(eventsCatalog.asOf)
  const cutoff12m = subtractUtcMonthsMs(asOfMs, 12)
  const cutoff24m = subtractUtcMonthsMs(asOfMs, 24)
  const cutoff36m = subtractUtcMonthsMs(asOfMs, 36)

  // Build series snapshots & coverage report
  for (const catalyst of catalystsCatalog.catalysts) {
    const seriesEvents = publishedEvents.filter((e) => e.catalyst === catalyst.key)
    const pastEvents = seriesEvents.filter((e) => {
      const t = eventSortTime(e)
      return e.schedulingStatus === 'released' || (Number.isFinite(t) && t <= asOfMs)
    })

    const horizonSpecs: {
      key: MacroCohortHorizonKey
      months: MacroCohortHorizonMonths
      cutoffMs: number
      prevCutoffMs: number | null
    }[] = [
      { key: '12m', months: 12, cutoffMs: cutoff12m, prevCutoffMs: null },
      { key: '24m', months: 24, cutoffMs: cutoff24m, prevCutoffMs: cutoff12m },
      { key: '36m', months: 36, cutoffMs: cutoff36m, prevCutoffMs: cutoff24m },
    ]

    const defaultHorizonMonths: MacroCohortHorizonMonths =
      catalyst.defaultCohortMonths ?? (catalyst.category === 'central_bank' ? 24 : 12)

    const cohortsByHorizon = {} as Record<MacroCohortHorizonKey, MacroHorizonCohortEntry>
    for (const spec of horizonSpecs) {
      const inHorizonEvents = pastEvents.filter((e) => {
        const t = eventSortTime(e)
        return Number.isFinite(t) && t >= spec.cutoffMs
      })
      const horizonPeers = inHorizonEvents.flatMap((e) => {
        const ev = evalBySlug.get(e.slug)
        return ev ? [ev] : []
      })
      const horizonCohort = buildCohortComparison(catalyst, horizonPeers, {
        horizonMonths: spec.months,
      })
      const hasDeeperCoverage =
        spec.prevCutoffMs === null
          ? inHorizonEvents.length > 0
          : inHorizonEvents.some((e) => {
              const t = eventSortTime(e)
              return Number.isFinite(t) && t < (spec.prevCutoffMs ?? Number.NEGATIVE_INFINITY)
            })
      cohortsByHorizon[spec.key] = {
        horizonKey: spec.key,
        months: spec.months,
        available: hasDeeperCoverage,
        eligiblePriceCount: horizonCohort.eligiblePriceCount,
        totalInventoriedInHorizon: inHorizonEvents.length,
        cohort: horizonCohort,
      }
    }

    const preferredDefaultKey: MacroCohortHorizonKey =
      defaultHorizonMonths === 36 ? '36m' : defaultHorizonMonths === 24 ? '24m' : '12m'
    const effectiveDefaultKey: MacroCohortHorizonKey = cohortsByHorizon[preferredDefaultKey].available
      ? preferredDefaultKey
      : ((['12m', '24m', '36m'] as const).find((k) => cohortsByHorizon[k].available) ?? '12m')
    const effectiveDefaultHorizonMonths: MacroCohortHorizonMonths =
      effectiveDefaultKey === '36m' ? 36 : effectiveDefaultKey === '24m' ? 24 : 12
    const cohort = cohortsByHorizon[effectiveDefaultKey].cohort

    const releases = seriesEvents.flatMap((e) => {
      const ev = evalBySlug.get(e.slug)
      if (!ev) return []
      const row = toSeriesReleaseRow(ev, catalyst, cohort.rangeBasis, autoOverlapsBySlug.get(e.slug)?.slugs ?? [])
      row.companion = companions.get(e.slug)
      if (e.schedulingStatus === 'released') {
        row.context = seriesContext(ev, options.currencyMoves, conferences.get(e.slug), sessions.get(e.slug))
        const report = e.values.report
        if (report?.kind === 'ppi') {
          row.context.cpiAtRelease = cpiPrints.find(cpi => Date.parse(cpi.publishedAt) <= Date.parse(report.publishedAt))
        }
        if (report?.kind === 'cpi') {
          const candidates = payrolls.filter(p => p.referencePeriod === e.referencePeriod)
          const jobs = candidates.length === 1 ? candidates[0] : undefined
          const r = jobs?.values.report
          if (jobs && r?.kind === 'nfp' && Date.parse(r.publishedAt) <= Date.parse(report.publishedAt)) {
            row.context.jobsDay = {
              slug: jobs.slug, referencePeriod: r.referencePeriod, publishedAt: r.publishedAt,
              hourlyChange: r.pay.hourly - r.pay.previousHourly, monthly: r.pay.monthly,
            }
          }
        }
      }
      return [row]
    })

    const hubSummary = buildHubSeriesSummary(catalyst.key, cohort, releases, {
      windowPostMinutes: catalyst.windowPostMinutes ?? 60,
      activeHorizonMonths: effectiveDefaultHorizonMonths,
    })
    hubSummaries[catalyst.key] = hubSummary

    const snapshot: MacroSeriesSnapshot = {
      schemaVersion: 1,
      aiComparisons: summaries.comparisons.get(catalyst.key),
      cpiIndexes: catalyst.key === 'cpi' ? eventsCatalog.cpiIndexes : undefined,
      publicationId: eventsCatalog.publicationId,
      asOf: eventsCatalog.asOf,
      catalyst,
      defaultHorizonMonths: effectiveDefaultHorizonMonths,
      hubSummary,
      cohort,
      cohortsByHorizon,
      releases,
    }
    const serialized = JSON.stringify(snapshot, null, 2) + '\n'
    const digest = shortDigest(serialized)
    const assetPath = `/macro/assets/series-${catalyst.key}-${digest}.json`
    files[assetPath.slice(1)] = serialized
    seriesSnapshots[catalyst.key] = snapshot
    seriesAssets[catalyst.key] = assetPath

    // Coverage report across default-horizon (or recent 12+) past releases per series
    const coverageEvents = pastEvents.filter((e) => {
      const t = eventSortTime(e)
      const cutoff =
        defaultHorizonMonths === 36 ? cutoff36m : defaultHorizonMonths === 24 ? cutoff24m : cutoff12m
      return Number.isFinite(t) && t >= cutoff
    })
    const coveragePeers = coverageEvents.flatMap((e) => {
      const ev = evalBySlug.get(e.slug)
      return ev ? [ev] : []
    })
    const coverageRows: MacroCoverageRow[] = coveragePeers.map((peer) => {
      const eligibility = evaluatePeerEligibility(peer)
      return {
        slug: peer.event.slug,
        catalyst: peer.event.catalyst,
        referencePeriod: peer.event.referencePeriod,
        effectiveAt: peer.event.effectiveAt,
        schedulingStatus: peer.event.schedulingStatus,
        supportsPrice: eligibility.eligibleForPrice,
        supportsSurprise: eligibility.eligibleForSurprise,
        supportsExcursion: eligibility.eligibleForExcursion,
        quality: peer.metrics?.aggregateQuality ?? 'unavailable',
        exclusionReasons: eligibility.exclusionReasons,
      }
    })
    const priceCount = coverageRows.filter((r) => r.supportsPrice).length
    const surpriseCount = coverageRows.filter((r) => r.supportsSurprise).length
    const excursionCount = coverageRows.filter((r) => r.supportsExcursion).length
    coverageSeries[catalyst.key] = {
      totalInventoried: coverageRows.length,
      priceSupported: priceCount,
      surpriseSupported: surpriseCount,
      excursionSupported: excursionCount,
      rows: coverageRows,
    }
    coverageSummary[catalyst.key] = {
      total: coverageRows.length,
      price: priceCount,
      surprise: surpriseCount,
      excursion: excursionCount,
    }
  }

  // Build individual event snapshots with pinned or prior-horizon comparison cohort
  const eventSnapshots: Record<string, MacroEventSnapshot> = {}
  const manifestEvents: MacroManifestEventSummary[] = []

  for (const event of publishedEvents) {
    const catalyst = catalystByKey.get(event.catalyst)
    const evaluated = evalBySlug.get(event.slug)
    if (!catalyst || !evaluated) continue
    const tSelf = eventSortTime(event)
    const defaultHorizonMonths: MacroCohortHorizonMonths =
      catalyst.defaultCohortMonths ?? (catalyst.category === 'central_bank' ? 24 : 12)
    const priorPeerLimit = defaultHorizonMonths === 36 ? 36 : defaultHorizonMonths === 24 ? 24 : 12

    // Use pinned frozenComparisonSet (resolving each peer's exact pinned windowRevision) when present;
    // otherwise last prior same-catalyst releases strictly before T
    const peerEvals: PeerEvaluationInput[] = event.frozenComparisonSet
      ? event.frozenComparisonSet.peers.flatMap((ref) => {
          const peerEvent = eventBySlug.get(ref.slug)
          const peerCatalyst = peerEvent ? catalystByKey.get(peerEvent.catalyst) : undefined
          if (!peerEvent || !peerCatalyst) return []
          // A report-only revision has identical headline inputs. A backfilled
          // or corrected print must use the figures frozen before that change.
          const prior = peerEvent.priorPrints?.find(print => print.contentRevision === ref.contentRevision)
          const pinned = {
            ...peerEvent,
            contentRevision: ref.contentRevision,
            referencePeriod: prior?.referencePeriod ?? peerEvent.referencePeriod,
            policyAction: prior ? prior.policyAction : peerEvent.policyAction,
            effectiveAt: prior ? prior.effectiveAt : peerEvent.effectiveAt,
            overlappingReleases: prior?.overlappingReleases ?? peerEvent.overlappingReleases,
            values: { ...peerEvent.values, ...prior?.values, report: undefined },
          }
          return [evaluateEventAtWindowRevision(pinned, peerCatalyst, ref.windowRevision)]
        })
      : publishedEvents
          .filter(
            (other) =>
              other.catalyst === event.catalyst &&
              other.slug !== event.slug &&
              eventSortTime(other) < tSelf,
          )
          .slice(0, priorPeerLimit)
          .flatMap((other) => {
            const ev = evalBySlug.get(other.slug)
            return ev ? [ev] : []
          })

    const cohort = buildCohortComparison(catalyst, peerEvals)
    const peerRows = peerEvals.map((p) => {
      const row = toSeriesReleaseRow(p, catalyst, cohort.rangeBasis, autoOverlapsBySlug.get(p.event.slug)?.slugs ?? [])
      row.companion = companions.get(p.event.slug)
      if (p.event.sessionWindow && p.window) {
        // Use the frozen peer revision for the Tokyo session, not today's series.
        row.context = seriesContext(p, undefined, conferences.get(p.event.slug),
          p.metrics?.mode === 'raw_plxy' ? undefined : sessions.get(p.event.slug))
      }
      return row
    })

    const eligiblePriorReturns = peerEvals.flatMap((p) => {
      const ret = p.metrics?.return15m.returnPct
      return evaluatePeerEligibility(p).eligibleForPrice && ret != null ? [ret] : []
    })

    const rank15m =
      evaluated.metrics?.return15m.eligibleForAggregate
        ? computeAbs15mRank(evaluated.metrics.return15m.returnPct, eligiblePriorReturns)
        : null

    const archivedPressConferenceWindow = conferences.get(event.slug)?.window ?? null
    const archivedPressConferenceMetrics = conferences.get(event.slug)?.metrics ?? null

    const idxAll = chronologicalAll.findIndex((item) => item.slug === event.slug)
    const nextEvent =
      chronologicalAll
        .slice(idxAll + 1)
        .find((item) => item.schedulingStatus !== 'cancelled' && eventSortTime(item) > eventSortTime(event)) ?? null
    const prevEvent =
      [...chronologicalAll.slice(0, idxAll)]
        .reverse()
        .find((item) => item.catalyst === event.catalyst && item.schedulingStatus === 'released' && item.values.firstActual) ?? null

    const policyAction = derivePolicyAction(event, catalyst)
    // Carry the same verified FX breakdown as the category page. Consumers of
    // a frozen event (including the OG worker) need no second manifest lookup.
    const row = seriesSnapshots[catalyst.key]?.releases.find(r => r.slug === event.slug)
    const context = row?.context

    const snapshot: MacroEventSnapshot = {
      schemaVersion: 1,
      aiSummary: summaries.releases.get(event.slug),
      companion: companions.get(event.slug),
      jobsDay: context?.jobsDay,
      cpiAtRelease: context?.cpiAtRelease,
      fomcPrior: fedPriors.get(event.slug),
      ecbPrior: ecbPriors.get(event.slug),
      bojPrior: bojPriors.get(event.slug),
      publicationId: eventsCatalog.publicationId,
      asOf: eventsCatalog.asOf,
      network: targetNetwork,
      catalyst,
      event,
      ...(context?.currencies || context?.session || context?.conference ? {
        reactionContext: { currencies: context.currencies, session: context.session, conference: context.conference },
      } : {}),
      ...(row?.autoDetectedOverlaps?.length ? { autoDetectedOverlaps: row.autoDetectedOverlaps } : {}),
      policyAction,
      surprise: evaluated.surprise,
      archivedWindow: evaluated.window,
      archivedMetrics: evaluated.metrics,
      archivedSessionMetrics: sessions.get(event.slug)?.metrics,
      ...(archivedPressConferenceWindow
        ? { archivedPressConferenceWindow, archivedPressConferenceMetrics }
        : {}),
      rank15m,
      cohort,
      peers: peerRows,
      nextEventSlug: nextEvent?.slug ?? null,
      previousEventSlug: prevEvent?.slug ?? null,
    }

    const serialized = JSON.stringify(snapshot, null, 2) + '\n'
    const digest = shortDigest(serialized)
    const assetPath = `/macro/assets/event-${event.slug}-r${String(event.contentRevision)}-${digest}.json`
    files[assetPath.slice(1)] = serialized
    eventSnapshots[event.slug] = snapshot

    manifestEvents.push({
      slug: event.slug,
      companion: companions.get(event.slug),
      gdpEstimate: event.gdpEstimate,
      catalyst: event.catalyst,
      referencePeriod: event.referencePeriod,
      originalScheduledAt: event.originalScheduledAt,
      effectiveAt: event.effectiveAt,
      timingPrecision: event.timingPrecision ?? 'confirmed_minute',
      windowPostMinutes: catalyst.windowPostMinutes ?? 60,
      ...(event.sessionWindow ? { sessionWindow: event.sessionWindow } : {}),
      ...(event.pressConferenceWindow ? { pressConferenceWindow: event.pressConferenceWindow } : {}),
      ...(event.activePressConferenceWindowRevision != null
        ? { activePressConferenceWindowRevision: event.activePressConferenceWindowRevision }
        : {}),
      policyAction,
      schedulingStatus: event.schedulingStatus,
      scheduleNotice: event.scheduleNotice,
      overlappingReleases: event.overlappingReleases,
      contentRevision: event.contentRevision,
      activeWindowRevision: event.activeWindowRevision,
      liveEnabled: event.liveEnabled,
      hasConsensus: event.values.consensus !== null,
      hasFirstActual: event.values.firstActual !== null,
      surpriseLabel:
        evaluated.surprise.direction === 'unclassified' ? null : evaluated.surprise.label,
      return15mPct: evaluated.metrics?.return15m.returnPct ?? null,
      return60mPct: evaluated.metrics?.return60m.returnPct ?? null,
      return90mPct: evaluated.metrics?.return90m?.returnPct ?? null,
      evidenceLabel: evaluated.metrics?.evidenceLabel ?? 'Price data unavailable',
      assetPath,
      ogImagePath: `/og/macro/${event.slug}/${String(event.contentRevision)}.png`,
      valuesSummary: {
        previousText: formatScaledValue(event.values.previousAsKnown?.scaledInt, catalyst),
        consensusText: formatScaledValue(event.values.consensus?.scaledInt, catalyst),
        firstActualText: formatScaledValue(event.values.firstActual?.scaledInt, catalyst),
      },
    })
  }

  const featuredDiscovery = selectFeaturedDiscovery(
    [...evalBySlug.values()],
    catalystByKey,
    eventsCatalog.asOf,
  )

  const manifest: MacroManifest = {
    schemaVersion: 1,
    publicationId: eventsCatalog.publicationId,
    manifestRevision: eventsCatalog.manifestRevision ?? 1,
    asOf: eventsCatalog.asOf,
    network: targetNetwork,
    features: eventsCatalog.features,
    expectedBasket: eventsCatalog.expectedBasket,
    reservedSlugs: catalystsCatalog.reservedSlugs,
    catalysts: catalystsCatalog.catalysts,
    events: manifestEvents,
    seriesAssets,
    hubSummaries,
    featuredDiscovery,
    coverageSummary,
  }

  files['macro/current.json'] = JSON.stringify(manifest, null, 2) + '\n'

  const coverageReport: MacroCoverageReport = {
    generatedAt: eventsCatalog.asOf,
    calculationVersion: CALCULATION_VERSION,
    series: coverageSeries,
  }

  const siteOrigin =
    options.siteOrigin ??
    (targetNetwork === 'sepolia'
      ? 'https://insights.sepolia.plether.com'
      : 'https://insights.plether.com')
  const sitemapXml = buildMacroSitemapXml(siteOrigin, manifest)

  return {
    manifest,
    seriesSnapshots,
    eventSnapshots,
    files,
    coverageReport,
    sitemapXml,
    issues,
  }
}
