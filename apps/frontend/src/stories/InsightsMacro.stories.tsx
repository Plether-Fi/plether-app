import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useEffect, useMemo, useState, type ReactNode } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import catalystsJson from '../../../insights/data/macro/catalysts.json'
import eventsJson from '../../../insights/data/macro/events.json'
import dec10CpiWindowJson from '../../../insights/data/macro/windows/cpi-2026-12-10/1.json'
import dec4NfpWindowJson from '../../../insights/data/macro/windows/nfp-2026-12-04/1.json'
import type { MacroManifestQueryResult } from '../../../insights/src/api/macro'
import {
  ShareCardModal,
  type ShareCardOption,
} from '../../../insights/src/components/ShareCardModal'
import {
  buildCohortComparison,
  buildHubSeriesSummary,
  classifySurprise,
  computeAbs15mRank,
  computeWindowMetrics,
  derivePolicyAction,
  evaluatePeerEligibility,
  formatScaledValue,
  selectFeaturedDiscovery,
  subtractUtcMonthsMs,
  type PeerEvaluationInput,
} from '../../../insights/src/macro/math.ts'
import {
  buildMacroEventViewModel,
  buildMacroMatrixCardPayload,
  buildMacroRecapCardPayload,
} from '../../../insights/src/macro/viewModel.ts'
import { buildMacroOgScheduleSvg } from '../../../insights/src/macro/macroCardSvg.js'
import type {
  MacroCatalyst,
  MacroCatalystKey,
  MacroCatalystsCatalog,
  MacroCohortHorizonKey,
  MacroCohortHorizonMonths,
  MacroEventRecord,
  MacroEventsCatalog,
  MacroEventSnapshot,
  MacroHorizonCohortEntry,
  MacroLiveWindowPayload,
  MacroLiveWindowResponse,
  MacroManifest,
  MacroManifestEventSummary,
  MacroMinuteCandle,
  MacroRangeBasis,
  MacroSeriesReleaseRow,
  MacroSeriesSnapshot,
  MacroWindowFile,
} from '../../../insights/src/macro/types.ts'
import { MacroEventPage } from '../../../insights/src/pages/MacroEventPage'
import { MacroHubPage } from '../../../insights/src/pages/MacroHubPage'
import { MacroMethodologyPage } from '../../../insights/src/pages/MacroMethodologyPage'
import { MacroSeriesPage } from '../../../insights/src/pages/MacroSeriesPage'
import { buildShareCardSvg, svgToDataUrl } from '../../../insights/src/utils/shareCard'
import { InsightsPreviewLayout } from './InsightsPreviewLayout'

const CATALYSTS = catalystsJson as unknown as MacroCatalystsCatalog
const BASE_EVENTS = eventsJson as unknown as MacroEventsCatalog
const DEC4_WINDOW = dec4NfpWindowJson as unknown as MacroWindowFile
const DEC10_WINDOW = dec10CpiWindowJson as unknown as MacroWindowFile
const EXPECTED_BASKET = BASE_EVENTS.expectedBasket

/**
 * Generates deterministic Storybook-only synthetic peer windows so the Scenario Matrix,
 * pointwise IQR band (n >= 6), and interactive row isolation can be explored visually
 * alongside the real captured Dec 4 NFP and Dec 10 CPI windows.
 */
function buildSyntheticWindow(
  slug: string,
  effectiveAt: string,
  pathShape: { r15Pct: number; r60Pct: number; dip5Pct: number; pop5Pct: number },
  quality: 'observed' | 'legacy_sampled' = 'observed',
): MacroWindowFile {
  const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
  const cap = 200_000_000n
  const refD0 = 100_000_000n // PLXY 1.00000000
  const candles: MacroMinuteCandle[] = []

  for (let offset = -15; offset <= 60; offset += 1) {
    const ts = tSec + (offset - 1) * 60
    let retPct: number
    if (offset < 0) {
      retPct = Math.sin((offset + 15) * 0.4) * 0.015
    } else if (offset === 0) {
      retPct = 0
    } else if (offset <= 5) {
      const frac = offset / 5
      retPct =
        offset === 2
          ? pathShape.r15Pct * 0.35 - pathShape.dip5Pct * 0.6
          : pathShape.r15Pct * frac * 0.85
    } else if (offset <= 15) {
      const frac = (offset - 5) / 10
      retPct = pathShape.r15Pct * (0.85 + 0.15 * frac)
    } else {
      const frac = (offset - 15) / 45
      retPct =
        pathShape.r15Pct +
        (pathShape.r60Pct - pathShape.r15Pct) * frac +
        Math.sin(frac * Math.PI * 2) * 0.02
    }

    const dClose = BigInt(Math.round(Number(refD0) * (1 + retPct / 100)))
    const extraLowPct = offset >= 1 && offset <= 5 ? pathShape.dip5Pct : 0.012
    const extraHighPct = offset >= 1 && offset <= 5 ? pathShape.pop5Pct : 0.012
    const dLow =
      quality === 'observed'
        ? BigInt(
            Math.min(
              Number(dClose),
              Math.round(Number(refD0) * (1 - extraLowPct / 100)),
            ),
          )
        : dClose
    const dHigh =
      quality === 'observed'
        ? BigInt(
            Math.max(
              Number(dClose),
              Math.round(Number(refD0) * (1 + extraHighPct / 100)),
            ),
          )
        : dClose

    candles.push({
      timestamp: ts,
      offsetMinutes: offset,
      rawOpenPrice: String(cap - dClose),
      rawHighPrice: String(cap - dLow),
      rawLowPrice: String(cap - dHigh),
      rawClosePrice: String(cap - dClose),
      sampleCount: quality === 'observed' ? 58 : 1,
      revision: 1,
      priceComplete: true,
      volumeComplete: quality === 'observed',
      quality,
      tradeCount: quality === 'observed' && offset === 2 ? 2 : 0,
    })
  }

  return {
    slug,
    revision: 1,
    effectiveAt,
    windowStart: tSec - 960,
    windowEnd: tSec + 3600,
    intervalSeconds: 60,
    chainId: 42161,
    seriesId: EXPECTED_BASKET.seriesId,
    configurationHash: EXPECTED_BASKET.configurationHash,
    displayPriceCap: EXPECTED_BASKET.displayPriceCap,
    sourceType: 'published_candles',
    datasetGeneration: 671088643,
    coverageStart: tSec - 3600,
    coverageEnd: tSec + 7200,
    finalizedThrough: tSec + 3600,
    collectedAt: '2026-12-23T11:30:00Z',
    inputCursors: [],
    inputDigest: `sha256:${'a'.repeat(64)}`,
    calculationVersion: 'macro-calc-v1',
    missingOffsets: [],
    candles,
  }
}

function toSeriesRow(
  peer: PeerEvaluationInput,
  catalyst: MacroCatalyst,
  rangeBasis: MacroRangeBasis,
): MacroSeriesReleaseRow {
  const elig = evaluatePeerEligibility(peer)
  const excursion =
    peer.metrics == null
      ? null
      : rangeBasis === 'observed_ohlc'
        ? peer.metrics.earlyExcursion
        : peer.metrics.earlyExcursionCloses

  return {
    slug: peer.event.slug,
    catalyst: peer.event.catalyst,
    referencePeriod: peer.event.referencePeriod,
    effectiveAt: peer.event.effectiveAt,
    originalScheduledAt: peer.event.originalScheduledAt,
    schedulingStatus: peer.event.schedulingStatus,
    timingPrecision: peer.event.timingPrecision ?? 'confirmed_minute',
    policyAction: derivePolicyAction(peer.event, catalyst),
    contentRevision: peer.event.contentRevision,
    activeWindowRevision: peer.event.activeWindowRevision,
    overlappingReleases: peer.event.overlappingReleases,
    previousText: formatScaledValue(peer.event.values.previousAsKnown?.scaledInt ?? null, catalyst),
    consensusText: formatScaledValue(peer.event.values.consensus?.scaledInt ?? null, catalyst),
    firstActualText: formatScaledValue(peer.event.values.firstActual?.scaledInt ?? null, catalyst),
    surprise: peer.surprise,
    return15mPct: peer.metrics?.return15m.returnPct ?? null,
    return15mHasGap: peer.metrics?.return15m.hasInteriorGap ?? false,
    return60mPct: peer.metrics?.return60m.returnPct ?? null,
    return60mHasGap: peer.metrics?.return60m.hasInteriorGap ?? false,
    return90mPct: peer.metrics?.return90m?.returnPct ?? null,
    return90mHasGap: peer.metrics?.return90m?.hasInteriorGap ?? false,
    statementPresserReversal: peer.metrics?.statementPresserReversal ?? null,
    first5mRangePct: excursion?.complete ? excursion.rangeWidthPct : null,
    first5mDownsideLongPct: excursion?.complete ? excursion.downsideLongUsdPct : null,
    first5mUpsideShortPct: excursion?.complete ? excursion.upsideShortUsdPct : null,
    rangeBasis: excursion?.basis ?? 'unavailable',
    quality: peer.metrics?.aggregateQuality ?? 'unavailable',
    evidenceLabel: peer.metrics?.evidenceLabel ?? 'Price window unavailable',
    overlayPoints:
      peer.metrics?.points
        .filter((p) => !p.provisional)
        .map((p) => ({ offsetMinutes: p.offsetMinutes, returnPct: p.returnPct })) ?? [],
    fullOverlayComplete: peer.metrics?.fullOverlayComplete ?? false,
    eligibleForPrice: elig.eligibleForPrice,
    eligibleForSurprise: elig.eligibleForSurprise,
    eligibleForExcursion: elig.eligibleForExcursion,
    exclusionReasons: elig.exclusionReasons,
  }
}

interface StoryMacroDataset {
  manifest: MacroManifest
  seriesSnapshots: Partial<Record<MacroCatalystKey, MacroSeriesSnapshot>>
  eventSnapshots: Record<string, MacroEventSnapshot>
}

function buildStoryDataset(enrichedPeers = false): StoryMacroDataset {
  const catalystByKey = new Map<MacroCatalystKey, MacroCatalyst>(
    CATALYSTS.catalysts.map((c) => [c.key, c]),
  )

  const windowsBySlug = new Map<string, MacroWindowFile>([
    [DEC4_WINDOW.slug, DEC4_WINDOW],
    [DEC10_WINDOW.slug, DEC10_WINDOW],
  ])

  // Clone base events; optionally enrich 6 historical CPI & NFP peers with
  // Storybook-only consensus/actual/window fixtures so ScenarioMatrix & IQR bands render richly.
  const events: MacroEventRecord[] = BASE_EVENTS.events.map((ev) => structuredClone(ev))

  if (enrichedPeers) {
    const storyCpiScenarios: Record<
      string,
      {
        prev: number
        cons: number
        act: number
        shape: { r15Pct: number; r60Pct: number; dip5Pct: number; pop5Pct: number }
      }
    > = {
      'cpi-2026-12-10': {
        prev: 2,
        cons: 2,
        act: -1,
        shape: { r15Pct: 0.1, r60Pct: 0.23, dip5Pct: 0.11, pop5Pct: 0.16 },
      },
      'cpi-2026-11-12': {
        prev: 3,
        cons: 2,
        act: 4,
        shape: { r15Pct: 0.34, r60Pct: 0.42, dip5Pct: 0.08, pop5Pct: 0.26 },
      },
      'cpi-2026-10-14': {
        prev: 2,
        cons: 2,
        act: 3,
        shape: { r15Pct: 0.26, r60Pct: 0.19, dip5Pct: 0.12, pop5Pct: 0.22 },
      },
      'cpi-2026-09-11': {
        prev: 2,
        cons: 2,
        act: 2,
        shape: { r15Pct: 0.04, r60Pct: -0.06, dip5Pct: 0.15, pop5Pct: 0.14 },
      },
      'cpi-2026-08-12': {
        prev: 3,
        cons: 3,
        act: 1,
        shape: { r15Pct: -0.31, r60Pct: -0.22, dip5Pct: 0.28, pop5Pct: 0.09 },
      },
      'cpi-2026-07-14': {
        prev: 2,
        cons: 2,
        act: 0,
        shape: { r15Pct: -0.24, r60Pct: -0.38, dip5Pct: 0.22, pop5Pct: 0.11 },
      },
      'cpi-2026-06-10': {
        prev: 2,
        cons: 1,
        act: 3,
        shape: { r15Pct: 0.29, r60Pct: 0.35, dip5Pct: 0.09, pop5Pct: 0.21 },
      },
    }

    const storyNfpScenarios: Record<
      string,
      {
        prev: number
        cons: number
        act: number
        shape: { r15Pct: number; r60Pct: number; dip5Pct: number; pop5Pct: number }
      }
    > = {
      'nfp-2026-12-04': {
        prev: 119,
        cons: 120,
        act: -6,
        shape: { r15Pct: -0.37, r60Pct: -0.17, dip5Pct: 0.39, pop5Pct: 0.0 },
      },
      'nfp-2026-11-06': {
        prev: 142,
        cons: 150,
        act: 215,
        shape: { r15Pct: 0.32, r60Pct: 0.28, dip5Pct: 0.11, pop5Pct: 0.27 },
      },
      'nfp-2026-10-02': {
        prev: 138,
        cons: 140,
        act: 185,
        shape: { r15Pct: 0.24, r60Pct: 0.31, dip5Pct: 0.09, pop5Pct: 0.19 },
      },
      'nfp-2026-09-04': {
        prev: 145,
        cons: 145,
        act: 145,
        shape: { r15Pct: -0.05, r60Pct: 0.08, dip5Pct: 0.18, pop5Pct: 0.16 },
      },
      'nfp-2026-08-07': {
        prev: 160,
        cons: 155,
        act: 92,
        shape: { r15Pct: -0.28, r60Pct: -0.34, dip5Pct: 0.31, pop5Pct: 0.07 },
      },
      'nfp-2026-07-02': {
        prev: 130,
        cons: 145,
        act: 205,
        shape: { r15Pct: 0.41, r60Pct: 0.22, dip5Pct: 0.14, pop5Pct: 0.33 },
      },
      'nfp-2026-06-05': {
        prev: 152,
        cons: 150,
        act: 88,
        shape: { r15Pct: -0.19, r60Pct: -0.12, dip5Pct: 0.24, pop5Pct: 0.09 },
      },
    }

    for (const ev of events) {
      if (ev.slug === 'nfp-2027-01-08') {
        ev.values.consensus = {
          scaledInt: 140,
          sourceLabel: 'Storybook demo consensus (pre-release)',
          sourceUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
          publishedAt: '2027-01-07T15:00:00Z',
          capturedAt: '2027-01-07T15:05:00Z',
          pollDefinition: 'Median economist forecast (Storybook fixture)',
          vintageAt: '2027-01-07T15:00:00Z',
          lockedAt: null,
        }
        continue
      }
      if (ev.slug === 'cpi-2027-01-13') {
        ev.values.consensus = {
          scaledInt: 2,
          sourceLabel: 'Storybook demo consensus (pre-release)',
          sourceUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
          publishedAt: '2027-01-12T15:00:00Z',
          capturedAt: '2027-01-12T15:05:00Z',
          pollDefinition: 'Median economist forecast (Storybook fixture)',
          vintageAt: '2027-01-12T15:00:00Z',
          lockedAt: null,
        }
        continue
      }
      const patch = storyCpiScenarios[ev.slug] ?? storyNfpScenarios[ev.slug]
      if (!patch || !ev.effectiveAt) continue
      const preReleaseIso = new Date(Date.parse(ev.effectiveAt) - 24 * 3600_000).toISOString()
      ev.values.previousAsKnown = {
        scaledInt: patch.prev,
        sourceLabel: 'BLS archive',
        sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
        publishedAt: preReleaseIso,
        capturedAt: preReleaseIso,
      }
      ev.values.consensus = {
        scaledInt: patch.cons,
        sourceLabel: 'Storybook demo poll vintage',
        sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
        publishedAt: preReleaseIso,
        capturedAt: preReleaseIso,
        pollDefinition: 'Median economist forecast (Storybook fixture)',
        vintageAt: preReleaseIso,
        lockedAt: ev.effectiveAt,
      }
      if (!ev.values.firstActual) {
        ev.values.firstActual = {
          scaledInt: patch.act,
          sourceLabel: 'BLS archive (Storybook fixture)',
          sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
          publishedAt: ev.effectiveAt,
          capturedAt: ev.effectiveAt,
          verifiedAt: ev.effectiveAt,
        }
      }
      if (!windowsBySlug.has(ev.slug)) {
        ev.activeWindowRevision = 1
        windowsBySlug.set(
          ev.slug,
          buildSyntheticWindow(
            ev.slug,
            ev.effectiveAt,
            patch.shape,
            ev.catalyst === 'cpi' ? 'observed' : 'legacy_sampled',
          ),
        )
      }
    }
  }

  const evalBySlug = new Map<string, PeerEvaluationInput>()
  for (const ev of events) {
    const cat = catalystByKey.get(ev.catalyst)
    if (!cat) continue
    const win = windowsBySlug.get(ev.slug) ?? null
    const metrics = win
      ? computeWindowMetrics({
          effectiveAt: win.effectiveAt,
          displayPriceCap: win.displayPriceCap,
          sourceType: win.sourceType,
          finalizedCandles: win.candles,
        })
      : null
    evalBySlug.set(ev.slug, {
      event: ev,
      window: win,
      metrics,
      surprise: classifySurprise(ev, cat),
      expectedBasket: EXPECTED_BASKET,
    })
  }

  const seriesSnapshots: Partial<Record<MacroCatalystKey, MacroSeriesSnapshot>> = {}
  const hubSummaries: MacroManifest['hubSummaries'] = {}
  const seriesAssets: Partial<Record<MacroCatalystKey, string>> = {
    nfp: '/macro/assets/series-nfp-story.json',
    cpi: '/macro/assets/series-cpi-story.json',
  }
  const coverageSummary: MacroManifest['coverageSummary'] = {}

  const sortedDesc = [...events].sort(
    (a, b) =>
      Date.parse(b.effectiveAt ?? b.originalScheduledAt) -
      Date.parse(a.effectiveAt ?? a.originalScheduledAt),
  )

  for (const catalyst of CATALYSTS.catalysts) {
    const seriesEvents = sortedDesc.filter((e) => e.catalyst === catalyst.key)
    const pastEvents = seriesEvents.filter((e) => e.schedulingStatus === 'released')
    const cohortPeers = pastEvents
      .slice(0, 12)
      .flatMap((e) => {
        const p = evalBySlug.get(e.slug)
        return p ? [p] : []
      })
    const cohort = buildCohortComparison(catalyst, cohortPeers)
    const releases = seriesEvents.flatMap((e) => {
      const p = evalBySlug.get(e.slug)
      return p ? [toSeriesRow(p, catalyst, cohort.rangeBasis)] : []
    })
    const hubSummary = buildHubSeriesSummary(catalyst.key, cohort, releases, {
      windowPostMinutes: catalyst.windowPostMinutes ?? 60,
      activeHorizonMonths: 12,
    })
    hubSummaries[catalyst.key] = hubSummary
    seriesSnapshots[catalyst.key] = {
      schemaVersion: 1,
      publicationId: 'macro-story-r1',
      asOf: '2026-12-23T14:30:00Z',
      catalyst,
      hubSummary,
      cohort,
      releases,
    }
    coverageSummary[catalyst.key] = {
      total: cohortPeers.length,
      price: cohort.eligiblePriceCount,
      surprise: cohort.eligibleSurpriseCount,
      excursion: cohort.eligibleExcursionCount,
    }
  }

  const chronological = [...sortedDesc].reverse()
  const eventSnapshots: Record<string, MacroEventSnapshot> = {}
  const manifestEvents: MacroManifestEventSummary[] = []

  for (const ev of sortedDesc) {
    const catalyst = catalystByKey.get(ev.catalyst)
    const evaluated = evalBySlug.get(ev.slug)
    if (!catalyst || !evaluated) continue
    const tSelf = Date.parse(ev.effectiveAt ?? ev.originalScheduledAt)
    const peerEvals = sortedDesc
      .filter(
        (o) =>
          o.catalyst === ev.catalyst &&
          o.slug !== ev.slug &&
          Date.parse(o.effectiveAt ?? o.originalScheduledAt) < tSelf,
      )
      .slice(0, 12)
      .flatMap((o) => {
        const p = evalBySlug.get(o.slug)
        return p ? [p] : []
      })
    const cohort = buildCohortComparison(catalyst, peerEvals)
    const peers = peerEvals.map((p) => toSeriesRow(p, catalyst, cohort.rangeBasis))
    const priorReturns = peerEvals.flatMap((p) => {
      const r = p.metrics?.return15m.returnPct
      return evaluatePeerEligibility(p).eligibleForPrice && r != null ? [r] : []
    })
    const rank15m = evaluated.metrics?.return15m.eligibleForAggregate
      ? computeAbs15mRank(evaluated.metrics.return15m.returnPct, priorReturns)
      : null

    const idx = chronological.findIndex((item) => item.slug === ev.slug)
    const nextEvent =
      chronological.slice(idx + 1).find((item) => item.schedulingStatus !== 'cancelled') ?? null
    const prevEvent =
      [...chronological.slice(0, idx)]
        .reverse()
        .find((item) => item.catalyst === ev.catalyst) ?? null

    const assetPath = `/macro/assets/event-${ev.slug}-story.json`
    eventSnapshots[ev.slug] = {
      schemaVersion: 1,
      publicationId: 'macro-story-r1',
      asOf: '2026-12-23T14:30:00Z',
      network: 'mainnet',
      catalyst,
      event: ev,
      surprise: evaluated.surprise,
      archivedWindow: evaluated.window,
      archivedMetrics: evaluated.metrics,
      cohort,
      peers,
      rank15m,
      nextEventSlug: nextEvent?.slug ?? null,
      previousEventSlug: prevEvent?.slug ?? null,
    }
    manifestEvents.push({
      slug: ev.slug,
      catalyst: ev.catalyst,
      referencePeriod: ev.referencePeriod,
      originalScheduledAt: ev.originalScheduledAt,
      effectiveAt: ev.effectiveAt,
      schedulingStatus: ev.schedulingStatus,
      scheduleNotice: ev.scheduleNotice,
      contentRevision: ev.contentRevision,
      liveEnabled: ev.liveEnabled,
      activeWindowRevision: ev.activeWindowRevision,
      hasConsensus: ev.values.consensus !== null,
      hasFirstActual: ev.values.firstActual !== null,
      surpriseLabel: evaluated.surprise.direction === 'unclassified' ? null : evaluated.surprise.label,
      return15mPct: evaluated.metrics?.return15m.returnPct ?? null,
      return60mPct: evaluated.metrics?.return60m.returnPct ?? null,
      evidenceLabel: evaluated.metrics?.evidenceLabel ?? 'Price window unavailable',
      assetPath,
      ogImagePath: `/og/macro/${ev.slug}/r${String(ev.contentRevision)}.png`,
      valuesSummary: {
        previousText: formatScaledValue(ev.values.previousAsKnown?.scaledInt ?? null, catalyst),
        consensusText: formatScaledValue(ev.values.consensus?.scaledInt ?? null, catalyst),
        firstActualText: formatScaledValue(ev.values.firstActual?.scaledInt ?? null, catalyst),
      },
    })
  }

  const manifest: MacroManifest = {
    schemaVersion: 1,
    publicationId: 'macro-story-r1',
    asOf: '2026-12-23T14:30:00Z',
    network: 'mainnet',
    features: {
      enabled: true,
      liveEnabled: true,
      exportsEnabled: true,
    },
    expectedBasket: EXPECTED_BASKET,
    reservedSlugs: CATALYSTS.reservedSlugs,
    catalysts: CATALYSTS.catalysts,
    seriesAssets,
    hubSummaries,
    coverageSummary,
    featuredDiscovery: selectFeaturedDiscovery(
      Array.from(evalBySlug.values()),
      catalystByKey,
      '2026-12-23T14:30:00Z',
    ),
    events: manifestEvents,
  }

  return { manifest, seriesSnapshots, eventSnapshots }
}

function buildLiveReactionPayload(
  slug: string,
  effectiveAt: string,
  elapsedMinutes: number,
): MacroLiveWindowPayload {
  const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
  const full = buildSyntheticWindow(
    slug,
    effectiveAt,
    { r15Pct: 0.28, r60Pct: 0.34, dip5Pct: 0.14, pop5Pct: 0.25 },
    'observed',
  )
  const finalizedMinutes = full.candles.filter((c) => c.offsetMinutes <= elapsedMinutes)
  const nextCandle = full.candles.find((c) => c.offsetMinutes === elapsedMinutes + 1) ?? null
  return {
    slug,
    effectiveAt,
    asOf: new Date((tSec + elapsedMinutes * 60 + 28) * 1000).toISOString(),
    publicationId: 'macro-story-r1',
    seriesId: EXPECTED_BASKET.seriesId,
    configurationHash: EXPECTED_BASKET.configurationHash,
    displayPriceCap: EXPECTED_BASKET.displayPriceCap,
    datasetGeneration: 671088643,
    coverageStart: tSec - 3600,
    coverageEnd: tSec + elapsedMinutes * 60,
    finalizedThrough: tSec + elapsedMinutes * 60,
    sourceType: 'published_candles',
    archived: false,
    finalizedMinutes,
    currentMinute: nextCandle
      ? { ...nextCandle, priceComplete: false, sampleCount: 24 }
      : null,
    missingOffsets: [],
  }
}

const REAL_DATASET = buildStoryDataset(false)
const ENRICHED_DATASET = buildStoryDataset(true)

/**
 * Storybook-only Phase 2 FOMC dataset demonstrating 90-minute statement + press conference windows,
 * Statement-vs-Presser Reversal classification, 12m/24m/36m cohort horizon tabs, Hike/Hold/Cut
 * filters, and overlap exclusions — without modifying production catalysts.json.
 */
function buildFomcPhase2StoryDataset(): StoryMacroDataset {
  const fomcCatalyst: MacroCatalyst = {
    key: 'fomc',
    title: 'FOMC Rate Decision & Press Conference',
    shortTitle: 'FOMC Rate Decision',
    currency: 'USD',
    category: 'central_bank',
    importance: 'tier1',
    valueDisplayMode: 'rate_pct_from_bps',
    windowPostMinutes: 90,
    secondaryHorizon: '90m',
    defaultCohortMonths: 24,
    expectationMethod: 'cme_fedwatch',
    supportsStatementPresserReversal: true,
    reporter: 'Federal Reserve',
    seriesDefinition: 'Federal Open Market Committee target federal funds upper-bound rate (stored in bps).',
    reportingUnit: 'basis points (displayed as %)',
    unitShort: '%',
    decimalScale: 2,
    comparisonRuleVersion: 'macro-compare-v1',
    officialScheduleUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
    archiveUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
    surpriseLabels: {
      positive: 'Higher than expected',
      zero: 'As expected',
      negative: 'Lower than expected',
    },
    consensusPolicy: 'Requires dated pre-release CME FedWatch modal target rate before T.',
    eventBrief: {
      whatItMeasures:
        'Target federal funds rate decision at T (18:00/19:00 UTC) followed by the Fed Chair press conference at T+30m.',
      whyItMovesUsd:
        'Surprise rate decisions or shifts in the Summary of Economic Projections and Chair Q&A directly reprice front-end US yields and PLXY.',
      whipsawDrivers:
        'Statement wording moves PLXY at T, while the T+30m press conference Q&A frequently fades or fully reverses the opening statement move.',
      companionReleases: ['FOMC Statement', 'Summary of Economic Projections (SEP)', 'Chair Press Conference (T+30m)'],
    },
  }

  const makeFomcWindow = (
    slug: string,
    effectiveAt: string,
    shape: { r15: number; r30: number; r90: number; dip5: number; pop5: number },
  ): MacroWindowFile => {
    const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
    const cap = 200_000_000n
    const refD0 = 100_000_000n
    const candles: MacroMinuteCandle[] = []
    for (let off = -15; off <= 90; off += 1) {
      const ts = tSec + (off - 1) * 60
      let retPct: number
      if (off < 0) retPct = Math.sin((off + 15) * 0.4) * 0.012
      else if (off === 0) retPct = 0
      else if (off <= 15) retPct = (shape.r15 * off) / 15
      else if (off <= 30) retPct = shape.r15 + ((shape.r30 - shape.r15) * (off - 15)) / 15
      else {
        const frac = (off - 30) / 60
        retPct = shape.r30 + (shape.r90 - shape.r30) * frac + Math.sin(frac * Math.PI * 2) * 0.018
      }
      const dClose = BigInt(Math.round(Number(refD0) * (1 + retPct / 100)))
      const extraLow = off >= 1 && off <= 5 ? shape.dip5 : 0.01
      const extraHigh = off >= 1 && off <= 5 ? shape.pop5 : 0.01
      const dLow = BigInt(Math.min(Number(dClose), Math.round(Number(refD0) * (1 - extraLow / 100))))
      const dHigh = BigInt(Math.max(Number(dClose), Math.round(Number(refD0) * (1 + extraHigh / 100))))
      candles.push({
        timestamp: ts,
        offsetMinutes: off,
        rawOpenPrice: String(cap - dClose),
        rawHighPrice: String(cap - dLow),
        rawLowPrice: String(cap - dHigh),
        rawClosePrice: String(cap - dClose),
        sampleCount: 54,
        revision: 1,
        priceComplete: true,
        volumeComplete: true,
        quality: 'observed',
        tradeCount: off === 2 || off === 34 ? 3 : 0,
      })
    }
    return {
      slug,
      revision: 1,
      effectiveAt,
      windowStart: tSec - 960,
      windowEnd: tSec + 5400,
      intervalSeconds: 60,
      chainId: 42161,
      seriesId: EXPECTED_BASKET.seriesId,
      configurationHash: EXPECTED_BASKET.configurationHash,
      displayPriceCap: EXPECTED_BASKET.displayPriceCap,
      sourceType: 'published_candles',
      datasetGeneration: 671088643,
      coverageStart: tSec - 3600,
      coverageEnd: tSec + 7200,
      finalizedThrough: tSec + 5400,
      collectedAt: '2026-12-23T11:30:00Z',
      inputCursors: [],
      inputDigest: `sha256:${'f'.repeat(64)}`,
      calculationVersion: 'macro-calc-v1',
      missingOffsets: [],
      candles,
    }
  }

  const meetings = [
    { slug: 'fomc-2026-12-16', period: '2026-12', at: '2026-12-16T19:00:00Z', prev: 450, cons: 425, act: 425, overlaps: [], shape: { r15: 0.31, r30: 0.28, r90: -0.24, dip5: 0.08, pop5: 0.25 } },
    { slug: 'fomc-2026-11-05', period: '2026-11', at: '2026-11-05T19:00:00Z', prev: 450, cons: 450, act: 450, overlaps: ['US Retail Sales'], shape: { r15: -0.26, r30: -0.22, r90: 0.14, dip5: 0.24, pop5: 0.09 } },
    { slug: 'fomc-2026-09-17', period: '2026-09', at: '2026-09-17T18:00:00Z', prev: 475, cons: 450, act: 450, overlaps: [], shape: { r15: 0.24, r30: 0.21, r90: 0.07, dip5: 0.09, pop5: 0.21 } },
    { slug: 'fomc-2026-07-29', period: '2026-07', at: '2026-07-29T18:00:00Z', prev: 475, cons: 475, act: 475, overlaps: [], shape: { r15: 0.19, r30: 0.22, r90: 0.36, dip5: 0.07, pop5: 0.18 } },
    { slug: 'fomc-2026-06-18', period: '2026-06', at: '2026-06-18T18:00:00Z', prev: 475, cons: 475, act: 475, overlaps: [], shape: { r15: -0.21, r30: -0.18, r90: 0.12, dip5: 0.22, pop5: 0.06 } },
    { slug: 'fomc-2025-12-17', period: '2025-12', at: '2025-12-17T19:00:00Z', prev: 500, cons: 475, act: 475, overlaps: [], shape: { r15: 0.28, r30: 0.26, r90: -0.15, dip5: 0.11, pop5: 0.24 } },
    { slug: 'fomc-2025-09-17', period: '2025-09', at: '2025-09-17T18:00:00Z', prev: 525, cons: 500, act: 500, overlaps: [], shape: { r15: -0.32, r30: -0.28, r90: -0.41, dip5: 0.29, pop5: 0.08 } },
    { slug: 'fomc-2025-05-07', period: '2025-05', at: '2025-05-07T18:00:00Z', prev: 525, cons: 525, act: 525, overlaps: [], shape: { r15: 0.22, r30: 0.2, r90: 0.09, dip5: 0.1, pop5: 0.19 } },
  ]

  const windowsMap = new Map<string, MacroWindowFile>(
    meetings.map((m) => [`${m.slug}/1`, makeFomcWindow(m.slug, m.at, m.shape)]),
  )

  const fomcEvents: MacroEventRecord[] = [
    {
      slug: 'fomc-2027-01-27',
      catalyst: 'fomc',
      referencePeriod: '2027-01',
      originalScheduledAt: '2027-01-27T19:00:00Z',
      effectiveAt: '2027-01-27T19:00:00Z',
      timingPrecision: 'confirmed_minute',
      markers: [
        { offsetMinutes: 30, atIso: '2027-01-27T19:30:00Z', kind: 'press_conference', label: 'Presser (+30m)' },
      ],
      schedulingStatus: 'scheduled',
      scheduleNotice: null,
      scheduleHistory: [],
      scheduleSource: { label: 'Federal Reserve FOMC Calendar', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
      checkedAt: '2026-12-23T12:00:00Z',
      contentRevision: 1,
      supersededRevision: null,
      published: true,
      network: 'all',
      liveEnabled: true,
      overlappingReleases: [],
      values: {
        previousAsKnown: {
          scaledInt: 425,
          sourceLabel: 'Federal Reserve',
          sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
          publishedAt: '2026-12-16T19:00:00Z',
          capturedAt: '2026-12-23T12:00:00Z',
        },
        consensus: {
          scaledInt: 425,
          sourceLabel: 'CME FedWatch (Storybook fixture)',
          sourceUrl: 'https://www.cmegroup.com/markets/interest-rates/cme-fedwatch-tool.html',
          publishedAt: '2026-12-23T11:00:00Z',
          capturedAt: '2026-12-23T11:05:00Z',
          pollDefinition: 'CME FedWatch modal target rate',
          vintageAt: '2026-12-23T11:00:00Z',
          lockedAt: null,
          expectationMethod: 'cme_fedwatch',
        },
        firstActual: null,
        revisions: [],
        corrections: [],
        secondaryContext: [],
      },
      activeWindowRevision: null,
      frozenComparisonSet: null,
    },
    ...meetings.map((m) => {
      const preIso = new Date(Date.parse(m.at) - 24 * 3600_000).toISOString().replace('.000Z', 'Z')
      const presserIso = new Date(Date.parse(m.at) + 30 * 60_000).toISOString().replace('.000Z', 'Z')
      return {
        slug: m.slug,
        catalyst: 'fomc' as const,
        referencePeriod: m.period,
        originalScheduledAt: m.at,
        effectiveAt: m.at,
        timingPrecision: 'confirmed_minute' as const,
        markers: [
          { offsetMinutes: 30, atIso: presserIso, kind: 'press_conference' as const, label: 'Presser (+30m)' },
        ],
        schedulingStatus: 'released' as const,
        scheduleNotice: null,
        scheduleHistory: [],
        scheduleSource: { label: 'Federal Reserve FOMC Calendar', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
        checkedAt: '2026-12-23T12:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'all' as const,
        liveEnabled: false,
        overlappingReleases: m.overlaps,
        values: {
          previousAsKnown: {
            scaledInt: m.prev,
            sourceLabel: 'Federal Reserve',
            sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            publishedAt: preIso,
            capturedAt: preIso,
          },
          consensus: {
            scaledInt: m.cons,
            sourceLabel: 'CME FedWatch (Storybook fixture)',
            sourceUrl: 'https://www.cmegroup.com/markets/interest-rates/cme-fedwatch-tool.html',
            publishedAt: preIso,
            capturedAt: preIso,
            pollDefinition: 'CME FedWatch modal target rate',
            vintageAt: preIso,
            lockedAt: m.at,
            expectationMethod: 'cme_fedwatch' as const,
          },
          firstActual: {
            scaledInt: m.act,
            sourceLabel: 'Federal Reserve',
            sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            publishedAt: m.at,
            capturedAt: m.at,
            verifiedAt: m.at,
          },
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: 1,
        frozenComparisonSet: null,
      }
    }),
  ]

  const asOfIso = '2026-12-23T14:30:00Z'
  const asOfMs = Date.parse(asOfIso)
  const evalBySlug = new Map<string, PeerEvaluationInput>()
  for (const ev of fomcEvents) {
    const win = windowsMap.get(`${ev.slug}/1`) ?? null
    const metrics = win
      ? computeWindowMetrics({
          effectiveAt: win.effectiveAt,
          displayPriceCap: win.displayPriceCap,
          sourceType: win.sourceType,
          finalizedCandles: win.candles,
          windowPostMinutes: 90,
          supportsStatementPresserReversal: true,
        })
      : null
    evalBySlug.set(ev.slug, {
      event: ev,
      window: win,
      metrics,
      surprise: classifySurprise(ev, fomcCatalyst),
      expectedBasket: EXPECTED_BASKET,
    })
  }

  const sortedDesc = [...fomcEvents].sort(
    (a, b) =>
      Date.parse(b.effectiveAt ?? b.originalScheduledAt) -
      Date.parse(a.effectiveAt ?? a.originalScheduledAt),
  )
  const pastEvents = sortedDesc.filter((e) => e.schedulingStatus === 'released')

  const cutoff12m = subtractUtcMonthsMs(asOfMs, 12)
  const cutoff24m = subtractUtcMonthsMs(asOfMs, 24)
  const cutoff36m = subtractUtcMonthsMs(asOfMs, 36)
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

  const cohortsByHorizon = {} as Record<MacroCohortHorizonKey, MacroHorizonCohortEntry>
  for (const spec of horizonSpecs) {
    const inHorizon = pastEvents.filter((e) => {
      const t = Date.parse(e.effectiveAt ?? e.originalScheduledAt)
      return Number.isFinite(t) && t >= spec.cutoffMs
    })
    const peers = inHorizon.flatMap((e) => {
      const p = evalBySlug.get(e.slug)
      return p ? [p] : []
    })
    const hCohort = buildCohortComparison(fomcCatalyst, peers, { horizonMonths: spec.months })
    const hasDeeper =
      spec.prevCutoffMs === null
        ? inHorizon.length > 0
        : inHorizon.some((e) => {
            const t = Date.parse(e.effectiveAt ?? e.originalScheduledAt)
            return Number.isFinite(t) && t < (spec.prevCutoffMs ?? Number.NEGATIVE_INFINITY)
          })
    cohortsByHorizon[spec.key] = {
      horizonKey: spec.key,
      months: spec.months,
      available: hasDeeper,
      eligiblePriceCount: hCohort.eligiblePriceCount,
      totalInventoriedInHorizon: inHorizon.length,
      cohort: hCohort,
    }
  }

  const effectiveDefaultKey: MacroCohortHorizonKey = cohortsByHorizon['24m'].available ? '24m' : '12m'
  const effectiveDefaultMonths: MacroCohortHorizonMonths = effectiveDefaultKey === '24m' ? 24 : 12
  const seriesCohort = cohortsByHorizon[effectiveDefaultKey].cohort
  const seriesReleases = sortedDesc.flatMap((e) => {
    const p = evalBySlug.get(e.slug)
    return p ? [toSeriesRow(p, fomcCatalyst, seriesCohort.rangeBasis)] : []
  })
  const hubSummary = buildHubSeriesSummary('fomc', seriesCohort, seriesReleases, {
    windowPostMinutes: 90,
    activeHorizonMonths: effectiveDefaultMonths,
  })
  const seriesSnapshots: Partial<Record<MacroCatalystKey, MacroSeriesSnapshot>> = {
    fomc: {
      schemaVersion: 1,
      publicationId: 'macro-story-fomc-p2',
      asOf: asOfIso,
      catalyst: fomcCatalyst,
      defaultHorizonMonths: effectiveDefaultMonths,
      hubSummary,
      cohort: seriesCohort,
      cohortsByHorizon,
      releases: seriesReleases,
    },
  }

  const chronological = [...sortedDesc].reverse()
  const eventSnapshots: Record<string, MacroEventSnapshot> = {}
  const manifestEvents: MacroManifestEventSummary[] = []

  for (const ev of sortedDesc) {
    const evaluated = evalBySlug.get(ev.slug)
    if (!evaluated) continue
    const tSelf = Date.parse(ev.effectiveAt ?? ev.originalScheduledAt)
    const peerEvals = sortedDesc
      .filter(
        (o) =>
          o.slug !== ev.slug &&
          Date.parse(o.effectiveAt ?? o.originalScheduledAt) < tSelf,
      )
      .flatMap((o) => {
        const p = evalBySlug.get(o.slug)
        return p ? [p] : []
      })
    const evCohort = buildCohortComparison(fomcCatalyst, peerEvals)
    const peers = peerEvals.map((p) => toSeriesRow(p, fomcCatalyst, evCohort.rangeBasis))
    const priorReturns = peerEvals.flatMap((p) => {
      const r = p.metrics?.return15m.returnPct
      return evaluatePeerEligibility(p).eligibleForPrice && r != null ? [r] : []
    })
    const rank15m = evaluated.metrics?.return15m.eligibleForAggregate
      ? computeAbs15mRank(evaluated.metrics.return15m.returnPct, priorReturns)
      : null
    const idx = chronological.findIndex((item) => item.slug === ev.slug)
    const nextEvent = chronological.slice(idx + 1).at(0) ?? null
    const prevEvent = [...chronological.slice(0, idx)].reverse().at(0) ?? null
    const assetPath = `/macro/assets/event-${ev.slug}-story.json`
    const policyAction = derivePolicyAction(ev, fomcCatalyst)

    eventSnapshots[ev.slug] = {
      schemaVersion: 1,
      publicationId: 'macro-story-fomc-p2',
      asOf: asOfIso,
      network: 'mainnet',
      catalyst: fomcCatalyst,
      event: ev,
      policyAction,
      surprise: evaluated.surprise,
      archivedWindow: evaluated.window,
      archivedMetrics: evaluated.metrics,
      cohort: evCohort,
      peers,
      rank15m,
      nextEventSlug: nextEvent?.slug ?? null,
      previousEventSlug: prevEvent?.slug ?? null,
    }
    manifestEvents.push({
      slug: ev.slug,
      catalyst: 'fomc',
      referencePeriod: ev.referencePeriod,
      originalScheduledAt: ev.originalScheduledAt,
      effectiveAt: ev.effectiveAt,
      timingPrecision: 'confirmed_minute',
      windowPostMinutes: 90,
      policyAction,
      schedulingStatus: ev.schedulingStatus,
      scheduleNotice: ev.scheduleNotice,
      overlappingReleases: ev.overlappingReleases,
      contentRevision: ev.contentRevision,
      liveEnabled: ev.liveEnabled,
      activeWindowRevision: ev.activeWindowRevision,
      hasConsensus: ev.values.consensus !== null,
      hasFirstActual: ev.values.firstActual !== null,
      surpriseLabel: evaluated.surprise.direction === 'unclassified' ? null : evaluated.surprise.label,
      return15mPct: evaluated.metrics?.return15m.returnPct ?? null,
      return60mPct: evaluated.metrics?.return60m.returnPct ?? null,
      return90mPct: evaluated.metrics?.return90m?.returnPct ?? null,
      evidenceLabel: evaluated.metrics?.evidenceLabel ?? 'Price window unavailable',
      assetPath,
      ogImagePath: `/og/macro/${ev.slug}/r${String(ev.contentRevision)}.png`,
      valuesSummary: {
        previousText: formatScaledValue(ev.values.previousAsKnown?.scaledInt ?? null, fomcCatalyst),
        consensusText: formatScaledValue(ev.values.consensus?.scaledInt ?? null, fomcCatalyst),
        firstActualText: formatScaledValue(ev.values.firstActual?.scaledInt ?? null, fomcCatalyst),
      },
    })
  }

  const manifest: MacroManifest = {
    schemaVersion: 1,
    publicationId: 'macro-story-fomc-p2',
    asOf: asOfIso,
    network: 'mainnet',
    features: { enabled: true, liveEnabled: true, exportsEnabled: true },
    expectedBasket: EXPECTED_BASKET,
    reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
    catalysts: [fomcCatalyst],
    seriesAssets: { fomc: '/macro/assets/series-fomc-story.json' },
    hubSummaries: { fomc: hubSummary },
    coverageSummary: {
      fomc: {
        total: pastEvents.length,
        price: seriesCohort.eligiblePriceCount,
        surprise: seriesCohort.eligibleSurpriseCount,
        excursion: seriesCohort.eligibleExcursionCount,
      },
    },
    events: manifestEvents,
  }

  return { manifest, seriesSnapshots, eventSnapshots }
}

const FOMC_PHASE2_DATASET = buildFomcPhase2StoryDataset()

/**
 * Storybook-only Phase 2b Global Multi-Currency dataset (USD NFP/CPI/PPI + FOMC + EUR ECB + JPY BoJ)
 * showcasing Currency (All/USD/EUR/JPY), Importance (All/Tier 1), Upcoming Quarter grouped calendar,
 * ECB+PPI overlap badges, inverse-USD polarity notes, and BoJ dual-window (Tokyo session + presser).
 */
function buildGlobalPhase2bStoryDataset(): StoryMacroDataset {
  const asOfIso = '2026-12-23T14:30:00Z'
  const ppiCat: MacroCatalyst = {
    key: 'ppi',
    title: 'US Producer Price Index (PPI)',
    shortTitle: 'US PPI',
    currency: 'USD',
    category: 'data_release',
    importance: 'tier2',
    valueDisplayMode: 'signed_change',
    windowPostMinutes: 60,
    secondaryHorizon: '60m',
    defaultCohortMonths: 12,
    expectationMethod: 'economist_survey',
    supportsStatementPresserReversal: false,
    reporter: 'BLS',
    seriesDefinition: 'First reported SA monthly change in Final Demand PPI.',
    reportingUnit: 'tenths of a percentage point',
    unitShort: '%',
    decimalScale: 1,
    comparisonRuleVersion: 'macro-compare-v1',
    officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
    archiveUrl: 'https://www.bls.gov/ppi/',
    surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
    consensusPolicy: 'Requires dated pre-release survey estimate.',
    eventBrief: {
      whatItMeasures: 'Monthly wholesale inflation across US producers (Final Demand PPI).',
      whyItMovesUsd: 'Hotter wholesale prices feed into PCE inflation expectations, lifting yields and PLXY.',
      whipsawDrivers: 'Core PPI and trade-services components print simultaneously.',
      companionReleases: ['Core PPI (ex food & energy)'],
    },
  }
  const ecbCat: MacroCatalyst = {
    key: 'ecb',
    title: 'ECB Deposit Rate & Press Conference',
    shortTitle: 'ECB Rate Decision',
    currency: 'EUR',
    category: 'central_bank',
    importance: 'tier1',
    valueDisplayMode: 'rate_pct_from_bps',
    windowPostMinutes: 90,
    secondaryHorizon: '90m',
    defaultCohortMonths: 24,
    expectationMethod: 'ois_modal',
    supportsStatementPresserReversal: true,
    reporter: 'ECB',
    seriesDefinition: 'ECB Governing Council deposit facility rate in bps.',
    reportingUnit: 'basis points',
    unitShort: '%',
    decimalScale: 2,
    comparisonRuleVersion: 'macro-compare-v1',
    officialScheduleUrl: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html',
    archiveUrl: 'https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html',
    surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
    consensusPolicy: 'Requires dated pre-release OIS modal deposit rate.',
    eventBrief: {
      whatItMeasures: 'Eurozone deposit facility rate decision at 13:15 UTC with President Q&A at +30m.',
      whyItMovesUsd: 'EUR represents 57.6% of PLXY — a hawkish ECB lifts EUR/USD and pulls PLXY lower.',
      whipsawDrivers: 'US 13:30 UTC macro releases frequently overlap directly with the ECB statement.',
      companionReleases: ['ECB Monetary Policy Statement', 'President Press Conference (+30m)'],
    },
  }
  const bojCat: MacroCatalyst = {
    key: 'boj',
    title: 'Bank of Japan Policy Decision',
    shortTitle: 'BoJ Rate Decision',
    currency: 'JPY',
    category: 'central_bank',
    importance: 'tier1',
    valueDisplayMode: 'rate_pct_from_bps',
    windowPostMinutes: 60,
    secondaryHorizon: '60m',
    defaultCohortMonths: 24,
    expectationMethod: 'ois_modal',
    supportsStatementPresserReversal: false,
    reporter: 'BoJ',
    seriesDefinition: 'BoJ uncollateralized overnight call target rate in bps.',
    reportingUnit: 'basis points',
    unitShort: '%',
    decimalScale: 2,
    comparisonRuleVersion: 'macro-compare-v1',
    officialScheduleUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
    archiveUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
    surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
    consensusPolicy: 'Requires dated 02:00 UTC OIS modal target rate.',
    eventBrief: {
      whatItMeasures: 'BoJ overnight policy rate announced during Tokyo hours (02:30–04:30 UTC), with a fixed 06:30 UTC press conference.',
      whyItMovesUsd: 'JPY is 13.6% of PLXY — hawkish BoJ tightening strengthens JPY and pulls PLXY lower.',
      whipsawDrivers: 'Decision timing varies across Tokyo lunch; Governor Q&A at 06:30 UTC often sets the second leg.',
      companionReleases: ['BoJ Outlook Report', 'Governor Press Conference (06:30 UTC)'],
    },
  }

  const fomcCat = FOMC_PHASE2_DATASET.manifest.catalysts[0]
  // This story supplies its own PPI and policy meetings. Keep only the
  // payroll and CPI releases from the shared catalog, which now has all six.
  const baseSeries = (key: MacroCatalystKey) => key === 'nfp' || key === 'cpi'
  const allCatalysts: MacroCatalyst[] = [
    ...ENRICHED_DATASET.manifest.catalysts.filter(({ key }) => baseSeries(key)),
    ppiCat,
    fomcCat,
    ecbCat,
    bojCat,
  ]

  // Build BoJ Dec 18 2026 dual-window replay (Tokyo raw_plxy + 06:30 UTC presser)
  const bojSessionStart = Math.floor(Date.parse('2026-12-18T02:30:00Z') / 1000)
  const bojSessionEnd = Math.floor(Date.parse('2026-12-18T04:30:00Z') / 1000)
  const cap = 200_000_000n
  const bojSessionCandles: MacroMinuteCandle[] = Array.from({ length: 120 }, (_, i) => {
    const wave =
      i < 42
        ? Math.sin(i * 0.25) * 0.0004
        : -0.0032 * Math.min(1, (i - 42) / 14) + Math.sin(i * 0.18) * 0.0005
    const dClose = BigInt(Math.round(1.045e8 * (1 + wave)))
    const raw = (cap - dClose).toString()
    return {
      timestamp: bojSessionStart + i * 60,
      offsetMinutes: i,
      rawOpenPrice: raw,
      rawHighPrice: (cap - dClose + 18_000n).toString(),
      rawLowPrice: (cap - dClose - 18_000n).toString(),
      rawClosePrice: raw,
      sampleCount: 48,
      quality: 'observed',
      revision: 1,
      priceComplete: true,
      volumeComplete: true,
      tradeCount: i === 44 ? 4 : 0,
    }
  })
  const bojSessionWindow: MacroWindowFile = {
    slug: 'boj-2026-12-18',
    revision: 1,
    windowPart: 'decision',
    effectiveAt: null,
    windowStart: bojSessionStart,
    windowEnd: bojSessionEnd,
    intervalSeconds: 60,
    chainId: 42161,
    seriesId: EXPECTED_BASKET.seriesId,
    configurationHash: EXPECTED_BASKET.configurationHash,
    displayPriceCap: EXPECTED_BASKET.displayPriceCap,
    sourceType: 'published_candles',
    datasetGeneration: 671088643,
    coverageStart: bojSessionStart - 3600,
    coverageEnd: bojSessionEnd + 3600,
    finalizedThrough: bojSessionEnd,
    collectedAt: asOfIso,
    inputCursors: [],
    inputDigest: `sha256:${'e'.repeat(64)}`,
    calculationVersion: 'macro-calc-v1',
    missingOffsets: [],
    candles: bojSessionCandles,
  }
  const bojPresserWindow = buildSyntheticWindow(
    'boj-2026-12-18',
    '2026-12-18T06:30:00Z',
    { r15Pct: -0.22, r60Pct: -0.34, dip5Pct: 0.26, pop5Pct: 0.07 },
    'observed',
  )
  bojPresserWindow.windowPart = 'press_conference'

  const bojSessionMetrics = computeWindowMetrics({
    effectiveAt: null,
    displayPriceCap: bojSessionWindow.displayPriceCap,
    sourceType: 'published_candles',
    finalizedCandles: bojSessionWindow.candles,
    mode: 'raw_plxy',
    windowStart: bojSessionStart,
    windowEnd: bojSessionEnd,
  })
  const bojPresserMetrics = computeWindowMetrics({
    effectiveAt: '2026-12-18T06:30:00Z',
    displayPriceCap: bojPresserWindow.displayPriceCap,
    sourceType: 'published_candles',
    finalizedCandles: bojPresserWindow.candles,
  })

  const bojPastEvent: MacroEventRecord = {
    slug: 'boj-2026-12-18',
    catalyst: 'boj',
    referencePeriod: '2026-12',
    originalScheduledAt: '2026-12-18T03:00:00Z',
    effectiveAt: null,
    timingPrecision: 'day_only',
    sessionWindow: {
      startAt: '2026-12-18T02:30:00Z',
      endAt: '2026-12-18T04:30:00Z',
      label: 'Tokyo session (02:30–04:30 UTC)',
    },
    pressConferenceWindow: {
      scheduledAt: '2026-12-18T06:30:00Z',
      startAt: '2026-12-18T06:14:00Z',
      endAt: '2026-12-18T07:30:00Z',
      label: 'BoJ Press Conference (06:30 UTC)',
    },
    activePressConferenceWindowRevision: 1,
    schedulingStatus: 'released',
    scheduleNotice:
      'Decision released during Tokyo trading hours without a fixed minute; toggle between Decision Window (absolute PLXY) and Press Conference (06:30 UTC minute-aligned).',
    scheduleHistory: [],
    scheduleSource: { label: 'Bank of Japan', url: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm' },
    checkedAt: asOfIso,
    contentRevision: 1,
    supersededRevision: null,
    published: true,
    network: 'all',
    liveEnabled: false,
    overlappingReleases: [],
    values: {
      previousAsKnown: {
        scaledInt: 50,
        sourceLabel: 'BoJ',
        sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
        publishedAt: '2026-10-30T03:00:00Z',
        capturedAt: asOfIso,
      },
      consensus: {
        scaledInt: 75,
        sourceLabel: 'OIS modal (Storybook fixture)',
        sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
        publishedAt: '2026-12-18T02:00:00Z',
        capturedAt: '2026-12-18T02:00:00Z',
        pollDefinition: '02:00 UTC JPY OIS modal target rate',
        vintageAt: '2026-12-18T02:00:00Z',
        lockedAt: '2026-12-18T02:30:00Z',
        expectationMethod: 'ois_modal',
      },
      firstActual: {
        scaledInt: 75,
        sourceLabel: 'Bank of Japan Statement',
        sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
        publishedAt: '2026-12-18T03:12:00Z',
        capturedAt: '2026-12-18T03:15:00Z',
        verifiedAt: '2026-12-18T03:15:00Z',
      },
      revisions: [],
      corrections: [],
      secondaryContext: [],
    },
    activeWindowRevision: 1,
    frozenComparisonSet: null,
  }

  const emptyCohort = (cat: MacroCatalyst) => buildCohortComparison(cat, [])
  const ppiCohort = emptyCohort(ppiCat)
  const ecbCohort = emptyCohort(ecbCat)
  const bojCohort = emptyCohort(bojCat)

  const extraManifestEvents: MacroManifestEventSummary[] = [
    {
      slug: 'ppi-2027-01-14',
      catalyst: 'ppi',
      referencePeriod: '2026-12',
      originalScheduledAt: '2027-01-14T13:30:00Z',
      effectiveAt: '2027-01-14T13:30:00Z',
      timingPrecision: 'confirmed_minute',
      windowPostMinutes: 60,
      schedulingStatus: 'scheduled',
      scheduleNotice: null,
      overlappingReleases: [],
      contentRevision: 1,
      activeWindowRevision: null,
      liveEnabled: true,
      hasConsensus: true,
      hasFirstActual: false,
      surpriseLabel: null,
      return15mPct: null,
      return60mPct: null,
      evidenceLabel: 'Scheduled',
      assetPath: '/macro/assets/event-ppi-2027-01-14-story.json',
      ogImagePath: '/og/macro/ppi-2027-01-14/r1.png',
      valuesSummary: { previousText: '+0.2%', consensusText: '+0.3%', firstActualText: null },
    },
    {
      slug: 'boj-2027-01-22',
      catalyst: 'boj',
      referencePeriod: '2027-01',
      originalScheduledAt: '2027-01-22T03:00:00Z',
      effectiveAt: null,
      timingPrecision: 'day_only',
      sessionWindow: {
        startAt: '2027-01-22T02:30:00Z',
        endAt: '2027-01-22T04:30:00Z',
        label: 'Tokyo session (02:30–04:30 UTC)',
      },
      windowPostMinutes: 60,
      schedulingStatus: 'scheduled',
      scheduleNotice: null,
      overlappingReleases: [],
      contentRevision: 1,
      activeWindowRevision: null,
      liveEnabled: true,
      hasConsensus: true,
      hasFirstActual: false,
      surpriseLabel: null,
      return15mPct: null,
      return60mPct: null,
      evidenceLabel: 'Tokyo session',
      assetPath: '/macro/assets/event-boj-2027-01-22-story.json',
      ogImagePath: '/og/macro/boj-2027-01-22/r1.png',
      valuesSummary: { previousText: '0.75%', consensusText: '0.75%', firstActualText: null },
    },
    {
      slug: 'ecb-2027-02-04',
      catalyst: 'ecb',
      referencePeriod: '2027-02',
      originalScheduledAt: '2027-02-04T13:15:00Z',
      effectiveAt: '2027-02-04T13:15:00Z',
      timingPrecision: 'confirmed_minute',
      windowPostMinutes: 90,
      schedulingStatus: 'scheduled',
      scheduleNotice: null,
      overlappingReleases: ['US PPI (2027-02-04)'],
      contentRevision: 1,
      activeWindowRevision: null,
      liveEnabled: true,
      hasConsensus: true,
      hasFirstActual: false,
      surpriseLabel: null,
      return15mPct: null,
      return60mPct: null,
      return90mPct: null,
      evidenceLabel: 'Scheduled',
      assetPath: '/macro/assets/event-ecb-2027-02-04-story.json',
      ogImagePath: '/og/macro/ecb-2027-02-04/r1.png',
      valuesSummary: { previousText: '2.50%', consensusText: '2.25%', firstActualText: null },
    },
    {
      slug: 'ppi-2027-02-04',
      catalyst: 'ppi',
      referencePeriod: '2027-01',
      originalScheduledAt: '2027-02-04T13:30:00Z',
      effectiveAt: '2027-02-04T13:30:00Z',
      timingPrecision: 'confirmed_minute',
      windowPostMinutes: 60,
      schedulingStatus: 'scheduled',
      scheduleNotice: null,
      overlappingReleases: ['ECB Rate Decision (2027-02-04)'],
      contentRevision: 1,
      activeWindowRevision: null,
      liveEnabled: true,
      hasConsensus: false,
      hasFirstActual: false,
      surpriseLabel: null,
      return15mPct: null,
      return60mPct: null,
      evidenceLabel: 'Scheduled',
      assetPath: '/macro/assets/event-ppi-2027-02-04-story.json',
      ogImagePath: '/og/macro/ppi-2027-02-04/r1.png',
      valuesSummary: { previousText: '+0.3%', consensusText: null, firstActualText: null },
    },
    {
      slug: 'boj-2026-12-18',
      catalyst: 'boj',
      referencePeriod: '2026-12',
      originalScheduledAt: '2026-12-18T03:00:00Z',
      effectiveAt: null,
      timingPrecision: 'day_only',
      sessionWindow: bojPastEvent.sessionWindow,
      pressConferenceWindow: bojPastEvent.pressConferenceWindow,
      activePressConferenceWindowRevision: 1,
      policyAction: 'hike',
      windowPostMinutes: 60,
      schedulingStatus: 'released',
      scheduleNotice: bojPastEvent.scheduleNotice,
      overlappingReleases: [],
      contentRevision: 1,
      activeWindowRevision: 1,
      liveEnabled: false,
      hasConsensus: true,
      hasFirstActual: true,
      surpriseLabel: 'As expected',
      return15mPct: null,
      return60mPct: null,
      evidenceLabel: bojSessionMetrics.evidenceLabel,
      assetPath: '/macro/assets/event-boj-2026-12-18-story.json',
      ogImagePath: '/og/macro/boj-2026-12-18/r1.png',
      valuesSummary: { previousText: '0.50%', consensusText: '0.75%', firstActualText: '0.75%' },
    },
  ]

  const bojSnapshot: MacroEventSnapshot = {
    schemaVersion: 1,
    publicationId: 'macro-story-global-p24',
    asOf: asOfIso,
    network: 'mainnet',
    catalyst: bojCat,
    event: bojPastEvent,
    policyAction: 'hike',
    surprise: classifySurprise(bojPastEvent, bojCat),
    archivedWindow: bojSessionWindow,
    archivedMetrics: bojSessionMetrics,
    archivedPressConferenceWindow: bojPresserWindow,
    archivedPressConferenceMetrics: bojPresserMetrics,
    rank15m: null,
    cohort: bojCohort,
    peers: [],
    nextEventSlug: 'boj-2027-01-22',
    previousEventSlug: null,
  }

  const seriesSnapshots: Partial<Record<MacroCatalystKey, MacroSeriesSnapshot>> = {
    ...ENRICHED_DATASET.seriesSnapshots,
    ...FOMC_PHASE2_DATASET.seriesSnapshots,
    ppi: {
      schemaVersion: 1,
      publicationId: 'macro-story-global-p24',
      asOf: asOfIso,
      catalyst: ppiCat,
      defaultHorizonMonths: 12,
      hubSummary: buildHubSeriesSummary('ppi', ppiCohort, []),
      cohort: ppiCohort,
      releases: [],
    },
    ecb: {
      schemaVersion: 1,
      publicationId: 'macro-story-global-p24',
      asOf: asOfIso,
      catalyst: ecbCat,
      defaultHorizonMonths: 24,
      hubSummary: buildHubSeriesSummary('ecb', ecbCohort, []),
      cohort: ecbCohort,
      releases: [],
    },
    boj: {
      schemaVersion: 1,
      publicationId: 'macro-story-global-p24',
      asOf: asOfIso,
      catalyst: bojCat,
      defaultHorizonMonths: 24,
      hubSummary: buildHubSeriesSummary('boj', bojCohort, []),
      cohort: bojCohort,
      releases: [],
    },
  }

  const manifest: MacroManifest = {
    schemaVersion: 1,
    publicationId: 'macro-story-global-p24',
    asOf: asOfIso,
    network: 'mainnet',
    features: { enabled: true, liveEnabled: true, exportsEnabled: true },
    expectedBasket: EXPECTED_BASKET,
    reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
    catalysts: allCatalysts,
    seriesAssets: {
      ...ENRICHED_DATASET.manifest.seriesAssets,
      ...FOMC_PHASE2_DATASET.manifest.seriesAssets,
      ppi: '/macro/assets/series-ppi-story.json',
      ecb: '/macro/assets/series-ecb-story.json',
      boj: '/macro/assets/series-boj-story.json',
    },
    hubSummaries: {
      ...ENRICHED_DATASET.manifest.hubSummaries,
      ...FOMC_PHASE2_DATASET.manifest.hubSummaries,
      ppi: buildHubSeriesSummary('ppi', ppiCohort, []),
      ecb: buildHubSeriesSummary('ecb', ecbCohort, []),
      boj: buildHubSeriesSummary('boj', bojCohort, []),
    },
    coverageSummary: {
      ...ENRICHED_DATASET.manifest.coverageSummary,
      ...FOMC_PHASE2_DATASET.manifest.coverageSummary,
      ppi: { total: 12, price: 0, surprise: 0, excursion: 0 },
      ecb: { total: 12, price: 0, surprise: 0, excursion: 0 },
      boj: { total: 12, price: 0, surprise: 0, excursion: 0 },
    },
    events: [
      ...ENRICHED_DATASET.manifest.events.filter(({ catalyst }) => baseSeries(catalyst)),
      ...FOMC_PHASE2_DATASET.manifest.events,
      ...extraManifestEvents,
    ],
  }

  return {
    manifest,
    seriesSnapshots,
    eventSnapshots: {
      ...ENRICHED_DATASET.eventSnapshots,
      ...FOMC_PHASE2_DATASET.eventSnapshots,
      'boj-2026-12-18': bojSnapshot,
    },
  }
}

const GLOBAL_PHASE2B_DATASET = buildGlobalPhase2bStoryDataset()

function MacroStoryFrame({
  initialPath,
  dataset,
  simulatedNowIso,
  liveWindow,
  children,
}: {
  initialPath: string
  dataset: StoryMacroDataset
  simulatedNowIso: string
  liveWindow?: MacroLiveWindowPayload | null
  children: ReactNode
}) {
  const liveResponse: MacroLiveWindowResponse | null = useMemo(
    () =>
      liveWindow
        ? {
            data: liveWindow,
            meta: { chainId: 42161, blockNumber: null },
          }
        : null,
    [liveWindow],
  )

  useEffect(() => {
    const origFetch = globalThis.fetch.bind(globalThis)
    globalThis.fetch = async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = typeof input === 'string' ? input : input instanceof URL ? input.href : input.url
      if (liveResponse && url.includes(`/api/insights/v1/macro/events/${liveResponse.data.slug}/window`)) {
        return new Response(JSON.stringify(liveResponse), {
          status: 200,
          headers: { 'Content-Type': 'application/json' },
        })
      }
      if (url.endsWith('/macro/current.json')) {
        return new Response(JSON.stringify(dataset.manifest), {
          status: 200,
          headers: {
            'Content-Type': 'application/json',
            Date: new Date(simulatedNowIso).toUTCString(),
          },
        })
      }
      for (const [key, path] of Object.entries(dataset.manifest.seriesAssets)) {
        if (url.endsWith(path)) {
          return new Response(
            JSON.stringify(dataset.seriesSnapshots[key as MacroCatalystKey]),
            { status: 200, headers: { 'Content-Type': 'application/json' } },
          )
        }
      }
      for (const ev of dataset.manifest.events) {
        if (url.endsWith(ev.assetPath)) {
          return new Response(JSON.stringify(dataset.eventSnapshots[ev.slug]), {
            status: 200,
            headers: { 'Content-Type': 'application/json' },
          })
        }
      }
      return origFetch(input, init)
    }
    return () => {
      globalThis.fetch = origFetch
    }
  }, [dataset, liveResponse, simulatedNowIso])

  const [mountedAtMs] = useState(() => Date.now())

  const client = useMemo(() => {
    const qc = new QueryClient({
      defaultOptions: {
        queries: {
          retry: false,
          staleTime: Infinity,
          refetchInterval: false,
          refetchOnMount: false,
          refetchOnWindowFocus: false,
          refetchOnReconnect: false,
        },
      },
    })

    const targetMs = Date.parse(simulatedNowIso)
    const offsetMs = targetMs - mountedAtMs

    qc.setQueryData(['insights', 'status'], {
      healthy: true,
      latestIndexedBlock: 334102480,
      latestIndexedAt: simulatedNowIso,
      chainId: 42161,
    })

    const manifestResult: MacroManifestQueryResult = {
      manifest: dataset.manifest,
      serverClockOffsetMs: offsetMs,
      fetchedAtMs: mountedAtMs,
    }
    qc.setQueryData(['insights', 'macro', 'manifest'], manifestResult)

    for (const key of Object.keys(dataset.manifest.seriesAssets) as MacroCatalystKey[]) {
      const assetPath = dataset.manifest.seriesAssets[key]
      if (assetPath && dataset.seriesSnapshots[key]) {
        qc.setQueryData(
          ['insights', 'macro', 'series', key, assetPath],
          dataset.seriesSnapshots[key],
        )
      }
    }

    for (const ev of dataset.manifest.events) {
      qc.setQueryData(
        ['insights', 'macro', 'event', ev.slug, ev.assetPath],
        dataset.eventSnapshots[ev.slug],
      )
    }

    if (liveResponse) {
      qc.setQueryData(['insights', 'macro', 'window', liveResponse.data.slug], liveResponse)
    }

    return qc
  }, [dataset, liveResponse, mountedAtMs, simulatedNowIso])

  return (
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={[initialPath]}>
        <InsightsPreviewLayout>
          <Routes>
            <Route path="/macro" element={<MacroHubPage />} />
            <Route path="/macro/risk-scanner" element={<MacroHubPage view="risk" />} />
            <Route path="/macro/methodology" element={<MacroMethodologyPage />} />
            <Route path="/macro/nfp" element={<MacroSeriesPage catalystKey="nfp" />} />
            <Route path="/macro/cpi" element={<MacroSeriesPage catalystKey="cpi" />} />
            <Route path="/macro/ppi" element={<MacroSeriesPage catalystKey="ppi" />} />
            <Route path="/macro/fomc" element={<MacroSeriesPage catalystKey="fomc" />} />
            <Route path="/macro/ecb" element={<MacroSeriesPage catalystKey="ecb" />} />
            <Route path="/macro/boj" element={<MacroSeriesPage catalystKey="boj" />} />
            <Route
              path="/macro/:slug"
              element={children}
            />
            <Route path="*" element={children} />
          </Routes>
        </InsightsPreviewLayout>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta: Meta = {
  title: 'Insights/Plether Macro — USD Event Lab',
  parameters: {
    layout: 'fullscreen',
    backgrounds: { default: 'plether-bg' },
  },
}

export default meta

export const HubOverview: StoryObj = {
  name: '1. Macro Events (/macro)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro"
      dataset={ENRICHED_DATASET}
      simulatedNowIso="2027-01-07T13:30:00Z"
    >
      <MacroHubPage />
    </MacroStoryFrame>
  ),
}

export const RiskScanner: StoryObj = {
  name: 'Macro Risk scanner (/macro/risk-scanner)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/risk-scanner"
      dataset={GLOBAL_PHASE2B_DATASET}
      simulatedNowIso="2027-01-07T13:30:00Z"
    >
      <MacroHubPage view="risk" />
    </MacroStoryFrame>
  ),
}

export const SeriesPageCPI: StoryObj = {
  name: '2. Series Page — US CPI (/macro/cpi)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/cpi"
      dataset={ENRICHED_DATASET}
      simulatedNowIso="2027-01-07T13:30:00Z"
    >
      <MacroSeriesPage catalystKey="cpi" />
    </MacroStoryFrame>
  ),
}

export const EventUpcomingPlaybook: StoryObj = {
  name: '3. Event — Upcoming Playbook (T−24h)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/nfp-2027-01-08"
      dataset={ENRICHED_DATASET}
      simulatedNowIso="2027-01-07T13:30:00Z"
    >
      <MacroEventPage slug="nfp-2027-01-08" />
    </MacroStoryFrame>
  ),
}

export const EventLiveReaction: StoryObj = {
  name: '4. Event — Live Reaction (T+22m, Awaiting Actual)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/nfp-2027-01-08"
      dataset={ENRICHED_DATASET}
      simulatedNowIso="2027-01-08T13:52:28Z"
      liveWindow={buildLiveReactionPayload('nfp-2027-01-08', '2027-01-08T13:30:00Z', 22)}
    >
      <MacroEventPage slug="nfp-2027-01-08" />
    </MacroStoryFrame>
  ),
}

export const EventRecapObservedCPI: StoryObj = {
  name: '5. Event — Real Dec 10 CPI Observed Recap',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/cpi-2026-12-10"
      dataset={REAL_DATASET}
      simulatedNowIso="2026-12-23T14:30:00Z"
    >
      <MacroEventPage slug="cpi-2026-12-10" />
    </MacroStoryFrame>
  ),
}

export const EventRecapSampledNFP: StoryObj = {
  name: '6. Event — Real Dec 4 NFP Sampled Recap',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/nfp-2026-12-04"
      dataset={REAL_DATASET}
      simulatedNowIso="2026-12-23T14:30:00Z"
    >
      <MacroEventPage slug="nfp-2026-12-04" />
    </MacroStoryFrame>
  ),
}

export const Methodology: StoryObj = {
  name: '7. Methodology (/macro/methodology)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/methodology"
      dataset={REAL_DATASET}
      simulatedNowIso="2026-12-23T14:30:00Z"
    >
      <MacroMethodologyPage />
    </MacroStoryFrame>
  ),
}

function MacroShareCardsShowcase() {
  const cpiSnapshot = REAL_DATASET.eventSnapshots['cpi-2026-12-10']
  const nfpSnapshot = REAL_DATASET.eventSnapshots['nfp-2026-12-04']
  const upcomingSnapshot = ENRICHED_DATASET.eventSnapshots['nfp-2027-01-08']

  const cpiVm = buildMacroEventViewModel({
    snapshot: cpiSnapshot,
    liveWindow: null,
    nowMs: Date.parse('2026-12-23T14:30:00Z'),
  })
  const nfpVm = buildMacroEventViewModel({
    snapshot: nfpSnapshot,
    liveWindow: null,
    nowMs: Date.parse('2026-12-23T14:30:00Z'),
  })
  const upcomingVm = buildMacroEventViewModel({
    snapshot: upcomingSnapshot,
    liveWindow: null,
    nowMs: Date.parse('2027-01-07T13:30:00Z'),
  })

  const cpiRecap15 = buildMacroRecapCardPayload(cpiVm, '15m', 'Arbitrum One', 'https://insights.plether.com')
  const nfpRecap60 = buildMacroRecapCardPayload(nfpVm, '60m', 'Arbitrum One', 'https://insights.plether.com')
  const fomcSnapshot = FOMC_PHASE2_DATASET.eventSnapshots['fomc-2026-12-16']
  const fomcVm = buildMacroEventViewModel({
    snapshot: fomcSnapshot,
    liveWindow: null,
    nowMs: Date.parse('2026-12-23T14:30:00Z'),
  })
  const fomcRecap90 = buildMacroRecapCardPayload(
    fomcVm,
    '90m',
    'Arbitrum One',
    'https://insights.plether.com',
  )
  const upcomingMatrix = buildMacroMatrixCardPayload(
    upcomingVm,
    upcomingSnapshot,
    'Arbitrum One',
    'https://insights.plether.com',
  )

  const modalOptions: ShareCardOption[] = [
    ...(fomcRecap90 ? [{ id: 'fomc-90m', label: '+90m Recap (FOMC)', data: fomcRecap90 }] : []),
    ...(cpiRecap15 ? [{ id: 'cpi-15m', label: '+15m Recap (CPI)', data: cpiRecap15 }] : []),
    ...(nfpRecap60 ? [{ id: 'nfp-60m', label: '+60m Recap (NFP)', data: nfpRecap60 }] : []),
    { id: 'nfp-matrix', label: 'Typical move (Jan NFP)', data: upcomingMatrix },
  ]

  const cards = [
    {
      title: 'Upcoming NFP release',
      subtitle: 'Median absolute PLXY move across eligible releases after 15 minutes',
      svg: buildShareCardSvg(upcomingMatrix),
    },
    ...(fomcRecap90
      ? [
          {
            title: 'FOMC recap',
            subtitle: 'PLXY return 90 minutes after the statement',
            svg: buildShareCardSvg(fomcRecap90),
          },
        ]
      : []),
    ...(cpiRecap15
      ? [
          {
            title: 'US CPI recap',
            subtitle: 'PLXY return 15 minutes after the release',
            svg: buildShareCardSvg(cpiRecap15),
          },
        ]
      : []),
    ...(nfpRecap60
      ? [
          {
            title: 'US payrolls recap',
            subtitle: 'PLXY return 60 minutes after the release',
            svg: buildShareCardSvg(nfpRecap60),
          },
        ]
      : []),
    {
      title: 'Static 1200×630 Open Graph Preview (Social Unfurl)',
      subtitle: 'Time-independent schedule preview rendered by the Cloudflare Pages Worker',
      svg: buildMacroOgScheduleSvg({
        title: 'US Nonfarm Payrolls (NFP) · December 2026',
        subtitle: 'Scheduled release preview · PLXY reaction lab',
        effectiveAt: '2027-01-08T13:30:00Z',
        evidenceLabel: 'Observed Pyth basket · Public read-only telemetry',
        canonicalUrl: 'https://insights.plether.com/macro/nfp-2027-01-08',
        networkName: 'Arbitrum One',
      }),
    },
  ]

  return (
    <div className="min-h-screen bg-app-bg px-6 py-8 text-content-primary">
      <div className="mx-auto max-w-6xl space-y-6">
        <div className="flex flex-wrap items-center justify-between gap-4 border-b border-brand-border/30 pb-4">
          <div>
            <p className="font-mono text-xs uppercase tracking-[0.16em] text-brand-peach">
              Plether Macro · Social &amp; OG Cards
            </p>
            <h1 className="mt-1 text-2xl font-bold">
              Share Cards &amp; Interactive Export Modal
            </h1>
          </div>
          <ShareCardModal
            cards={modalOptions}
            triggerLabel="Open Share Modal"
            shareUrl="https://insights.plether.com/macro/cpi-2026-12-10"
          />
        </div>

        <div className="grid grid-cols-1 gap-6 lg:grid-cols-2">
          {cards.map((card) => (
            <div
              key={card.title}
              className="space-y-2 border border-brand-border/30 bg-surface-panel p-4"
            >
              <div>
                <h2 className="text-sm font-semibold text-content-primary">{card.title}</h2>
                <p className="text-xs text-content-tertiary">{card.subtitle}</p>
              </div>
              <img
                src={svgToDataUrl(card.svg)}
                alt={card.title}
                className="w-full border border-brand-border/20"
              />
            </div>
          ))}
        </div>
      </div>
    </div>
  )
}

export const ShareCardsGallery: StoryObj = {
  name: '8. Share Cards & OG Unfurl Gallery',
  render: () => <MacroShareCardsShowcase />,
}

export const Phase2FomcSeries: StoryObj = {
  name: '9. Phase 2 — FOMC Series (12m/24m/36m, Reversal & Filters)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/fomc"
      dataset={FOMC_PHASE2_DATASET}
      simulatedNowIso="2026-12-23T14:30:00Z"
    >
      <MacroSeriesPage catalystKey="fomc" />
    </MacroStoryFrame>
  ),
}

export const Phase2Fomc90mRecap: StoryObj = {
  name: '10. Phase 2 — FOMC 90m Recap (Statement vs. Presser Reversal)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/fomc-2026-12-16"
      dataset={FOMC_PHASE2_DATASET}
      simulatedNowIso="2026-12-23T14:30:00Z"
    >
      <MacroEventPage slug="fomc-2026-12-16" />
    </MacroStoryFrame>
  ),
}

export const Phase2bGlobalHub: StoryObj = {
  name: '11. Phase 2b — Global Hub (USD/EUR/JPY & Quarter View)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro"
      dataset={GLOBAL_PHASE2B_DATASET}
      simulatedNowIso="2027-01-07T13:30:00Z"
    >
      <MacroHubPage />
    </MacroStoryFrame>
  ),
}

export const Phase2bBojDualWindow: StoryObj = {
  name: '12. Phase 2b — BoJ Dual Window (Tokyo Session + Presser)',
  render: () => (
    <MacroStoryFrame
      initialPath="/macro/boj-2026-12-18"
      dataset={GLOBAL_PHASE2B_DATASET}
      simulatedNowIso="2026-12-23T14:30:00Z"
    >
      <MacroEventPage slug="boj-2026-12-18" />
    </MacroStoryFrame>
  ),
}
