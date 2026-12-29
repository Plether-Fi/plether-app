import { readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { describe, expect, it } from 'vitest'
import { buildMacroArtifacts, detectIntraCatalogOverlaps } from './builder.ts'
import {
  buildCohortComparison,
  buildIndicativeLeverageScale,
  classifySurprise,
  computeAbs15mRank,
  computeIndicativeGrossSensitivityPct,
  computeStatementPresserReversal,
  computeWindowMetrics,
  derivePolicyAction,
  easternWallTimeToUtcIso,
  formatScaledValue,
  INDICATIVE_LEVERAGE_DISCLOSURE,
  linearPercentile,
  REVERSAL_NOISE_FLOOR_PCT,
  resolveEventPhase,
  type PeerEvaluationInput,
} from './math.ts'
import type {
  MacroCatalyst,
  MacroCatalystsCatalog,
  MacroEventRecord,
  MacroEventsCatalog,
  MacroMinuteCandle,
  MacroWindowFile,
} from './types.ts'
import { validateMacroCatalog } from './validation.ts'
import {
  computeCursorPlan,
  fetchLiveMacroWindow,
} from './windowAdapter.js'

const CAP = '200000000'
const EXPECTED_BASKET = {
  seriesId: 'dxy-v1',
  configurationHash: 'sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c',
  displayPriceCap: CAP,
}

const NFP_CATALYST: MacroCatalyst = {
  key: 'nfp',
  title: 'US Nonfarm Payrolls (NFP)',
  shortTitle: 'US Payrolls (NFP)',
  currency: 'USD',
  reporter: 'BLS',
  seriesDefinition: 'Monthly change in nonfarm payrolls',
  reportingUnit: 'thousands of jobs',
  unitShort: 'k',
  decimalScale: 0,
  comparisonRuleVersion: 'macro-compare-v1',
  officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
  archiveUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
  surpriseLabels: { positive: 'Above consensus', zero: 'In line', negative: 'Below consensus' },
  consensusPolicy: 'Dated pre-release estimate required',
}

const CPI_CATALYST: MacroCatalyst = {
  key: 'cpi',
  title: 'US Consumer Price Index (CPI)',
  shortTitle: 'US CPI',
  currency: 'USD',
  reporter: 'BLS',
  seriesDefinition: 'Monthly SA change in CPI-U',
  reportingUnit: 'tenths of a percentage point',
  unitShort: '%',
  decimalScale: 1,
  comparisonRuleVersion: 'macro-compare-v1',
  officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
  archiveUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
  surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
  consensusPolicy: 'Dated pre-release estimate required',
}

function makeCandles(
  effectiveAt: string,
  closeDisplayAt: (offset: number) => number,
  options?: {
    quality?: 'observed' | 'legacy_sampled' | 'mixed'
    skipOffsets?: Set<number>
    intraminuteSpread?: (offset: number) => { highDelta: number; lowDelta: number }
  },
): MacroMinuteCandle[] {
  const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
  const cap = BigInt(CAP)
  const out: MacroMinuteCandle[] = []
  for (let offset = -15; offset <= 60; offset += 1) {
    if (options?.skipOffsets?.has(offset)) continue
    const ts = tSec + (offset - 1) * 60
    const dClose = BigInt(Math.round(closeDisplayAt(offset) * 1e8))
    const spread = options?.intraminuteSpread?.(offset) ?? { highDelta: 0, lowDelta: 0 }
    const dHigh = dClose + BigInt(Math.round(spread.highDelta * 1e8))
    const dLow = dClose - BigInt(Math.round(spread.lowDelta * 1e8))
    // Inverse mapping: rawHigh = cap - dLow, rawLow = cap - dHigh
    const rawClose = (cap - dClose).toString()
    const rawHigh = (cap - dLow).toString()
    const rawLow = (cap - dHigh).toString()
    out.push({
      timestamp: ts,
      offsetMinutes: offset,
      rawOpenPrice: rawClose,
      rawHighPrice: rawHigh,
      rawLowPrice: rawLow,
      rawClosePrice: rawClose,
      sampleCount: options?.quality === 'legacy_sampled' ? 1 : 12,
      quality: options?.quality ?? 'observed',
      revision: 1,
      priceComplete: true,
      volumeComplete: true,
      tradeCount: 0,
    })
  }
  return out
}

function makeSyntheticPeer(
  idx: number,
  return15mTarget: number,
  options?: {
    catalyst?: MacroCatalyst
    actual?: number | null
    consensus?: number | null
    quality?: 'observed' | 'legacy_sampled'
    skipOffsets?: Set<number>
    adverseLong?: number
    adverseShort?: number
  },
): PeerEvaluationInput {
  const catalyst = options?.catalyst ?? CPI_CATALYST
  const effectiveAt = `2026-${String(idx).padStart(2, '0')}-10T13:30:00Z`
  const slug = `${catalyst.key}-2026-${String(idx).padStart(2, '0')}-10`
  const candles = makeCandles(
    effectiveAt,
    (off) => {
      if (off <= 0) return 1.0
      if (off <= 15) return 1.0 + (return15mTarget / 100) * (off / 15)
      return 1.0 + return15mTarget / 100
    },
    {
      quality: options?.quality ?? 'observed',
      skipOffsets: options?.skipOffsets,
      intraminuteSpread: (off) =>
        off === 2
          ? { highDelta: (options?.adverseShort ?? 0.05) / 100, lowDelta: (options?.adverseLong ?? 0.08) / 100 }
          : { highDelta: 0, lowDelta: 0 },
    },
  )

  const event: MacroEventRecord = {
    slug,
    catalyst: catalyst.key,
    referencePeriod: `2026-${String(idx).padStart(2, '0')}`,
    originalScheduledAt: effectiveAt,
    effectiveAt,
    schedulingStatus: 'released',
    scheduleNotice: null,
    scheduleHistory: [],
    scheduleSource: { label: 'BLS', url: 'https://www.bls.gov/schedule/2026/home.htm' },
    checkedAt: '2026-12-23T11:00:00Z',
    contentRevision: 1,
    supersededRevision: null,
    published: true,
    network: 'all',
    liveEnabled: false,
    overlappingReleases: [],
    values: {
      previousAsKnown: null,
      consensus:
        options?.consensus != null
          ? {
              scaledInt: options.consensus,
              sourceLabel: 'Survey',
              sourceUrl: 'https://www.reuters.com/markets/us/',
              publishedAt: `2026-${String(idx).padStart(2, '0')}-09T13:30:00Z`,
              capturedAt: `2026-${String(idx).padStart(2, '0')}-09T14:00:00Z`,
              pollDefinition: 'Median economist poll',
              vintageAt: `2026-${String(idx).padStart(2, '0')}-09T13:30:00Z`,
              lockedAt: effectiveAt,
            }
          : null,
      firstActual:
        options?.actual != null
          ? {
              scaledInt: options.actual,
              sourceLabel: 'BLS',
              sourceUrl: catalyst.archiveUrl,
              publishedAt: effectiveAt,
              capturedAt: effectiveAt,
              verifiedAt: effectiveAt,
            }
          : null,
      revisions: [],
      corrections: [],
      secondaryContext: [],
    },
    activeWindowRevision: 1,
    frozenComparisonSet: null,
  }

  const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
  const win: MacroWindowFile = {
    slug,
    revision: 1,
    effectiveAt,
    windowStart: tSec - 960,
    windowEnd: tSec + 3600,
    intervalSeconds: 60,
    chainId: 42161,
    seriesId: EXPECTED_BASKET.seriesId,
    configurationHash: EXPECTED_BASKET.configurationHash,
    displayPriceCap: CAP,
    sourceType: 'published_candles',
    datasetGeneration: 100,
    coverageStart: tSec - 86400,
    coverageEnd: tSec + 86400,
    finalizedThrough: tSec + 7200,
    collectedAt: '2026-12-23T11:00:00Z',
    inputCursors: [Math.ceil((tSec + 3600) / 30000) * 30000],
    inputDigest: `sha256:${'a'.repeat(64)}`,
    calculationVersion: 'macro-calc-v1',
    candles,
    missingOffsets: [],
  }

  const metrics = computeWindowMetrics({
    effectiveAt,
    displayPriceCap: CAP,
    sourceType: 'published_candles',
    finalizedCandles: candles,
  })
  const surprise = classifySurprise(event, catalyst)

  return { event, window: win, metrics, surprise, expectedBasket: EXPECTED_BASKET }
}

describe('Plether Macro pure math & calculation rules', () => {
  it('inverts raw oracle prices, swaps high/low, and preserves exact release-minute jump', () => {
    const effectiveAt = '2027-01-08T13:30:00Z'
    // Reference 0m ([13:29, 13:30)) has rawClose = 100_000_000 => D0 = 1.0000
    // Release minute +1m ([13:30, 13:31)) has rawLow = 99_500_000 (Dhigh = 1.0050), rawHigh = 100_300_000 (Dlow = 0.9970), rawClose = 99_600_000 (Dclose = 1.0040)
    const candles = makeCandles(effectiveAt, (off) => (off <= 0 ? 1.0 : 1.004), {
      intraminuteSpread: (off) => (off === 1 ? { highDelta: 0.001, lowDelta: 0.007 } : { highDelta: 0, lowDelta: 0 }),
    })
    const m = computeWindowMetrics({
      effectiveAt,
      displayPriceCap: CAP,
      sourceType: 'published_candles',
      finalizedCandles: candles,
    })

    expect(m.referenceValid).toBe(true)
    expect(m.referenceDisplayClose).toBeCloseTo(1.0, 8)
    expect(m.return15m.complete).toBe(true)
    expect(m.return15m.returnPct).toBeCloseTo(0.4, 6)
    expect(m.return60m.returnPct).toBeCloseTo(0.4, 6)
    expect(m.earlyExcursion.basis).toBe('observed_ohlc')
    expect(m.earlyExcursion.downsideLongUsdPct).toBeCloseTo(0.3, 6)
    expect(m.earlyExcursion.upsideShortUsdPct).toBeCloseTo(0.5, 6)
    expect(m.earlyExcursion.rangeWidthPct).toBeCloseTo(0.8, 6)

    // Indicative gross sensitivity for +0.40% move at D0 = 1.00 (D0 / (2 - D0) = 1.0)
    expect(m.leverage15m.favorableDirection).toBe('long_usd')
    expect(m.leverage15m.referenceDisplayClose).toBeCloseTo(1.0, 6)
    expect(m.leverage15m.notionalScaleFactor).toBeCloseTo(1.0, 6)
    expect(m.leverage15m.adverseExcursionPct).toBeCloseTo(0.3, 6)
    expect(m.leverage15m.tiers.map((t) => t.leverage)).toEqual([50, 150, 333])
    expect(m.leverage15m.tiers[0].indicativeGrossMovePct).toBeCloseTo(20.0, 5)
    expect('linear100LossDistancePct' in m.leverage15m.tiers[0]).toBe(false)
    expect(m.leverage15m.disclosure).toBe(INDICATIVE_LEVERAGE_DISCLOSURE)
  })

  it('computes Plether raw-notional leverage sensitivity |R| * L * D0 / (2 - D0) without theoretical 100%-loss distance', () => {
    // Worked verification vector: 0.20% PLXY move starting at D0 = 1.08 (raw notional = 2 - 1.08 = 0.92)
    expect(computeIndicativeGrossSensitivityPct(0.2, 50, 1.08, 2)?.toFixed(1)).toBe('11.7')
    expect(computeIndicativeGrossSensitivityPct(0.2, 150, 1.08, 2)?.toFixed(1)).toBe('35.2')
    expect(computeIndicativeGrossSensitivityPct(0.2, 333, 1.08, 2)?.toFixed(1)).toBe('78.2')

    // End-to-end through computeWindowMetrics with D0 = 1.08 and +0.20% move
    const effectiveAt = '2027-01-08T13:30:00Z'
    const candles = makeCandles(effectiveAt, (off) => (off <= 0 ? 1.08 : 1.08 * 1.002))
    const m = computeWindowMetrics({
      effectiveAt,
      displayPriceCap: CAP,
      sourceType: 'published_candles',
      finalizedCandles: candles,
    })
    expect(m.referenceDisplayClose).toBeCloseTo(1.08, 6)
    expect(m.leverage15m.notionalScaleFactor).toBeCloseTo(1.08 / 0.92, 6)
    expect(m.leverage15m.tiers[0].indicativeGrossMovePct?.toFixed(1)).toBe('11.7')
    expect(m.leverage15m.tiers[1].indicativeGrossMovePct?.toFixed(1)).toBe('35.2')
    expect(m.leverage15m.tiers[2].indicativeGrossMovePct?.toFixed(1)).toBe('78.2')

    const nullScale = buildIndicativeLeverageScale('15m', 0.2, m.earlyExcursion, null, 2)
    expect(nullScale.tiers.every((t) => t.indicativeGrossMovePct === null)).toBe(true)
  })

  it('suppresses all relative returns when reference close is missing or nonpositive', () => {
    const effectiveAt = '2027-01-08T13:30:00Z'
    const candles = makeCandles(effectiveAt, () => 1.05, { skipOffsets: new Set([0]) })
    const m = computeWindowMetrics({
      effectiveAt,
      displayPriceCap: CAP,
      sourceType: 'published_candles',
      finalizedCandles: candles,
    })
    expect(m.referenceValid).toBe(false)
    expect(m.return15m.returnPct).toBeNull()
    expect(m.return60m.returnPct).toBeNull()
    expect(m.points.every((pt) => pt.returnPct === null)).toBe(true)
  })

  it('evaluates +15m and +60m completeness independently: a gap at +45m never invalidates +15m', () => {
    const effectiveAt = '2027-01-08T13:30:00Z'
    const candles = makeCandles(effectiveAt, (off) => (off <= 0 ? 1.0 : 1.002), {
      skipOffsets: new Set([45]),
    })
    const m = computeWindowMetrics({
      effectiveAt,
      displayPriceCap: CAP,
      sourceType: 'published_candles',
      finalizedCandles: candles,
    })
    expect(m.return15m.complete).toBe(true)
    expect(m.return15m.eligibleForAggregate).toBe(true)
    expect(m.return15m.hasInteriorGap).toBe(false)
    expect(m.return60m.complete).toBe(false)
    expect(m.return60m.hasInteriorGap).toBe(true)
    expect(m.return60m.returnPct).toBeCloseTo(0.2, 6)
    expect(m.return60m.eligibleForAggregate).toBe(false)
    expect(m.fullOverlayComplete).toBe(false)
  })

  it('classifies negative payrolls, equal surprises, and rejects missing pre-release consensus proof', () => {
    const baseEvent: Pick<MacroEventRecord, 'effectiveAt' | 'values'> = {
      effectiveAt: '2026-12-04T13:30:00Z',
      values: {
        previousAsKnown: null,
        consensus: {
          scaledInt: 120,
          sourceLabel: 'Poll',
          sourceUrl: 'https://www.reuters.com/',
          publishedAt: '2026-12-03T13:30:00Z',
          capturedAt: '2026-12-03T13:30:00Z',
          pollDefinition: 'Median',
          vintageAt: '2026-12-03T13:30:00Z',
          lockedAt: '2026-12-04T13:30:00Z',
        },
        firstActual: {
          scaledInt: -6,
          sourceLabel: 'BLS',
          sourceUrl: NFP_CATALYST.archiveUrl,
          publishedAt: '2026-12-04T13:30:00Z',
          capturedAt: '2026-12-04T13:31:00Z',
          verifiedAt: '2026-12-04T13:31:00Z',
        },
        revisions: [],
        corrections: [],
        secondaryContext: [],
      },
    }

    const negPayroll = classifySurprise(baseEvent, NFP_CATALYST)
    expect(negPayroll.direction).toBe('negative')
    expect(negPayroll.label).toBe('Below consensus')
    expect(negPayroll.formattedActual).toBe('−6k')
    expect(negPayroll.formattedDelta).toBe('−126k')

    // Equal surprise -> In line
    const equalCpi = classifySurprise(
      {
        effectiveAt: '2026-12-10T13:30:00Z',
        values: {
          ...baseEvent.values,
          consensus: { ...baseEvent.values.consensus!, scaledInt: 3, vintageAt: '2026-12-09T13:30:00Z' },
          firstActual: { ...baseEvent.values.firstActual!, scaledInt: 3 },
        },
      },
      CPI_CATALYST,
    )
    expect(equalCpi.direction).toBe('zero')
    expect(equalCpi.label).toBe('In line')
    expect(equalCpi.formattedActual).toBe('+0.3%')

    // Post-release consensus vintage rejected -> Unclassified
    const postRelease = classifySurprise(
      {
        effectiveAt: '2026-12-04T13:30:00Z',
        values: {
          ...baseEvent.values,
          consensus: { ...baseEvent.values.consensus!, vintageAt: '2026-12-04T13:31:00Z' },
        },
      },
      NFP_CATALYST,
    )
    expect(postRelease.direction).toBe('unclassified')
  })

  it('enforces sample thresholds (0, 1-4 small sample, 5 median, 6+ pointwise band & rank with ties) and mixed quality closes-only rule', () => {
    // 6 peers with mixed qualities (one legacy_sampled forces entire cohort onto sampled_closes)
    const peers = [
      makeSyntheticPeer(1, 0.30, { actual: 4, consensus: 3, quality: 'observed' }),
      makeSyntheticPeer(2, 0.20, { actual: 4, consensus: 3, quality: 'observed' }),
      makeSyntheticPeer(3, 0.10, { actual: 4, consensus: 3, quality: 'legacy_sampled' }),
      makeSyntheticPeer(4, -0.05, { actual: 4, consensus: 3, quality: 'observed' }),
      makeSyntheticPeer(5, 0.40, { actual: 4, consensus: 3, quality: 'observed' }),
      makeSyntheticPeer(6, 0.0, { actual: 3, consensus: 3, quality: 'observed' }),
    ]

    const cohort = buildCohortComparison(CPI_CATALYST, peers)
    expect(cohort.eligiblePriceCount).toBe(6)
    expect(cohort.rangeBasis).toBe('sampled_closes') // never blends OHLC and sampled closes
    expect(cohort.pointwiseBand).not.toBeNull()
    expect(cohort.pointwiseBand?.length).toBe(76)

    const hotRow = cohort.scenarios[0]
    expect(hotRow.direction).toBe('positive')
    expect(hotRow.matchingCount).toBe(5)
    expect(hotRow.smallSample).toBe(false)
    expect(hotRow.summaryText).toBe('USD rose in 4 of 5 releases')
    expect(hotRow.median15mPct).toBeCloseTo(0.2, 5)

    const inlineRow = cohort.scenarios[1]
    expect(inlineRow.matchingCount).toBe(1)
    expect(inlineRow.smallSample).toBe(true)
    expect(inlineRow.usdFlatCount).toBe(1)
    expect(inlineRow.usdDownCount).toBe(0)
    expect(inlineRow.summaryText).toBe('USD was flat in 1 of 1 release')

    const coolRow = cohort.scenarios[2]
    expect(coolRow.matchingCount).toBe(0)
    expect(coolRow.summaryText).toBe('No matching history')

    // Linear interpolation check at (n-1)*p
    expect(linearPercentile([1, 2, 3, 4], 0.25)).toBeCloseTo(1.75, 6)

    // Rank with tie and denominator including today
    const rank = computeAbs15mRank(0.30, [0.40, 0.30, 0.20, 0.10, -0.05, 0.0])
    expect(rank).toEqual({
      rank: 2,
      total: 7,
      ties: 1,
      label: '2nd of 7 releases by absolute 15m move (tied with 1 prior)',
    })

    // Below 6 prior observations suppresses rank
    expect(computeAbs15mRank(0.30, [0.40, 0.20, 0.10, 0.05, 0.01])).toBeNull()
  })

  it('converts US Eastern wall time across EST and EDT DST transitions accurately', () => {
    expect(easternWallTimeToUtcIso('2026-03-06', 8, 30)).toBe('2026-03-06T13:30:00Z') // EST
    expect(easternWallTimeToUtcIso('2026-03-11', 8, 30)).toBe('2026-03-11T12:30:00Z') // EDT
    expect(easternWallTimeToUtcIso('2026-10-14', 8, 30)).toBe('2026-10-14T12:30:00Z') // EDT
    expect(easternWallTimeToUtcIso('2026-11-06', 8, 30)).toBe('2026-11-06T13:30:00Z') // EST
    expect(easternWallTimeToUtcIso('2027-01-08', 8, 30)).toBe('2027-01-08T13:30:00Z') // EST
  })

  it('reproduces December 4 NFP and December 10 CPI offline from compact raw API fixtures', async () => {
    const fixturesDir = resolve(import.meta.dirname, '__fixtures__')
    const pNfp = JSON.parse(readFileSync(resolve(fixturesDir, 'dec4-nfp-page-1796400000.json'), 'utf8'))
    const pCpi1 = JSON.parse(readFileSync(resolve(fixturesDir, 'dec10-cpi-page-1796910000.json'), 'utf8'))
    const pCpi2 = JSON.parse(readFileSync(resolve(fixturesDir, 'dec10-cpi-page-1796940000.json'), 'utf8'))

    // Dec 4 NFP single-page read
    const nfpPlan = computeCursorPlan(Math.floor(Date.parse('2026-12-04T13:30:00Z') / 1000), 1798023000)
    expect(nfpPlan.initialCursor).toBe(1796400000)
    expect(nfpPlan.needsSecondPage).toBe(false)

    const nfpRes = await fetchLiveMacroWindow({
      slug: 'nfp-2026-12-04',
      effectiveAt: '2026-12-04T13:30:00Z',
      publicationId: 'test',
      nowSec: 1798023000,
      includeCurrent: false,
      expectedBasket: EXPECTED_BASKET,
      fetchJson: async () => ({ ok: true, status: 200, body: pNfp }),
    })
    expect(nfpRes.ok).toBe(true)
    if (!nfpRes.ok) return
    expect(nfpRes.body.data.finalizedMinutes).toHaveLength(76)
    expect(nfpRes.body.data.missingOffsets).toEqual([])
    const nfpMetrics = computeWindowMetrics({
      effectiveAt: '2026-12-04T13:30:00Z',
      displayPriceCap: nfpRes.body.data.displayPriceCap,
      sourceType: 'published_candles',
      finalizedCandles: nfpRes.body.data.finalizedMinutes,
    })
    expect(nfpMetrics.return15m.returnPct?.toFixed(2)).toBe('-0.37')
    expect(nfpMetrics.return60m.returnPct?.toFixed(2)).toBe('-0.17')
    expect(nfpMetrics.aggregateQuality).toBe('legacy_sampled')
    expect(nfpMetrics.tradeCountInHour).toBeNull()

    // Dec 10 CPI two-page stitching across 13:40 UTC boundary (1796910000 -> 1796940000)
    const cpiPlan = computeCursorPlan(Math.floor(Date.parse('2026-12-10T13:30:00Z') / 1000), 1798023000)
    expect(cpiPlan.initialCursor).toBe(1796940000)
    expect(cpiPlan.needsSecondPage).toBe(true)

    const cpiRes = await fetchLiveMacroWindow({
      slug: 'cpi-2026-12-10',
      effectiveAt: '2026-12-10T13:30:00Z',
      publicationId: 'test',
      nowSec: 1798023000,
      includeCurrent: false,
      expectedBasket: EXPECTED_BASKET,
      fetchJson: async (path) => ({
        ok: true,
        status: 200,
        body: path.includes('1796940000') ? pCpi2 : pCpi1,
      }),
    })
    expect(cpiRes.ok).toBe(true)
    if (!cpiRes.ok) return
    expect(cpiRes.body.data.finalizedMinutes).toHaveLength(76)
    expect(cpiRes.body.data.missingOffsets).toEqual([])
    const cpiMetrics = computeWindowMetrics({
      effectiveAt: '2026-12-10T13:30:00Z',
      displayPriceCap: cpiRes.body.data.displayPriceCap,
      sourceType: 'published_candles',
      finalizedCandles: cpiRes.body.data.finalizedMinutes,
    })
    expect(cpiMetrics.return15m.returnPct?.toFixed(2)).toBe('0.10')
    expect(cpiMetrics.return60m.returnPct?.toFixed(2)).toBe('0.23')
    expect(cpiMetrics.aggregateQuality).toBe('observed')
    expect(cpiMetrics.tradeCountInHour).toBe(1)
  })

  it('handles phase progression, delays, cancellations, and catalog validation invariants', () => {
    const t = Date.parse('2027-01-08T13:30:00Z')
    const base = { effectiveAt: '2027-01-08T13:30:00Z', schedulingStatus: 'scheduled' as const, activeWindowRevision: null }
    expect(resolveEventPhase(base, t - 901_000)).toBe('upcoming')
    expect(resolveEventPhase(base, t - 900_000)).toBe('live_waiting')
    expect(resolveEventPhase(base, t)).toBe('live_reaction')
    expect(resolveEventPhase(base, t + 3600_000)).toBe('recap')
    expect(resolveEventPhase({ ...base, schedulingStatus: 'delayed' }, t + 60_000)).toBe('upcoming')
    expect(resolveEventPhase({ ...base, schedulingStatus: 'cancelled' }, t - 3600_000)).toBe('recap')

    const catalysts: MacroCatalystsCatalog = {
      schemaVersion: 1,
      reservedSlugs: ['nfp', 'cpi', 'methodology'],
      catalysts: [NFP_CATALYST, CPI_CATALYST],
    }
    const invalidCatalog: MacroEventsCatalog = {
      schemaVersion: 1,
      publicationId: 'test-r1',
      asOf: '2026-12-23T12:00:00Z',
      network: 'mainnet',
      features: { enabled: true, liveEnabled: true, exportsEnabled: true },
      expectedBasket: EXPECTED_BASKET,
      events: [
        {
          slug: 'methodology', // collides with reserved slug
          catalyst: 'nfp',
          referencePeriod: '2026-12',
          originalScheduledAt: '2027-01-08T13:30:00Z',
          effectiveAt: '2027-01-08T13:30:00Z',
          schedulingStatus: 'scheduled',
          scheduleNotice: null,
          scheduleHistory: [],
          scheduleSource: { label: 'Bad', url: 'http://insecure.example.com' },
          checkedAt: '2026-12-23T11:00:00Z',
          contentRevision: 1,
          supersededRevision: null,
          published: true,
          network: 'sepolia', // cannot publish sepolia in mainnet
          liveEnabled: true,
          overlappingReleases: [],
          values: {
            previousAsKnown: null,
            consensus: null,
            firstActual: {
              scaledInt: 150, // future actual
              sourceLabel: 'BLS',
              sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
              publishedAt: '2027-01-08T13:30:00Z',
              capturedAt: '2026-12-23T11:00:00Z',
              verifiedAt: '2026-12-23T11:00:00Z',
            },
            revisions: [],
            corrections: [],
            secondaryContext: [],
          },
          activeWindowRevision: null,
          frozenComparisonSet: null,
        },
      ],
    }

    const issues = validateMacroCatalog(catalysts, invalidCatalog, new Map(), { targetNetwork: 'mainnet' })
    const codes = new Set(issues.map((i) => i.code))
    expect(codes.has('reserved_slug_collision')).toBe(true)
    expect(codes.has('unapproved_source_url')).toBe(true)
    expect(codes.has('sepolia_fixture_in_mainnet')).toBe(true)
    expect(codes.has('future_actual')).toBe(true)
    expect(() => buildMacroArtifacts(catalysts, invalidCatalog, new Map(), { targetNetwork: 'mainnet' })).toThrow()
  })

  it('resolves exact pinned windowRevision in frozenComparisonSet even if peer activeWindowRevision changes or is removed, and fails validation if the pinned archive is deleted', () => {
    const catalysts: MacroCatalystsCatalog = {
      schemaVersion: 1,
      reservedSlugs: ['nfp', 'cpi', 'methodology'],
      catalysts: [NFP_CATALYST, CPI_CATALYST],
    }

    const peerRev1 = makeSyntheticPeer(11, 0.35, { catalyst: NFP_CATALYST, actual: 210, consensus: 150 })
    const peerRev2Candles = makeCandles(peerRev1.event.effectiveAt!, (off) => (off <= 0 ? 1.0 : 0.992))
    const peerRev2Window: MacroWindowFile = {
      ...peerRev1.window!,
      revision: 2,
      candles: peerRev2Candles,
    }

    const janEvent: MacroEventRecord = {
      ...peerRev1.event,
      slug: 'nfp-2027-01-08',
      referencePeriod: '2026-12',
      originalScheduledAt: '2027-01-08T13:30:00Z',
      effectiveAt: '2027-01-08T13:30:00Z',
      schedulingStatus: 'scheduled',
      values: {
        previousAsKnown: null,
        consensus: null,
        firstActual: null,
        revisions: [],
        corrections: [],
        secondaryContext: [],
      },
      activeWindowRevision: null,
      frozenComparisonSet: {
        classifierVersion: 'macro-classify-v1',
        calculationVersion: 'macro-calc-v1',
        consensusCutoffAt: '2027-01-08T13:30:00Z',
        peers: [
          {
            slug: peerRev1.event.slug,
            contentRevision: 1,
            windowRevision: 1,
            eligibleForPrice: true,
            eligibleForSurprise: true,
            eligibleForExcursion: true,
            exclusionReasons: [],
          },
        ],
      },
    }

    const windows = new Map<string, MacroWindowFile>([
      [`${peerRev1.event.slug}/1`, peerRev1.window!],
      [`${peerRev1.event.slug}/2`, peerRev2Window],
    ])

    // 1. Peer's activeWindowRevision is cleared (null) -> frozen recap MUST still keep rev 1 (+0.35%)
    const catalogPeerRemovedActive: MacroEventsCatalog = {
      schemaVersion: 1,
      publicationId: 'macro-2026-12-23-r1',
      asOf: '2026-12-23T12:00:00Z',
      network: 'mainnet',
      features: { enabled: true, liveEnabled: true, exportsEnabled: true },
      expectedBasket: EXPECTED_BASKET,
      events: [{ ...peerRev1.event, activeWindowRevision: null }, janEvent],
    }
    const builtCleared = buildMacroArtifacts(catalysts, catalogPeerRemovedActive, windows, {
      targetNetwork: 'mainnet',
    })
    const frozenPeerCleared = builtCleared.eventSnapshots['nfp-2027-01-08'].peers[0]
    expect(frozenPeerCleared.activeWindowRevision).toBe(1)
    expect(frozenPeerCleared.return15mPct).toBeCloseTo(0.35, 5)

    // 2. Peer's activeWindowRevision advances to rev 2 (-0.80%) -> frozen recap MUST still keep rev 1 (+0.35%)
    const catalogPeerRev2: MacroEventsCatalog = {
      ...catalogPeerRemovedActive,
      events: [{ ...peerRev1.event, activeWindowRevision: 2 }, janEvent],
    }
    const builtRev2 = buildMacroArtifacts(catalysts, catalogPeerRev2, windows, {
      targetNetwork: 'mainnet',
    })
    expect(builtRev2.eventSnapshots['nfp-2027-01-08'].peers[0].return15mPct).toBeCloseTo(0.35, 5)
    // While the rolling series page sees active rev 2 (-0.80%)
    const seriesRow = builtRev2.seriesSnapshots.nfp?.releases.find((r) => r.slug === peerRev1.event.slug)
    expect(seriesRow?.return15mPct).toBeCloseTo(-0.8, 5)

    // 3. Deleting the pinned rev 1 archive file itself MUST fail validation loudly
    const windowsMissingPinned = new Map<string, MacroWindowFile>([
      [`${peerRev1.event.slug}/2`, peerRev2Window],
    ])
    const missingIssues = validateMacroCatalog(catalysts, catalogPeerRev2, windowsMissingPinned, {
      targetNetwork: 'mainnet',
    })
    expect(missingIssues.some((i) => i.code === 'missing_frozen_peer_window')).toBe(true)
    expect(() =>
      buildMacroArtifacts(catalysts, catalogPeerRev2, windowsMissingPinned, { targetNetwork: 'mainnet' }),
    ).toThrow(/missing_frozen_peer_window/)
  })

  it('computes 90m FOMC windows, bps rate formatting, policy actions, and Statement-vs-Presser Reversal with 0.05% dead-zone and pre-presser attribution guard', () => {
    const FOMC_CATALYST: MacroCatalyst = {
      key: 'fomc',
      title: 'Federal Reserve Rate Decision (FOMC)',
      shortTitle: 'FOMC',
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
      seriesDefinition: 'Federal Funds Target Range upper bound in bps.',
      reportingUnit: 'basis points',
      unitShort: 'bps',
      decimalScale: 0,
      comparisonRuleVersion: 'macro-compare-v1',
      officialScheduleUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
      archiveUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
      surpriseLabels: {
        positive: 'Higher than expected',
        zero: 'As expected',
        negative: 'Lower than expected',
      },
      consensusPolicy: 'CME FedWatch 30-Day Fed Funds futures modal upper bound locked at T-2h.',
    }

    expect(formatScaledValue(425, FOMC_CATALYST)).toBe('4.25%')
    expect(formatScaledValue(25, FOMC_CATALYST, { signed: true, asDelta: true })).toBe('+25 bps')
    expect(formatScaledValue(-25, FOMC_CATALYST, { signed: true, asDelta: true })).toBe('−25 bps')

    const makeFomcWindow = (
      effectiveAt: string,
      opts: { r15: number; r30: number; r90: number },
    ): MacroMinuteCandle[] => {
      const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
      const d0 = 100_000_000
      const candles: MacroMinuteCandle[] = []
      for (let off = -15; off <= 90; off += 1) {
        let pct = 0
        if (off >= 1 && off <= 15) pct = (opts.r15 * off) / 15
        else if (off > 15 && off <= 30) pct = opts.r15 + ((opts.r30 - opts.r15) * (off - 15)) / 15
        else if (off > 30) pct = opts.r30 + ((opts.r90 - opts.r30) * (off - 30)) / 60
        const dClose = Math.round(d0 * (1 + pct / 100))
        const raw = String(200_000_000 - dClose)
        candles.push({
          timestamp: tSec + (off - 1) * 60,
          offsetMinutes: off,
          rawOpenPrice: raw,
          rawHighPrice: raw,
          rawLowPrice: raw,
          rawClosePrice: raw,
          sampleCount: 10,
          quality: 'observed',
          revision: 1,
          priceComplete: true,
          volumeComplete: true,
          tradeCount: 0,
        })
      }
      return candles
    }

    // 1. Full reversal: +0.24% statement, -0.41% presser -> -0.18% total
    const fullRevMetrics = computeWindowMetrics({
      effectiveAt: '2026-12-16T19:00:00Z',
      displayPriceCap: CAP,
      sourceType: 'published_candles',
      finalizedCandles: makeFomcWindow('2026-12-16T19:00:00Z', { r15: 0.24, r30: 0.23, r90: -0.18 }),
      windowPostMinutes: 90,
      supportsStatementPresserReversal: true,
    })
    expect(fullRevMetrics.points).toHaveLength(106)
    expect(fullRevMetrics.return90m?.complete).toBe(true)
    expect(fullRevMetrics.return90m?.returnPct).toBeCloseTo(-0.18, 2)
    expect(fullRevMetrics.leverage90m?.horizon).toBe('90m')
    expect(fullRevMetrics.statementPresserReversal?.outcome).toBe('full_reversal')
    expect(fullRevMetrics.statementPresserReversal?.noiseFloorPct).toBe(REVERSAL_NOISE_FLOOR_PCT)
    expect(fullRevMetrics.takeaway).toContain('full press-conference reversal')

    // 2. Pre-presser reversal guard: +0.20% at +15m, already flipped to -0.15% by +30m,
    //    then presser rallied +0.08% to -0.07% -> MUST NOT be attributed to presser as full_reversal!
    const prePresser = computeStatementPresserReversal({
      d0: 100_000_000n,
      d15: 100_200_000n, // +0.20%
      d30: 99_850_000n, // -0.15% before presser starts
      d90: 99_930_000n, // +0.08% during presser (same direction as statement!)
      hasInteriorGap: false,
    })
    expect(prePresser.outcome).toBe('pre_presser_reversal')

    // 3. Noise dead-zone (0.05%): tiny +0.02% statement flip is flat_statement, NOT full_reversal
    const noiseFlip = computeStatementPresserReversal({
      d0: 100_000_000n,
      d15: 100_020_000n, // +0.02% < 0.05%
      d30: 100_010_000n,
      d90: 99_940_000n,
      hasInteriorGap: false,
    })
    expect(noiseFlip.outcome).toBe('flat_statement')

    // 4. Fade, continuation, and flat_presser classifications
    const fade = computeStatementPresserReversal({
      d0: 100_000_000n,
      d15: 100_300_000n, // +0.30%
      d30: 100_300_000n,
      d90: 100_150_000n, // -0.15% presser, still positive overall
      hasInteriorGap: false,
    })
    expect(fade.outcome).toBe('fade')

    const cont = computeStatementPresserReversal({
      d0: 100_000_000n,
      d15: 100_200_000n,
      d30: 100_220_000n,
      d90: 100_420_000n,
      hasInteriorGap: false,
    })
    expect(cont.outcome).toBe('continuation')

    const flatPresser = computeStatementPresserReversal({
      d0: 100_000_000n,
      d15: 100_250_000n,
      d30: 100_250_000n,
      d90: 100_230_000n, // -0.02% presser (< 0.05%)
      hasInteriorGap: false,
    })
    expect(flatPresser.outcome).toBe('flat_presser')

    // 5. Cohort reversal frequency stats: 5 directional statements (2 full_reversal, 1 fade, 2 continuation) + 1 flat_statement
    const cases = [
      { slug: 'fomc-2026-01-28', date: '2026-01-28T19:00:00Z', r15: 0.24, r30: 0.24, r90: -0.18, actual: 425, prev: 450 }, // full_reversal (cut)
      { slug: 'fomc-2026-03-18', date: '2026-03-18T18:00:00Z', r15: -0.22, r30: -0.20, r90: 0.16, actual: 425, prev: 425 }, // full_reversal (hold)
      { slug: 'fomc-2026-05-06', date: '2026-05-06T18:00:00Z', r15: 0.30, r30: 0.30, r90: 0.12, actual: 425, prev: 425 }, // fade (hold)
      { slug: 'fomc-2026-06-17', date: '2026-06-17T18:00:00Z', r15: 0.20, r30: 0.22, r90: 0.42, actual: 450, prev: 425 }, // continuation (hike)
      { slug: 'fomc-2026-07-29', date: '2026-07-29T18:00:00Z', r15: -0.25, r30: -0.26, r90: -0.48, actual: 425, prev: 450 }, // continuation (cut)
      { slug: 'fomc-2026-09-16', date: '2026-09-16T18:00:00Z', r15: 0.02, r30: 0.01, r90: -0.10, actual: 425, prev: 425 }, // flat_statement (excluded from directional denominator)
    ]

    const peers: PeerEvaluationInput[] = cases.map((c) => {
      const candles = makeFomcWindow(c.date, { r15: c.r15, r30: c.r30, r90: c.r90 })
      const tSec = Math.floor(Date.parse(c.date) / 1000)
      const event: MacroEventRecord = {
        slug: c.slug,
        catalyst: 'fomc',
        referencePeriod: c.date.slice(0, 7),
        originalScheduledAt: c.date,
        effectiveAt: c.date,
        timingPrecision: 'confirmed_minute',
        schedulingStatus: 'released',
        scheduleNotice: null,
        scheduleHistory: [],
        scheduleSource: { label: 'Fed', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
        checkedAt: '2026-12-23T11:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'all',
        liveEnabled: false,
        overlappingReleases: [],
        values: {
          previousAsKnown: {
            scaledInt: c.prev,
            sourceLabel: 'Fed',
            sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            publishedAt: c.date,
            capturedAt: c.date,
          },
          consensus: {
            scaledInt: 425,
            sourceLabel: 'CME FedWatch',
            sourceUrl: 'https://www.cmegroup.com/markets/interest-rates/cme-fedwatch-tool.html',
            publishedAt: '2026-01-01T12:00:00Z',
            capturedAt: '2026-01-01T12:00:00Z',
            pollDefinition: '30-Day Fed Funds futures modal upper bound',
            expectationMethod: 'cme_fedwatch',
            vintageAt: '2026-01-01T12:00:00Z',
            lockedAt: '2026-01-01T12:00:00Z',
          },
          firstActual: {
            scaledInt: c.actual,
            sourceLabel: 'Fed',
            sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            publishedAt: c.date,
            capturedAt: c.date,
            verifiedAt: c.date,
          },
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: 1,
        frozenComparisonSet: null,
      }
      const win: MacroWindowFile = {
        slug: c.slug,
        revision: 1,
        effectiveAt: c.date,
        windowStart: tSec - 960,
        windowEnd: tSec + 5400,
        intervalSeconds: 60,
        chainId: 42161,
        ...EXPECTED_BASKET,
        sourceType: 'published_candles',
        datasetGeneration: 1,
        coverageStart: tSec - 1200,
        coverageEnd: tSec + 6000,
        finalizedThrough: tSec + 5400,
        collectedAt: '2026-12-23T11:00:00Z',
        inputCursors: [],
        inputDigest: 'sha256:' + 'a'.repeat(64),
        calculationVersion: 'macro-calc-v1',
        candles,
        missingOffsets: [],
      }
      const metrics = computeWindowMetrics({
        effectiveAt: c.date,
        displayPriceCap: CAP,
        sourceType: 'published_candles',
        finalizedCandles: candles,
        windowPostMinutes: 90,
        supportsStatementPresserReversal: true,
      })
      return {
        event,
        window: win,
        metrics,
        surprise: classifySurprise(event, FOMC_CATALYST),
        expectedBasket: EXPECTED_BASKET,
      }
    })

    expect(derivePolicyAction(peers[0].event, FOMC_CATALYST)).toBe('cut')
    expect(derivePolicyAction(peers[1].event, FOMC_CATALYST)).toBe('hold')
    expect(derivePolicyAction(peers[3].event, FOMC_CATALYST)).toBe('hike')
    expect(peers[3].surprise.formattedActual).toBe('4.50%')
    expect(peers[3].surprise.formattedDelta).toBe('+25 bps')

    const cohort = buildCohortComparison(FOMC_CATALYST, peers)
    expect(cohort.pointwiseBand).toHaveLength(106)
    expect(cohort.statementPresserStats).toMatchObject({
      eligibleCount: 6,
      directionalStatementCount: 5,
      fullReversalCount: 2,
      fadeCount: 1,
      continuationCount: 2,
      flatStatementCount: 1,
      smallSample: false,
    })
    expect(cohort.statementPresserStats?.fullReversalPct).toBeCloseTo(40, 5)
    expect(cohort.statementPresserStats?.anyOppositePresserPct).toBeCloseTo(60, 5)

    // Policy action filter isolates cuts only
    const cutsOnly = buildCohortComparison(FOMC_CATALYST, peers, { policyActionFilter: 'cut' })
    expect(cutsOnly.totalPriors).toBe(2)
    expect(cutsOnly.statementPresserStats?.fullReversalPct).toBeNull() // small sample (2 < 5)
    expect(cutsOnly.statementPresserStats?.smallSample).toBe(true)

    // 90m phase transition keeps event live until T+90m
    const tFomc = Date.parse('2026-12-16T19:00:00Z')
    expect(
      resolveEventPhase(
        { effectiveAt: '2026-12-16T19:00:00Z', schedulingStatus: 'scheduled', activeWindowRevision: null },
        tFomc + 75 * 60_000,
        90,
      ),
    ).toBe('live_reaction')
    expect(
      resolveEventPhase(
        { effectiveAt: '2026-12-16T19:00:00Z', schedulingStatus: 'scheduled', activeWindowRevision: null },
        tFomc + 90 * 60_000,
        90,
      ),
    ).toBe('recap')
  })

  it('handles BoJ separate day_only Decision Window and fixed Press Conference Window, marker bounds validation, 12m/24m/36m horizons, and auto-detected intra-catalog overlaps', () => {
    const ECB_CATALYST: MacroCatalyst = {
      key: 'ecb',
      title: 'ECB Monetary Policy Decision',
      shortTitle: 'ECB',
      currency: 'EUR',
      category: 'central_bank',
      importance: 'tier1',
      valueDisplayMode: 'rate_pct_from_bps',
      windowPostMinutes: 90,
      secondaryHorizon: '90m',
      defaultCohortMonths: 24,
      expectationMethod: 'ois_modal',
      supportsStatementPresserReversal: true,
      reporter: 'European Central Bank',
      seriesDefinition: 'ECB Deposit Facility Rate in bps.',
      reportingUnit: 'basis points',
      unitShort: 'bps',
      decimalScale: 0,
      comparisonRuleVersion: 'macro-compare-v1',
      officialScheduleUrl: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html',
      archiveUrl: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html',
      surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
      consensusPolicy: 'EUR OIS modal Deposit Rate locked at T-2h.',
    }
    const PPI_CATALYST: MacroCatalyst = {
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
      seriesDefinition: 'Final Demand PPI m/m SA.',
      reportingUnit: 'tenths of a percentage point',
      unitShort: '%',
      decimalScale: 1,
      comparisonRuleVersion: 'macro-compare-v1',
      officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
      archiveUrl: 'https://www.bls.gov/bls/news-release/ppi.htm',
      surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
      consensusPolicy: 'Dated pre-release economist survey.',
    }
    const BOJ_CATALYST: MacroCatalyst = {
      key: 'boj',
      title: 'Bank of Japan Policy Decision',
      shortTitle: 'BoJ',
      currency: 'JPY',
      category: 'central_bank',
      importance: 'tier1',
      valueDisplayMode: 'rate_pct_from_bps',
      windowPostMinutes: 90,
      secondaryHorizon: '90m',
      defaultCohortMonths: 24,
      expectationMethod: 'ois_modal',
      supportsStatementPresserReversal: false,
      reporter: 'Bank of Japan',
      seriesDefinition: 'Uncollateralized Overnight Call Rate target in bps.',
      reportingUnit: 'basis points',
      unitShort: 'bps',
      decimalScale: 0,
      comparisonRuleVersion: 'macro-compare-v1',
      officialScheduleUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
      archiveUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
      surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
      consensusPolicy: 'JPY OIS modal policy rate locked at 02:00 UTC.',
    }

    const catalysts: MacroCatalystsCatalog = {
      schemaVersion: 1,
      reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
      catalysts: [ECB_CATALYST, PPI_CATALYST, BOJ_CATALYST],
    }

    // BoJ day_only decision (02:30-04:30 UTC) + separate fixed-minute presser (06:15-07:30 UTC at 06:30 UTC)
    const bojSessionStart = Math.floor(Date.parse('2026-12-18T02:30:00Z') / 1000)
    const bojSessionEnd = Math.floor(Date.parse('2026-12-18T04:30:00Z') / 1000)
    const bojPresserStart = Math.floor(Date.parse('2026-12-18T06:15:00Z') / 1000)
    const bojPresserAt = Math.floor(Date.parse('2026-12-18T06:30:00Z') / 1000)
    const bojPresserEnd = Math.floor(Date.parse('2026-12-18T07:30:00Z') / 1000)

    const bojDecisionCandles: MacroMinuteCandle[] = []
    for (let ts = bojSessionStart; ts < bojSessionEnd; ts += 60) {
      bojDecisionCandles.push({
        timestamp: ts,
        offsetMinutes: Math.round((ts - bojSessionStart) / 60),
        rawOpenPrice: '94000000',
        rawHighPrice: '94000000',
        rawLowPrice: '94000000',
        rawClosePrice: '94000000',
        sampleCount: 1,
        quality: 'legacy_sampled',
        revision: 1,
        priceComplete: true,
        volumeComplete: false,
        tradeCount: null,
      })
    }
    const bojPresserCandles: MacroMinuteCandle[] = []
    for (let ts = bojPresserStart; ts < bojPresserEnd; ts += 60) {
      const off = Math.round((ts + 60 - bojPresserAt) / 60)
      const raw = off > 0 ? '93800000' : '94000000'
      bojPresserCandles.push({
        timestamp: ts,
        offsetMinutes: off,
        rawOpenPrice: raw,
        rawHighPrice: raw,
        rawLowPrice: raw,
        rawClosePrice: raw,
        sampleCount: 5,
        quality: 'observed',
        revision: 1,
        priceComplete: true,
        volumeComplete: true,
        tradeCount: 0,
      })
    }

    const bojEvent: MacroEventRecord = {
      slug: 'boj-2026-12-18',
      catalyst: 'boj',
      referencePeriod: '2026-12',
      originalScheduledAt: '2026-12-18T03:00:00Z',
      effectiveAt: null,
      timingPrecision: 'day_only',
      sessionWindow: {
        startAt: '2026-12-18T02:30:00Z',
        endAt: '2026-12-18T04:30:00Z',
        label: 'Tokyo Decision Window',
      },
      pressConferenceWindow: {
        scheduledAt: '2026-12-18T06:30:00Z',
        startAt: '2026-12-18T06:15:00Z',
        endAt: '2026-12-18T07:30:00Z',
        label: 'BoJ Governor Press Conference',
      },
      activePressConferenceWindowRevision: 1,
      schedulingStatus: 'released',
      scheduleNotice: null,
      scheduleHistory: [],
      scheduleSource: { label: 'BoJ', url: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm' },
      checkedAt: '2026-12-23T11:00:00Z',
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
          sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
          publishedAt: '2026-10-30T03:00:00Z',
          capturedAt: '2026-12-23T11:00:00Z',
        },
        consensus: null,
        firstActual: {
          scaledInt: 75,
          sourceLabel: 'BoJ',
          sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
          publishedAt: '2026-12-18T03:12:00Z',
          capturedAt: '2026-12-23T11:00:00Z',
          verifiedAt: '2026-12-23T11:00:00Z',
        },
        revisions: [],
        corrections: [],
        secondaryContext: [],
      },
      activeWindowRevision: 1,
      frozenComparisonSet: null,
    }

    // Putting a 06:30 UTC marker inside a 02:30-04:30 UTC BoJ decision window MUST fail validation
    const invalidBojMarkerCatalog: MacroEventsCatalog = {
      schemaVersion: 1,
      publicationId: 'macro-2026-12-23-r1',
      asOf: '2026-12-23T12:00:00Z',
      network: 'mainnet',
      features: { enabled: true, liveEnabled: true, exportsEnabled: true },
      expectedBasket: EXPECTED_BASKET,
      events: [
        {
          ...bojEvent,
          markers: [
            { offsetMinutes: 210, atIso: '2026-12-18T06:30:00Z', kind: 'press_conference', label: 'Out of bounds' },
          ],
        },
      ],
    }
    const markerIssues = validateMacroCatalog(catalysts, invalidBojMarkerCatalog, new Map(), { targetNetwork: 'mainnet' })
    expect(markerIssues.some((i) => i.code === 'marker_out_of_window_bounds')).toBe(true)

    // Overlapping ECB (12:15 UTC, 90m) + US PPI (12:30 UTC, 60m) on the same day, plus an 18-month-old ECB release
    const ecbRecent: MacroEventRecord = {
      ...bojEvent,
      slug: 'ecb-2026-09-10',
      catalyst: 'ecb',
      referencePeriod: '2026-09',
      originalScheduledAt: '2026-09-10T12:15:00Z',
      effectiveAt: '2026-09-10T12:15:00Z',
      timingPrecision: 'confirmed_minute',
      sessionWindow: null,
      pressConferenceWindow: null,
      activePressConferenceWindowRevision: null,
      activeWindowRevision: null,
      scheduleSource: { label: 'ECB', url: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html' },
      values: { previousAsKnown: null, consensus: null, firstActual: null, revisions: [], corrections: [], secondaryContext: [] },
    }
    const ecbOlder18m: MacroEventRecord = {
      ...ecbRecent,
      slug: 'ecb-2025-06-05',
      referencePeriod: '2025-06',
      originalScheduledAt: '2025-06-05T12:15:00Z',
      effectiveAt: '2025-06-05T12:15:00Z',
    }
    const ppiOverlap: MacroEventRecord = {
      ...ecbRecent,
      slug: 'ppi-2026-09-10',
      catalyst: 'ppi',
      referencePeriod: '2026-08',
      originalScheduledAt: '2026-09-10T12:30:00Z',
      effectiveAt: '2026-09-10T12:30:00Z',
      scheduleSource: { label: 'BLS', url: 'https://www.bls.gov/schedule/2026/09_sched.htm' },
    }

    const windows = new Map<string, MacroWindowFile>([
      [
        'boj-2026-12-18/1',
        {
          slug: 'boj-2026-12-18',
          revision: 1,
          windowPart: 'decision',
          effectiveAt: null,
          windowStart: bojSessionStart,
          windowEnd: bojSessionEnd,
          intervalSeconds: 60,
          chainId: 42161,
          ...EXPECTED_BASKET,
          sourceType: 'pyth_reconstructed',
          datasetGeneration: null,
          coverageStart: null,
          coverageEnd: null,
          finalizedThrough: bojSessionEnd,
          collectedAt: '2026-12-23T11:00:00Z',
          inputCursors: [],
          inputDigest: 'sha256:' + 'b'.repeat(64),
          calculationVersion: 'macro-calc-v1',
          candles: bojDecisionCandles,
          missingOffsets: [],
        },
      ],
      [
        'boj-2026-12-18/presser-1',
        {
          slug: 'boj-2026-12-18',
          revision: 1,
          windowPart: 'press_conference',
          effectiveAt: '2026-12-18T06:30:00Z',
          windowStart: bojPresserStart,
          windowEnd: bojPresserEnd,
          intervalSeconds: 60,
          chainId: 42161,
          ...EXPECTED_BASKET,
          sourceType: 'published_candles',
          datasetGeneration: 1,
          coverageStart: bojPresserStart,
          coverageEnd: bojPresserEnd,
          finalizedThrough: bojPresserEnd,
          collectedAt: '2026-12-23T11:00:00Z',
          inputCursors: [],
          inputDigest: 'sha256:' + 'c'.repeat(64),
          calculationVersion: 'macro-calc-v1',
          candles: bojPresserCandles,
          missingOffsets: [],
        },
      ],
    ])

    const catalog: MacroEventsCatalog = {
      schemaVersion: 1,
      publicationId: 'macro-2026-12-23-r1',
      asOf: '2026-12-23T12:00:00Z',
      network: 'mainnet',
      features: { enabled: true, liveEnabled: true, exportsEnabled: true },
      expectedBasket: EXPECTED_BASKET,
      events: [bojEvent, ecbRecent, ecbOlder18m, ppiOverlap],
    }

    const built = buildMacroArtifacts(catalysts, catalog, windows, { targetNetwork: 'mainnet' })

    // 1. BoJ decision window is raw_plxy (no relative returns, excluded from minute cohorts) while presser window is relative
    const bojSnap = built.eventSnapshots['boj-2026-12-18']
    expect(bojSnap.policyAction).toBe('hike')
    expect(bojSnap.archivedMetrics?.mode).toBe('raw_plxy')
    expect(bojSnap.archivedMetrics?.return15m.returnPct).toBeNull()
    expect(bojSnap.archivedMetrics?.points.every((pt) => pt.returnPct === null)).toBe(true)
    expect(bojSnap.archivedPressConferenceMetrics?.mode).toBe('relative')
    expect(bojSnap.archivedPressConferenceMetrics?.return15m.returnPct).toBeCloseTo(
      ((106_200_000 - 106_000_000) / 106_000_000) * 100,
      4,
    )
    const bojRow = built.seriesSnapshots.boj?.releases[0]
    expect(bojRow?.eligibleForPrice).toBe(false)
    expect(bojRow?.exclusionReasons).toContain('unscheduled_minute_window')

    // 2. Auto-detected intra-catalog overlaps link ECB 12:15 UTC and US PPI 12:30 UTC automatically
    const overlaps = detectIntraCatalogOverlaps(catalog.events, new Map(catalysts.catalysts.map((c) => [c.key, c])))
    expect(overlaps.get('ecb-2026-09-10')?.slugs).toEqual(['ppi-2026-09-10'])
    expect(overlaps.get('ppi-2026-09-10')?.slugs).toEqual(['ecb-2026-09-10'])
    expect(built.eventSnapshots['ecb-2026-09-10'].event.overlappingReleases).toContain('US PPI (2026-08)')
    expect(built.eventSnapshots['ppi-2026-09-10'].event.overlappingReleases).toContain('ECB (2026-09)')

    // 3. Multi-horizon series cohorts (12m/24m/36m): ECB has 1 in 12m, 2 in 24m (available), 0 older than 24m (36m unavailable)
    const ecbSeries = built.seriesSnapshots.ecb
    expect(ecbSeries?.defaultHorizonMonths).toBe(24)
    expect(ecbSeries?.cohortsByHorizon?.['12m'].totalInventoriedInHorizon).toBe(1)
    expect(ecbSeries?.cohortsByHorizon?.['12m'].available).toBe(true)
    expect(ecbSeries?.cohortsByHorizon?.['24m'].totalInventoriedInHorizon).toBe(2)
    expect(ecbSeries?.cohortsByHorizon?.['24m'].available).toBe(true)
    expect(ecbSeries?.cohortsByHorizon?.['36m'].available).toBe(false)

    // 4. day_only phase progression respects Tokyo sessionWindow without fake minute countdown
    expect(resolveEventPhase(bojEvent, Date.parse('2026-12-18T02:00:00Z'))).toBe('upcoming')
    expect(resolveEventPhase(bojEvent, Date.parse('2026-12-18T03:00:00Z'))).toBe('live_reaction')
    expect(resolveEventPhase(bojEvent, Date.parse('2026-12-18T04:30:00Z'))).toBe('recap')
  })

  it('deterministically selects the highest-signal verified replay for featuredDiscovery from the real checked-in catalog', () => {
    const dataDir = resolve(process.cwd(), 'data/macro')
    const catalysts = JSON.parse(
      readFileSync(resolve(dataDir, 'catalysts.json'), 'utf8'),
    ) as MacroCatalystsCatalog
    const events = JSON.parse(
      readFileSync(resolve(dataDir, 'events.json'), 'utf8'),
    ) as MacroEventsCatalog
    const windows = new Map<string, MacroWindowFile>()
    for (const ev of events.events) {
      if (ev.sessionWindow?.archiveRevision != null) {
        const key = ev.slug + '/' + String(ev.sessionWindow.archiveRevision)
        windows.set(key, JSON.parse(readFileSync(resolve(dataDir, 'windows', key + '.json'), 'utf8')) as MacroWindowFile)
      }
      if (ev.activeWindowRevision !== null && !ev.sharedWindowSlug) {
        const winPath = resolve(dataDir, `windows/${ev.slug}/${ev.activeWindowRevision}.json`)
        windows.set(
          `${ev.slug}/${ev.activeWindowRevision}`,
          JSON.parse(readFileSync(winPath, 'utf8')) as MacroWindowFile,
        )
      }
      if (ev.activePressConferenceWindowRevision !== undefined && ev.activePressConferenceWindowRevision !== null) {
        const rev = ev.activePressConferenceWindowRevision
        const winPath = resolve(dataDir, `windows/${ev.slug}/presser-${rev}.json`)
        windows.set(
          `${ev.slug}/presser-${rev}`,
          JSON.parse(readFileSync(winPath, 'utf8')) as MacroWindowFile,
        )
      }
    }

    const built = buildMacroArtifacts(catalysts, events, windows, { targetNetwork: 'mainnet' })
    const discovery = built.manifest.featuredDiscovery
    expect(discovery).not.toBeNull()
    expect(discovery?.slug).toBe('fomc-2026-12-09')
    expect(discovery?.dateLabel).toBe('December 9')
    expect(discovery?.headline).toBe(
      'The Fed met expectations. The dollar jumped 0.42% and gave it all back within an hour.',
    )
    expect(discovery?.return1mPct).toBeCloseTo(0.1329, 3)
    expect(discovery?.return15mPct).toBeCloseTo(0.4228, 3)
    expect(discovery?.return60mPct).toBeCloseTo(-0.0675, 3)
    expect(discovery?.sparklinePoints.length).toBeGreaterThanOrEqual(15)
  })
})
