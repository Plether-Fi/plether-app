import type { FadPositionRiskRecord } from '../api/positions'

const SIZE_TO_ASSET_DIVISOR = 100_000_000_000_000_000_000n // 1e20 = (1e18 * 1e8) / 1e6
const DEFAULT_CAP_RAW = 200_000_000n // 2.00 plDXY in 1e8 raw units
const PRICE_SCALE = 1e8

export type PayoffRangeId = '2pct' | '5pct' | '15pct' | 'full'

export interface NormalizedPayoffPosition {
  account: string
  side: 'long' | 'short'
  size: bigint
  entryRaw: bigint
  entryCostAssets: bigint
  collateralAssets: bigint
  maxProfitAssets: bigint
  normalLiquidationRaw: bigint | null
  zeroEquityRaw: bigint | null
  profitCapRaw: bigint
}

export interface PayoffCurvePoint {
  /** Raw basket price in 1e8 units (0 < rawPrice <= capRaw). */
  rawPrice: number
  /** Canonical inverted plDXY display price: (capRaw - rawPrice) / 1e8. */
  displayPrice: number
  /** Percentage shock vs live display mark (e.g. +2.5 means +2.5% plDXY). */
  shockPct: number
  /** Simulated LP terminal price delta in USDG 1e6 units (positive = LP gain, negative = LP loss). */
  lpDeltaAssets: number
  /** Projected pool assets at this mark (poolBaseAssets + lpDeltaAssets) in USDG 1e6 units. */
  projectedPoolAssets: number
  /** Net LP liability owed to traders at this mark: max(0, -lpDeltaAssets) in USDG 1e6 units. */
  netLiabilityAssets: number
  /** Solvency multiple (poolTotal / netLiability), or null when netLiability <= 0. */
  solvencyMultiple: number | null
  /** Number of open positions whose collateral hits zero or liquidation at this mark. */
  liquidatedCount: number
  /** Number of open positions whose trader profit reaches maxProfitAssets at this mark. */
  cappedCount: number
  /** True when this point is an exact position liquidation/cap kink or the live mark. */
  isKink: boolean
  isLiveMark: boolean
}

export interface PayoffCurveResult {
  points: PayoffCurvePoint[]
  postFadPoints: PayoffCurvePoint[]
  liveMarkDisplay: number
  liveMarkRaw: number
  capDisplay: number
  livePoint: PayoffCurvePoint
  postFadLivePoint: PayoffCurvePoint
  worstCasePoint: PayoffCurvePoint
  postFadWorstCasePoint: PayoffCurvePoint
  bestCasePoint: PayoffCurvePoint
  minLpDeltaAssets: number
  maxLpDeltaAssets: number
  kinkDisplayPrices: number[]
  positionCount: number
  longCount: number
  shortCount: number
  sweptAtFadCount: number
  survivingFadCount: number
}

function parseBigIntSafe(raw: string | null | undefined, fallback = 0n): bigint {
  if (!raw || !/^-?\d+$/.test(raw.trim())) return fallback
  try {
    return BigInt(raw.trim())
  } catch {
    return fallback
  }
}

function computeNotionalAssets(size: bigint, rawPrice: bigint, capRaw: bigint): bigint {
  if (size <= 0n || rawPrice <= 0n) return 0n
  const clamped = rawPrice > capRaw ? capRaw : rawPrice
  return (size * clamped) / SIZE_TO_ASSET_DIVISOR
}

function computeRawTraderPnl(
  side: 'long' | 'short',
  size: bigint,
  entryCostAssets: bigint,
  rawPrice: bigint,
  capRaw: bigint,
): bigint {
  const curNotional = computeNotionalAssets(size, rawPrice, capRaw)
  return side === 'long' ? entryCostAssets - curNotional : curNotional - entryCostAssets
}

export function normalizePayoffPositions(
  positions: readonly FadPositionRiskRecord[],
  capRawBig: bigint = DEFAULT_CAP_RAW,
  options?: { postFad?: boolean },
): NormalizedPayoffPosition[] {
  const postFad = options?.postFad === true
  const result: NormalizedPayoffPosition[] = []
  for (const pos of positions) {
    if (
      postFad &&
      (pos.dangerStatus === 'liquidatable_now' || pos.dangerStatus === 'would_liquidate_at_fad')
    ) {
      continue
    }
    const size = parseBigIntSafe(pos.size)
    const entryRaw = parseBigIntSafe(pos.entryPrice)
    const markRaw = parseBigIntSafe(pos.markPrice)
    if (size <= 0n || entryRaw <= 0n || markRaw <= 0n) continue

    const entryCostAssets = computeNotionalAssets(size, entryRaw, capRawBig)
    const equityRawStr = postFad ? pos.projectedEquityAtFadAssets : pos.currentEquityAssets
    const currentEquity = parseBigIntSafe(equityRawStr)
    const pnlAtMark = computeRawTraderPnl(pos.side, size, entryCostAssets, markRaw, capRawBig)
    const collateralAssets = currentEquity > pnlAtMark ? currentEquity - pnlAtMark : 0n

    const fallbackMaxProfit =
      pos.side === 'long'
        ? entryCostAssets
        : (() => {
            const capNotional = computeNotionalAssets(size, capRawBig, capRawBig)
            return capNotional > entryCostAssets ? capNotional - entryCostAssets : 0n
          })()
    const explicitMaxProfit =
      pos.maxProfitAssets != null ? parseBigIntSafe(pos.maxProfitAssets, -1n) : -1n
    const maxProfitAssets = explicitMaxProfit >= 0n ? explicitMaxProfit : fallbackMaxProfit

    // Zero-equity raw price where rawTraderPnl == -collateralAssets
    let zeroEquityRaw: bigint | null = null
    if (pos.side === 'long') {
      // entryCost - size*r/1e20 = -collateral => r = (entryCost + collateral) * 1e20 / size
      const targetRaw = ((entryCostAssets + collateralAssets) * SIZE_TO_ASSET_DIVISOR) / size
      if (targetRaw >= 1n && targetRaw <= capRawBig) {
        zeroEquityRaw = targetRaw
      }
    } else if (entryCostAssets > collateralAssets) {
      // size*r/1e20 - entryCost = -collateral => r = (entryCost - collateral) * 1e20 / size
      const targetRaw = ((entryCostAssets - collateralAssets) * SIZE_TO_ASSET_DIVISOR) / size
      if (targetRaw >= 1n && targetRaw <= capRawBig) {
        zeroEquityRaw = targetRaw
      }
    }

    // Profit-cap raw price where rawTraderPnl == maxProfitAssets
    let profitCapRaw: bigint
    if (pos.side === 'long') {
      // entryCost - size*r/1e20 = maxProfit => r = max(1, (entryCost - maxProfit) * 1e20 / size)
      const numer = entryCostAssets > maxProfitAssets ? entryCostAssets - maxProfitAssets : 0n
      const targetRaw = (numer * SIZE_TO_ASSET_DIVISOR) / size
      profitCapRaw = targetRaw < 1n ? 1n : targetRaw > capRawBig ? capRawBig : targetRaw
    } else {
      // size*r/1e20 - entryCost = maxProfit => r = min(capRaw, (entryCost + maxProfit) * 1e20 / size)
      const targetRaw = ((entryCostAssets + maxProfitAssets) * SIZE_TO_ASSET_DIVISOR) / size
      profitCapRaw = targetRaw < 1n ? 1n : targetRaw > capRawBig ? capRawBig : targetRaw
    }

    const liqSource = postFad ? pos.fadLiquidationPrice : pos.normalLiquidationPrice
    const normalLiquidationRaw =
      liqSource != null && /^\d+$/.test(liqSource) ? BigInt(liqSource) : null

    result.push({
      account: pos.account,
      side: pos.side,
      size,
      entryRaw,
      entryCostAssets,
      collateralAssets,
      maxProfitAssets,
      normalLiquidationRaw,
      zeroEquityRaw,
      profitCapRaw,
    })
  }
  return result
}

export function evaluatePayoffAtRawPrice(
  normalized: readonly NormalizedPayoffPosition[],
  rawPriceBig: bigint,
  capRawBig: bigint,
  liveMarkDisplay: number,
  poolBaseAssets: number,
  livePoolTotalAssets: number,
  isKink: boolean,
  isLiveMark: boolean,
): PayoffCurvePoint {
  let lpDeltaBig = 0n
  let liquidatedCount = 0
  let cappedCount = 0

  for (const pos of normalized) {
    const rawPnl = computeRawTraderPnl(pos.side, pos.size, pos.entryCostAssets, rawPriceBig, capRawBig)
    let boundedPnl = rawPnl
    if (boundedPnl < -pos.collateralAssets) {
      boundedPnl = -pos.collateralAssets
    }
    if (boundedPnl > pos.maxProfitAssets) {
      boundedPnl = pos.maxProfitAssets
    }
    lpDeltaBig += -boundedPnl

    // Check liquidation / zero-equity boundary
    const hitLiq =
      pos.normalLiquidationRaw != null
        ? pos.side === 'long'
          ? rawPriceBig >= pos.normalLiquidationRaw
          : rawPriceBig <= pos.normalLiquidationRaw
        : rawPnl <= -pos.collateralAssets
    if (hitLiq) {
      liquidatedCount += 1
    }

    if (pos.maxProfitAssets > 0n && rawPnl >= pos.maxProfitAssets) {
      cappedCount += 1
    }
  }

  const rawPrice = Number(rawPriceBig)
  const capNum = Number(capRawBig)
  const displayPrice = (capNum - rawPrice) / PRICE_SCALE
  const shockPct = liveMarkDisplay > 0 ? ((displayPrice - liveMarkDisplay) / liveMarkDisplay) * 100 : 0
  const lpDeltaAssets = Number(lpDeltaBig)
  const projectedPoolAssets = Math.max(0, poolBaseAssets + lpDeltaAssets)
  const netLiabilityAssets = Math.max(0, -lpDeltaAssets)
  const solvencyMultiple =
    netLiabilityAssets > 0 ? livePoolTotalAssets / netLiabilityAssets : null

  return {
    rawPrice,
    displayPrice,
    shockPct,
    lpDeltaAssets,
    projectedPoolAssets,
    netLiabilityAssets,
    solvencyMultiple,
    liquidatedCount,
    cappedCount,
    isKink,
    isLiveMark,
  }
}

export function buildLpPayoffCurve({
  positions,
  liveMarkRaw,
  poolTotalAssets,
  capRaw = DEFAULT_CAP_RAW,
  range = '5pct',
  sampleCount = 72,
}: {
  positions: readonly FadPositionRiskRecord[]
  liveMarkRaw: string | number | bigint
  poolTotalAssets: string | number
  capRaw?: string | number | bigint
  range?: PayoffRangeId
  sampleCount?: number
}): PayoffCurveResult | null {
  const capRawBig =
    typeof capRaw === 'bigint'
      ? capRaw
      : typeof capRaw === 'number'
        ? BigInt(Math.round(capRaw))
        : parseBigIntSafe(capRaw, DEFAULT_CAP_RAW)
  const liveRawBig =
    typeof liveMarkRaw === 'bigint'
      ? liveMarkRaw
      : typeof liveMarkRaw === 'number'
        ? BigInt(Math.round(liveMarkRaw))
        : parseBigIntSafe(liveMarkRaw, 0n)

  if (capRawBig <= 1n || liveRawBig <= 0n || liveRawBig >= capRawBig) {
    return null
  }

  const capNum = Number(capRawBig)
  const liveRawNum = Number(liveRawBig)
  const capDisplay = capNum / PRICE_SCALE
  const liveMarkDisplay = (capNum - liveRawNum) / PRICE_SCALE
  const livePoolAssetsNum =
    typeof poolTotalAssets === 'number' ? poolTotalAssets : Number(poolTotalAssets)
  if (!Number.isFinite(livePoolAssetsNum) || livePoolAssetsNum < 0) return null

  const normalized = normalizePayoffPositions(positions, capRawBig)
  const postFadNormalized = normalizePayoffPositions(positions, capRawBig, { postFad: true })
  const longCount = normalized.filter((p) => p.side === 'long').length
  const shortCount = normalized.length - longCount
  const sweptAtFadCount = Math.max(0, normalized.length - postFadNormalized.length)
  const survivingFadCount = postFadNormalized.length

  // Anchor poolBaseAssets so at liveMarkRaw projectedPoolAssets === livePoolAssetsNum
  const initialLiveEval = evaluatePayoffAtRawPrice(
    normalized,
    liveRawBig,
    capRawBig,
    liveMarkDisplay,
    livePoolAssetsNum,
    livePoolAssetsNum,
    false,
    true,
  )
  const poolBaseAssets = livePoolAssetsNum - initialLiveEval.lpDeltaAssets

  const initialPostFadLiveEval = evaluatePayoffAtRawPrice(
    postFadNormalized,
    liveRawBig,
    capRawBig,
    liveMarkDisplay,
    livePoolAssetsNum,
    livePoolAssetsNum,
    false,
    true,
  )
  const postFadPoolBaseAssets = livePoolAssetsNum - initialPostFadLiveEval.lpDeltaAssets

  // Determine visible display price bounds
  const minDisplayBound = 0.01
  const maxDisplayBound = capDisplay - 0.01
  let minDisplay: number
  let maxDisplay: number
  if (range === 'full') {
    minDisplay = minDisplayBound
    maxDisplay = maxDisplayBound
  } else {
    const pct = range === '2pct' ? 0.02 : range === '5pct' ? 0.05 : 0.15
    minDisplay = Math.max(minDisplayBound, liveMarkDisplay * (1 - pct))
    maxDisplay = Math.min(maxDisplayBound, liveMarkDisplay * (1 + pct))
  }

  // Convert display bounds to raw bounds (remember inverse relation!)
  const maxRawVisible = Math.min(
    capNum - 1,
    Math.max(1, Math.round(capNum - minDisplay * PRICE_SCALE)),
  )
  const minRawVisible = Math.min(
    capNum - 1,
    Math.max(1, Math.round(capNum - maxDisplay * PRICE_SCALE)),
  )

  // Collect exact sample grid + exact kinks (zero-equity, normal liq, FAD liq, profit cap) + live mark
  const rawSamples = new Map<number, { isKink: boolean; isPostFadKink: boolean; isLiveMark: boolean }>()
  const steps = Math.max(24, sampleCount)
  for (let i = 0; i <= steps; i += 1) {
    const t = i / steps
    const d = minDisplay + (maxDisplay - minDisplay) * t
    const r = Math.min(capNum - 1, Math.max(1, Math.round(capNum - d * PRICE_SCALE)))
    rawSamples.set(r, { isKink: false, isPostFadKink: false, isLiveMark: false })
  }

  // Always inject live mark
  rawSamples.set(liveRawNum, { isKink: false, isPostFadKink: false, isLiveMark: true })

  // Inject exact live kinks inside visible range
  const kinkDisplayPrices: number[] = []
  for (const pos of normalized) {
    const candidates = [pos.zeroEquityRaw, pos.normalLiquidationRaw, pos.profitCapRaw]
    for (const c of candidates) {
      if (c == null) continue
      const cNum = Number(c)
      if (cNum >= minRawVisible && cNum <= maxRawVisible) {
        const existing = rawSamples.get(cNum)
        rawSamples.set(cNum, {
          isKink: true,
          isPostFadKink: existing?.isPostFadKink ?? false,
          isLiveMark: existing?.isLiveMark ?? false,
        })
        kinkDisplayPrices.push((capNum - cNum) / PRICE_SCALE)
      }
    }
  }

  // Also inject post-FAD kinks on the shared x-grid so hovering aligns 1-to-1
  for (const pos of postFadNormalized) {
    const candidates = [pos.zeroEquityRaw, pos.normalLiquidationRaw, pos.profitCapRaw]
    for (const c of candidates) {
      if (c == null) continue
      const cNum = Number(c)
      if (cNum >= minRawVisible && cNum <= maxRawVisible) {
        const existing = rawSamples.get(cNum)
        rawSamples.set(cNum, {
          isKink: existing?.isKink ?? false,
          isPostFadKink: true,
          isLiveMark: existing?.isLiveMark ?? false,
        })
      }
    }
  }

  // Sort ascending by displayPrice (descending by rawPrice)
  const sortedEntries = Array.from(rawSamples.entries()).sort((a, b) => b[0] - a[0])
  const points = sortedEntries.map(([r, meta]) =>
    evaluatePayoffAtRawPrice(
      normalized,
      BigInt(r),
      capRawBig,
      liveMarkDisplay,
      poolBaseAssets,
      livePoolAssetsNum,
      meta.isKink,
      meta.isLiveMark,
    ),
  )
  const postFadPoints = sortedEntries.map(([r, meta]) =>
    evaluatePayoffAtRawPrice(
      postFadNormalized,
      BigInt(r),
      capRawBig,
      liveMarkDisplay,
      postFadPoolBaseAssets,
      livePoolAssetsNum,
      meta.isPostFadKink,
      meta.isLiveMark,
    ),
  )

  const livePoint =
    points.find((p) => p.isLiveMark) ??
    evaluatePayoffAtRawPrice(
      normalized,
      liveRawBig,
      capRawBig,
      liveMarkDisplay,
      poolBaseAssets,
      livePoolAssetsNum,
      false,
      true,
    )

  const postFadLivePoint =
    postFadPoints.find((p) => p.isLiveMark) ??
    evaluatePayoffAtRawPrice(
      postFadNormalized,
      liveRawBig,
      capRawBig,
      liveMarkDisplay,
      postFadPoolBaseAssets,
      livePoolAssetsNum,
      false,
      true,
    )

  let worstCasePoint = points[0]
  let bestCasePoint = points[0]
  for (const pt of points) {
    if (pt.lpDeltaAssets < worstCasePoint.lpDeltaAssets) worstCasePoint = pt
    if (pt.lpDeltaAssets > bestCasePoint.lpDeltaAssets) bestCasePoint = pt
  }

  let postFadWorstCasePoint = postFadPoints[0]
  for (const pt of postFadPoints) {
    if (pt.lpDeltaAssets < postFadWorstCasePoint.lpDeltaAssets) postFadWorstCasePoint = pt
  }

  // Deduplicate nearby kink display prices for subtle markers
  const uniqueKinks = Array.from(new Set(kinkDisplayPrices.map((d) => Number(d.toFixed(5))))).sort(
    (a, b) => a - b,
  )

  return {
    points,
    postFadPoints,
    liveMarkDisplay,
    liveMarkRaw: liveRawNum,
    capDisplay,
    livePoint,
    postFadLivePoint,
    worstCasePoint,
    postFadWorstCasePoint,
    bestCasePoint,
    minLpDeltaAssets: worstCasePoint.lpDeltaAssets,
    maxLpDeltaAssets: bestCasePoint.lpDeltaAssets,
    kinkDisplayPrices: uniqueKinks,
    positionCount: normalized.length,
    longCount,
    shortCount,
    sweptAtFadCount,
    survivingFadCount,
  }
}
