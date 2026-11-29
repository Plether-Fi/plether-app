import { describe, expect, it } from 'vitest'
import type { FadPositionRiskRecord } from '../api/positions'
import { buildLpPayoffCurve, normalizePayoffPositions } from './lpPayoffCurve'

function makePosition(overrides: Partial<FadPositionRiskRecord> = {}): FadPositionRiskRecord {
  return {
    account: '0x1111111111111111111111111111111111111111',
    discordUsername: 'alice',
    side: 'long',
    size: '100000000000000000000000', // 100,000 plDXY
    notionalAssets: '100000000000', // 100,000 USDG at raw 1.00
    marginAssets: '5000000000', // 5,000 USDG
    maxProfitAssets: '20000000000', // 20,000 USDG cap
    traderClaimAssets: '0',
    unrealizedPnlAssets: '0',
    currentEquityAssets: '5000000000',
    projectedCarryToFadAssets: '0',
    projectedEquityAtFadAssets: '5000000000',
    normalRequiredMarginAssets: '100000000',
    fadRequiredMarginAssets: '3000000000',
    fadMarginBufferAssets: '2000000000',
    marginNeededToSurviveAssets: '0',
    effectiveLeverageX100: 2000,
    entryPrice: '100000000', // raw 1.00 -> display 1.00
    markPrice: '100000000',
    normalLiquidationPrice: '104900000', // raw 1.049 -> display 0.951
    fadLiquidationPrice: '102000000',
    distanceToFadLiquidationBps: 200,
    liquidatableNow: false,
    dangerStatus: 'safe',
    ...overrides,
  }
}

describe('lpPayoffCurve', () => {
  it('bounds long position LP gains at posted collateral and LP losses at maxProfitAssets', () => {
    const pos = makePosition()
    const curve = buildLpPayoffCurve({
      positions: [pos],
      liveMarkRaw: '100000000',
      poolTotalAssets: '500000000000', // 500k USDG
      capRaw: '200000000',
      range: 'full',
      sampleCount: 80,
    })

    expect(curve).not.toBeNull()
    if (!curve) return

    // At live mark (1.00 display), PnL = 0 -> LP delta = 0
    expect(curve.livePoint.lpDeltaAssets).toBe(0)
    // When display drops sharply (long loses), LP gain is capped at trader collateral (+5,000 USDG)
    expect(curve.maxLpDeltaAssets).toBe(5_000_000_000)
    // When display surges (long profits), LP loss is capped at -maxProfitAssets (-20,000 USDG)
    expect(curve.minLpDeltaAssets).toBe(-20_000_000_000)
    // Solvency multiple at worst-case point: 500k / 20k = 25x
    expect(curve.worstCasePoint.solvencyMultiple).toBeCloseTo(25, 4)
  })

  it('nets opposing long and short positions and injects liquidation/cap kinks', () => {
    const longPos = makePosition({
      account: '0x1111111111111111111111111111111111111111',
      side: 'long',
      marginAssets: '3000000000',
      currentEquityAssets: '3000000000',
      normalLiquidationPrice: '102900000', // display 0.971
    })
    const shortPos = makePosition({
      account: '0x2222222222222222222222222222222222222222',
      side: 'short',
      marginAssets: '3000000000',
      currentEquityAssets: '3000000000',
      normalLiquidationPrice: '97100000', // display 1.029
    })

    const normalized = normalizePayoffPositions([longPos, shortPos])
    expect(normalized).toHaveLength(2)

    const curve = buildLpPayoffCurve({
      positions: [longPos, shortPos],
      liveMarkRaw: '100000000',
      poolTotalAssets: '500000000000',
      range: '5pct',
    })

    expect(curve).not.toBeNull()
    if (!curve) return

    expect(curve.longCount).toBe(1)
    expect(curve.shortCount).toBe(1)
    expect(curve.kinkDisplayPrices.length).toBeGreaterThanOrEqual(2)
    // Because balanced long & short cancel near live mark, LP delta stays ~0 between the two kinks
    expect(curve.livePoint.lpDeltaAssets).toBe(0)
    // Beyond either kink (>3% shock), the losing side caps out while the winning side continues
    const leftEdge = curve.points[0]
    const rightEdge = curve.points[curve.points.length - 1]
    expect(leftEdge.liquidatedCount).toBe(1)
    expect(rightEdge.liquidatedCount).toBe(1)
    expect(leftEdge.lpDeltaAssets).toBeLessThan(0)
    expect(rightEdge.lpDeltaAssets).toBeLessThan(0)
  })

  it('computes a flatter post-FAD curve after sweeping positions that liquidate at FAD', () => {
    const sweptLong = makePosition({
      account: '0x1111111111111111111111111111111111111111',
      side: 'long',
      size: '200000000000000000000000',
      marginAssets: '2000000000',
      currentEquityAssets: '2000000000',
      projectedEquityAtFadAssets: '1900000000',
      dangerStatus: 'would_liquidate_at_fad',
    })
    const safeLong = makePosition({
      account: '0x2222222222222222222222222222222222222222',
      side: 'long',
      size: '50000000000000000000000',
      marginAssets: '10000000000',
      currentEquityAssets: '10000000000',
      projectedEquityAtFadAssets: '9950000000',
      dangerStatus: 'safe',
    })

    const curve = buildLpPayoffCurve({
      positions: [sweptLong, safeLong],
      liveMarkRaw: '100000000',
      poolTotalAssets: '500000000000',
      range: '5pct',
    })

    expect(curve).not.toBeNull()
    if (!curve) return

    expect(curve.sweptAtFadCount).toBe(1)
    expect(curve.survivingFadCount).toBe(1)
    expect(curve.postFadPoints).toHaveLength(curve.points.length)
    // Post-FAD worst-case loss is strictly smaller in magnitude than live intraday worst-case loss
    expect(Math.abs(curve.postFadWorstCasePoint.lpDeltaAssets)).toBeLessThan(
      Math.abs(curve.worstCasePoint.lpDeltaAssets),
    )
  })
})
