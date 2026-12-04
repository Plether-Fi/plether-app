import { describe, expect, it } from 'vitest'
import {
  assessPositionFadRisk,
  calculatePriceRisk,
  findLiquidationThreshold,
  formatLiquidationPrice,
  projectCarry,
  type PerpsPriceRiskInputs,
} from '../perpsRisk'
import fixtures from './fixtures/perpsRisk.v1.2.2.json'

describe('canonical price risk (unchanged Solidity vectors from v1.2.2)', () => {
  for (const fixture of fixtures.cases) {
    it(`matches Solidity: ${fixture.name}`, () => {
      // Preserve the recorded Solidity vectors; adapt their field spelling only at this test boundary.
      const input = Object.fromEntries(Object.entries(fixture.input).map(([key, value]) => [key.replace('UsdcAtoms', 'AssetAtoms').replace('Usdc', 'Assets'), key === 'side' ? value : BigInt(value)])) as unknown as PerpsPriceRiskInputs
      const result = findLiquidationThreshold(input)
      expect(result).toEqual(fixture.expected.status === 'boundary'
        ? { status: 'boundary', price: BigInt(fixture.expected.price!) }
        : { status: 'out-of-range' })
      if (result.status === 'boundary') {
        expect(calculatePriceRisk(input, result.price).liquidatable).toBe(true)
        const healthyTick = result.price + (input.side === 0 ? -1n : 1n)
        if (healthyTick >= 0n && healthyTick <= input.capPrice) expect(calculatePriceRisk(input, healthyTick).liquidatable).toBe(false)
      }
    })
  }

  it('keeps missing input distinct from a proven absent boundary', () => {
    expect(findLiquidationThreshold(undefined)).toEqual({ status: 'unavailable' })
  })
  it('formats valid endpoint thresholds and exact precision', () => {
    expect(formatLiquidationPrice(0n, 200_000_000n)).toBe('2.0000')
    expect(formatLiquidationPrice(200_000_000n, 200_000_000n)).toBe('0.0000')
    expect(formatLiquidationPrice(102_397_603n, 200_000_000n, 8)).toBe('0.97602397')
    expect(formatLiquidationPrice(97_597_597n, 200_000_000n, 8)).toBe('1.02402403')
  })
  it('pays carry from position margin before touching free USDG', () => {
    expect(projectCarry(250_000_000n, 750_000_000n, 20_000_000n)).toEqual({
      positionMarginAssets: 230_000_000n, freeSettlementAssets: 750_000_000n, uncoveredCarryAssets: 0n,
    })
    expect(projectCarry(250n, 750n, 300n)).toEqual({
      positionMarginAssets: 0n, freeSettlementAssets: 700n, uncoveredCarryAssets: 0n,
    })
    expect(projectCarry(250n, 750n, 1007n)).toEqual({
      positionMarginAssets: 0n, freeSettlementAssets: 0n, uncoveredCarryAssets: 7n,
    })
    expect(projectCarry(250n, 750n, 1007n, 5n)).toEqual({
      positionMarginAssets: 0n, freeSettlementAssets: 0n, uncoveredCarryAssets: 2n,
    })
    expect(projectCarry(250n, 750n, 1007n, 20n)).toEqual({
      positionMarginAssets: 0n, freeSettlementAssets: 0n, uncoveredCarryAssets: 0n,
    })
  })
})

describe('assessPositionFadRisk', () => {
  const notional = 100_000_000_000n // 100,000 USDG
  const fadMarginBps = 200n // 2.00% -> 2,000 USDG FAD maintenance

  it('flags positions at or below the FAD maintenance boundary as intraday', () => {
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: 920_000_000n, fadMarginBps })).toEqual({
      status: 'intraday',
      fadMarginBps: 200n,
      fadMaintenanceMarginAssets: 2_000_000_000n,
      marginShortfallAssets: 1_080_000_001n,
      bufferAssets: 0n,
      bufferBps: 0n,
    })
    // Equality triggers liquidation onchain (equity <= maintenance).
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: 2_000_000_000n, fadMarginBps })).toEqual({
      status: 'intraday',
      fadMarginBps: 200n,
      fadMaintenanceMarginAssets: 2_000_000_000n,
      marginShortfallAssets: 1n,
      bufferAssets: 0n,
      bufferBps: 0n,
    })
  })

  it('flags positions strictly above FAD maintenance up to 1.5x as approaching', () => {
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: 2_450_000_000n, fadMarginBps })).toEqual({
      status: 'approaching',
      fadMarginBps: 200n,
      fadMaintenanceMarginAssets: 2_000_000_000n,
      marginShortfallAssets: 0n,
      bufferAssets: 450_000_000n,
      bufferBps: 45n,
    })
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: 3_000_000_000n, fadMarginBps })?.status)
      .toBe('approaching')
  })

  it('marks positions above 1.5x FAD maintenance as safe and handles missing inputs', () => {
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: 3_000_000_001n, fadMarginBps })?.status)
      .toBe('safe')
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: undefined, fadMarginBps })).toBeUndefined()
    expect(assessPositionFadRisk({ notionalAssets: 0n, equityAssets: 1_000_000n, fadMarginBps })).toBeUndefined()
    expect(assessPositionFadRisk({ notionalAssets: notional, equityAssets: 1_000_000n, fadMarginBps: 0n })).toBeUndefined()
  })
})
