import { describe, expect, it } from 'vitest'
import {
  advanceLiveCarryState,
  calculateCarryRateAtomsPerMs,
  calculateCarryRatePerSecondUsdg,
  calculatePendingCarryAssets,
  formatLiveCarrySummary,
  syncLiveCarrySnapshot,
  type PerpsCarryAccrual,
} from '../perpsCarry'

const snapshot = {
  unsettledCarryAssets: 2_000_000n,
  maxProfitAssets: 100_000_000n,
  lastCarryIndex: 0n,
  currentCarryIndex: 50_000_000_000_000_000n, // 5% annual index growth (0.05e18)
}

describe('calculatePendingCarryAssets', () => {
  it('adds unpaid carry to one year of flat 5% carry on maxProfitAssets', () => {
    expect(calculatePendingCarryAssets(snapshot)).toBe(7_000_000n)
  })

  it.each([
    { maxProfitAssets: 0n },
    { currentCarryIndex: 0n },
    { lastCarryIndex: 50_000_000_000_000_000n },
  ])('retains unpaid carry without new accrual for %o', (overrides) => {
    expect(calculatePendingCarryAssets({ ...snapshot, ...overrides })).toBe(2_000_000n)
  })

  it('does not subtract unpaid carry when the current index is below the checkpoint', () => {
    expect(calculatePendingCarryAssets({ ...snapshot, lastCarryIndex: 10n ** 18n })).toBe(2_000_000n)
  })

  it('accrues from the delta between currentCarryIndex and lastCarryIndex', () => {
    expect(calculatePendingCarryAssets({
      ...snapshot, lastCarryIndex: 10_000_000_000_000_000n, currentCarryIndex: 35_000_000_000_000_000n,
    })).toBe(4_500_000n)
  })

  it('floors fractional USDG atoms instead of rounding up', () => {
    expect(calculatePendingCarryAssets({ ...snapshot, maxProfitAssets: 39n })).toBe(2_000_001n)
  })

  it.each(Object.keys(snapshot) as (keyof typeof snapshot)[])('returns unavailable for missing %s', (key) => {
    expect(calculatePendingCarryAssets({ ...snapshot, [key]: undefined })).toBeUndefined()
  })
})

describe('live carry accrual projection', () => {
  const baseAccrual: PerpsCarryAccrual = {
    basePendingCarryAssets: 73_731_400n,
    maxProfitAssets: 152_136_315_554n,
    baseCarryBps: 500n,
    lastCarryIndex: 5_287_315_765_581n,
    unsettledCarryAssets: 0n,
  }

  it('computes exact flat annual carry rates per second and per ms', () => {
    const ratePerSec = calculateCarryRatePerSecondUsdg(100_000_000_000n, 500n) // 100k USDG @ 5%
    expect(ratePerSec * 365 * 86_400).toBeCloseTo(5_000, 8)
    expect(calculateCarryRateAtomsPerMs(100_000_000_000n, 500n)).toBeCloseTo(ratePerSec * 1_000, 8)
    expect(calculateCarryRatePerSecondUsdg(0n, 500n)).toBe(0)
    expect(calculateCarryRatePerSecondUsdg(100_000_000_000n, 0n)).toBe(0)
  })

  it('formats live carry at standard 2-decimal summary precision and whole USDG at >= 100 000', () => {
    expect(formatLiveCarrySummary(73_731_482)).toEqual({
      text: '73.73',
      decimals: 2,
      quantizedUnits: 7_373,
    })
    expect(formatLiveCarrySummary(1_234_567_890)).toEqual({
      text: '1 234.56',
      decimals: 2,
      quantizedUnits: 123_456,
    })
    expect(formatLiveCarrySummary(73_739_999)).toEqual({
      text: '73.73',
      decimals: 2,
      quantizedUnits: 7_373,
    })
    expect(formatLiveCarrySummary(100_000_999_999)).toEqual({
      text: '100 000',
      decimals: 0,
      quantizedUnits: 100_000,
    })
  })

  it('grows smoothly without waiting for new API snapshots', () => {
    const ratePerMs = calculateCarryRateAtomsPerMs(baseAccrual.maxProfitAssets, baseAccrual.baseCarryBps)
    let state = syncLiveCarrySnapshot(undefined, baseAccrual, 1_000)

    for (let t = 1_100; t <= 11_000; t += 100) {
      state = advanceLiveCarryState(state, t)
    }

    expect(state.displayedAtoms).toBeCloseTo(73_731_400 + ratePerMs * 10_000, 4)
  })

  it('stays monotonic without backward jumps when a lagging RPC snapshot arrives', () => {
    let state = syncLiveCarrySnapshot(undefined, baseAccrual, 0)
    // Advance 2 seconds locally (~482.4 atoms)
    for (let t = 50; t <= 2_000; t += 50) {
      state = advanceLiveCarryState(state, t)
    }
    const beforeLaggingSnapshot = state.displayedAtoms

    // RPC snapshot arrives with only +1s of onchain block timestamp advancement (~241 atoms)
    const laggingSnapshot: PerpsCarryAccrual = {
      ...baseAccrual,
      basePendingCarryAssets: 73_731_641n,
    }
    state = syncLiveCarrySnapshot(state, laggingSnapshot, 2_000)
    expect(state.displayedAtoms).toBeGreaterThanOrEqual(beforeLaggingSnapshot)

    // Subsequent frames stay monotonic while easing back onto the chain trajectory
    let prevAtoms = state.displayedAtoms
    for (let t = 2_050; t <= 4_000; t += 50) {
      state = advanceLiveCarryState(state, t)
      expect(state.displayedAtoms).toBeGreaterThanOrEqual(prevAtoms)
      prevAtoms = state.displayedAtoms
    }
  })

  it('resets immediately when the carry checkpoint changes or carry is settled', () => {
    let state = syncLiveCarrySnapshot(undefined, baseAccrual, 0)
    state = advanceLiveCarryState(state, 2_000)
    expect(state.displayedAtoms).toBeGreaterThan(73_731_400)

    const settled: PerpsCarryAccrual = {
      ...baseAccrual,
      basePendingCarryAssets: 0n,
      lastCarryIndex: 5_400_000_000_000n,
    }
    state = syncLiveCarrySnapshot(state, settled, 2_050)
    expect(state.displayedAtoms).toBe(0)
  })

  it('snaps forward cleanly after a long background tab pause', () => {
    const ratePerMs = calculateCarryRateAtomsPerMs(baseAccrual.maxProfitAssets, baseAccrual.baseCarryBps)
    const initial = syncLiveCarrySnapshot(undefined, baseAccrual, 0)
    const resumed = advanceLiveCarryState(initial, 60_000)

    expect(resumed.displayedAtoms).toBeCloseTo(73_731_400 + ratePerMs * 60_000, 4)
  })
})
