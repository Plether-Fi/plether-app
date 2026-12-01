const CARRY_INDEX_SCALE = 10n ** 18n
const CARRY_BPS_DENOMINATOR = 10_000
const SECONDS_PER_YEAR = 365 * 86_400
const MS_PER_YEAR = SECONDS_PER_YEAR * 1_000
const PERPS_ASSET_DECIMALS = 6
const PERPS_ASSET_SCALE = 10 ** PERPS_ASSET_DECIMALS
const LIVE_CARRY_SUMMARY_DECIMALS = 2
const LIVE_CARRY_WHOLE_THRESHOLD_ATOMS = 100_000 * PERPS_ASSET_SCALE
const LIVE_CARRY_CORRECTION_WINDOW_MS = 4_000
const LIVE_CARRY_RESET_DIVERGENCE_MS = 15_000
const LIVE_CARRY_BACKGROUND_SNAP_MS = 5_000
const LIVE_CARRY_MAX_INITIAL_AGE_MS = 30_000

export interface PerpsCarryAccrual {
  /** Authoritative onchain pending carry in asset atoms (1e6 = 1 USDG) at snapshot time. */
  basePendingCarryAssets: bigint
  /** Full bounded maximum-profit exposure in asset atoms (1e6 = 1 USDG). */
  maxProfitAssets: bigint
  /** Flat annual carry rate in basis points (e.g. 500n = 5.00% APR). */
  baseCarryBps: bigint
  /** Position carry checkpoint index; changes when carry is settled or position changes. */
  lastCarryIndex: bigint
  /** Checkpointed unpaid carry; changes when carry is partially collected or checkpointed. */
  unsettledCarryAssets: bigint
  /** Wall-clock timestamp in ms when this snapshot was fetched, if known. */
  anchorTimeMs?: number
}

export interface LiveCarryTrackerState {
  checkpointKey: string
  lastSnapshotAtoms: number
  displayedAtoms: number
  targetBaseAtoms: number
  targetAnchorMs: number
  lastFrameMs: number
  rateAtomsPerMs: number
}

export interface LiveCarryDisplayValue {
  text: string
  decimals: 0 | 2
  quantizedUnits: number
}

/** Mirrors PositionRiskAccountingLib's flat-carry integer rounding using one onchain snapshot. */
export function calculatePendingCarryAssets({
  unsettledCarryAssets,
  maxProfitAssets,
  lastCarryIndex,
  currentCarryIndex,
}: {
  unsettledCarryAssets?: bigint
  maxProfitAssets?: bigint
  lastCarryIndex?: bigint
  currentCarryIndex?: bigint
}): bigint | undefined {
  if (
    unsettledCarryAssets === undefined || maxProfitAssets === undefined ||
    lastCarryIndex === undefined || currentCarryIndex === undefined
  ) return undefined

  const indexDelta = currentCarryIndex > lastCarryIndex ? currentCarryIndex - lastCarryIndex : 0n
  return unsettledCarryAssets + maxProfitAssets * indexDelta / CARRY_INDEX_SCALE
}

/** Flat continuous USDG accrual rate per second matching PositionRiskAccountingLib. */
export function calculateCarryRatePerSecondUsdg(
  maxProfitAssets: bigint,
  baseCarryBps: bigint,
): number {
  if (maxProfitAssets <= 0n || baseCarryBps <= 0n) return 0
  return (Number(maxProfitAssets) / PERPS_ASSET_SCALE) *
    (Number(baseCarryBps) / (CARRY_BPS_DENOMINATOR * SECONDS_PER_YEAR))
}

/** Flat continuous accrual rate in USDG atoms (1e-6 USDG) per millisecond. */
export function calculateCarryRateAtomsPerMs(
  maxProfitAssets: bigint,
  baseCarryBps: bigint,
): number {
  if (maxProfitAssets <= 0n || baseCarryBps <= 0n) return 0
  return (Number(maxProfitAssets) * Number(baseCarryBps)) / (CARRY_BPS_DENOMINATOR * MS_PER_YEAR)
}

function liveCarryCheckpointKey(accrual: PerpsCarryAccrual): string {
  return [
    accrual.maxProfitAssets.toString(),
    accrual.baseCarryBps.toString(),
    accrual.lastCarryIndex.toString(),
    accrual.unsettledCarryAssets.toString(),
  ].join(':')
}

/**
 * Reconciles an incoming onchain carry snapshot with the running local projection.
 * Resets immediately on checkpoint/position changes or drops; otherwise updates the
 * target trajectory without reversing or visibly jumping the displayed value.
 */
export function syncLiveCarrySnapshot(
  prev: LiveCarryTrackerState | undefined,
  accrual: PerpsCarryAccrual,
  nowMs: number,
  wallNowMs?: number,
): LiveCarryTrackerState {
  const checkpointKey = liveCarryCheckpointKey(accrual)
  const snapshotAtoms = Math.max(0, Number(accrual.basePendingCarryAssets))
  const rateAtomsPerMs = calculateCarryRateAtomsPerMs(accrual.maxProfitAssets, accrual.baseCarryBps)
  const snapshotAgeMs = accrual.anchorTimeMs !== undefined && wallNowMs !== undefined
    ? Math.max(0, Math.min(LIVE_CARRY_MAX_INITIAL_AGE_MS, wallNowMs - accrual.anchorTimeMs))
    : 0
  const targetAnchorMs = nowMs - snapshotAgeMs
  const targetNowAtoms = snapshotAtoms + rateAtomsPerMs * snapshotAgeMs

  if (prev?.checkpointKey !== checkpointKey || snapshotAtoms < prev.lastSnapshotAtoms) {
    return {
      checkpointKey,
      lastSnapshotAtoms: snapshotAtoms,
      displayedAtoms: targetNowAtoms,
      targetBaseAtoms: snapshotAtoms,
      targetAnchorMs,
      lastFrameMs: nowMs,
      rateAtomsPerMs,
    }
  }

  const advanced = advanceLiveCarryState(prev, nowMs)
  const resetThresholdAtoms = Math.max(rateAtomsPerMs * LIVE_CARRY_RESET_DIVERGENCE_MS, 1_000)
  if (Math.abs(targetNowAtoms - advanced.displayedAtoms) > resetThresholdAtoms) {
    return {
      checkpointKey,
      lastSnapshotAtoms: snapshotAtoms,
      displayedAtoms: targetNowAtoms,
      targetBaseAtoms: snapshotAtoms,
      targetAnchorMs,
      lastFrameMs: nowMs,
      rateAtomsPerMs,
    }
  }

  return {
    ...advanced,
    lastSnapshotAtoms: snapshotAtoms,
    targetBaseAtoms: snapshotAtoms,
    targetAnchorMs,
    rateAtomsPerMs,
  }
}

/**
 * Advances the displayed carry monotonically toward the continuous target trajectory
 * using a 1st-order phase-locked loop so minor RPC/block-time jitter eases out smoothly.
 */
export function advanceLiveCarryState(
  state: LiveCarryTrackerState,
  nowMs: number,
): LiveCarryTrackerState {
  const dtMs = nowMs - state.lastFrameMs
  if (dtMs <= 0 || state.rateAtomsPerMs <= 0) {
    return {
      ...state,
      lastFrameMs: Math.max(state.lastFrameMs, nowMs),
    }
  }

  const targetAtEnd =
    state.targetBaseAtoms + state.rateAtomsPerMs * Math.max(0, nowMs - state.targetAnchorMs)

  if (dtMs > LIVE_CARRY_BACKGROUND_SNAP_MS) {
    return {
      ...state,
      displayedAtoms: Math.max(state.displayedAtoms, targetAtEnd),
      lastFrameMs: nowMs,
    }
  }

  const targetAtStart =
    state.targetBaseAtoms + state.rateAtomsPerMs * Math.max(0, state.lastFrameMs - state.targetAnchorMs)
  const gapAtoms = targetAtStart - state.displayedAtoms
  const windowAtoms = state.rateAtomsPerMs * LIVE_CARRY_CORRECTION_WINDOW_MS
  const rawFactor = windowAtoms > 0 ? 1 + gapAtoms / windowAtoms : 1
  const speedFactor = Math.max(0, Math.min(2, rawFactor))
  const stepAtoms = state.rateAtomsPerMs * speedFactor * dtMs

  return {
    ...state,
    displayedAtoms: state.displayedAtoms + stepAtoms,
    lastFrameMs: nowMs,
  }
}

/**
 * Formats micro-USDG atoms at the standard summary precision: 2 decimal places
 * below 100 000 USDG and whole USDG at or above 100 000 USDG.
 */
export function formatLiveCarrySummary(atoms: number): LiveCarryDisplayValue {
  const safeAtoms = Number.isFinite(atoms) && atoms > 0 ? atoms : 0
  if (safeAtoms >= LIVE_CARRY_WHOLE_THRESHOLD_ATOMS) {
    const whole = Math.floor((safeAtoms + 1e-6) / PERPS_ASSET_SCALE)
    return {
      text: whole.toLocaleString('en-US').replaceAll(',', ' '),
      decimals: 0,
      quantizedUnits: whole,
    }
  }

  const scale = 10 ** LIVE_CARRY_SUMMARY_DECIMALS
  const atomsPerCent = PERPS_ASSET_SCALE / scale
  const cents = Math.floor((safeAtoms + 1e-6) / atomsPerCent)
  const whole = Math.floor(cents / scale)
  const fractional = cents % scale
  const wholeText = whole.toLocaleString('en-US').replaceAll(',', ' ')
  const fractionalText = fractional.toString().padStart(LIVE_CARRY_SUMMARY_DECIMALS, '0')

  return {
    text: `${wholeText}.${fractionalText}`,
    decimals: 2,
    quantizedUnits: cents,
  }
}
