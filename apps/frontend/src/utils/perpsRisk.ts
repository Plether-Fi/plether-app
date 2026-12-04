import { formatUnits } from 'viem'

/** v1.2.3 PositionRiskAccountingLib.buildExactPriceRiskState, source ffe45937.
 * Supply position margin after projecting carry; claims cannot pay carry.
 */
export interface PerpsPriceRiskInputs {
  size: bigint
  side: number
  entryCostAssetAtoms: bigint
  positionMarginAssets: bigint
  traderClaimBalanceAssets: bigint
  capPrice: bigint
  maintenanceMarginBps: bigint
}

export type LiquidationThreshold =
  | { status: 'boundary'; price: bigint }
  | { status: 'out-of-range' }
  | { status: 'unavailable' }

export function calculatePriceRisk(input: PerpsPriceRiskInputs, rawPrice: bigint) {
  const price = rawPrice > input.capPrice ? input.capPrice : rawPrice
  const notionalAssets = input.size / 10n ** 20n * price
  const pnlAssets = input.side === 0
    ? input.entryCostAssetAtoms - notionalAssets
    : notionalAssets - input.entryCostAssetAtoms
  const equityAssets = input.positionMarginAssets + input.traderClaimBalanceAssets + pnlAssets
  const maintenanceMarginAssets = notionalAssets * input.maintenanceMarginBps / 10_000n
  return { pnlAssets, equityAssets, notionalAssets, maintenanceMarginAssets, liquidatable: equityAssets <= maintenanceMarginAssets }
}

export function findLiquidationThreshold(input: PerpsPriceRiskInputs | undefined): LiquidationThreshold {
  if (!input || input.size <= 0n || input.size % (10n ** 20n) !== 0n ||
    (input.side !== 0 && input.side !== 1) || input.capPrice <= 0n ||
    input.maintenanceMarginBps < 0n || input.maintenanceMarginBps > 10_000n ||
    input.entryCostAssetAtoms < 0n || input.positionMarginAssets < 0n || input.traderClaimBalanceAssets < 0n) {
    return { status: 'unavailable' }
  }
  const at = (price: bigint) => calculatePriceRisk(input, price).liquidatable
  const long = input.side === 0
  if (!(long ? at(input.capPrice) : at(0n))) return { status: 'out-of-range' }
  if (long ? at(0n) : at(input.capPrice)) return { status: 'boundary', price: long ? 0n : input.capPrice }
  let low = 0n
  let high = input.capPrice
  while (low < high) {
    const mid = (low + high + (long ? 0n : 1n)) / 2n
    if (long) {
      if (at(mid)) high = mid
      else low = mid + 1n
    } else {
      if (at(mid)) low = mid
      else high = mid - 1n
    }
  }
  return { status: 'boundary', price: low }
}

/** Unlike live-mark formatting, both endpoints are valid liquidation prices. */
export function liquidationDisplayPrice(rawPrice: bigint | undefined, capPrice: bigint): bigint | undefined {
  return rawPrice === undefined || rawPrice < 0n || rawPrice > capPrice ? undefined : capPrice - rawPrice
}

export function formatLiquidationPrice(rawPrice: bigint | undefined, capPrice: bigint, decimals = 4): string {
  const display = liquidationDisplayPrice(rawPrice, capPrice)
  if (display === undefined) return 'Unavailable'
  return Number(formatUnits(display, 8)).toFixed(decimals)
}

/**
 * MarginClearinghouseAccountingLib.projectCarryLoss: active margin, then free
 * settlement funds, then eligible released protected top-ups (reducing/liquidation paths).
 */
export function projectCarry(
  positionMarginAssets: bigint,
  freeAssets: bigint,
  carryAssets: bigint,
  eligibleReleasedAssets = 0n
) {
  const fromMargin = carryAssets < positionMarginAssets ? carryAssets : positionMarginAssets
  const residual = carryAssets - fromMargin
  const fromFree = residual < freeAssets ? residual : freeAssets
  const afterFree = residual - fromFree
  const fromReleased = afterFree < eligibleReleasedAssets ? afterFree : eligibleReleasedAssets
  return {
    positionMarginAssets: positionMarginAssets - fromMargin,
    freeSettlementAssets: freeAssets - fromFree,
    uncoveredCarryAssets: afterFree - fromReleased,
  }
}

export type PositionFadRiskStatus = 'intraday' | 'approaching' | 'safe'

export interface PositionFadRisk {
  status: PositionFadRiskStatus
  fadMarginBps: bigint
  fadMaintenanceMarginAssets: bigint
  /** Minimum additional equity needed to exceed the FAD maintenance floor (`>`). Zero unless `intraday`. */
  marginShortfallAssets: bigint
  /** Equity headroom above the FAD maintenance floor. Zero when `intraday`. */
  bufferAssets: bigint
  /** Equity headroom expressed as basis points of contract notional. Zero when `intraday`. */
  bufferBps: bigint
}

/**
 * Assesses whether an open position would be immediately liquidatable under the
 * scheduled close-only (FAD) maintenance rate, or is approaching that threshold.
 *
 * - `intraday`: `equityAssets <= fadMaintenanceMarginAssets` (matches onchain `<=`).
 * - `approaching`: `equityAssets <= 1.5 × fadMaintenanceMarginAssets` (e.g. 2.00%–3.00%
 *   equity under Core v2.1.0's 200 bps FAD rate, i.e. 33.3x–50x equity leverage).
 * - `safe`: above 1.5× FAD maintenance.
 */
export function assessPositionFadRisk(input: {
  notionalAssets?: bigint
  equityAssets?: bigint
  fadMarginBps?: bigint
}): PositionFadRisk | undefined {
  const { notionalAssets, equityAssets, fadMarginBps } = input
  if (
    notionalAssets === undefined ||
    notionalAssets <= 0n ||
    equityAssets === undefined ||
    fadMarginBps === undefined ||
    fadMarginBps <= 0n
  ) {
    return undefined
  }

  const fadMaintenanceMarginAssets = (notionalAssets * fadMarginBps) / 10_000n
  if (fadMaintenanceMarginAssets <= 0n) return undefined

  if (equityAssets <= fadMaintenanceMarginAssets) {
    return {
      status: 'intraday',
      fadMarginBps,
      fadMaintenanceMarginAssets,
      marginShortfallAssets: fadMaintenanceMarginAssets - equityAssets + 1n,
      bufferAssets: 0n,
      bufferBps: 0n,
    }
  }

  const bufferAssets = equityAssets - fadMaintenanceMarginAssets
  const bufferBps = (bufferAssets * 10_000n) / notionalAssets
  const approachingThresholdAssets = (fadMaintenanceMarginAssets * 3n) / 2n

  return {
    status: equityAssets <= approachingThresholdAssets ? 'approaching' : 'safe',
    fadMarginBps,
    fadMaintenanceMarginAssets,
    marginShortfallAssets: 0n,
    bufferAssets,
    bufferBps,
  }
}
