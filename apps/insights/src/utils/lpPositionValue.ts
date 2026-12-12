import type { LiquidityAttributionResponse, VaultHistoryPoint } from '../api/liquidity'
import { vaultSharesToAssets, type AccountVaultBalance } from '../api/wallets'

export interface LpPositionValuePoint {
  timestamp: number
  blockNumber: string
  markFresh: boolean
  totalAssets: string
  seniorAssets: string | null
  juniorAssets: string | null
  seniorSharePriceWad: string | null
  juniorSharePriceWad: string | null
}

const MAX_PLOT_POINTS = 260

function parsePositiveBigInt(raw: string | null | undefined): bigint {
  if (!raw || !/^\d+$/.test(raw)) return 0n
  try {
    return BigInt(raw)
  } catch {
    return 0n
  }
}

function downsampleSeries<T>(points: readonly T[], maxPoints: number): T[] {
  if (points.length <= maxPoints) return [...points]
  const step = (points.length - 1) / (maxPoints - 1)
  const out: T[] = []
  let lastIndex = -1
  for (let i = 0; i < maxPoints; i += 1) {
    const idx = i === maxPoints - 1 ? points.length - 1 : Math.round(i * step)
    if (idx !== lastIndex && idx < points.length) {
      out.push(points[idx])
      lastIndex = idx
    }
  }
  return out
}

function validPointsByTimestamp(
  points: readonly VaultHistoryPoint[] | undefined,
): Map<number, VaultHistoryPoint> {
  const map = new Map<number, VaultHistoryPoint>()
  if (!points) return map
  for (const pt of points) {
    if (!Number.isFinite(pt.timestamp) || !/^\d+$/.test(pt.sharePrice)) continue
    map.set(pt.timestamp, pt)
  }
  return map
}

/**
 * Reconstructs mark-to-market USDG value of the wallet's current attributed
 * Senior and/or Junior shares across hourly canonical vault snapshots.
 */
export function buildLpPositionValueSeries(
  balances: readonly AccountVaultBalance[],
  attribution: LiquidityAttributionResponse | null | undefined,
): {
  points: LpPositionValuePoint[]
  hasSenior: boolean
  hasJunior: boolean
  seniorShares: string
  juniorShares: string
} {
  let seniorShares = 0n
  let juniorShares = 0n
  for (const bal of balances) {
    const attributed = parsePositiveBigInt(bal.totalAttributedShares)
    if (attributed <= 0n) continue
    if (bal.tranche === 'senior') seniorShares += attributed
    if (bal.tranche === 'junior') juniorShares += attributed
  }

  const hasSenior = seniorShares > 0n
  const hasJunior = juniorShares > 0n

  if ((!hasSenior && !hasJunior) || !attribution) {
    return {
      points: [],
      hasSenior,
      hasJunior,
      seniorShares: seniorShares.toString(),
      juniorShares: juniorShares.toString(),
    }
  }

  const seniorMap = validPointsByTimestamp(attribution.senior.points)
  const juniorMap = validPointsByTimestamp(attribution.junior.points)

  const timestamps: number[] = []
  if (hasSenior && hasJunior) {
    for (const ts of seniorMap.keys()) {
      if (juniorMap.has(ts)) timestamps.push(ts)
    }
  } else if (hasSenior) {
    timestamps.push(...seniorMap.keys())
  } else {
    timestamps.push(...juniorMap.keys())
  }

  timestamps.sort((a, b) => a - b)

  const seniorSharesStr = seniorShares.toString()
  const juniorSharesStr = juniorShares.toString()
  const rawPoints: LpPositionValuePoint[] = []

  for (const ts of timestamps) {
    const sr = seniorMap.get(ts)
    const jr = juniorMap.get(ts)

    const seniorAssets = hasSenior && sr ? vaultSharesToAssets(seniorSharesStr, sr.sharePrice) : null
    const juniorAssets = hasJunior && jr ? vaultSharesToAssets(juniorSharesStr, jr.sharePrice) : null

    if ((hasSenior && seniorAssets === null) || (hasJunior && juniorAssets === null)) {
      continue
    }

    const total =
      (seniorAssets !== null ? BigInt(seniorAssets) : 0n) +
      (juniorAssets !== null ? BigInt(juniorAssets) : 0n)
    const anchor = jr ?? sr
    if (!anchor) continue

    rawPoints.push({
      timestamp: ts,
      blockNumber: anchor.blockNumber,
      markFresh: (sr?.markFresh ?? true) && (jr?.markFresh ?? true),
      totalAssets: total.toString(),
      seniorAssets,
      juniorAssets,
      seniorSharePriceWad: sr?.sharePrice ?? null,
      juniorSharePriceWad: jr?.sharePrice ?? null,
    })
  }

  return {
    points: downsampleSeries(rawPoints, MAX_PLOT_POINTS),
    hasSenior,
    hasJunior,
    seniorShares: seniorSharesStr,
    juniorShares: juniorSharesStr,
  }
}
