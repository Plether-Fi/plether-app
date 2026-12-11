export interface BasketUncertaintyComponent {
  confidenceBps: number | null | undefined
  effectiveShareBps?: number | null | undefined
  weightBps?: number | null | undefined
}

export function computeComponentBasketImpactBps(
  confidenceBps: number | null | undefined,
  shareBps: number | null | undefined,
): number | null {
  if (
    confidenceBps == null ||
    !Number.isFinite(confidenceBps) ||
    shareBps == null ||
    !Number.isFinite(shareBps) ||
    shareBps < 0
  ) {
    return null
  }
  return (Math.max(0, confidenceBps) * shareBps) / 10_000
}

export function computeAggregateBasketUncertaintyBps(
  components: readonly BasketUncertaintyComponent[],
): number | null {
  let total = 0
  let count = 0
  for (const comp of components) {
    const shareBps = comp.effectiveShareBps ?? comp.weightBps
    const impact = computeComponentBasketImpactBps(comp.confidenceBps, shareBps)
    if (impact != null) {
      total += impact
      count += 1
    }
  }
  return count > 0 ? total : null
}

export function formatCapShare(pct: number): string {
  if (pct <= 0) return '0%'
  if (pct < 1) return '<1%'
  return `${String(Math.round(pct))}%`
}

export function formatBasketImpactBps(impactBps: number): string {
  const clamped = Math.max(0, impactBps)
  if (clamped === 0) return '±0.00 bps'
  if (clamped < 0.01) return '<±0.01 bps'
  if (clamped < 10) return `±${clamped.toFixed(2)} bps`
  return `±${clamped.toFixed(1)} bps`
}
