const TOOLTIP_WARM_WINDOW_MS = 400

let activeTooltipCount = 0
let lastTooltipClosedAt = -Infinity

export function isTooltipGroupWarm(): boolean {
  return activeTooltipCount > 0 || Date.now() - lastTooltipClosedAt <= TOOLTIP_WARM_WINDOW_MS
}

export function incrementActiveTooltips(): void {
  activeTooltipCount += 1
}

export function decrementActiveTooltips(): void {
  activeTooltipCount = Math.max(0, activeTooltipCount - 1)
  lastTooltipClosedAt = Date.now()
}

/** Resets shared warm-group hover state between isolated tests. */
export function resetTooltipGroupState(): void {
  activeTooltipCount = 0
  lastTooltipClosedAt = -Infinity
}
