import type { usd } from './format'
import type { Close } from './position'

// Price the actual slider stops, including fees and the margin check at each
// quote. The nearest failed example is illustrative, not a liquidation price.
export function guidedRates<Result extends { close: Close | null }>(
  base: number, distance: number, step: number, formatUsd: typeof usd, label: (value: number) => string, simulate: (value: number) => Result | null,
) {
  const min = base - distance
  const max = base + distance
  const points = Array.from({ length: (max - min) / step + 1 }, (_, index) => {
    const value = min + index * step
    const result = simulate(value)
    // null means a margin breach. An invalid quote is undefined and cannot be selected.
    return { value, label: label(value), result, close: result?.close }
  })
  const breach = points.reduce<(typeof points)[number] | undefined>((nearest, point) =>
    point.close === null && (!nearest || Math.abs(point.value - base) < Math.abs(nearest.value - base))
      ? point : nearest, undefined)
  // Use the entire range so the controls stay still while dragging.
  const large = points.some(({ close }) => close && formatUsd(close.net, true).length > 11)
  const at = (value: number) => points[(value - min) / step]
  return { min, max, step, base, points, at, breach, large }
}

export type GuidedRates = ReturnType<typeof guidedRates>
export type RatePoint = GuidedRates['points'][number]
