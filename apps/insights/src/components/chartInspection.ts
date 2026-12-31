import type { KeyboardEvent, PointerEvent } from 'react'

interface ChartInspection {
  count: number
  index: number
  width: number
  xAt: (index: number) => number
  valueText: string
  select: (index: number | null) => void
}

// Treat the plot as one timeline. Real timestamps may be uneven, and many
// samples may share a pixel. Keyboard stepping can still reach every point.
export function chartInspection({ count, index, width, xAt, valueText, select }: ChartInspection) {
  function inspect(event: PointerEvent<SVGSVGElement>) {
    const rect = event.currentTarget.getBoundingClientRect()
    if (!rect.width || count === 0) return
    const x = ((event.clientX - rect.left) / rect.width) * width
    let nearest = 0
    for (let i = 1; i < count; i++) {
      if (Math.abs(xAt(i) - x) < Math.abs(xAt(nearest) - x)) nearest = i
    }
    select(nearest)
  }

  function step(event: KeyboardEvent<SVGSVGElement>) {
    const next: Record<string, number> = {
      ArrowLeft: index - 1, ArrowDown: index - 1, ArrowRight: index + 1, ArrowUp: index + 1,
      PageDown: index - 10, PageUp: index + 10, Home: 0, End: count - 1,
    }
    if (event.key === 'Escape') select(null)
    else if (Object.hasOwn(next, event.key)) select(Math.max(0, Math.min(count - 1, next[event.key])))
    else return
    event.preventDefault()
  }

  return {
    direction: 'ltr',
    role: 'slider',
    tabIndex: 0,
    'aria-valuemin': 0,
    'aria-valuemax': count - 1,
    'aria-valuenow': index,
    'aria-valuetext': valueText,
    onKeyDown: step,
    onPointerDown: inspect,
    onPointerMove: inspect,
    onPointerLeave(event: PointerEvent<SVGSVGElement>) {
      // A longer readout can move the plot away from a stationary pointer.
      // Keep the focused point until Escape or blur, including after reflow.
      if (event.pointerType === 'mouse' && document.activeElement !== event.currentTarget) select(null)
    },
    onBlur: () => { select(null) },
  }
}
