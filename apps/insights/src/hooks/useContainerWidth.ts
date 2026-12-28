import { useCallback, useEffect, useState } from 'react'

/**
 * Tracks a container element's live CSS content-box width via ResizeObserver
 * so SVG charts render at 100% width with a 1:1 coordinate system and zero
 * horizontal letterboxing or aspect-ratio distortion.
 *
 * Uses a callback ref so conditionally rendered or mode-switched chart wrappers
 * always attach an observer immediately on mount.
 */
export function useContainerWidth(
  fallbackWidth: number,
): [(node: HTMLElement | null) => void, number] {
  const [ref, width] = useContainerSize(fallbackWidth)
  return [ref, width]
}

// Only track height for plots whose containing layout sets both dimensions.
// Width-only consumers may derive their height from the chart itself.
export function useContainerSize(
  fallbackWidth: number,
  fallbackHeight = 0,
): [(node: HTMLElement | null) => void, number, number] {
  const [element, setElement] = useState<HTMLElement | null>(null)
  const [width, setWidth] = useState(fallbackWidth)
  const [height, setHeight] = useState(fallbackHeight)

  const refCallback = useCallback((node: HTMLElement | null) => {
    setElement(node)
  }, [])

  useEffect(() => {
    if (!element) return

    const update = () => {
      let innerWidth = element.clientWidth
      let innerHeight = fallbackHeight ? element.clientHeight : 0
      if (typeof window !== 'undefined' && typeof window.getComputedStyle === 'function') {
        const style = window.getComputedStyle(element)
        const padLeft = parseFloat(style.paddingLeft) || 0
        const padRight = parseFloat(style.paddingRight) || 0
        innerWidth -= padLeft + padRight
        if (fallbackHeight) innerHeight -= (parseFloat(style.paddingTop) || 0) + (parseFloat(style.paddingBottom) || 0)
      }
      const next = Math.round(innerWidth)
      if (next > 0) {
        setWidth(next)
      }
      if (innerHeight > 0) setHeight(Math.round(innerHeight))
    }

    update()
    if (typeof ResizeObserver === 'undefined') return
    const observer = new ResizeObserver(update)
    observer.observe(element)
    return () => {
      observer.disconnect()
    }
  }, [element, fallbackHeight])

  return [refCallback, width, height]
}
