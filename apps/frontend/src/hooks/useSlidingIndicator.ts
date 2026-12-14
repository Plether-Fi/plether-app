import { type RefObject, useCallback, useLayoutEffect, useRef } from 'react'

export interface UseSlidingIndicatorOptions<T extends string> {
  /** Positioned container holding the sliding indicator and interactive items. */
  containerRef: RefObject<HTMLElement | null>
  /** Sliding indicator element positioned via inline transform and dimensions. */
  indicatorRef: RefObject<HTMLElement | null>
  /** Currently active item identifier. */
  activeId: T
  /** Ordered list of visible item identifiers observed for layout changes. */
  itemIds: readonly T[]
  /** `'x'` tracks horizontal offset and width (including scrollLeft); `'both'` tracks 2D offset, width, and height. */
  axis?: 'x' | 'both'
  /** Optional value whose changes trigger a re-measurement (for example, a dynamic badge inside a tab). */
  remeasureKey?: string | number | boolean
}

export interface UseSlidingIndicatorResult<T extends string> {
  /** Ref callback helper to register each item element by id. */
  setItemRef: (id: T, element: HTMLElement | null) => void
}

function prefersReducedMotion(): boolean {
  return (
    typeof window !== 'undefined' &&
    typeof window.matchMedia === 'function' &&
    window.matchMedia('(prefers-reduced-motion: reduce)').matches
  )
}

function applyIndicatorGeometry(
  indicator: HTMLElement,
  geometry: {
    left: number
    top: number
    width: number
    height: number
    axis: 'x' | 'both'
    animate: boolean
  },
): void {
  const transform =
    geometry.axis === 'both'
      ? `translate3d(${String(geometry.left)}px, ${String(geometry.top)}px, 0)`
      : `translate3d(${String(geometry.left)}px, 0, 0)`

  if (!geometry.animate) {
    indicator.style.transition = 'none'
    indicator.style.transform = transform
    indicator.style.width = `${String(geometry.width)}px`
    if (geometry.axis === 'both') {
      indicator.style.height = `${String(geometry.height)}px`
    }
    indicator.getBoundingClientRect()
    indicator.style.transition = ''
    return
  }

  indicator.style.transform = transform
  indicator.style.width = `${String(geometry.width)}px`
  if (geometry.axis === 'both') {
    indicator.style.height = `${String(geometry.height)}px`
  }
}

export function useSlidingIndicator<T extends string>({
  containerRef,
  indicatorRef,
  activeId,
  itemIds,
  axis = 'x',
  remeasureKey,
}: UseSlidingIndicatorOptions<T>): UseSlidingIndicatorResult<T> {
  const itemRefs = useRef<Partial<Record<T, HTMLElement | null>>>({})
  const activeIdRef = useRef<T>(activeId)
  const itemIdsRef = useRef<readonly T[]>(itemIds)
  const hasMeasuredRef = useRef(false)
  const itemIdsKey = itemIds.join('\0')

  const setItemRef = useCallback((id: T, element: HTMLElement | null) => {
    itemRefs.current[id] = element
  }, [])

  const syncIndicator = useCallback(
    (targetId: T, animate: boolean) => {
      const container = containerRef.current
      const activeItem = itemRefs.current[targetId]
      const indicator = indicatorRef.current
      if (!container || !activeItem || !indicator) return

      const containerRect = container.getBoundingClientRect()
      const itemRect = activeItem.getBoundingClientRect()
      const width = itemRect.width
      const height = itemRect.height
      if (width <= 0 || (axis === 'both' && height <= 0)) return

      const left =
        axis === 'both'
          ? itemRect.left - containerRect.left
          : itemRect.left - containerRect.left + container.scrollLeft
      const top = axis === 'both' ? itemRect.top - containerRect.top : 0
      const shouldAnimate = animate && hasMeasuredRef.current && !prefersReducedMotion()

      applyIndicatorGeometry(indicator, {
        left,
        top,
        width,
        height,
        axis,
        animate: shouldAnimate,
      })

      if (!shouldAnimate) {
        hasMeasuredRef.current = true
      }
    },
    [axis, containerRef, indicatorRef],
  )

  useLayoutEffect(() => {
    itemIdsRef.current = itemIds
  })

  useLayoutEffect(() => {
    activeIdRef.current = activeId
    syncIndicator(activeId, true)
  }, [activeId, itemIdsKey, remeasureKey, syncIndicator])

  useLayoutEffect(() => {
    const container = containerRef.current
    if (!container || typeof ResizeObserver === 'undefined') return undefined

    let isInitialObservation = true
    const observer = new ResizeObserver(() => {
      if (isInitialObservation) {
        isInitialObservation = false
        return
      }
      syncIndicator(activeIdRef.current, false)
    })

    observer.observe(container)
    for (const id of itemIdsRef.current) {
      const element = itemRefs.current[id]
      if (element) observer.observe(element)
    }

    return () => {
      observer.disconnect()
    }
  }, [containerRef, itemIdsKey, syncIndicator])

  return { setItemRef }
}
