import { type RefObject, useCallback, useLayoutEffect, useRef } from 'react'

export interface AnimatedHeightMeasurement {
  /** Target border-box height in pixels for the animated container. */
  targetHeight: number
  /** When true, temporarily hides overflow during the height transition to avoid transient scrollbars. */
  suppressOverflow?: boolean
}

export interface UseAnimatedHeightOptions {
  /** Element whose inline `height` transitions smoothly. */
  containerRef: RefObject<HTMLElement | null>
  /** Elements observed by ResizeObserver to track content height changes. */
  observeRefs: readonly RefObject<HTMLElement | null>[]
  /** Measures the natural target height of the container. Returning `null` skips syncing. */
  measure: () => AnimatedHeightMeasurement | null
  /** Disables observation and resets tracked height when false (for example, while a modal is closed). */
  enabled?: boolean
  /** Key whose changes trigger a pre-paint animated height sync (for example, active tab or view key). */
  triggerKey?: string | number
  /** Key whose changes re-register ResizeObserver targets (for example, when a header or footer mounts). */
  observeKey?: string | number
  /** When true, ResizeObserver changes animate height directly; when false, they passively update the baseline height. */
  animateOnResize?: boolean
  /** Optional element whose overflow is suppressed during animation (defaults to `containerRef`). */
  overflowTargetRef?: RefObject<HTMLElement | null>
  /** Overflow axis to suppress during animation (`'both'` sets `overflow`, `'y'` sets `overflowY`). */
  overflowAxis?: 'both' | 'y'
  /** Transition property to keep active while locking the starting height (for example, `'max-width'`). */
  preservedTransitionProperty?: string
  /** Clears any active height animation and refreshes the baseline height when the window resizes. */
  resetOnWindowResize?: boolean
  /** Safety timeout (ms) releasing inline height back to `auto` if `transitionend` does not fire. */
  cleanupDelayMs?: number
}

const DEFAULT_CLEANUP_DELAY_MS = 320
const HEIGHT_EPSILON_PX = 1.5

function prefersReducedMotion(): boolean {
  return (
    typeof window !== 'undefined' &&
    typeof window.matchMedia === 'function' &&
    window.matchMedia('(prefers-reduced-motion: reduce)').matches
  )
}

function setOverflowSuppression(
  element: HTMLElement | null,
  axis: 'both' | 'y',
  value: '' | 'hidden',
): void {
  if (!element) return
  if (axis === 'y') {
    element.style.overflowY = value
  } else {
    element.style.overflow = value
  }
}

function clearContainerInlineHeight(
  container: HTMLElement | null,
  preservedTransitionProperty: string,
): void {
  if (!container) return
  container.style.height = ''
  if (preservedTransitionProperty === 'none') {
    container.style.transition = ''
  } else {
    container.style.transitionProperty = ''
  }
}

export function useAnimatedHeight({
  containerRef,
  observeRefs,
  measure,
  enabled = true,
  triggerKey,
  observeKey,
  animateOnResize = false,
  overflowTargetRef,
  overflowAxis = 'both',
  preservedTransitionProperty = 'none',
  resetOnWindowResize = false,
  cleanupDelayMs = DEFAULT_CLEANUP_DELAY_MS,
}: UseAnimatedHeightOptions): void {
  const lastHeightRef = useRef<number | null>(null)
  const isAnimatingRef = useRef(false)
  const cleanupTimerRef = useRef<number | undefined>(undefined)
  const observeRefsRef = useRef(observeRefs)
  const measureRef = useRef(measure)

  useLayoutEffect(() => {
    observeRefsRef.current = observeRefs
    measureRef.current = measure
  })

  const clearOverflowSuppression = useCallback(() => {
    const overflowTarget = overflowTargetRef?.current ?? containerRef.current
    setOverflowSuppression(overflowTarget, overflowAxis, '')
  }, [containerRef, overflowAxis, overflowTargetRef])

  const finishAnimation = useCallback(() => {
    if (cleanupTimerRef.current !== undefined) {
      window.clearTimeout(cleanupTimerRef.current)
      cleanupTimerRef.current = undefined
    }
    isAnimatingRef.current = false
    clearContainerInlineHeight(containerRef.current, preservedTransitionProperty)
    clearOverflowSuppression()
    const settled = measureRef.current()
    if (settled && settled.targetHeight > 0) {
      lastHeightRef.current = settled.targetHeight
    }
  }, [clearOverflowSuppression, containerRef, preservedTransitionProperty])

  const syncHeight = useCallback((animate: boolean) => {
    const container = containerRef.current
    if (!container) return

    const measured = measureRef.current()
    if (!measured || measured.targetHeight <= 0) return

    const nextHeight = measured.targetHeight
    const prevHeight = lastHeightRef.current

    if (!animate || prevHeight === null || prefersReducedMotion()) {
      lastHeightRef.current = nextHeight
      return
    }

    if (Math.abs(nextHeight - prevHeight) < HEIGHT_EPSILON_PX) {
      if (!isAnimatingRef.current) {
        lastHeightRef.current = nextHeight
      }
      return
    }

    const fromHeight = isAnimatingRef.current
      ? container.getBoundingClientRect().height
      : prevHeight

    if (Math.abs(nextHeight - fromHeight) < HEIGHT_EPSILON_PX) {
      if (isAnimatingRef.current) {
        finishAnimation()
      } else {
        lastHeightRef.current = nextHeight
      }
      return
    }

    if (cleanupTimerRef.current !== undefined) {
      window.clearTimeout(cleanupTimerRef.current)
      cleanupTimerRef.current = undefined
    }

    if (preservedTransitionProperty === 'none') {
      container.style.transition = 'none'
    } else {
      container.style.transitionProperty = preservedTransitionProperty
    }
    container.style.height = `${String(fromHeight)}px`
    container.getBoundingClientRect()

    isAnimatingRef.current = true
    lastHeightRef.current = nextHeight

    setOverflowSuppression(
      overflowTargetRef?.current ?? containerRef.current,
      overflowAxis,
      measured.suppressOverflow ? 'hidden' : '',
    )

    if (preservedTransitionProperty === 'none') {
      container.style.transition = ''
    } else {
      container.style.transitionProperty = ''
    }
    container.style.height = `${String(nextHeight)}px`

    cleanupTimerRef.current = window.setTimeout(finishAnimation, cleanupDelayMs)
  }, [
    cleanupDelayMs,
    containerRef,
    finishAnimation,
    overflowAxis,
    overflowTargetRef,
    preservedTransitionProperty,
  ])

  // Lifecycle: capture initial baseline height without animating, listen for transitionend and optional window resize.
  useLayoutEffect(() => {
    if (!enabled) {
      if (cleanupTimerRef.current !== undefined) {
        window.clearTimeout(cleanupTimerRef.current)
        cleanupTimerRef.current = undefined
      }
      isAnimatingRef.current = false
      lastHeightRef.current = null
      return undefined
    }

    syncHeight(false)

    const container = containerRef.current
    const handleTransitionEnd = (event: TransitionEvent) => {
      if (event.target !== container || event.propertyName !== 'height') return
      if (isAnimatingRef.current) {
        finishAnimation()
      }
    }
    const handleWindowResize = () => {
      finishAnimation()
    }

    container?.addEventListener('transitionend', handleTransitionEnd)
    if (resetOnWindowResize) {
      window.addEventListener('resize', handleWindowResize)
    }

    return () => {
      container?.removeEventListener('transitionend', handleTransitionEnd)
      if (resetOnWindowResize) {
        window.removeEventListener('resize', handleWindowResize)
      }
      if (cleanupTimerRef.current !== undefined) {
        window.clearTimeout(cleanupTimerRef.current)
        cleanupTimerRef.current = undefined
      }
      if (isAnimatingRef.current) {
        clearContainerInlineHeight(container, preservedTransitionProperty)
        clearOverflowSuppression()
      }
      isAnimatingRef.current = false
      lastHeightRef.current = null
    }
  }, [clearOverflowSuppression, containerRef, enabled, finishAnimation, preservedTransitionProperty, resetOnWindowResize, syncHeight])

  // Observe layout size changes via ResizeObserver.
  useLayoutEffect(() => {
    if (!enabled || typeof ResizeObserver === 'undefined') return undefined

    const observer = new ResizeObserver(() => {
      if (animateOnResize) {
        syncHeight(true)
      } else if (!isAnimatingRef.current) {
        const measured = measureRef.current()
        if (measured && measured.targetHeight > 0) {
          lastHeightRef.current = measured.targetHeight
        }
      }
    })

    for (const ref of observeRefsRef.current) {
      if (ref.current) observer.observe(ref.current)
    }

    return () => {
      observer.disconnect()
    }
  }, [animateOnResize, enabled, observeKey, syncHeight])

  // Pre-paint animated height sync whenever triggerKey changes.
  useLayoutEffect(() => {
    if (!enabled) return
    syncHeight(true)
  }, [enabled, syncHeight, triggerKey])
}
