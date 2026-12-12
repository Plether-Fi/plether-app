import { useEffect, useRef, useState } from 'react'

export type ContentTransitionPhase = 'visible' | 'exiting' | 'entering'

export interface ContentTransitionOptions {
  /** When false (for example, while a modal is closed), key changes snap immediately without animating. */
  active?: boolean
  /** Duration of the exit fade before swapping to the incoming content key. */
  exitDurationMs?: number
}

export interface ContentTransitionState<T> {
  displayedKey: T
  phase: ContentTransitionPhase
  /** Classes for the transitioning body panel (opacity + subtle vertical glide). */
  className: string
  /** Classes for a synchronized sticky footer (pure opacity fade, flush to modal bottom). */
  footerClassName: string
}

const DEFAULT_EXIT_DURATION_MS = 110

function prefersReducedMotion(): boolean {
  return (
    typeof window !== 'undefined' &&
    typeof window.matchMedia === 'function' &&
    window.matchMedia('(prefers-reduced-motion: reduce)').matches
  )
}

export function useContentTransition<T>(
  targetKey: T,
  { active = true, exitDurationMs = DEFAULT_EXIT_DURATION_MS }: ContentTransitionOptions = {},
): ContentTransitionState<T> {
  const [state, setState] = useState<{
    displayedKey: T
    phase: ContentTransitionPhase
    wasActive: boolean
  }>({
    displayedKey: targetKey,
    phase: 'visible',
    wasActive: active,
  })

  const latestTargetKeyRef = useRef(targetKey)
  useEffect(() => {
    latestTargetKeyRef.current = targetKey
  }, [targetKey])

  if (!active) {
    if (state.displayedKey !== targetKey || state.phase !== 'visible' || state.wasActive) {
      setState({ displayedKey: targetKey, phase: 'visible', wasActive: false })
    }
  } else if (!state.wasActive) {
    setState({ displayedKey: targetKey, phase: 'visible', wasActive: true })
  } else if (targetKey !== state.displayedKey) {
    if (prefersReducedMotion()) {
      setState({ displayedKey: targetKey, phase: 'visible', wasActive: true })
    } else if (state.phase !== 'exiting') {
      setState({ displayedKey: state.displayedKey, phase: 'exiting', wasActive: true })
    }
  } else if (state.phase === 'exiting') {
    setState({ displayedKey: state.displayedKey, phase: 'visible', wasActive: true })
  }

  useEffect(() => {
    if (!active || state.phase !== 'exiting') return undefined
    const timer = window.setTimeout(() => {
      setState({
        displayedKey: latestTargetKeyRef.current,
        phase: 'entering',
        wasActive: true,
      })
    }, exitDurationMs)
    return () => {
      window.clearTimeout(timer)
    }
  }, [active, exitDurationMs, state.phase])

  useEffect(() => {
    if (!active || state.phase !== 'entering') return undefined
    let frame1 = 0
    let frame2 = 0
    frame1 = window.requestAnimationFrame(() => {
      frame2 = window.requestAnimationFrame(() => {
        setState((current) =>
          current.phase === 'entering'
            ? { ...current, phase: 'visible' }
            : current,
        )
      })
    })
    return () => {
      window.cancelAnimationFrame(frame1)
      window.cancelAnimationFrame(frame2)
    }
  }, [active, state.phase])

  const className =
    state.phase === 'exiting'
      ? 'modal-content-transition modal-content-transition-exiting pointer-events-none motion-reduce:transition-none'
      : state.phase === 'entering'
        ? 'modal-content-transition modal-content-transition-entering motion-reduce:transition-none'
        : 'modal-content-transition modal-content-transition-visible motion-reduce:transition-none'

  const footerClassName =
    state.phase === 'exiting'
      ? 'modal-footer-transition modal-footer-transition-exiting pointer-events-none motion-reduce:transition-none'
      : state.phase === 'entering'
        ? 'modal-footer-transition modal-footer-transition-entering motion-reduce:transition-none'
        : 'modal-footer-transition modal-footer-transition-visible motion-reduce:transition-none'

  return {
    displayedKey: state.displayedKey,
    phase: state.phase,
    className,
    footerClassName,
  }
}
