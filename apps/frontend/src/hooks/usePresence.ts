import { useEffect, useState } from 'react'

function prefersReducedMotion(): boolean {
  return (
    typeof window !== 'undefined' &&
    typeof window.matchMedia === 'function' &&
    window.matchMedia('(prefers-reduced-motion: reduce)').matches
  )
}

export interface PresenceState {
  /** Whether the element should remain mounted (true while open or running its exit transition). */
  isMounted: boolean
  /** True only while the element has closed and is running its exit transition before unmounting. */
  isExiting: boolean
}

export function usePresence(open: boolean, exitDurationMs = 120): PresenceState {
  const [exiting, setExiting] = useState(false)
  const [prevOpen, setPrevOpen] = useState(open)

  if (open !== prevOpen) {
    setPrevOpen(open)
    if (!open && !prefersReducedMotion()) {
      setExiting(true)
    } else if (open && exiting) {
      setExiting(false)
    }
  }

  useEffect(() => {
    if (!exiting) return undefined
    const timer = window.setTimeout(() => {
      setExiting(false)
    }, exitDurationMs)
    return () => {
      window.clearTimeout(timer)
    }
  }, [exitDurationMs, exiting])

  return {
    isMounted: open || exiting,
    isExiting: !open && exiting,
  }
}
