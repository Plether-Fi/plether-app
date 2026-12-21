import { useEffect, useState } from 'react'

// Like the trading UI, keep only the visual shell for the short exit animation.
// Focus handling, scroll locks and event listeners follow the real open state.
export function usePresence(open: boolean, exitDuration: number) {
  const [present, setPresent] = useState(open)
  if (open && !present) setPresent(true)
  const exiting = !open && present
  if (exiting && window.matchMedia('(prefers-reduced-motion: reduce)').matches) setPresent(false)

  useEffect(() => {
    if (!exiting) return
    const timer = window.setTimeout(() => { setPresent(false) }, exitDuration)
    return () => { window.clearTimeout(timer) }
  }, [exiting, exitDuration])

  return { mounted: open || exiting, exiting }
}
