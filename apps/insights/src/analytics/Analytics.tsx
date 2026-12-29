import { useEffect, useSyncExternalStore } from 'react'
import { useLocation } from 'react-router-dom'
import { getConsent, subscribeConsent } from './consent'
import { startAnalytics, viewPage } from './client'
import { installInteractions } from './interactions'

export function Analytics() {
  const consent = useSyncExternalStore(subscribeConsent, getConsent)
  const { pathname } = useLocation()

  useEffect(() => {
    if (consent !== 'granted') return
    const stop = startAnalytics()
    const uninstall = installInteractions()
    return () => {
      uninstall()
      stop?.()
    }
  }, [consent])

  // Query-only changes are tracked as control interactions. A new detail
  // pathname counts as a view even when both URLs share a route template.
  useEffect(() => {
    if (consent === 'granted') viewPage(pathname)
  }, [consent, pathname])

  return null
}
