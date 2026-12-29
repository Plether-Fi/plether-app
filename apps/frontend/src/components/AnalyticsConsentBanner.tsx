import { Link, useLocation } from 'react-router-dom'
import { useHydrated } from '../hooks/useHydrated'
import { isLegalTermsGateBlocking, useLegalTermsGateStore } from '../stores/legalTermsGateStore'
import { useSettingsStore } from '../stores/settingsStore'
import { useSponsoredTransactionsPromptStore } from '../stores/sponsoredTransactionsPromptStore'
import { Button } from './ui/Button'

export function AnalyticsConsentBanner() {
  const location = useLocation()
  const hydrated = useHydrated()
  const analyticsConsent = useSettingsStore((s) => s.analyticsConsent)
  const legalGateBlocking = useLegalTermsGateStore(isLegalTermsGateBlocking)
  const sponsoredPromptOpen = useSponsoredTransactionsPromptStore((s) => s.isOpen)
  const setAnalyticsConsent = useSettingsStore((s) => s.setAnalyticsConsent)

  if (!hydrated || analyticsConsent !== 'unset') return null
  if (legalGateBlocking || sponsoredPromptOpen) return null
  if (location.pathname === '/privacy') return null

  return (
    <aside
      role="region"
      aria-label="Analytics privacy preferences"
      className="fixed inset-x-0 bottom-0 z-40 border-t border-brand-border/35 bg-surface-panel/95 backdrop-blur-sm"
    >
      <div className="mx-auto flex max-w-7xl flex-col gap-3 page-gutter py-3 text-xs text-content-secondary sm:flex-row sm:items-center sm:justify-between">
        <p className="max-w-3xl leading-relaxed">
          We use optional, cookie-free analytics, sanitized crash diagnostics, and sampled masked session replay via PostHog EU Cloud to improve Plether. It stays off unless you opt in. You can change your choice anytime in our{' '}
          <Link to="/privacy#privacy-preferences" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Privacy Policy
          </Link>.
        </p>
        <div className="flex shrink-0 items-center gap-2">
          <Button
            type="button"
            variant="secondary"
            size="sm"
            onClick={() => { setAnalyticsConsent('denied') }}
          >
            Decline
          </Button>
          <Button
            type="button"
            variant="primary"
            size="sm"
            onClick={() => { setAnalyticsConsent('granted') }}
          >
            Allow analytics
          </Button>
        </div>
      </div>
    </aside>
  )
}
