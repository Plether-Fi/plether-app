import { useState, useSyncExternalStore } from 'react'
import { analyticsAvailable, getConsent, setConsent, subscribeConsent } from '../analytics/consent'
import { resolvePerpsChain } from '../utils/chain'
import { Modal } from './Modal'

const description = 'With your permission, PostHog measures page views and actions. We store an anonymous ID in this browser to count repeat visits for up to 90 days. We exclude wallet addresses, transaction hashes and search text.'
const action = 'action-target border border-interactive/60 px-3 py-2 text-sm font-semibold text-interactive transition-colors hover:border-interactive hover:bg-interactive/10'

function PrivacyLink() {
  return (
    <a
      href={`${resolvePerpsChain().tradeAppUrl}/privacy`}
      target="_blank"
      rel="noopener"
      className="action-target text-xs text-interactive underline underline-offset-2"
    >
      Privacy policy<span aria-hidden="true">&nbsp;↗</span>
    </a>
  )
}

export function AnalyticsConsentBanner() {
  const consent = useSyncExternalStore(subscribeConsent, getConsent)
  if (!analyticsAvailable() || consent !== 'unset') return null

  return (
    <section aria-label="Optional analytics" className="border-b border-brand-border/30 bg-surface-canvas">
      <div className="insights-shell flex flex-col gap-2 py-3 lg:flex-row lg:items-center lg:justify-between lg:gap-6">
        <p className="max-w-4xl text-sm text-content-secondary">
          <strong className="text-content-primary">Optional analytics.</strong>{' '}
          {description} Change your choice in the footer.
        </p>
        <div className="flex flex-wrap items-center justify-between gap-3 lg:shrink-0 lg:gap-5">
          <PrivacyLink />
          <div className="grid grid-cols-2 gap-2">
            <button type="button" className={action} onClick={() => { setConsent('denied') }}>Decline</button>
            <button type="button" className={action} onClick={() => { setConsent('granted') }}>Allow</button>
          </div>
        </div>
      </div>
    </section>
  )
}

export function AnalyticsSettings() {
  const [open, setOpen] = useState(false)
  const consent = useSyncExternalStore(subscribeConsent, getConsent)
  if (!analyticsAvailable()) return null
  const enabled = consent === 'granted'

  function close() {
    setOpen(false)
  }

  return (
    <>
      <button type="button" aria-haspopup="dialog" className="action-target hover:text-interactive" onClick={() => { setOpen(true) }}>
        <span className="insights-label">Analytics settings</span>
      </button>
      <Modal
        isOpen={open}
        onClose={close}
        title="Analytics settings"
        subtitle={`Insights analytics is ${enabled ? 'on' : 'off'} in this browser.`}
        footer={
          <div className="grid grid-cols-2 gap-2">
            <button type="button" className={action} onClick={close}>Cancel</button>
            <button
              type="button"
              className={action}
              onClick={() => {
                setConsent(enabled ? 'denied' : 'granted')
                close()
              }}
            >
              {enabled ? 'Turn off' : 'Turn on'}
            </button>
          </div>
        }
      >
        <p className="text-sm text-content-secondary">{description}</p>
        <PrivacyLink />
      </Modal>
    </>
  )
}
