import { useState, useSyncExternalStore } from 'react'
import { analyticsAvailable, getConsent, setConsent, subscribeConsent } from '../analytics/consent'
import { useI18n } from '../i18n'
import { resolvePerpsChain } from '../utils/chain'
import { Modal } from './Modal'

const action = 'action-target border border-interactive/60 px-3 py-2 text-sm font-semibold text-interactive transition-colors hover:border-interactive hover:bg-interactive/10'

function PrivacyLink() {
  const { t } = useI18n()
  return (
    <a
      href={`${resolvePerpsChain().tradeAppUrl}/privacy`}
      target="_blank"
      rel="noopener"
      className="action-target text-xs text-interactive underline underline-offset-2"
    >
      {t('shell.consent.privacy')}<span aria-hidden="true">&nbsp;↗</span>
    </a>
  )
}

export function AnalyticsConsentBanner() {
  const { t } = useI18n()
  const consent = useSyncExternalStore(subscribeConsent, getConsent)
  if (!analyticsAvailable() || consent !== 'unset') return null

  return (
    <section aria-label={t('shell.consent.name')} className="border-b border-brand-border/30 bg-surface-canvas">
      <div className="insights-shell flex flex-col gap-2 py-3 lg:flex-row lg:items-center lg:justify-between lg:gap-6">
        <p className="max-w-4xl text-sm text-content-secondary">
          <strong className="text-content-primary">{t('shell.consent.heading')}</strong>{' '}
          {t('shell.consent.description')}{' '}{t('shell.consent.change')}
        </p>
        <div className="flex flex-wrap items-center justify-between gap-3 lg:shrink-0 lg:gap-5">
          <PrivacyLink />
          <div className="grid grid-cols-2 gap-2">
            <button type="button" className={action} onClick={() => { setConsent('denied') }}>{t('shell.consent.decline')}</button>
            <button type="button" className={action} onClick={() => { setConsent('granted') }}>{t('shell.consent.allow')}</button>
          </div>
        </div>
      </div>
    </section>
  )
}

export function AnalyticsSettings() {
  const { t } = useI18n()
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
        <span className="insights-label">{t('shell.consent.settings')}</span>
      </button>
      <Modal
        isOpen={open}
        onClose={close}
        title={t('shell.consent.settings')}
        subtitle={enabled ? t('shell.consent.enabled') : t('shell.consent.disabled')}
        footer={
          <div className="grid grid-cols-2 gap-2">
            <button type="button" className={action} onClick={close}>{t('shell.consent.cancel')}</button>
            <button
              type="button"
              className={action}
              onClick={() => {
                setConsent(enabled ? 'denied' : 'granted')
                close()
              }}
            >
              {enabled ? t('shell.consent.disable') : t('shell.consent.enable')}
            </button>
          </div>
        }
      >
        <p className="text-sm text-content-secondary">{t('shell.consent.description')}</p>
        <PrivacyLink />
      </Modal>
    </>
  )
}
