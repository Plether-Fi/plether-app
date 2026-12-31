import { useEffect, useRef, useState } from 'react'
import { useI18n, type MessageId } from '../i18n'
import { isPasskeyOriginSupported, localhostPasskeyUrl } from './passkeyOrigin'

type LoginMessage = Extract<MessageId, `shared.login.${string}`>

interface LoginOption {
  label: LoginMessage
  onClick: (() => void) | (() => Promise<LoginMessage | undefined>)
  disabled?: boolean
  kind?: 'passkey-login' | 'passkey-link'
  icon?: 'google'
}

// Rendered inside the Privy portal, where vendor styles override utility classes.
const optionStyle = {
  display: 'flex', alignItems: 'center', gap: 'var(--space-12)', width: '100%', minHeight: 'var(--space-56)',
  padding: 'var(--space-12) var(--space-16)', border: '1px solid color-mix(in srgb, var(--color-brand-border) 40%, transparent)',
  borderRadius: 'var(--privy-border-radius-md)', background: 'var(--color-app-bg)', color: 'var(--color-content-primary)',
  textAlign: 'start', overflowWrap: 'anywhere', fontSize: 'var(--text-base)', lineHeight: 'var(--text-base--line-height)', fontWeight: 500,
} as const

export function EmailLoginOption({ onClick, labelId = 'shared.login.email', options = [] }: {
  onClick: () => void
  labelId?: LoginMessage
  options?: LoginOption[]
}) {
  const { t } = useI18n()
  const [error, setError] = useState<LoginMessage | null>(null)
  const [pending, setPending] = useState(false)
  const attempt = useRef(0)
  useEffect(() => () => { attempt.current++ }, [])
  const selectOption = async (option: LoginOption) => {
    if (pending) return
    setError(null)
    const current = ++attempt.current
    if (option.kind !== 'passkey-login') {
      await option.onClick()
      return
    }
    setPending(true)
    try {
      const result = await option.onClick()
      if (attempt.current === current && typeof result === 'string') setError(result)
    } finally {
      if (attempt.current === current) setPending(false)
    }
  }
  const passkeySupported = isPasskeyOriginSupported()
  const hasPasskey = options.some(option => option.kind)
  const localhostUrl = localhostPasskeyUrl()
  const passkeyDisabled = (option: LoginOption) => pending || option.disabled === true || (option.kind !== undefined && !passkeySupported)
  return (
    <span className="ph-no-capture ph-no-record" style={{ display: 'block', width: 'var(--spacing-wallet-option)', maxWidth: '100%', overflowWrap: 'anywhere' }}>
      <button
        type="button"
        disabled={pending}
        onClick={() => { setError(null); onClick() }}
        style={{
          ...optionStyle, cursor: 'pointer',
        }}
      >
        <svg className="size-6" viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="1.7" aria-hidden="true">
          <rect x="3" y="5" width="18" height="14" rx="2" />
          <path d="m3 6 9 7 9-7" />
        </svg>
        {t(labelId)}
      </button>
      {options.map(option => (
        <button key={option.label} type="button" onClick={() => { void selectOption(option) }} disabled={passkeyDisabled(option)}
          style={{ ...optionStyle, marginTop: 'var(--space-8)', cursor: passkeyDisabled(option) ? 'default' : 'pointer',
            opacity: passkeyDisabled(option) ? 0.65 : 1 }}>
          {option.icon === 'google' ? <img src="/google.svg" alt="" aria-hidden="true" className="size-6" /> : null}
          {t(option.label)}
        </button>
      ))}
      {error ? <span role="alert" style={{ display: 'block', marginTop: 'var(--space-12)', padding: 'var(--space-12)',
        border: '1px solid color-mix(in srgb, var(--color-negative) 50%, transparent)', background: 'color-mix(in srgb, var(--color-negative) 10%, transparent)',
        color: 'var(--color-negative)', fontSize: 'var(--text-sm)', lineHeight: 'var(--text-sm--line-height)' }}>{t(error)}</span> : null}
      {hasPasskey && !passkeySupported ? (
        <span style={{ display: 'block', marginTop: 'var(--space-10)', color: 'var(--color-content-secondary)', fontSize: 'var(--text-xs)', lineHeight: 'var(--text-xs--line-height)' }}>
          {t('shared.login.requiresHttps')}{localhostUrl ? <> <a href={localhostUrl}
              style={{ color: 'var(--color-content-primary)', textDecoration: 'underline' }}>{t('shared.login.openLocalhost')}</a>.</> : null}
        </span>
      ) : null}
      <span style={{ display: 'flex', alignItems: 'center', gap: 'var(--space-12)', margin: 'var(--space-20) 0 var(--space-4)', color: 'var(--color-content-secondary)', fontSize: 'var(--text-xs)', lineHeight: 'var(--text-xs--line-height)' }}>
        <span style={{ height: 1, flex: 1, background: 'var(--privy-color-foreground-4)' }} />
        {t('shared.login.alternative')}
        <span style={{ height: 1, flex: 1, background: 'var(--privy-color-foreground-4)' }} />
      </span>
    </span>
  )
}
