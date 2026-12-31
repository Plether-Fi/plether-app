import { useMessages } from '../i18n/sharing'
import { useId } from 'react'
import { Link, useInRouterContext } from 'react-router-dom'
import type { useShareReferral } from '../hooks/useShareReferral'

export function ShareCardReferral({ referral, url, busy, onChange, onClose }: {
  referral: ReturnType<typeof useShareReferral>
  url?: string | null
  busy: boolean
  onChange: () => void
  onClose: () => void
}) {
  const i18n = useMessages()
  const { codes, enabled, input, code, wallet, eligible } = referral
  const inRouter = useInRouterContext()
  const errorId = useId()
  const invalid = enabled && input.trim().length > 0 && !code
  const guide = eligible ? i18n.t('sharing.generateACode') : i18n.t('sharing.howToUnlock')
  const linkStyle = 'inline-flex min-h-touch items-center font-semibold text-interactive hover:underline'

  function change(checked: boolean, value: string) {
    referral.change(checked, value)
    onChange()
  }

  return (
    <fieldset disabled={busy} className="min-w-0 border-t border-brand-border/25 text-sm text-content-primary">
      <div className="flex flex-wrap items-center justify-between gap-x-3">
        <label className="inline-flex min-h-touch cursor-pointer items-center gap-2 font-semibold">
          <input
            type="checkbox"
            checked={enabled}
            className="size-4 accent-interactive"
            onChange={(event) => {
              change(event.target.checked, input.trim() ? input : (codes.at(0) ?? ''))
            }}
          />
          {i18n.t('sharing.includeReferralLink')}
        </label>
        {!enabled && codes.length > 0 && (
          <button
            type="button"
            className={linkStyle + ' min-w-0 break-all font-mono'}
            onClick={() => {
              change(true, codes[0])
            }}
          >
            {i18n.t('sharing.useCodes', { codes: codes[0] })}
          </button>
        )}
        {!code && (
          <div className="flex flex-wrap items-center gap-x-2 text-content-secondary">
            <span>
              {eligible ? i18n.t('sharing.silverUnlocked') : i18n.t('sharing.silverDivisionUnlocksYourOwnCode')}
            </span>
            {inRouter ? (
              <Link to="/referrals" onClick={onClose} className={linkStyle}>
                {guide}
              </Link>
            ) : (
              <a href="/referrals" className={linkStyle}>
                {guide}
              </a>
            )}
            {!wallet.isConnected && wallet.configured && (
              <button
                type="button"
                disabled={!wallet.ready || wallet.isSelecting}
                className={linkStyle}
                onClick={wallet.connect}
              >
                {wallet.isSelecting ? i18n.t('sharing.connecting') : i18n.t('sharing.connectWallet')}
              </button>
            )}
          </div>
        )}
      </div>
      {enabled && (
        <div className="space-y-2">
          <div className="flex min-w-0 flex-wrap items-center gap-2">
            {codes.length > 0 && (
              <div
                role="group"
                aria-label={i18n.t('sharing.savedReferralCodes')}
                className="flex min-w-0 flex-wrap gap-2"
              >
                {codes.map((item) => (
                  <button
                    type="button"
                    key={item}
                    aria-pressed={input.trim().toLowerCase() === item.toLowerCase()}
                    className="min-h-touch min-w-0 break-all border border-brand-border/35 px-2 font-mono font-semibold text-content-secondary hover:text-content-primary aria-pressed:border-interactive aria-pressed:text-interactive"
                    onClick={() => {
                      change(true, item)
                    }}
                  >
                    {item}
                  </button>
                ))}
              </div>
            )}
            <input
              type="text"
              value={input}
              onChange={(event) => {
                change(true, event.target.value)
              }}
              aria-label={i18n.t('sharing.referralCode2')}
              aria-invalid={invalid}
              aria-describedby={invalid ? errorId : undefined}
              placeholder={i18n.t('sharing.enterReferralCode')}
              spellCheck={false}
              autoComplete="off"
              autoCapitalize="none"
              className="min-h-touch w-32 min-w-0 flex-auto border border-brand-border/40 bg-app-bg px-2 font-mono text-base placeholder:font-sans"
            />
          </div>
          {invalid && (
            <p id={errorId} role="alert" className="text-warning">
              {i18n.t('sharing.use332LettersNumbersHyphens')}
            </p>
          )}
          {code && url && (
            <p title={url} className="truncate font-mono text-xs text-content-secondary">
              {url}
            </p>
          )}
        </div>
      )}
    </fieldset>
  )
}
