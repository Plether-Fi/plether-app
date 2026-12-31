import { Link } from 'react-router-dom'
import { useCatalog } from '../i18n'
import messages from '../i18n/registration/en.json'
import type { RegistrationSession } from '../api'
import { shortAddress } from '../utils/format'

const PRIMARY_BUTTON =
  'min-h-touch border primary-action px-5 py-2.5 text-sm font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50'

interface RegistrationReviewStepProps {
  registration: RegistrationSession
  acceptRules: boolean
  acceptPrivacy: boolean
  acceptPromotionalEmail: boolean
  isCompleting: boolean
  onAcceptRulesChange: (accepted: boolean) => void
  onAcceptPrivacyChange: (accepted: boolean) => void
  onAcceptPromotionalEmailChange: (accepted: boolean) => void
  onComplete: () => void
}

export function RegistrationReviewStep({
  registration,
  acceptRules,
  acceptPrivacy,
  acceptPromotionalEmail,
  isCompleting,
  onAcceptRulesChange,
  onAcceptPrivacyChange,
  onAcceptPromotionalEmailChange,
  onComplete,
}: RegistrationReviewStepProps) {
  const { t, rich } = useCatalog(messages)
  return (
    <div>
      <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
        {t('registration.step', { step: 5, total: 5 })}
      </p>
      <h2 className="mt-2 text-2xl font-semibold">{t('registration.legacy.title')}</h2>
      <dl className="mt-5 grid wrap-anywhere gap-px bg-brand-border/20 sm:grid-cols-2">
        <div className="bg-app-bg p-4">
          <dt className="text-xs uppercase tracking-wider text-content-tertiary">
            {t('registration.legacy.publicHandle')}
          </dt>
          <dd className="mt-1 font-semibold">
            <bdi dir="ltr">@{registration.identity?.xHandle.replace(/^@/, '')}</bdi>
          </dd>
        </div>
        <div className="bg-app-bg p-4">
          <dt className="text-xs uppercase tracking-wider text-content-tertiary">{t('registration.legacy.email')}</dt>
          <dd className="mt-1">
            <bdi dir="ltr">{registration.identity?.maskedEmail}</bdi>
          </dd>
        </div>
        <div className="bg-app-bg p-4">
          <dt className="text-xs uppercase tracking-wider text-content-tertiary">{t('registration.legacy.owner')}</dt>
          <dd className="mt-1 font-mono text-sm" dir="ltr" title={registration.wallet?.ownerAddress}>
            {registration.wallet ? shortAddress(registration.wallet.ownerAddress) : '—'}
          </dd>
        </div>
        <div className="bg-app-bg p-4">
          <dt className="text-xs uppercase tracking-wider text-content-tertiary">{t('registration.legacy.trading')}</dt>
          <dd className="mt-1 font-mono text-sm" dir="ltr" title={registration.wallet?.tradingAccount}>
            {registration.wallet ? shortAddress(registration.wallet.tradingAccount) : '—'}
          </dd>
        </div>
      </dl>
      <div className="mt-5 space-y-3 text-sm leading-6 text-content-secondary">
        <label className="flex items-start gap-3">
          <input
            type="checkbox"
            checked={acceptRules}
            onChange={(event) => {
              onAcceptRulesChange(event.target.checked)
            }}
            className="mt-1 h-4 w-4 shrink-0 accent-interactive"
          />
          <span className="font-semibold text-content-primary">
            {rich('registration.legacy.accept', {
              rules: (
                <Link to="/methodology" className="text-brand-peach hover:underline">
                  {t('registration.legacy.rules')}
                </Link>
              ),
            })}
          </span>
        </label>
        <div className="flex items-start gap-3">
          <input
            id="accept-registration-privacy"
            type="checkbox"
            checked={acceptPrivacy}
            onChange={(event) => {
              onAcceptPrivacyChange(event.target.checked)
            }}
            aria-describedby="registration-privacy-details"
            className="mt-1 h-4 w-4 shrink-0 accent-interactive"
          />
          <div>
            <label htmlFor="accept-registration-privacy" className="font-semibold text-content-primary">
              {t('registration.legacy.notice')}
            </label>
            <ul id="registration-privacy-details" className="mt-1 list-disc space-y-1 ps-4">
              <li>{t('registration.legacy.public')}</li>
              <li>{t('registration.legacy.retention')}</li>
            </ul>
          </div>
        </div>
        <label className="flex items-start gap-3">
          <input
            type="checkbox"
            checked={acceptPromotionalEmail}
            onChange={(event) => {
              onAcceptPromotionalEmailChange(event.target.checked)
            }}
            className="mt-1 h-4 w-4 shrink-0 accent-interactive"
          />
          <span>
            {rich('registration.legacy.marketing', {
              optional: <span className="text-content-tertiary">{t('registration.legacy.optional')}</span>,
            })}
          </span>
        </label>
      </div>
      <div className="mt-5">
        <button
          type="button"
          className={PRIMARY_BUTTON}
          disabled={!acceptRules || !acceptPrivacy || isCompleting}
          onClick={onComplete}
        >
          {isCompleting ? t('registration.legacy.completing') : t('registration.review.complete')}
        </button>
      </div>
    </div>
  )
}
