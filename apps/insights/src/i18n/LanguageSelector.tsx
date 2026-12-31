import { useI18n } from './index'
import { enabledLocales, hasLanguageChoice, isPreference, languages } from './locales'

export function LanguageSelector() {
  const { t, preference, locale, selectLocale } = useI18n()
  if (!hasLanguageChoice) return null
  return (
    <label className="relative flex items-center lg:min-w-64">
      <svg
        aria-hidden="true"
        className="pointer-events-none absolute start-3 size-5 text-interactive"
        viewBox="0 0 20 20"
        fill="none"
        stroke="currentColor"
        strokeWidth="1.65"
      >
        <circle cx="10" cy="10" r="8" />
        <ellipse cx="10" cy="10" rx="3.5" ry="8" />
        <path d="M2 10h16" />
      </svg>
      <select
        data-insights-locale=""
        aria-label={t('shared.language')}
        title={t('shared.language') + ' · ' + languages[locale].name}
        value={preference}
        onChange={event => {
          const next = event.target.value
          if (isPreference(next)) void selectLocale(next)
        }}
        className="min-h-touch w-full min-w-0 cursor-pointer border border-brand-border/35 bg-app-bg ps-10 pe-2 text-base text-content-primary hover:border-interactive lg:text-sm"
      >
        <option value="auto">{t('shared.automatic')}</option>
        {enabledLocales.map(tag =>
          <option key={tag} value={tag} lang={tag}>{languages[tag].name}</option>)}
      </select>
    </label>
  )
}

export function LanguageLoadError({ className = '' }: { className?: string }) {
  const { t, selectLocale, failed } = useI18n()
  if (!hasLanguageChoice || !failed) return null
  return (
    <div role="alert" className={`flex flex-wrap items-center gap-x-3 text-sm text-warning ${className}`}>
      {t('shared.loadFailed')}
      <button type="button" className="action-target shrink-0 text-interactive underline" onClick={() => void selectLocale(failed)}>
        {t('shared.retry')}
      </button>
    </div>
  )
}
