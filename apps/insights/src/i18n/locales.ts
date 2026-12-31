import { readStored, saveStored } from '../utils/browserPreferences'
import release from './release.json'
import translations from './translations.json'

export const localeKey = 'plether.insights.locale.v1'
// A pilot flag left in the build environment must never publish test locales.
const pilotEnabled = import.meta.env.DEV &&
  (import.meta.env.VITE_INSIGHTS_I18N_PILOT === 'true' || import.meta.env.MODE === 'test')

export const languages = {
  en: { name: 'English', dir: 'ltr' },
  ...translations,
  'en-XA': { name: 'Expanded English', dir: 'ltr' },
  'ar-XB': { name: 'RTL preview', dir: 'rtl' },
} as const
export type Translation = keyof typeof translations
export type Locale = keyof typeof languages
export type Preference = Locale | 'auto'

export function isLocale(value: string): value is Locale {
  return Object.hasOwn(languages, value)
}

export function isTranslation(value: string): value is Translation {
  return Object.hasOwn(translations, value)
}

export const enabledLocales = Object.keys(languages).filter(isLocale).filter(tag =>
  pilotEnabled || tag === 'en' || (isTranslation(tag) && release[tag].enabled),
)
export const hasLanguageChoice = enabledLocales.length > 1

export function isPreference(value: string, enabled: readonly Locale[] = enabledLocales): value is Preference {
  return value === 'auto' || (isLocale(value) && enabled.includes(value))
}

// Pseudolocales are explicit preview choices only. Match language tags and
// their approved aliases in browser order, without assuming de-CH uses de-DE.
export function resolveLocale(choice: string, preferred: readonly string[], enabled: readonly Locale[] = enabledLocales): Locale {
  if (isPreference(choice, enabled) && choice !== 'auto') return choice
  for (const tag of preferred) {
    let candidate
    try {
      candidate = new Intl.Locale(tag).baseName
    } catch { continue }
    if (candidate === 'en-XA' || candidate === 'ar-XB') continue
    const match = enabled.find(locale => isTranslation(locale) &&
      (candidate === locale || candidate === translations[locale].alias))
    if (match) return match
    if (candidate === 'en' || candidate.startsWith('en-')) return 'en'
  }
  return 'en'
}

export function readPreference(): Preference {
  return readStored<Preference>(localeKey, raw => isPreference(raw) ? raw : null, 'auto').value
}

export function savePreference(value: Preference) {
  if (isPreference(value)) saveStored(localeKey, value, value === 'auto')
}
