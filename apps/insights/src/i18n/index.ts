import { createContext, useContext, type ReactNode } from 'react'
import { createIntl, createIntlCache } from 'react-intl'
import { defaults, type MessageId, type Messages } from './catalog'
import { createFormatters } from './format'
import { pseudolocalize } from './pseudo'
import type { Locale, Preference } from './locales'

export type { MessageId, Locale }
type Values = Record<string, string | number | bigint | boolean | Date | null | undefined>
export type Translate<Id extends string = MessageId> = (id: Id, values?: Values) => string
type Source = Record<string, string>
const cache = createIntlCache()
const sourceIntl = createIntl({ locale: 'en', timeZone: 'UTC', messages: {} }, cache)

function translators<S extends Source>(locale: Locale, translations: Messages, source: S) {
  const messages = locale === 'en-XA' || locale === 'ar-XB'
    ? Object.fromEntries(Object.entries(source).map(([id, value]) => [id, pseudolocalize(value, locale === 'ar-XB')]))
    : translations
  const intl = locale === 'en' ? sourceIntl : createIntl({ locale, defaultLocale: 'en', timeZone: 'UTC', messages }, cache)
  type Id = keyof S & string
  const descriptor = (id: Id) => ({ id, defaultMessage: source[id] })
  const t: Translate<Id> = (id, values) => (messages[id] ? intl : sourceIntl).formatMessage(descriptor(id), values)
  const rich = (id: Id, values: Record<string, ReactNode>): ReactNode =>
    (messages[id] ? intl : sourceIntl).formatMessage(descriptor(id), values)
  return { t, rich }
}

export function createPresentation(locale: Locale, messages: Messages) {
  const { t, rich } = translators(locale, messages, defaults)
  const fmt = createFormatters(locale, t)
  // Source catalogs travel with lazy page modules. Reuse one set of bound
  // formatters per catalog for the lifetime of this locale and route.
  const bindings = new WeakMap<Source, ReturnType<typeof translators>>()
  function bind<S extends Source>(source: S): ReturnType<typeof translators<S>> {
    let binding = bindings.get(source)
    if (!binding) {
      binding = translators(locale, messages, source)
      bindings.set(source, binding)
    }
    return binding
  }
  return { locale, t, rich, fmt, bind }
}

export const english = createPresentation('en', defaults)
interface I18n extends ReturnType<typeof createPresentation> {
  preference: Preference
  failed: Preference | null
  selectLocale: (choice: Preference) => Promise<void>
}

// Isolated component renders have a deterministic source language with no browser effects.
export const LocaleContext = createContext<I18n>({
  ...english, preference: 'en', failed: null, selectLocale: () => Promise.resolve(),
})

export function useI18n() {
  return useContext(LocaleContext)
}

export function useCatalog<S extends Source>(source: S) {
  const { bind, locale, fmt } = useI18n()
  return { locale, fmt, ...bind(source) }
}
