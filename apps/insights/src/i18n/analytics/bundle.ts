import { useContext } from 'react'
import { SettlementSymbol } from './settlement'
import { english, useI18n } from '..'
import { apiError } from './apiError'
import { activityLabel, codeLabel, windowLabel } from './codes'
import common from './en.json'
import { analyticsFormatters } from './format'

type Presentation = Pick<typeof english, 'bind' | 'fmt' | 'locale'>

// Keep English defaults and message types in the same chunk as the feature.
// Cache by the provider's binding function, never by a global current locale.
export function analyticsBundle<S extends Record<string, string>>(source: S) {
  const defaults = { ...common, ...source }
  function bind({ bind, fmt, locale }: Presentation, assetSymbol: string) {
    const { t, rich } = bind(defaults)
    return {
      t, rich, locale, assetSymbol, fmt: analyticsFormatters(fmt, t, assetSymbol),
      code: (value: string) => codeLabel(t, locale, value),
      activity: (value: string) => activityLabel(t, locale, value),
      window: (value: string) => windowLabel(t, locale, value),
      error: (error: unknown, fallback?: string) => apiError(t, error, fallback),
    }
  }
  const bindings = new WeakMap<Presentation['bind'], Map<string, ReturnType<typeof bind>>>()

  function useMessages(symbol?: string) {
    const presentation = useI18n()
    const inherited = useContext(SettlementSymbol)
    const assetSymbol = symbol ?? inherited
    let bySymbol = bindings.get(presentation.bind)
    if (!bySymbol) {
      bySymbol = new Map()
      bindings.set(presentation.bind, bySymbol)
    }
    let result = bySymbol.get(assetSymbol)
    if (!result) {
      result = bind(presentation, assetSymbol)
      bySymbol.set(assetSymbol, result)
    }
    return result
  }

  return { useMessages, englishMessages: bind(english, 'USDG') }
}
