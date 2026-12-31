import { useMemo } from 'react'
import { english, useI18n } from '..'
import { macroFormatters } from './format'
import messages from './en.json'

function bindMacro({ bind, fmt, locale }: Pick<typeof english, 'bind' | 'fmt' | 'locale'>) {
  const { t, rich } = bind(messages)
  return { t, rich, fmt, locale, ...macroFormatters(fmt, t) }
}

export const englishMessages = bindMacro(english)
export type Messages = typeof englishMessages

export function useMessages() {
  const { bind, fmt, locale } = useI18n()
  return useMemo(() => bindMacro({ bind, fmt, locale }), [bind, fmt, locale])
}
