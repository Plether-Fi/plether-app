import { useCallback, useLayoutEffect, useRef, useState, type ReactNode } from 'react'
import { useLocation } from 'react-router-dom'
import { createPresentation, english, LocaleContext } from './index'
import { loadCatalog, routeCatalog } from './catalog'
import { isPreference, languages, readPreference, resolveLocale, savePreference, type Locale, type Preference } from './locales'

export function LocaleProvider({ children, initial }: { children: ReactNode; initial?: Locale }) {
  const route = routeCatalog(useLocation().pathname)
  // Embedders (including Storybook) can opt out of all visitor preferences.
  const [preference, setPreference] = useState<Preference>(() => initial ?? readPreference())
  const [presentation, setPresentation] = useState(english)
  const [failed, setFailed] = useState<Preference | null>(null)
  const latest = useRef<symbol | null>(null)

  const activate = useCallback(async (choice: Preference, persist: boolean) => {
    if (!isPreference(choice)) return
    const id = Symbol()
    latest.current = id
    const next = resolveLocale(choice, navigator.languages)
    try {
      const loaded = next === 'en' ? english : createPresentation(next, await loadCatalog(next, route))
      if (id !== latest.current) return
      setFailed(null)
      setPresentation(loaded)
      setPreference(choice)
      if (persist && initial === undefined) savePreference(choice)
    } catch {
      if (id !== latest.current) return
      // A failed manual switch keeps the previous language. New routes may
      // lack a catalog entirely, so give those a consistent English fallback.
      if (!persist) setPresentation(english)
      setFailed(choice)
    }
  }, [initial, route])

  // Start loading the new route alongside its lazy module. A manual selection
  // already loaded the current route, so don't re-fetch on preference changes.
  const choice = useRef(preference)
  useLayoutEffect(() => { choice.current = preference }, [preference])
  useLayoutEffect(() => {
    void activate(choice.current, false)
    return () => { latest.current = null }
  }, [activate])

  useLayoutEffect(() => {
    const root = document.documentElement
    const previous = { lang: root.lang, dir: root.dir }
    root.lang = presentation.locale
    root.dir = languages[presentation.locale].dir
    return () => {
      root.lang = previous.lang
      root.dir = previous.dir
    }
  }, [presentation.locale])

  return (
    <LocaleContext.Provider value={{ ...presentation, preference, failed, selectLocale: next => activate(next, true) }}>
      {children}
    </LocaleContext.Provider>
  )
}
