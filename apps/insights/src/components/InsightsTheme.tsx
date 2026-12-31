import { useContext, useEffect, useLayoutEffect, useState, type ReactNode } from 'react'
import { useI18n } from '../i18n'
import { readTheme, saveTheme, ThemeContext, themeKey, type InsightsTheme } from '../theme'

// Explicit themes keep isolated Storybook previews out of visitor preferences.
export function InsightsThemeProvider({ initial, children }: { initial?: InsightsTheme; children: ReactNode }) {
  const [theme, setTheme] = useState(() => initial ?? readTheme())

  useEffect(() => {
    if (initial !== undefined) return
    function syncTheme(event: StorageEvent) {
      if (event.key === themeKey || event.key === null) setTheme(readTheme())
    }
    window.addEventListener('storage', syncTheme)
    return () => { window.removeEventListener('storage', syncTheme) }
  }, [initial])

  useLayoutEffect(() => {
    // The document also owns dialogs and wallet portals outside the React root.
    const root = document.documentElement
    const meta = document.querySelector<HTMLMetaElement>('meta[name="theme-color"]')
    const previous = root.dataset.insightsTheme
    const previousColor = meta?.content
    // Apply the palette in a single paint, without disabling normal hover fades.
    root.setAttribute('data-insights-switching', '')
    root.dataset.insightsTheme = theme
    const background = getComputedStyle(root).getPropertyValue('--color-app-bg').trim()
    if (meta) meta.content = background
    root.removeAttribute('data-insights-switching')
    return () => {
      if (previous === undefined) delete root.dataset.insightsTheme
      else root.dataset.insightsTheme = previous
      if (meta && previousColor !== undefined) meta.content = previousColor
    }
  }, [theme])

  function toggle() {
    const next = theme === 'plum' ? 'ivory' : 'plum'
    setTheme(next)
    if (initial === undefined) saveTheme(next)
  }

  return <ThemeContext.Provider value={{ theme, toggle }}>{children}</ThemeContext.Provider>
}

export function ThemeToggle() {
  const { t } = useI18n()
  const context = useContext(ThemeContext)
  if (!context) return null
  const { theme, toggle } = context
  const label = theme === 'plum' ? t('shell.theme.ivory') : t('shell.theme.plum')
  return (
    <button
      type="button"
      className="insights-theme flex min-h-touch w-full cursor-pointer items-center gap-2 px-3 py-2 text-start text-sm font-semibold"
      onClick={toggle}
    >
      <svg className="size-5 shrink-0" viewBox="0 0 20 20" aria-hidden="true">
        {theme === 'plum' ? (
          <>
            <circle cx="10" cy="10" r="3.6" />
            <path d="M10 1.5v2M10 16.5v2M1.5 10h2M16.5 10h2M4 4l1.4 1.4m9.2 9.2L16 16M4 16l1.4-1.4m9.2-9.2L16 4" />
          </>
        ) : (
          <path d="M17.3 12.2a7.65 7.65 0 0 1-9.5-9.5 7.65 7.65 0 1 0 9.5 9.5Z" />
        )}
      </svg>
      {label}
    </button>
  )
}
