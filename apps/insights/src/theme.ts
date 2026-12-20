import { createContext, useContext } from 'react'
import { readStored, saveStored } from './utils/browserPreferences'

export type InsightsTheme = 'plum' | 'white'
export const themeKey = 'plether.insights.theme.v1'
const previousThemeKey = 'plether.insights.hedge.theme.v1'

function parseTheme(raw: string): InsightsTheme | null {
  return raw === 'plum' || raw === 'white' ? raw : null
}

export function readTheme(): InsightsTheme {
  // Honor a choice from the original sandbox until the first app-wide change.
  return readStored(themeKey, parseTheme, null).value
    ?? readStored(previousThemeKey, parseTheme, 'plum').value
}

export function saveTheme(theme: InsightsTheme) {
  return saveStored(themeKey, theme)
}

export const ThemeContext = createContext<{
  theme: InsightsTheme
  toggle: () => void
} | null>(null)

export function useInsightsTheme() {
  return useContext(ThemeContext)?.theme ?? 'plum'
}
