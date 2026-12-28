import { readFileSync } from 'node:fs'
import { runInNewContext } from 'node:vm'
import { fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { readTheme, saveTheme, themeKey } from '../theme'
import { InsightsThemeProvider, ThemeToggle } from './InsightsTheme'

const previousThemeKey = 'plether.insights.hedge.theme.v1'
const startupScript = readFileSync('public/theme-init.js', 'utf8')

afterEach(() => {
  vi.restoreAllMocks()
  sessionStorage.removeItem(themeKey)
})

describe('Insights themes', () => {
  it.each([
    { saved: 'plum', tab: 'ivory', expected: 'ivory' },
    { saved: 'ivory', tab: 'bad', expected: 'ivory' },
    { saved: 'plum', tab: 'white', expected: 'ivory' },
    { saved: 'white', tab: 'bad', expected: 'ivory' },
    { saved: 'white', tab: 'plum', expected: 'plum' },
    { saved: 'plum', tab: 'bad', expected: 'plum' },
    { saved: 'bad', tab: 'bad', expected: 'ivory' },
  ])('matches the first paint to the app with saved=$saved and tab=$tab', ({ saved, tab, expected }) => {
    localStorage.setItem(previousThemeKey, 'white')
    localStorage.setItem(themeKey, saved)
    sessionStorage.setItem(themeKey, tab)
    const dataset: DOMStringMap = {}
    const meta = { content: '#200b18' }
    const document = { documentElement: { dataset }, querySelector: () => meta }
    runInNewContext(startupScript, { window: { localStorage, sessionStorage }, document })
    expect(dataset.insightsTheme).toBe(expected)
    expect(readTheme()).toBe(expected)
    expect(meta.content).toBe(expected === 'ivory' ? '#efeee6' : '#200b18')
  })

  it('updates other open Insights tabs without disturbing isolated previews', () => {
    const view = render(<InsightsThemeProvider><ThemeToggle /></InsightsThemeProvider>)
    localStorage.setItem(themeKey, 'ivory')
    fireEvent(window, new StorageEvent('storage', { key: themeKey }))
    expect(screen.getByRole('button', { name: 'Switch to Plum theme' })).toBeVisible()
    view.unmount()
    render(<InsightsThemeProvider initial="plum"><ThemeToggle /></InsightsThemeProvider>)
    fireEvent(window, new StorageEvent('storage', { key: themeKey }))
    expect(screen.getByRole('button', { name: 'Switch to Ivory theme' })).toBeVisible()
  })

  it('uses the original sandbox preference until a visitor chooses a theme anywhere in Insights', () => {
    localStorage.setItem(previousThemeKey, 'white')
    expect(readTheme()).toBe('ivory')
    const view = render(<InsightsThemeProvider><ThemeToggle /></InsightsThemeProvider>)
    expect(document.documentElement).toHaveAttribute('data-insights-theme', 'ivory')
    fireEvent.click(screen.getByRole('button', { name: 'Switch to Plum theme' }))
    expect(document.documentElement).toHaveAttribute('data-insights-theme', 'plum')
    expect(readTheme()).toBe('plum')
    view.unmount()
    expect(document.documentElement).not.toHaveAttribute('data-insights-theme')
  })

  it('rejects unknown themes and uses a tab override when local writes fail', () => {
    localStorage.setItem(themeKey, 'unknown')
    expect(readTheme()).toBe('plum')
    const blocked = vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('Storage full') })
    expect(saveTheme('ivory')).toBe('tab')
    expect(readTheme()).toBe('ivory')
    blocked.mockRestore()
    expect(saveTheme('plum')).toBe('browser')
    expect(sessionStorage.getItem(themeKey)).toBeNull()
    expect(readTheme()).toBe('plum')
  })

  it('keeps the document and header in sync when browser storage is blocked', () => {
    for (const store of [localStorage, sessionStorage]) {
      vi.spyOn(store, 'getItem').mockImplementation(() => { throw new Error('Blocked') })
      vi.spyOn(store, 'setItem').mockImplementation(() => { throw new Error('Blocked') })
    }
    expect(saveTheme('ivory')).toBe('memory')
    render(<InsightsThemeProvider><ThemeToggle /></InsightsThemeProvider>)
    fireEvent.click(screen.getByRole('button', { name: 'Switch to Ivory theme' }))
    expect(document.documentElement).toHaveAttribute('data-insights-theme', 'ivory')
    expect(screen.getByRole('button', { name: 'Switch to Plum theme' })).toBeVisible()
  })
})
