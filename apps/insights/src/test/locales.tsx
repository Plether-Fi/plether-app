import { fireEvent, screen, waitFor } from '@testing-library/react'
import type { ReactNode } from 'react'
import { MemoryRouter } from 'react-router-dom'
import { expect } from 'vitest'
import { LanguageSelector } from '../i18n/LanguageSelector'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { languages, type Locale } from '../i18n/locales'

// Exercise the real chooser and route catalogs without persisting a preference.
export function LocaleHarness({ path, children }: { path: string; children: ReactNode }) {
  return (
    <MemoryRouter initialEntries={[path]}>
      <LocaleProvider initial="en">
        <LanguageSelector />
        {children}
      </LocaleProvider>
    </MemoryRouter>
  )
}

export async function chooseLanguage(locale: Locale) {
  const selector = screen.getByRole('option', { name: languages[locale].name }).closest('select')
  if (!selector) throw new Error('Missing language selector')
  fireEvent.change(selector, { target: { value: locale } })
  await waitFor(() => expect(document.documentElement.lang).toBe(locale))
}
