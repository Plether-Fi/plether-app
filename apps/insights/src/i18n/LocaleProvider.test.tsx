import { act, fireEvent, render, screen, waitFor } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { createPresentation, useCatalog, useI18n, type Locale } from './index'
import * as catalogs from './catalog'
import { localeKey, readPreference, resolveLocale, savePreference } from './locales'
import overview from './overview/en.json'
import results from './results/en.json'
import { LanguageLoadError, LanguageSelector } from './LanguageSelector'
import { LocaleProvider } from './LocaleProvider'

function Sample() {
  const { t, rich } = useI18n()
  const week = useCatalog(results)
  return <>
    <LanguageSelector />
    <LanguageLoadError />
    <h1>{t('shared.notFound.heading')}</h1>
    <p>{rich('shared.notFound.body', { path: <code>/path</code> })}</p>
    <p>{week.t('results.published', { date: 'UTC', count: 2 })}</p>
  </>
}

function show(initial?: Locale) {
  return render(<MemoryRouter initialEntries={['/results?week=1']}>
    <LocaleProvider initial={initial}><Sample /></LocaleProvider>
  </MemoryRouter>)
}

function select(value: string) {
  fireEvent.change(screen.getByRole('combobox'), { target: { value } })
}

afterEach(() => {
  vi.restoreAllMocks()
  window.sessionStorage.clear()
})

describe('language selection', () => {
  it('respects the public allowlist, including rollback and saved pilot choices', () => {
    const released = ['en', 'de-DE'] as const
    expect(resolveLocale('de-DE', ['en'], released)).toBe('de-DE')
    expect(resolveLocale('en', ['de-DE'], released)).toBe('en')
    expect(resolveLocale('auto', ['bad_tag', 'ar-XB', 'de-de-u-co-phonebk'], released)).toBe('de-DE')
    expect(resolveLocale('auto', ['de-CH', 'en-AU', 'de'], released)).toBe('en')
    expect(resolveLocale('auto', ['de-AT', 'de'], released)).toBe('de-DE')
    expect(resolveLocale('ar-XB', ['en-XA', 'de'], released)).toBe('de-DE')
    expect(resolveLocale('en-XA', ['fr'], released)).toBe('en')
    expect(resolveLocale('de-DE', ['de-DE'], ['en'])).toBe('en')
    expect(resolveLocale('ar-XB', ['ar-XB', 'de'], ['en'])).toBe('en')
    expect(resolveLocale('auto', ['en-XA', 'ar-XB', 'de'])).toBe('de-DE')
  })

  it('matches exact and approved bare tags independently of the other release switches', () => {
    const enabled = ['en', 'es-ES', 'fr-FR'] as const
    expect(resolveLocale('auto', ['de-DE', 'es-es-u-nu-latn', 'fr'], enabled)).toBe('es-ES')
    expect(resolveLocale('de-DE', ['es-MX', 'fr'], enabled)).toBe('fr-FR')
    expect(resolveLocale('auto', ['fr-CA', 'es'], enabled)).toBe('es-ES')
    expect(resolveLocale('fr-FR', ['es'], enabled)).toBe('fr-FR')
    expect(resolveLocale('es-ES', ['es', 'fr-FR'], ['en', 'fr-FR'])).toBe('fr-FR')
    expect(resolveLocale('fr-FR', ['fr', 'es'], ['en'])).toBe('en')
  })

  it.each([
    ['pt-BR', 'pt', 'pt-PT'],
    ['ja-JP', 'ja', 'ja-US'],
    ['ko-KR', 'ko', 'ko-KP'],
    ['zh-CN', 'zh', 'zh-TW'],
    ['tr-TR', 'tr', 'tr-CY'],
    ['vi-VN', 'vi', 'vi-US'],
    ['id-ID', 'id', 'id-SG'],
    ['it-IT', 'it', 'it-CH'],
  ] as const)('only matches %s and its bare alias when enabled', (locale, alias, otherRegion) => {
    const enabled = ['en', locale] as const
    expect(resolveLocale('auto', [locale.toLowerCase() + '-u-nu-latn'], enabled)).toBe(locale)
    expect(resolveLocale('auto', [alias], enabled)).toBe(locale)
    expect(resolveLocale('auto', [otherRegion], enabled)).toBe('en')
    expect(resolveLocale(locale, ['en'], enabled)).toBe(locale)
    expect(resolveLocale(locale, [locale, alias], ['en'])).toBe('en')
  })

  it('switches the same route across all translations without reusing another language’s messages', async () => {
    show('en')
    for (const [locale, label, name, heading, weekly] of [
      ['es-ES', 'Idioma', 'Español', 'Página no encontrada', 'Publicado el UTC · 2 traders'],
      ['fr-FR', 'Langue', 'Français', 'Page introuvable', 'Publication le UTC · 2 traders'],
      ['de-DE', 'Sprache', 'Deutsch', 'Seite nicht gefunden', 'Veröffentlicht am UTC · 2 Trader'],
      ['pt-BR', 'Idioma', 'Português (Brasil)', 'Página não encontrada', 'Publicado em UTC · 2 traders'],
      ['ja-JP', '言語', '日本語', 'ページが見つかりません', '公開：UTC · トレーダー2人'],
      ['ko-KR', '언어', '한국어', '페이지를 찾을 수 없습니다', 'UTC 발표 · 트레이더 2명'],
      ['zh-CN', '语言', '简体中文', '找不到页面', '发布于 UTC · 2 名交易者'],
      ['tr-TR', 'Dil', 'Türkçe', 'Sayfa bulunamadı', 'Yayın: UTC · 2 yatırımcı'],
      ['vi-VN', 'Ngôn ngữ', 'Tiếng Việt', 'Không tìm thấy trang', 'Công bố UTC · 2 nhà giao dịch'],
      ['id-ID', 'Bahasa', 'Bahasa Indonesia', 'Halaman tidak ditemukan', 'Diterbitkan UTC · 2 trader'],
      ['it-IT', 'Lingua', 'Italiano', 'Pagina non trovata', 'Pubblicazione UTC · 2 trader'],
      ['es-ES', 'Idioma', 'Español', 'Página no encontrada', 'Publicado el UTC · 2 traders'],
    ]) {
      select(locale)
      expect(await screen.findByRole('heading', { name: heading })).toBeVisible()
      expect(screen.getByRole('combobox', { name: label })).toHaveDisplayValue(name)
      expect(screen.getByText(weekly)).toBeVisible()
      expect(document.documentElement.lang).toBe(locale)
      expect(screen.getByText('/path').tagName).toBe('CODE')
    }
  })

  it('uses the browser language until an explicit selection is saved and supports resetting it', async () => {
    vi.spyOn(navigator, 'languages', 'get').mockReturnValue(['de-DE'])
    show()
    expect(await screen.findByRole('heading', { name: 'Seite nicht gefunden' })).toBeVisible()
    expect(localStorage.getItem(localeKey)).toBeNull()
    select('en')
    expect(document.documentElement.lang).toBe('en')
    expect(readPreference()).toBe('en')
    select('auto')
    await waitFor(() => expect(document.documentElement.lang).toBe('de-DE'))
    expect(localStorage.getItem(localeKey)).toBeNull()
    expect(readPreference()).toBe('auto')
  })

  it('honors newer tab choices and allows memory-only switching with blocked storage', async () => {
    savePreference('en')
    sessionStorage.setItem(localeKey, 'de-DE')
    expect(readPreference()).toBe('de-DE')
    savePreference('en')
    expect(sessionStorage.getItem(localeKey)).toBeNull()
    const blocked = () => { throw new Error('Storage disabled') }
    vi.spyOn(window, 'localStorage', 'get').mockImplementation(blocked)
    vi.spyOn(window, 'sessionStorage', 'get').mockImplementation(blocked)
    show()
    select('de-DE')
    expect(await screen.findByRole('heading', { name: 'Seite nicht gefunden' })).toBeVisible()
  })

  it('does not replace a newer choice when a slow catalog arrives', async () => {
    const delayed = Promise.withResolvers<catalogs.Messages>()
    vi.spyOn(catalogs, 'loadCatalog').mockReturnValueOnce(delayed.promise)
    show()
    select('de-DE')
    select('en')
    await act(async () => delayed.resolve({ 'shared.notFound.heading': 'Stale' }))
    expect(screen.getByRole('heading')).toHaveTextContent('Page not found')
    expect(readPreference()).toBe('en')
  })

  it('falls back on cold start and retries without reloading or replacing isolated preferences', async () => {
    savePreference('en')
    vi.spyOn(catalogs, 'loadCatalog').mockRejectedValueOnce(new Error('Unavailable'))
    show('de-DE')
    expect(await screen.findByRole('alert')).toHaveTextContent('Could not load')
    expect(screen.getByRole('heading')).toHaveTextContent('Page not found')
    fireEvent.click(screen.getByText('Try again'))
    expect(await screen.findByRole('heading', { name: 'Seite nicht gefunden' })).toBeVisible()
    expect(screen.queryByRole('alert')).toBeNull()
    expect(readPreference()).toBe('en')
  })

  it('keeps rich text slots and plural variables intact in both pseudolocales and restores direction', async () => {
    const before = document.documentElement.dir
    const view = show('en')
    for (const locale of ['en-XA', 'ar-XB']) {
      select(locale)
      await waitFor(() => expect(document.documentElement.lang).toBe(locale))
      expect(document.documentElement.dir).toBe(locale === 'ar-XB' ? 'rtl' : 'ltr')
      expect(screen.getByRole('heading').textContent).toMatch(/^⟦.+⟧$/)
      expect(screen.getByText('/path').tagName).toBe('CODE')
      expect(screen.getByText(/UTC/).textContent).toMatch(/2|٢/)
    }
    view.unmount()
    expect(document.documentElement.dir).toBe(before)
  })

  it('uses the English message for missing keys and only loads needed domains', async () => {
    const messages = await catalogs.loadCatalog('de-DE', 'shell')
    expect(messages).not.toHaveProperty(['overview.title'])
    const { t, bind } = createPresentation('de-DE', messages)
    expect(bind(overview).t('overview.title')).toBe(overview['overview.title'])
    expect(t('shared.notFound.heading')).toBe('Seite nicht gefunden')
  })
})
