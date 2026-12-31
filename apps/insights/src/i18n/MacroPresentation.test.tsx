import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { act, fireEvent, render, screen, within } from '@testing-library/react'
import type { ReactNode } from 'react'
import { useLocation } from 'react-router-dom'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { reportNumber } from '../macro/desk/reportRows'
import { legacyValue } from '../macro/desk/legacyValue'
import { timelineTicks } from '../macro/desk/chartScale'
import { formatScaledValue } from '../macro/math'
import type { MacroEventSnapshot, MacroLiveWindowPayload, MacroManifest } from '../macro/types'
import { resolveRouteTitle } from '../navigation/routes'
import { MacroEventPage } from '../pages/MacroEventPage'
import { MacroHubPage } from '../pages/MacroHubPage'
import { MacroMethodologyPage } from '../pages/MacroMethodologyPage'
import { MacroSeriesPage } from '../pages/MacroSeriesPage'
import { chooseLanguage, LocaleHarness } from '../test/locales'
import { createPresentation } from '.'
import { loadCatalog } from './catalog'
import { englishMessages } from './macro'
import de from './macro/de-DE.json'
import source from './macro/en.json'
import { macroFormatters } from './macro/format'

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: () => ({ chainId: 42161 }) }))
vi.mock('../analytics/client', () => ({ trackInteraction: vi.fn() }))

const load = (path: string) => readFileSync(join('public', path), 'utf8')
const manifest = JSON.parse(load('/macro/current.json')) as MacroManifest
const german = createPresentation('de-DE', de)
const fmt = macroFormatters(german.fmt, german.bind(source).t)

function Location() {
  const { pathname, search, hash } = useLocation()
  return <output data-testid="location">{pathname + search + hash}</output>
}

interface PublicationOptions {
  edit?: (snapshot: MacroEventSnapshot) => void
  asOf?: string
  getWindow?: () => Response
}

function show(path: string, page: ReactNode, { edit, asOf = manifest.asOf, getWindow }: PublicationOptions = {}) {
  const get = vi.fn(async (url: string) => {
    if (url === '/macro/current.json') {
      return new Response(JSON.stringify(manifest), { headers: { Date: new Date(asOf).toUTCString() } })
    }
    if (getWindow && url.startsWith('/api/insights/v1/macro/events/')) return getWindow()
    if (!url.startsWith('/macro/assets/')) throw new Error('Unexpected request ' + url)
    if (!edit || !url.includes('/event-')) return new Response(load(url))
    const snapshot = JSON.parse(load(url)) as MacroEventSnapshot
    edit(snapshot)
    return new Response(JSON.stringify(snapshot))
  })
  vi.stubGlobal('fetch', get)
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  render(
    <QueryClientProvider client={client}>
      <LocaleHarness path={path}>
        {page}
        <Location />
      </LocaleHarness>
    </QueryClientProvider>,
  )
  return { get, client }
}

const route = () => screen.getByTestId('location').textContent
const link = (name: RegExp) => screen.getByRole('link', { name }).getAttribute('href')

afterEach(() => vi.unstubAllGlobals())

describe('Macro presentation and publication boundaries', () => {
  it('preserves BEA estimates, contribution units and comparison links while switching languages', async () => {
    const path = '/macro/gdp?a=gdp-2026-11-25&b=gdp-2026-12-23&breakdown=revisions'
    show(path, <MacroSeriesPage catalystKey="gdp" />)
    const panel = await screen.findByRole('region', { name: 'Inside the release' })
    expect(within(panel).getByRole('row', { name: /Private domestic demand/ })).toHaveTextContent('−0.3 pp')
    await chooseLanguage('de-DE')
    expect(screen.getByLabelText(de['macro.gdpEstimate'])).toHaveValue('')
    expect(within(panel).getByRole('row', { name: /Private Inlandsnachfrage/ })).toHaveTextContent('−0,3 Pp.')
    expect(screen.getByRole('button', { name: de['macro.bea.lastQuarter'] })).toBeVisible()
    expect(route()).toBe(path)
    expect(fmt.period('2026-Q3')).toBe('Q3 2026')
    expect(fmt.scaled(43, 'gdp')).toBe('+4,3\u00a0%')
    expect(fmt.scaled(1, 'pce')).toBe('+0,1\u00a0%')
    expect(reportNumber(-17, 'contribution', false, { ...englishMessages, ...fmt })).toBe('−0,17 Pp.')
  })

  it('formats integer scales without changing the published decimal profile or accepting localized legacy data', () => {
    const rate = { decimalScale: 2, unitShort: '%', valueDisplayMode: 'rate_pct_from_bps' } as const
    const raw = formatScaledValue(425, rate)
    expect(raw).toBe('4.25%')
    expect(legacyValue(raw, rate)).toBe(425)
    expect(legacyValue('4,25 %', rate)).toBeNull()
    expect(fmt.manifestValue(raw, 'fomc')).toBe('4,25\u00a0%')
    expect(fmt.scaled(100, 'ecb', { asDelta: true })).toBe('+100 Bp.')
    expect(fmt.scaled(-1, 'cpi', { asDelta: true })).toBe('−0,1 Pp.')
    expect(fmt.scaled(0, 'cpi')).toBe('0,0\u00a0%')
    expect(fmt.scaled(1234, 'nfp')).toBe('+1.234 Tsd.')
    expect(fmt.scaled(null, 'nfp')).toBeNull()
    expect(fmt.scaled(Number.MAX_SAFE_INTEGER + 1, 'nfp')).toBeNull()
    expect(fmt.percent(-0.0001, 3, true)).toBe('−<0,001\u00a0%')
    expect(fmt.secondaryValue('−0.20%')).toBe('−0,20\u00a0%')
    expect(fmt.secondaryValue('Feb revised to -133k')).toBeNull()
    expect(fmt.basisPoints(0.001)).toBe('+<0,01')
    expect(englishMessages.manifestValue(raw, 'fomc')).toBe(raw)
  })

  it.each([
    ['es-ES', '4,25 %', '−25 pb', '−0,1 pp', '+12.345 mil', '29 mar 2026', 'mar', 'Sesión de Tokio (11:30–13:30 JST)'],
    ['fr-FR', '4,25 %', '−25 pb', '−0,1 pt', '+12 345 k', '29 mars 2026', 'mars', 'Séance de Tokyo (11:30–13:30 JST)'],
    ['pt-BR', '4,25%', '−25 pb', '−0,1 p.p.', '+12.345 mil', '29 de mar. de 2026', 'mar.', 'Sessão de Tóquio (11:30–13:30 JST)'],
    ['ja-JP', '4.25%', '−25 bp', '−0.1 pp', '+12,345千', '2026年3月29日', '3月', '東京市場（11:30～13:30 JST）'],
    ['ko-KR', '4.25%', '−25bp', '−0.1%p', '+12,345천', '2026년 3월 29일', '3월', '도쿄장(11:30~13:30 JST)'],
    ['zh-CN', '4.25%', '−25 个基点', '−0.1 个百分点', '+12,345千', '2026年3月29日', '3月', '东京时段（11:30–13:30 日本时间）'],
    ['tr-TR', '%4,25', '−25 bp', '−0,1 yp', '+12.345 bin', '29 Mar 2026', 'Mar', 'Tokyo seansı (11:30–13:30 JST)'],
    ['vi-VN', '4,25%', '−25 bp', '−0,1 đpt', '+12.345 nghìn', '29 thg 3, 2026', 'Tháng 3', 'Phiên Tokyo (11:30–13:30 JST)'],
    ['id-ID', '4,25%', '−25 bp', '−0,1 pp', '+12.345 rb', '29 Mar 2026', 'Mar', 'Sesi Tokyo (11.30–13.30 JST)'],
    ['it-IT', '4,25%', '−25 pb', '−0,1 pp', '+12.345 mila', '29 mar 2026', 'mar', 'Sessione di Tokyo (11:30–13:30 JST)'],
  ] as const)('distinguishes rates, basis points, percentage points and payrolls in %s', async (locale, rate, bp, change, jobs, day, month, session) => {
    const view = createPresentation(locale, await loadCatalog(locale, 'macro'))
    const report = macroFormatters(view.fmt, view.bind(source).t)
    expect(report.manifestValue('4.25%', 'fomc')).toBe(rate)
    expect(report.scaled(-25, 'ecb', { asDelta: true })).toBe(bp)
    expect(report.scaled(-1, 'cpi', { asDelta: true })).toBe(change)
    expect(report.scaled(12345, 'nfp')).toBe(jobs)
    expect(report.dayMonth('2026-03-29T00:15:00Z')).toEqual({ day: '29', month })
    expect(resolveRouteTitle('/macro/cpi-2026-03-29', view.t, view.fmt)).toContain(day)
    expect(report.tokyoSession({ startAt: '2026-03-29T02:30:00Z', endAt: '2026-03-29T04:30:00Z', label: 'original' }))
      .toBe(session)
  })

  it('uses UTC date parts at DST boundaries and keeps the separate Tokyo session on the Japanese clock', () => {
    const instant = '2026-03-29T00:15:00Z'
    expect(fmt.dayMonth(instant)).toEqual({ day: '29', month: expect.stringMatching(/^Mär/) })
    expect(resolveRouteTitle('/macro/cpi-2026-03-29', german.t, german.fmt)).toContain('29. März 2026')
    expect(fmt.timeLabel(instant)).toBe('00:15')
    expect(
      fmt.tokyoSession({ startAt: '2026-03-29T02:30:00Z', endAt: '2026-03-29T04:30:00Z', label: 'original' }),
    ).toBe('Sitzung in Tokio (11:30–13:30 JST)')
    const labels = [0, 15, 30, 45, 60].map(offset => ({ offset, label: fmt.minute(offset) }))
    const visible = timelineTicks(labels, x => x * 3, undefined, 60)
    expect(visible[0].offset).toBe(0)
    expect(visible.at(-1)?.offset).toBe(60)
    expect(visible.length).toBeLessThan(labels.length)
  })

  it('localizes a failed history request and retries the same series without exposing the server error', async () => {
    const path = '/macro?series=nfp&start=1&end=15'
    const { get } = show(path, <MacroHubPage />)
    get.mockRejectedValueOnce(new Error('Private upstream detail'))
    await screen.findByText('Release history unavailable')
    await chooseLanguage('de-DE')
    expect(screen.getByText('Verlauf nicht verfügbar')).toBeVisible()
    expect(screen.getByText(de['macro.requestError'])).toBeVisible()
    expect(screen.queryByText(/upstream detail/)).toBeNull()
    fireEvent.click(screen.getByRole('button', { name: 'Erneut versuchen' }))
    await screen.findByRole('region', { name: de['macro.pastReleases2'] })
    expect(get.mock.calls.map(([url]) => url)).toEqual([
      '/macro/current.json',
      manifest.seriesAssets.nfp,
      manifest.seriesAssets.nfp,
    ])
    expect(route()).toBe(path)
  })

  it('uses the same report, measure and history IDs for the localized CPI controls', async () => {
    const path = '/macro/cpi?breakdown=spending&metric=weight&history=all'
    show(path, <MacroSeriesPage catalystKey="cpi" />)
    const field = await screen.findByLabelText<HTMLSelectElement>('Historical measure')
    const selected = field.options[1].value
    fireEvent.change(field, { target: { value: selected } })
    const before = route()
    await chooseLanguage('de-DE')
    expect(screen.getByRole('button', { name: 'Ausgaben', pressed: true })).toBeVisible()
    expect(screen.getByRole('button', { name: 'Gewicht', pressed: true })).toBeVisible()
    expect(screen.getByLabelText('Historische Kennzahl')).toHaveValue(selected)
    expect(route()).toEqual(before)
    fireEvent.click(screen.getByRole('button', { name: 'Komponenten' }))
    expect(route()).toContain('breakdown=components&metric=weight&history=all')
    await chooseLanguage('en')
    expect(screen.getByRole('button', { name: 'Weight', pressed: true })).toBeVisible()
    expect(screen.getByRole('button', { name: 'Components', pressed: true })).toBeVisible()
  })

  it('keeps the active projection filter, hash and keyboard cursor when switching in either direction', async () => {
    const path = '/macro/fomc?meeting=sep&breakdown=dots&history=all#decision'
    const { get } = show(path, <MacroSeriesPage catalystKey="fomc" />)
    const plot = await screen.findByRole('slider', { name: 'Release timeline' })
    fireEvent.keyDown(plot, { key: 'ArrowLeft' })
    const selected = plot.getAttribute('aria-valuenow')
    const replay = link(/Replay .* FOMC/)
    const count = get.mock.calls.length
    await chooseLanguage('de-DE')
    expect(screen.getByRole('slider', { name: 'Zeitachse der Veröffentlichungen' })).toBe(plot)
    expect(plot).toHaveAttribute('aria-valuenow', selected)
    expect(plot.getAttribute('aria-valuetext')).toMatch(/Istwert [34],\d{2}/)
    expect(link(/Rückblick .* FOMC/)).toBe(replay)
    expect(screen.getByLabelText('Sitzungstyp')).toHaveValue('sep')
    expect(screen.getByRole('button', { name: 'Zinsprojektionen' })).toHaveAttribute('aria-pressed', 'true')
    expect(route()).toBe(path)
    await chooseLanguage('en')
    expect(plot).toHaveAttribute('aria-valuenow', selected)
    expect(route()).toBe(path)
    expect(get).toHaveBeenCalledTimes(count)
  })

  it('keeps a published ordered pair and its sources intact while swapping the displayed columns', async () => {
    const a = 'ecb-2026-09-10'
    const b = 'ecb-2026-12-17'
    show(`/macro/ecb?a=${a}&b=${b}`, <MacroSeriesPage catalystKey="ecb" />)
    const summary = await screen.findByRole('region', { name: 'AI comparison' })
    const original = summary.querySelector('[lang="en"]')?.textContent
    expect(original).toMatch(/projected growth/i)
    const sources = () =>
      within(summary)
        .getAllByRole('link', { hidden: true })
        .map(node => node.getAttribute('href'))
    const before = sources()
    await chooseLanguage('de-DE')
    expect(screen.getByRole('region', { name: 'KI-Vergleich' })).toHaveTextContent('+25 Bp.')
    expect(summary).toHaveTextContent('Original auf Englisch')
    expect(sources()).toEqual(before)
    fireEvent.click(screen.getByRole('button', { name: 'Daten tauschen' }))
    expect(screen.getByLabelText('Erste Veröffentlichung')).toHaveValue(b)
    expect(screen.getByRole('region', { name: 'KI-Vergleich' })).toHaveTextContent('−25 Bp.')
    expect(summary.querySelector('[lang="en"][dir="ltr"]')?.textContent).toBe(original)
    expect(route()).toContain(`a=${b}&b=${a}`)
  })

  it('leaves scanner thresholds and replay parameters canonical while rendering localized bar labels', async () => {
    const path = '/macro/risk-scanner?series=nfp&side=short&start=1&end=15&limit=0.15'
    show(path, <MacroHubPage view="risk" />)
    const bars = await screen.findByRole('region', { name: 'Adverse moves by release' })
    const before = within(bars)
      .getAllByRole('link')
      .map(a => a.getAttribute('href'))
    expect(before.some(value => value?.includes('replay=nfp-2026-12-04'))).toBe(true)
    await chooseLanguage('de-DE')
    expect(route()).toBe(path)
    const limit = screen.getByLabelText('Schwelle für ungünstige Bewegungen')
    expect(limit).toHaveValue('0.15')
    expect(limit).toHaveDisplayValue(/0,15\s%/)
    expect(
      within(bars)
        .getAllByRole('link')
        .map(a => a.getAttribute('href')),
    ).toEqual(before)
    fireEvent.change(limit, { target: { value: '0.25' } })
    expect(route()).toContain('limit=0.25')
    expect(within(bars).getByRole('link', { name: /4\. Dez\. 2026.*erneut abspielen/ })).toHaveAttribute(
      'href',
      expect.stringContaining('limit=0.25&scan=1&replay=nfp-2026-12-04&from=1&until=15&replayBase=start'),
    )
  })

  it('retains the inspected minute on the same event chart while its labels change', async () => {
    const slug = 'cpi-2026-12-10'
    show('/macro/' + slug, <MacroEventPage slug={slug} />)
    const chart = await screen.findByRole('img', { name: /release-relative PLXY return chart/ })
    fireEvent.keyDown(chart, { key: 'ArrowLeft' })
    const readout = screen.getByText(/^PLXY \d+\.\d{4}$/).closest('[role="status"]')
    expect(readout).toHaveTextContent(/UTC.*\+60m/)
    await chooseLanguage('de-DE')
    expect(chart).toBeInTheDocument()
    expect(chart).not.toHaveAccessibleName(/release-relative PLXY/)
    expect(readout).toHaveTextContent(/UTC.*\+60 Min\..*PLXY \d+,\d{4}/)
    expect(route()).toBe('/macro/' + slug)
  })

  it('keeps the live window while retrying an outage and updates the delayed-price and export notices', async () => {
    // Replay a published window at +15 minutes as delayed candles catch up.
    const slug = 'nfp-2026-12-04'
    const path = '/macro/' + slug
    const asOf = '2026-12-04T13:45:10Z'
    const entry = manifest.events.find(row => row.slug === slug)!
    const snapshot = JSON.parse(load(entry.assetPath)) as MacroEventSnapshot
    const prices = snapshot.archivedWindow!
    let minutes = 0
    const { get, client } = show(path, <MacroEventPage slug={slug} />, {
      asOf,
      edit: data => {
        data.event.liveEnabled = true
        data.archivedWindow = null
        data.archivedMetrics = null
      },
      getWindow() {
        if (!minutes) return new Response('unavailable', { status: 503 })
        const finalizedMinutes = prices.candles.filter(c => c.offsetMinutes <= minutes)
        const finalizedThrough = finalizedMinutes.at(-1)!.timestamp + 60
        const data: MacroLiveWindowPayload = {
          slug,
          asOf,
          publicationId: manifest.publicationId,
          effectiveAt: prices.effectiveAt,
          seriesId: prices.seriesId,
          configurationHash: prices.configurationHash,
          displayPriceCap: prices.displayPriceCap,
          datasetGeneration: prices.datasetGeneration,
          coverageStart: prices.coverageStart,
          coverageEnd: finalizedThrough,
          sourceType: prices.sourceType,
          archived: false,
          finalizedThrough,
          finalizedMinutes,
          currentMinute: null,
          missingOffsets: [],
        }
        return Response.json({ data })
      },
    })
    await screen.findByRole('button', { name: 'Refresh prices' })
    await chooseLanguage('de-DE')
    expect(screen.getByText(de['macro.livePriceStreamTemporarilyUnavailableThe'])).toBeVisible()
    minutes = 11
    fireEvent.click(screen.getByRole('button', { name: 'Kurse aktualisieren' }))
    const notice = await screen.findByText('Kurs verzögert.')
    expect(notice.parentElement).toHaveTextContent(/13:40:00 UTC/)
    fireEvent.click(screen.getByRole('button', { name: 'Karte teilen' }))
    const dialog = await screen.findByRole('dialog')
    expect(within(dialog).getByText(de['macro.export.stale'])).toBeVisible()
    expect(within(dialog).queryByRole('img')).toBeNull()
    fireEvent.click(within(dialog).getByRole('button', { name: 'Schließen' }))
    await chooseLanguage('en')
    expect(screen.getByText('Price delayed.')).toBeVisible()
    minutes = 15
    await act(async () => {
      await client.refetchQueries({ queryKey: ['insights', 'macro', 'window', slug] })
    })
    const latest = await screen.findByText('Latest close · 13:45 UTC')
    expect(latest.parentElement).toHaveTextContent('−0.368%')
    expect(screen.queryByText('Price delayed.')).toBeNull()
    const requests = get.mock.calls.filter(([url]) => url.endsWith('/window')).map(([url]) => url)
    expect(requests.length).toBeGreaterThanOrEqual(3)
    expect([...new Set(requests)]).toEqual(['/api/insights/v1/macro/events/' + slug + '/window'])
    expect(route()).toBe(path)
  })

  it('retains the BoJ replay window and preserves original source and correction prose', async () => {
    const slug = 'boj-2026-12-18'
    const path = '/macro/' + slug + '?window=tokyo'
    show(path, <MacroEventPage slug={slug} />, {
      edit: snapshot => {
        snapshot.event.values.corrections.push({
          revision: 3,
          correctedAt: '2026-12-19T13:30:00Z',
          summary: 'Updated publication',
          reason: 'Corrected timestamp',
        })
      },
    })
    await screen.findByRole('button', { name: 'Tokyo session', pressed: true })
    await chooseLanguage('de-DE')
    expect(screen.getByRole('button', { name: 'Sitzung in Tokio' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByText('Updated publication — Corrected timestamp')).toHaveAttribute('lang', 'en')
    expect(route()).toBe(path)
    fireEvent.click(screen.getByRole('button', { name: 'Pressekonferenz' }))
    expect(route()).toBe('/macro/' + slug + '?window=press_conference')
    await chooseLanguage('en')
    expect(screen.getByRole('button', { name: 'Press conference', pressed: true })).toBeInTheDocument()
    expect(route()).toBe('/macro/' + slug + '?window=press_conference')
  })

  it('keeps day-only schedules free of a fabricated decision time', async () => {
    show('/macro/boj-2027-01-22', <MacroEventPage slug="boj-2027-01-22" />)
    await screen.findByText('Tokyo session (11:30–13:30 JST)')
    await chooseLanguage('de-DE')
    expect(screen.getByText('Sitzung in Tokio (11:30–13:30 JST)')).toBeVisible()
    expect(screen.getByText(/02:30–04:30 UTC/)).toBeVisible()
    expect(screen.queryByText(/00:00 UTC/)).toBeNull()
  })

  it('localizes methodology examples while keeping the formulas and links unchanged', async () => {
    const { get } = show('/macro/methodology', <MacroMethodologyPage />)
    const formulas = () => Array.from(document.querySelectorAll('code')).map(n => n.textContent)
    const links = () => screen.getAllByRole('link').map(n => n.getAttribute('href'))
    const before = links()
    expect(formulas()).toEqual(expect.arrayContaining(['+0.3%', '−0.1%', '4.25%', '0.05%']))
    await chooseLanguage('de-DE')
    expect(formulas()).toEqual(expect.arrayContaining(['+0,3\u00a0%', '−0,1\u00a0%', '4,25\u00a0%', '0,05\u00a0%']))
    expect(screen.getByRole('heading', { level: 1 })).toHaveTextContent(
      'Wie wir die PLXY-Reaktion auf Makrodaten messen',
    )
    expect(formulas()).toContain('100 × (D(B) / D(A) − 1)')
    expect(links()).toEqual(before)
    expect(get).not.toHaveBeenCalled()
  })
})
