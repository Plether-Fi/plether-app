import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes, useParams } from 'react-router-dom'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { trackInteraction } from '../../analytics/client'
import { installInteractions } from '../../analytics/interactions'
import { MacroHubPage } from '../../pages/MacroHubPage'
import { MacroEventPage } from '../../pages/MacroEventPage'
import type { MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot } from '../types'

vi.mock('../../analytics/client', () => ({ trackInteraction: vi.fn() }))
vi.mock('../../hooks/useProtocolContext', () => ({
  useProtocolContext: () => ({ chainId: 42161 }),
}))

// Use the checked-in assets and freeze the comparison set as future prints arrive.
const load = (path: string) => readFileSync(join('public', path), 'utf8')
const manifest = JSON.parse(load('/macro/current.json')) as MacroManifest
const cutoff = Date.parse('2026-12-27T00:00:00Z')

function EventRoute() {
  const { slug = '' } = useParams()
  return <MacroEventPage slug={slug} />
}

function renderDesk(url: string, unavailable?: string, alter?: (snapshot: MacroEventSnapshot) => void) {
  const mock = vi.fn(async (path: string) => {
    if (path === unavailable) return new Response(null, { status: 503 })
    if (path === '/macro/current.json') {
      return new Response(JSON.stringify(manifest), { headers: { Date: new Date(cutoff).toUTCString() } })
    }
    if (!path.startsWith('/macro/assets/')) throw new Error('Unexpected request ' + path)
    if (Object.values(manifest.seriesAssets).includes(path)) {
      const series = JSON.parse(load(path)) as MacroSeriesSnapshot
      series.releases = series.releases.filter(row => row.effectiveAt &&
        Date.parse(row.effectiveAt) >= Date.parse('2026-04-01') && Date.parse(row.effectiveAt) < cutoff)
      return new Response(JSON.stringify(series))
    }
    if (!alter) return new Response(load(path))
    const snapshot = JSON.parse(load(path)) as MacroEventSnapshot
    alter(snapshot)
    return new Response(JSON.stringify(snapshot))
  })
  vi.stubGlobal('fetch', mock)
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  render(
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={[url]}>
        <Routes>
          <Route path="/macro" element={<MacroHubPage />} />
          <Route path="/macro/risk-scanner" element={<MacroHubPage view="risk" />} />
          <Route path="/macro/:slug" element={<EventRoute />} />
        </Routes>
      </MemoryRouter>
    </QueryClientProvider>,
  )
  return mock
}

afterEach(() => vi.unstubAllGlobals())

describe('Macro workspace with published PLXY data', () => {
  it.each(['/macro', '/macro/risk-scanner'])('keeps Methodology with the publication details on %s', async path => {
    renderDesk(path)
    const link = await screen.findByRole('link', { name: 'Methodology & formulas' })
    expect(link).toHaveAttribute('href', '/macro/methodology')
    expect(link.closest('footer')).toBeInTheDocument()
  })

  it.each(manifest.catalysts)('expands the published $key brief in Events and its playbook', async ({ key, eventBrief }) => {
    const name = 'About ' + (key === 'boj' ? 'BoJ' : key.toUpperCase())
    const checkBrief = async () => {
      const toggle = await screen.findByRole('button', { name, expanded: false })
      const header = screen.getByRole('heading', { level: 1 }).closest('header')
      expect(header).toContainElement(toggle)
      fireEvent.click(toggle)
      expect(toggle).toHaveAttribute('aria-expanded', 'true')
      const panel = document.getElementById(toggle.getAttribute('aria-controls')!)
      expect(header).toContainElement(panel)
      expect(panel).toBeVisible()
      expect(panel).toContainElement(screen.getByText(eventBrief!.whatItMeasures, { exact: false }))
      expect(panel).toHaveTextContent(eventBrief!.whyItMovesUsd)
      expect(panel).toHaveTextContent(eventBrief!.whipsawDrivers)
      fireEvent.click(toggle)
      expect(toggle).toHaveAttribute('aria-expanded', 'false')
      expect(panel).not.toBeVisible()
    }

    renderDesk('/macro?series=' + key)
    await checkBrief()
    expect(screen.getByText('Data coverage')).toBeVisible()
    fireEvent.click(screen.getByRole('link', { name: /Event playbook/ }))
    expect(await screen.findByText('Data and sources')).toBeVisible()
    await checkBrief()
  })

  it('opens Events on all releases from the pre-release close through +15m', async () => {
    renderDesk('/macro')
    expect(await screen.findByRole('button', { name: 'All 9 releases', pressed: true })).toBeVisible()
    expect(screen.getByLabelText('Start minute')).toHaveValue('0')
    expect(screen.getByRole('img', { name: /pre-release close through \+15m for 9 releases/ })).toBeVisible()
    expect(screen.getByRole('button', { name: 'Share card' })).toHaveClass('primary-action')
  })

  it('orders the tooltip by signed performance at the cursor while keeping release colors stable', async () => {
    renderDesk('/macro?series=nfp&group=all')
    const graph = await screen.findByRole('img', { name: /PLXY percentage change/ })
    expect(graph.querySelector('linearGradient')).toBeNull()
    const width = Number(graph.getAttribute('viewBox')?.split(' ')[2])
    vi.spyOn(graph, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, width, 240))
    const hover = (minute: number) => {
      const clientX = 55 + (width - 55 - 60) * (minute + 2) / 17
      fireEvent.pointerMove(graph, { clientX, pointerType: 'mouse' })
      return [...document.querySelectorAll('.md-tooltip > div')].map(row => ({
        date: row.firstElementChild?.textContent,
        color: row.querySelector('i')?.style.backgroundColor,
        value: row.lastElementChild?.textContent,
      }))
    }
    const pre = hover(0)
    expect(pre[0].date).toBe('4 Dec')
    const first = hover(1)
    expect(first.map(item => item.date)).toEqual([
      '4 Sept', '6 Nov', '5 Jun', '3 Apr', '8 May', '2 Oct', '4 Dec', '2 Jul', '7 Aug',
    ])
    expect(first[0].value).toBe('+0.342%')
    expect(first[8].value).toBe('−0.316%')
    const later = hover(15)
    expect(later[1].date).toBe('5 Jun')
    expect(later[8].date).toBe('2 Jul')
    for (const item of first) {
      expect(item.color).toBeTruthy()
      expect(later.find(row => row.date === item.date)?.color).toBe(item.color)
    }
    // Inspecting a path with a finger must not also move the window start.
    const pointer = { clientX: 55 + (width - 55 - 60) * 10 / 17, pointerType: 'touch' }
    fireEvent.pointerDown(graph, { ...pointer, clientX: 160 })
    fireEvent.pointerMove(graph, pointer)
    expect(document.querySelector('.md-tooltip')).toBeInTheDocument()
    fireEvent.pointerUp(graph, pointer)
    fireEvent.click(graph, pointer)
    expect(document.querySelector('.md-tooltip')).toBeNull()
    expect(screen.getByLabelText('Start minute')).toHaveValue('0')
    fireEvent.pointerDown(graph, pointer)
    fireEvent.pointerUp(graph, pointer)
    fireEvent.click(graph, pointer)
    expect(screen.getByLabelText('Start minute')).toHaveValue('8')
  })

  it('switches forecast groups and rebases without changing the table or losing the selected minute', async () => {
    const mock = renderDesk('/macro?series=nfp&group=negative&start=5')
    const paths = await screen.findByRole('img', { name: /pre-release close through \+15m for 4 releases/ })
    expect(paths).toBeInTheDocument()
    expect(screen.getByText('Pre-release', { selector: 'button' })).toHaveAttribute('aria-pressed', 'true')
    const history = screen.getByRole('region', { name: 'Past releases' })
    expect(history).toHaveTextContent('Small sample')
    expect(history).toHaveTextContent('+0.024%')
    expect(within(history).getAllByRole('button')[0]).toHaveAccessibleName(
      'Replay 4 Dec 2026 NFP Forecast +90k Actual −6k Pre to +15m −0.368% +5m → +15m +0.024%',
    )
    expect(screen.getByRole('button', { name: 'Below forecast 4 releases' })).toHaveAttribute('aria-pressed', 'true')
    fireEvent.change(screen.getByRole('combobox', { name: 'Start minute' }), { target: { value: '6' } })
    fireEvent.click(within(screen.getByRole('group', { name: 'Chart baseline' })).getByText('+6m'))
    expect(paths).toHaveAccessibleName(/since \+6m through \+15m/)
    expect(history).toHaveTextContent('+6m → +15m')
    fireEvent.click(screen.getByRole('button', { name: 'All 9 releases' }))
    expect(paths).toHaveAccessibleName(/for 9 releases/)
    expect(screen.getByText(/Median size/)).toBeInTheDocument()
    expect(mock).toHaveBeenCalledTimes(2)
  })

  it('ranks timed events, changes side and retains the exact custom scan through a replay', async ({ onTestFinished }) => {
    vi.mocked(trackInteraction).mockClear()
    onTestFinished(installInteractions())
    const mock = renderDesk('/macro/risk-scanner')
    const list = await screen.findByRole('group', { name: /Events ranked/ })
    const ranked = () => within(list).getAllByRole('button')
    expect(ranked()).toHaveLength(7)
    expect(within(list).getByRole('button', { name: /PCE \+ GDP/ })).toHaveTextContent(/\/ 10/)
    expect(ranked()[0]).toHaveTextContent(/US Payrolls.*4 \/ 9/)
    expect(mock).toHaveBeenCalledWith(manifest.seriesAssets.boj, expect.anything())
    expect(within(list).getByRole('button', { name: /BoJ/ })).toHaveTextContent(/\/ 6/)
    const exposure = screen.getByRole('group', { name: 'USD exposure' })
    const indicator = exposure.querySelector('.insights-indicator')
    expect(exposure).toHaveAttribute('data-direction', 'long')
    expect(indicator).toHaveClass('bg-chart-blue/10', 'border-chart-blue/75')
    expect(screen.getByRole('heading', { level: 1 }).querySelector('span')).toHaveClass('text-chart-blue')
    fireEvent.click(screen.getByRole('button', { name: 'Short' }))
    expect(exposure).toHaveAttribute('data-direction', 'short')
    expect(exposure.querySelector('.insights-indicator')).toBe(indicator)
    expect(indicator).toHaveClass('bg-chart-violet/10', 'border-chart-violet/75')
    expect(screen.getByRole('heading', { level: 1 }).querySelector('span')).toHaveClass('text-chart-violet')
    expect(ranked()[0]).toHaveTextContent(/Fed decision.*3 \/ 6/)
    fireEvent.click(screen.getByRole('button', { name: '+60m' }))
    fireEvent.change(screen.getByLabelText('Start minute'), { target: { value: '5' } })
    fireEvent.change(screen.getByLabelText('Adverse move threshold'), { target: { value: '0.2' } })
    expect(vi.mocked(trackInteraction).mock.calls).toEqual([
      ['filter', 'risk_side'], ['filter', 'risk_window'], ['filter', 'risk_window'], ['filter', 'risk_threshold'],
    ])
    fireEvent.click(within(list).getByRole('button', { name: /Fed decision/ }))
    fireEvent.click(screen.getByRole('link', { name: 'See paths →' }))
    expect(await screen.findByRole('img', { name: /since \+5m through \+60m for 6 releases/ })).toBeInTheDocument()
    expect(screen.getByText(/Short USD · 0.20%/)).toHaveClass('text-chart-violet')
    expect(screen.getByText(/First threshold hit/)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: /^Replay 9 Dec 2026 FOMC/ }))
    expect(screen.getByRole('heading', { name: 'FOMC · 9 Dec 2026' })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('link', { name: /Back to risk scanner/ }))
    expect(await screen.findByLabelText('Adverse move threshold')).toHaveValue('0.2')
    expect(screen.getByLabelText('Start minute')).toHaveValue('5')
    expect(screen.getByRole('button', { name: 'Short' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByRole('button', { name: /Fed decision/ })).toHaveAttribute('aria-pressed', 'true')
    fireEvent.click(screen.getByRole('link', { name: /^Replay 16 Sept 2026/ }))
    expect(trackInteraction).toHaveBeenCalledWith('replay', 'macro_release')
    expect(trackInteraction).toHaveBeenLastCalledWith('replay', 'risk_release')
    expect(screen.getByRole('heading', { name: /FOMC · 16 Sept/ })).toBeInTheDocument()
    expect(screen.getByRole('img')).toHaveAccessibleName(/since \+5m through \+60m/)
  })

  it('keeps long and short fixed as the December Fed path reverses', async () => {
    renderDesk('/macro?series=fomc&replay=fomc-2026-12-09')
    const list = await screen.findByRole('region', { name: 'Replay checkpoints' })
    expect(screen.getByRole('button', { name: 'About FOMC', expanded: false })).toBeVisible()
    expect(await within(list).findByText('1.0658')).toBeInTheDocument()
    expect(within(list).getByText('Long USD')).toHaveClass('text-chart-blue')
    expect(within(list).getByText('Short USD')).toHaveClass('text-chart-violet')
    const first = within(list).getByRole('button', { name: /^\+15m/ })
    const later = within(list).getByRole('button', { name: /^\+60m/ })
    expect(first).toHaveTextContent(/\+0.423%.*−0.423%/)
    expect(later).toHaveTextContent(/−0.068%.*\+0.068%/)
    fireEvent.click(first)
    expect(screen.getByRole('img')).toHaveAccessibleName(/through \+15m/)
    fireEvent.click(later)
    expect(screen.getByRole('img')).toHaveAccessibleName(/through \+60m/)
    expect(screen.getByText('0.112% at +57m')).toBeInTheDocument()
    expect(screen.getByText('0.423% at +15m')).toBeInTheDocument()
  })

  it('splits the replay at the plotted zero and follows the selected baseline, cursor and endpoint', async () => {
    renderDesk('/macro?series=fomc&replay=fomc-2026-12-09&until=60')
    const chart = await screen.findByRole('img', { name: /through \+60m for 1 release/ })
    const stroke = chart.querySelector('linearGradient[id$="-stroke"]')!
    const stops = stroke.querySelectorAll('stop')
    expect(stops[1]).toHaveAttribute('stop-color', 'var(--color-positive-dark)')
    expect(stops[2]).toHaveAttribute('stop-color', 'var(--color-brand-orange)')
    const split = () => {
      expect(stops[1].getAttribute('offset')).toBe(stops[2].getAttribute('offset'))
      const top = Number(stroke.getAttribute('y1'))
      const bottom = Number(stroke.getAttribute('y2'))
      const threshold = top + Number(stops[1].getAttribute('offset')) * (bottom - top)
      const zero = chart.querySelector('line[stroke-dasharray="4 4"]')!
      expect(threshold).toBeCloseTo(Number(zero.getAttribute('y1')), 6)
      return threshold
    }
    const initial = split()
    expect(chart.querySelector('polyline')).toHaveAttribute('stroke', 'url(#' + stroke.id + ')')
    expect(within(chart).getByText('−0.068%').parentElement).toHaveAttribute('fill', 'var(--color-brand-orange)')
    fireEvent.keyDown(chart, { key: 'ArrowRight' })
    expect(chart.querySelector('g[pointer-events="none"] circle')).toHaveAttribute('fill', 'var(--color-positive-dark)')
    fireEvent.click(within(screen.getByRole('group', { name: 'Measure from' })).getByText('+5m'))
    fireEvent.click(within(screen.getByRole('group', { name: 'Chart baseline' })).getByText('+5m'))
    expect(chart).toHaveAccessibleName(/since \+5m through \+60m/)
    expect(split()).not.toBeCloseTo(initial)
  })

  it('flags missing scanner data and never ranks a failed series as zero risk', async () => {
    renderDesk('/macro/risk-scanner', manifest.seriesAssets.cpi)
    expect(await screen.findByRole('alert')).toHaveTextContent(/Unavailable series · CPI/)
    const list = await screen.findByRole('group', { name: /Events ranked/ })
    expect(within(list).getAllByRole('button')).toHaveLength(6)
    expect(within(list).queryByRole('button', { name: /US CPI/ })).toBeNull()
  })
})

describe('Event detail with published release snapshots', () => {
  it.each([
    ['nfp-2026-01-09', 'Payrolls rose by 50,000', 1],
    ['cpi-2026-11-10', 'Consumer prices rose 0.4%', 1],
    ['ppi-2026-12-15', 'from 0.3% to 0.1%', 2],
    ['pce-2026-12-23', 'Energy subtracted 0.19 percentage points', 3],
    ['gdp-2026-12-23', 'Private domestic demand was revised down', 4],
    ['fomc-2026-12-09', 'median rate projection for the end of 2027', 3],
    ['ecb-2026-12-17', 'from 2.5% to 3.1%', 3],
    ['boj-2026-10-30', 'FY2027 CPI forecast excluding fresh food', 3],
  ] as const)('attributes the %s summary to the dated release and relevant vintages', async (slug, phrase, links) => {
    renderDesk('/macro/' + slug)
    const lead = await screen.findByRole('region', { name: 'AI summary' })
    expect(lead).toHaveTextContent(phrase)
    const source = within(lead)
    fireEvent.click(source.getByText('Sources and method'))
    expect(source.getByText(/Generated by/)).toHaveTextContent(/UTC.*AI can make mistakes/)
    const citations = source.getAllByRole('link')
    expect(citations).toHaveLength(links)
    const record = JSON.parse(load(manifest.events.find(event => event.slug === slug)!.assetPath)) as MacroEventSnapshot
    expect(citations[0]).toHaveAttribute('href', record.event.values.report!.sourceUrl)
    expect(citations.every(link => link.getAttribute('href')?.startsWith('https://'))).toBe(true)
  })

  it.each([
    ['nfp-2026-08-07', 'Private employers added 30,000 jobs'],
    ['cpi-2026-12-10', 'energy subtracted 0.347 pp'],
    ['ppi-2026-12-15', 'Gasoline fell 15.6%'],
  ])('retains the original %s lead on legacy publications', async (slug, text) => {
    renderDesk('/macro/' + slug, undefined, snapshot => { delete snapshot.aiSummary })
    const panel = await screen.findByRole('region', { name: 'Inside the release' })
    expect(panel).toHaveTextContent(text)
    expect(within(panel).queryByText('AI summary')).toBeNull()
  })

  it('falls back to the original decision text when the provenance points at another revision', async () => {
    renderDesk('/macro/boj-2026-12-18', undefined, snapshot => { snapshot.aiSummary!.sources[0].revision += 1 })
    const panel = await screen.findByRole('region', { name: 'Inside the decision' })
    expect(panel).toHaveTextContent('Two members preferred to wait')
    expect(within(panel).queryByText('AI summary')).toBeNull()
  })

  it('distinguishes June rate dissent, absence, bond dissent and the three BoJ price windows', async () => {
    renderDesk('/macro/boj-2026-06-16')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByText('Effective 17 Jun 2026')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'View votes' }))
    expect(report.getByText('Asada Toichiro', { selector: 'b' }).closest('p')).toHaveTextContent('preferred 0.75%')
    expect(report.getByText(/Ueda Kazuo/, { selector: 'p' })).toHaveTextContent('Absent')
    expect(report.getByText(/Tamura wanted/)).toHaveTextContent('separate vote')
    const member = report.getByLabelText('Board member')
    fireEvent.change(member, { target: { value: 'Tamura Naoki' } })
    expect(report.getByText('Tamura Naoki · For')).toBeVisible()
    expect(report.getByText(/Tamura wanted/)).toHaveTextContent(/Government bond purchases.*· Against/)
    fireEvent.change(member, { target: { value: 'Asada Toichiro' } })
    expect(report.getByText('Asada Toichiro · Against · 0.75%')).toBeVisible()
    expect(report.getByText(/Tamura wanted/)).toHaveTextContent(/Government bond purchases.*· For/)
    fireEvent.change(member, { target: { value: 'Ueda Kazuo' } })
    expect(report.queryByText(/Tamura wanted/)).toBeNull()
    fireEvent.click(report.getByRole('button', { name: 'Rates' }))
    const purchases = within(report.getByRole('table', { name: /Planned monthly/ }))
    expect(purchases.getByRole('cell', { name: /2,700/ })).toHaveTextContent('−200')
    fireEvent.click(report.getByRole('button', { name: 'Records' }))
    expect(report.getByText('12:19 JST · 03:19 UTC')).toBeVisible()
    expect(report.getByText(/Deputy Governor Uchida/)).toHaveTextContent('15:30 JST')
    expect(report.getByRole('link', { name: /Minutes · 5 Aug 2026/ })).toHaveAttribute('href',
      'https://www.boj.or.jp/en/mopo/mpmsche_minu/minu_2026/g260616.pdf')
    const windows = within(screen.getByRole('group', { name: 'Session window' }))
    fireEvent.click(windows.getByRole('button', { name: 'Tokyo session' }))
    expect(screen.getByText(/Absolute PLXY · UTC. Decision at 03:19 UTC/)).toBeVisible()
    expect(document.querySelector('[data-marker-kind="statement"]')).toHaveTextContent('Decision')
    expect(screen.getByLabelText('Session replays')).toHaveTextContent('02:30–04:30 UTC')
    expect(screen.queryByLabelText('PLXY checkpoints')).toBeNull()
    fireEvent.click(windows.getByRole('button', { name: 'Press conference' }))
    expect(screen.getByLabelText('PLXY checkpoints')).toHaveTextContent('−0.090%')
    expect(screen.getByText(/Conference began at 06:30 UTC/)).toBeVisible()
    expect(document.querySelector('[data-marker-kind="press_conference"]')).toHaveTextContent('Conference')
    expect(screen.getByLabelText('Session replays')).toHaveTextContent('06:30 UTC')
    fireEvent.click(windows.getByRole('button', { name: 'Decision' }))
    expect(screen.getByLabelText('PLXY checkpoints')).toHaveTextContent('+0.059%')
  })

  it('compares the April BoJ statement against March and forecasts against January, including actuals', async () => {
    renderDesk('/macro/boj-2026-04-28?breakdown=statement')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    fireEvent.click(report.getByRole('button', { name: 'Changes only' }))
    expect(report.queryByText('Other measures')).toBeNull()
    expect(report.getByRole('link', { name: /Compare previous/ })).toHaveAttribute('href',
      '/macro/boj?a=boj-2026-03-19&b=boj-2026-04-28&breakdown=statement&changes=only#decision')
    fireEvent.click(report.getByRole('button', { name: 'Projections' }))
    expect(report.getByRole('link', { name: /Compare previous Outlook/ }).getAttribute('href')).toContain('a=boj-2026-01-23')
    const chart = report.getByRole('slider')
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringMatching(/FY2026.*1.9%.*2.8%/))
    expect(report.getByRole('row', { name: /^Real GDP/ })).toHaveTextContent('−0.5 pp')
    fireEvent.keyDown(chart, { key: 'Home' })
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringContaining('2.7% actual'))
    fireEvent.keyDown(chart, { key: 'End' })
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringMatching(/FY2028.*—.*2.0%/))
    fireEvent.keyDown(chart, { key: 'Escape' })
    expect(chart).toHaveAttribute('aria-valuenow', '1')
    fireEvent.change(report.getByLabelText('Projection year'), { target: { value: '2025' } })
    expect(report.getByRole('row', { name: /and energy/ })).toHaveTextContent('3.0% actual')
    expect(report.getByRole('row', { name: /and energy/ })).not.toHaveTextContent('pp')
  })

  it('keeps scheduled BoJ meetings day-only and links to the last published Outlook', async () => {
    renderDesk('/macro/boj-2027-01-22')
    expect(await screen.findByText(/New Outlook expected/)).toBeVisible()
    expect(screen.getByRole('link', { name: /Last Outlook/ })).toHaveAttribute('href', '/macro/boj-2026-10-30?breakdown=projections')
    expect(screen.getByText(/exact decision minute is unconfirmed/)).toBeVisible()
    expect(screen.queryByRole('timer')).toBeNull()
  })

  it('compares ECB rates and the preceding statement, keeping the later account separate', async () => {
    renderDesk('/macro/ecb-2026-10-29')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    const open = (name: string) => { fireEvent.click(report.getByRole('button', { name })) }
    expect(report.getByText('In effect since 16 Sept 2026')).toBeVisible()
    expect(report.getByText(/Last projections · 10 Sept 2026/, { selector: 'h3' })).toBeVisible()
    open('Show breakdown')
    const current = report.getByRole('row', { name: /29 Oct 2026/ })
    expect(current).toHaveTextContent(/2.50%Hold.*2.65%Hold.*2.90%Hold/)
    open('Statement')
    expect(report.getByText(/4 of 7 topics changed/)).toBeVisible()
    open('Changes only')
    expect(report.queryByText('APP and PEPP')).toBeNull()
    expect(report.getByRole('link', { name: /Compare previous/ })).toHaveAttribute('href',
      '/macro/ecb?a=ecb-2026-09-10&b=ecb-2026-10-29&breakdown=statement&changes=only#decision')
    open('Projections')
    expect(report.getByText(/No new projections on 29 Oct/)).toBeVisible()
    expect(report.getByRole('link', { name: /Last projections/ })).toHaveAttribute('href', '/macro/ecb-2026-09-10?breakdown=projections')
    expect(report.queryByRole('slider')).toBeNull()
    open('Briefing')
    expect(report.getByRole('row', { name: /New loans/ })).toHaveTextContent(/Aug 2026.*3.8%.*3.6%/)
    expect(report.getByRole('row', { name: /Growth y\/y/ })).toHaveTextContent(/Sep 2026.*4.2%.*3.0%/)
    expect(report.getByText(/Council support · unanimous/)).toBeVisible()
    expect(report.getByText(/Meeting account · 26 Nov/)).toBeVisible()
    expect(screen.getByText(/45 minutes before the decision/)).toBeVisible()
    expect(document.querySelector('[data-marker-kind="overlap"]')).toBeNull()
  })

  it('compares ECB projections against the previous edition, including new years and December scenario gaps', async () => {
    renderDesk('/macro/ecb-2026-12-17')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByText('Effective 23 Dec 2026')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'View projections' }))
    expect(report.getByRole('link', { name: /Compare previous projections/ })).toHaveAttribute('href',
      '/macro/ecb?a=ecb-2026-09-10&b=ecb-2026-12-17&breakdown=projections#decision')
    const chart = report.getByRole('slider')
    expect(chart).toHaveAccessibleName('HICP inflation by projection year')
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringMatching(/2027.*2.5%.*3.1%/))
    expect(report.getByRole('row', { name: /^HICP inflation/ })).toHaveTextContent('+0.6 pp')
    expect(report.getByRole('row', { name: /^USD per EUR/ })).toHaveTextContent('−$0.06')
    fireEvent.keyDown(chart, { key: 'End' })
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringMatching(/2029.*—.*2.0%/))
    fireEvent.keyDown(chart, { key: 'Home' })
    expect(chart).toHaveAttribute('aria-valuenow', '0')
    fireEvent.keyDown(chart, { key: 'Escape' })
    expect(chart).toHaveAttribute('aria-valuenow', '1')
    fireEvent.change(report.getByLabelText('Projection measure'), { target: { value: 'energy' } })
    expect(chart.querySelector('[data-value="-3"]')).toBeTruthy()
    fireEvent.click(report.getByRole('button', { name: 'Scenarios' }))
    const table = report.getByRole('table', { name: /2027 scenarios published 17 Dec/ })
    expect(within(table).getByRole('row', { name: /Severe/ })).toHaveTextContent(/5.5%.*3.5%.*0.5%/)
    fireEvent.change(report.getByLabelText('Projection year'), { target: { value: '2026' } })
    expect(report.getByText(/No alternative scenarios for 2026/)).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Briefing' }))
    expect(report.getByText(/No level of support specified/)).toBeVisible()
    expect(report.getByText(/No account in this snapshot/)).toBeVisible()
  })

  it('uses the 2025 baseline without inventing unpublished March values or a PLXY window', async () => {
    renderDesk('/macro/ecb-2026-03-19?breakdown=projections')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByRole('columnheader', { name: '18 Dec 2025' })).toBeVisible()
    expect(report.getByRole('row', { name: /^Services/ })).toHaveTextContent('—')
    expect(report.queryByRole('link', { name: /Compare previous projections/ })).toBeNull()
    expect(screen.queryByLabelText('PLXY checkpoints')).toBeNull()
    fireEvent.click(report.getByRole('button', { name: 'Scenarios' }))
    expect(report.queryByRole('row', { name: /Milder/ })).toBeNull()
  })

  it('places US PPI between the announcement and the ECB press conference', async () => {
    renderDesk('/macro/ecb-2026-09-10')
    expect(await screen.findByText(/15 minutes after the decision/)).toBeVisible()
    expect(screen.getByRole('link', { name: /US PPI report/ })).toHaveAttribute('href', '/macro/ppi-2026-09-10')
    expect(document.querySelector('[data-marker-kind="overlap"]')).toHaveAttribute('data-marker-offset', '15')
    expect(document.querySelector('[data-marker-kind="press_conference"]')).toHaveAttribute('data-marker-offset', '30')
  })

  it('previews the next ECB projection meeting with only the latest available forecasts', async () => {
    renderDesk('/macro/ecb-2027-03-18?breakdown=projections')
    expect(await screen.findByText(/New staff projections expected/)).toBeVisible()
    expect(screen.getByRole('link', { name: /Last projections/ })).toHaveAttribute('href', '/macro/ecb-2026-12-17?breakdown=projections')
    expect(screen.queryByRole('region', { name: 'Inside the decision' })).toBeNull()
  })

  it('shows the held range, separates wording dissents and compares only changed statement topics', async () => {
    renderDesk('/macro/fomc-2026-04-29')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByText('8–4')).toBeVisible()
    expect(report.getByText('3 opposed guidance')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Show breakdown' }))
    expect(report.getByRole('row', { name: /Interest on reserves/ })).toHaveTextContent('3.65%')
    expect(report.getByRole('link', { name: /Implementation note/ })).toHaveAttribute('href',
      'https://www.federalreserve.gov/newsevents/pressreleases/monetary20260429a1.htm')
    fireEvent.click(report.getByRole('button', { name: 'Votes' }))
    expect(report.getByRole('row', { name: /Miran/ })).toHaveTextContent('−25 bp')
    expect(report.getByRole('row', { name: /Kashkari/ })).toHaveTextContent('Hold · Opposed guidance')
    expect(report.getByRole('link', { name: /Later minutes · 20 May/ })).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Statement' }))
    expect(report.getByText('Policy guidance')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Changes only' }))
    expect(report.queryByText('Policy guidance')).toBeNull()
    expect(report.getByText('Inflation')).toBeVisible()
    expect(report.getByRole('link', { name: /18 Mar 2026/ })).toHaveAttribute('href',
      'https://www.federalreserve.gov/newsevents/pressreleases/monetary20260318a.htm')
    expect(report.getByRole('link', { name: /Compare previous/ })).toHaveAttribute('href',
      '/macro/fomc?a=fomc-2026-03-18&b=fomc-2026-04-29&breakdown=statement&changes=only#compare')
    fireEvent.click(report.getByRole('button', { name: 'Dot plot' }))
    expect(report.getByText(/No new projections on 29 Apr/)).toBeVisible()
    expect(report.getByRole('link', { name: /Last projections/ })).toHaveAttribute('href', '/macro/fomc-2026-03-18?breakdown=dots')
    expect(report.queryByRole('slider')).toBeNull()
  })

  it('compares precise dots with the previous SEP and keeps Q&A and later voters separate', async () => {
    renderDesk('/macro/fomc-2026-12-09')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    fireEvent.click(report.getByRole('button', { name: 'View dot plot' }))
    const plot = report.getByRole('slider', { name: '2027 rate projections' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('4.625%, 16 Sept 2026 · 0 of 18, 9 Dec 2026 · 9 of 18'))
    expect(plot.querySelectorAll('circle')).toHaveLength(36)
    fireEvent.keyDown(plot, { key: 'Home' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('3.125%'))
    fireEvent.keyDown(plot, { key: 'End' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('4.875%'))
    fireEvent.keyDown(plot, { key: 'Escape' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('4.625%'))
    expect(report.getByText('+0.5 pp')).toBeVisible()
    fireEvent.change(report.getByLabelText('Projection horizon'), { target: { value: '2028' } })
    expect(report.getByRole('slider')).toHaveAttribute('aria-label', '2028 rate projections')
    expect(report.getByRole('link', { name: /Compare previous SEP/ })).toHaveAttribute('href',
      '/macro/fomc?a=fomc-2026-09-16&b=fomc-2026-12-09&breakdown=dots&year=2028#compare')
    fireEvent.click(report.getByRole('button', { name: 'Projections' }))
    fireEvent.change(report.getByLabelText('Projection distribution'), { target: { value: 'core' } })
    expect(report.getByRole('table', { name: /Core PCE inflation/ })).toBeVisible()
    fireEvent.change(report.getByLabelText('Projection horizon'), { target: { value: 'longer' } })
    expect(report.queryByRole('option', { name: 'Core PCE inflation' })).toBeNull()
    expect(report.getByText(/does not publish longer-run/)).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Decision' }))
    expect(report.getByRole('link', { name: /Preliminary transcript/ })).toHaveAttribute('href', expect.stringContaining('20261209.pdf#page='))
    fireEvent.click(report.getByRole('button', { name: 'Votes' }))
    expect(report.getByText(/No minutes in this snapshot/)).toBeVisible()
    expect(report.queryByRole('table')).toBeNull()
  })

  it('plots every year of one release at exact rates and resets inspection across SEP editions', async () => {
    renderDesk('/macro/fomc-2026-12-09?breakdown=dots&plot=path')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    const plot = report.getByRole('slider', { name: 'Rate path · 9 Dec 2026' })
    expect(plot.querySelectorAll('circle')).toHaveLength(88)
    const dots = plot.querySelectorAll('[data-year="2026"] [data-level="4125"] circle')
    expect(dots).toHaveLength(18)
    expect(new Set([...dots].map(dot => dot.getAttribute('cx'))).size).toBe(18)
    expect(new Set([...dots].map(dot => dot.getAttribute('cy'))).size).toBe(1)
    fireEvent.keyDown(plot, { key: 'Home' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('18 at 4.125%'))
    fireEvent.keyDown(plot, { key: 'End' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('Longer run'))
    fireEvent.change(report.getByLabelText('Projection release'), { target: { value: '2026-09-16' } })
    expect(report.getByRole('slider', { name: /16 Sept/ })).toHaveAttribute('aria-valuetext', expect.stringContaining('2027 · Median 4.1%'))
    expect(report.queryByText(/ pp$/)).toBeNull()
    fireEvent.click(report.getByRole('button', { name: 'Same year' }))
    expect(report.getByText('+0.5 pp')).toBeVisible()
  })

  it('retains the December 2025 projection comparison for March even without PLXY', async () => {
    renderDesk('/macro/fomc-2026-03-18?breakdown=dots&year=2026')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByRole('slider')).toHaveAttribute('aria-valuetext', expect.stringContaining('10 Dec 2025'))
    expect(report.getByRole('link', { name: /10 Dec 2025/ })).toHaveAttribute('href',
      'https://www.federalreserve.gov/monetarypolicy/fomcprojtabl20251210.htm')
    expect(report.queryByRole('link', { name: /Compare previous SEP/ })).toBeNull()
  })

  it.each([['01-27', 'No new projections'], ['03-17', 'New projections']])('previews the %s projection calendar without a forecast', async (day, label) => {
    renderDesk('/macro/fomc-2027-' + day + '?breakdown=dots')
    expect(await screen.findByText(/Watch the vote/)).toHaveTextContent(label + ' scheduled.')
    expect(screen.getByRole('link', { name: /Last projections/ })).toHaveAttribute('href', '/macro/fomc-2026-12-09?breakdown=dots')
    expect(screen.queryByRole('region', { name: 'Inside the decision' })).toBeNull()
  })

  it('distinguishes the PPI forecast surprise, prices and margins, inputs, and revised monthly rates', async () => {
    renderDesk('/macro/ppi-2026-12-15')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const click = (name: string) => { fireEvent.click(report.getByRole('button', { name })) }
    const line = (name: RegExp) => report.getByRole('row', { name })
    expect(screen.getByText('Hotter · +0.1 pp vs forecast')).toBeVisible()
    const lead = report.getByRole('region', { name: 'AI summary' })
    expect(lead).toHaveTextContent('Gasoline prices fell 15.6%')
    expect(lead).toHaveTextContent('fuel and lubricant retail margins rose 27.4%')
    expect(lead).toHaveTextContent('prior month’s gain from 0.3% to 0.1%')
    expect(report.getByText(/Oct 2026 ·/)).toHaveTextContent('+0.3% → +0.1%')
    click('Show breakdown')
    expect(line(/^Goods −/)).toHaveTextContent('−1.4%')
    expect(report.getByRole('link', { name: /Latest CPI at release/ })).toHaveAttribute('href', '/macro/cpi-2026-12-10')
    expect(line(/^Trade margins/)).toHaveTextContent('+0.8%')
    expect(line(/^Construction/)).toHaveTextContent('+0.1%')
    click('Expand all')
    expect(report.getAllByRole('row')).toHaveLength(31)
    click('Weight')
    expect(report.getByText('Relative importance as of Dec 2025')).toBeVisible()
    expect(line(/^Goods 29/)).toHaveTextContent('29.028%')
    click('Products')
    expect(report.queryByRole('button', { name: 'Weight' })).toBeNull()
    expect(line(/^Gasoline/)).toHaveTextContent('−15.6%')
    expect(line(/^Fuel and lubricant retail margins/)).toHaveTextContent('+27.4%')
    click('Annual')
    expect(line(/^Gasoline/)).toHaveTextContent('+38.5%')
    click('Service watch')
    click('Monthly')
    expect(report.getAllByRole('row')).toHaveLength(9)
    expect(line(/Portfolio management/)).toHaveTextContent(/NSA.*−0.1%/)
    expect(line(/Hospital inpatient care/)).toHaveTextContent(/SA.*\+0.2%/)
    click('Inputs')
    expect(line(/Processed goods/)).toHaveTextContent('0.0%')
    expect(line(/Unprocessed goods/)).toHaveTextContent('−6.2%')
    expect(report.queryByText('Final demand goods')).toBeNull()
    click('Revisions')
    expect(line(/Oct 2026/)).toHaveTextContent(/\+0.3%.*\+0.1%.*−0.2 pp/)
    expect(report.getByRole('link', { name: /Previous Table A/ })).toHaveAttribute('href', 'https://www.bls.gov/news.release/archives/ppi_11132026.htm')
    fireEvent.change(report.getByLabelText('Revision series'), { target: { value: 'trade' } })
    expect(line(/Oct 2026/)).toHaveTextContent(/−0.2%.*−1.3%.*−1.1 pp/)
    expect(report.getByRole('link', { name: /Compare previous/ })).toHaveAttribute('href',
      '/macro/ppi?a=ppi-2026-11-13&b=ppi-2026-12-15&breakdown=revisions&metric=trade#compare')
  })

  it('marks the shutdown gap as a first publication and includes revisions to older months', async () => {
    renderDesk('/macro/ppi-2026-01-14?breakdown=revisions')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    expect(report.getByText(/BLS first published October/)).toBeVisible()
    expect(report.getByRole('row', { name: /Oct 2025/ })).toHaveTextContent(/—.*\+0.1%.*First/)
    expect(report.getByRole('row', { name: /Sep 2025/ })).toHaveTextContent(/\+0.3%.*\+0.6%.*\+0.3 pp/)
    expect(report.queryByRole('link', { name: /Compare previous/ })).toBeNull()
    expect(report.getByRole('link', { name: /Previous Table A/ })).toHaveAttribute('href', 'https://www.bls.gov/news.release/archives/ppi_11252025.htm')
  })

  it('keeps the next PPI preview free of actuals and links to the previous report', async () => {
    renderDesk('/macro/ppi-2027-01-14')
    expect(await screen.findByText(/Watch goods prices, trade margins/)).toBeVisible()
    expect(screen.getByRole('link', { name: 'Previous report →' })).toHaveAttribute('href', '/macro/ppi-2026-12-15')
    expect(screen.queryByRole('region', { name: 'Inside the release' })).toBeNull()
  })

  it('explains a negative payroll print and keeps industry counts, revisions, pay and people separate', async () => {
    renderDesk('/macro/nfp-2026-08-07')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const lead = report.getByRole('region', { name: 'AI summary' })
    expect(lead).toHaveTextContent('Private payrolls rose by 30,000')
    expect(lead).toHaveTextContent('Local government education jobs fell by 49,600')
    expect(report.getByRole('link', { name: /BLS release/ })).toHaveAttribute('href', 'https://www.bls.gov/news.release/archives/empsit_08072026.htm')
    expect(report.queryByRole('table')).toBeNull()
    fireEvent.click(report.getByRole('button', { name: 'Show breakdown' }))
    const click = (name: string) => { fireEvent.click(report.getByRole('button', { name })) }
    expect(report.getAllByRole('row')).toHaveLength(15)
    click('Government')
    click('Local government')
    expect(report.getByRole('row', { name: /^Local education/ })).toHaveTextContent('−49.6k')
    click('Expand all')
    expect(report.getAllByRole('row')).toHaveLength(34)
    click('Collapse all')
    expect(report.queryByText('Local education')).toBeNull()
    click('Revisions')
    expect(report.getByRole('row', { name: /Combined revision/ })).toHaveTextContent('−103k')
    expect(report.getByRole('row', { name: /Two months prior · previous/ })).toHaveTextContent('May 2026+129k')
    expect(report.getByRole('link', { name: /Compare previous/ })).toHaveAttribute('href',
      '/macro/nfp?a=nfp-2026-07-02&b=nfp-2026-08-07&breakdown=revisions#compare')
    click('Pay & hours')
    expect(report.getByRole('row', { name: /Hourly pay change/ })).toHaveTextContent('+$0.02')
    expect(report.getByRole('row', { name: /Hourly pay · m\/m/ })).toHaveTextContent('—')
    expect(report.getByText(/change in cents only/)).toBeVisible()
    click('Households')
    expect(report.getByRole('row', { name: /Change in people employed/ })).toHaveTextContent('−87k')
    expect(report.getByRole('row', { name: /U-3 change/ })).toHaveTextContent('−0.1 pp')
    click('Hide breakdown')
    expect(report.queryByRole('table')).toBeNull()
  })

  it('separates CPI rates from effects, spending breadth and simultaneous real earnings', async () => {
    renderDesk('/macro/cpi-2026-12-10?breakdown=components')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    expect(report.getByText(/Gasoline prices fell 8.6%/)).toHaveTextContent('Energy subtracted 0.347 percentage points')
    const gas = within(report.getByRole('row', { name: /Gasoline/ }))
    expect(gas.getByText('−8.6%')).toBeVisible()
    expect(gas.getByText('−0.347 pp')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Shelter' }))
    expect(report.getByText('Owners’ equivalent rent')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Spending' }))
    expect(report.getByText(/5 up · 2 down · 1 flat · Weights from Oct 2026/)).toBeVisible()
    expect(report.getAllByRole('row')).toHaveLength(9)
    expect(report.queryByText('Gasoline')).toBeNull()
    const medical = within(report.getByRole('row', { name: /Medical care/ }))
    expect(medical.getByText('0.0%')).toBeVisible()
    expect(medical.getByText('−0.003 pp')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Real pay' }))
    expect(report.getByRole('row', { name: /Hourly pay on jobs day/ })).toHaveTextContent('+0.2%')
    expect(report.getByRole('link', { name: /Payrolls · / })).toHaveAttribute('href', '/macro/nfp-2026-12-04?breakdown=pay-hours')
    expect(report.queryByRole('button', { name: 'Trend' })).toBeNull()
    expect(report.getByRole('row', { name: /Real hourly pay · y\/y/ })).toHaveTextContent('−0.7%')
    expect(report.getByRole('link', { name: /BLS · Real Earnings/ })).toHaveAttribute('href', 'https://www.bls.gov/news.release/archives/realer_12102026.htm')
  })

  it('keeps the first archived CPI breakdown available without a previous event, PLXY or a monthly insurance rate', async () => {
    renderDesk('/macro/cpi-2026-01-13?breakdown=components')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    expect(report.queryByRole('link', { name: /Compare previous/ })).toBeNull()
    const insurance = within(report.getByRole('row', { name: /Motor vehicle insurance/ }))
    expect(insurance.getByText('—')).toBeVisible()
    expect(insurance.getByText('−0.012 pp')).toBeVisible()
    expect(report.getByText(/BLS did not publish a monthly rate/)).toBeVisible()
  })

  it('links all nine eligible payrolls from a single chart and keeps colors when filtering or sorting', async () => {
    const mock = renderDesk('/macro/nfp-2027-01-08')
    const plot = await screen.findByRole('img', { name: /pre-release close through \+15m for 9 releases/ })
    expect(screen.getByText('December 2026 report')).toBeInTheDocument()
    expect(screen.getByText('Watch private hiring, pay and prior revisions.')).toBeVisible()
    expect(screen.getByRole('link', { name: /Previous report/ })).toHaveAttribute('href', '/macro/nfp-2026-12-04')
    expect(screen.queryByRole('button', { name: 'Show breakdown' })).toBeNull()
    expect(screen.getByRole('link', { name: /Next CPI/ })).toHaveAttribute('href', '/macro/cpi-2027-01-13')
    expect(screen.getByText('8 Jan 2027 · 13:30 UTC')).toBeInTheDocument()
    const above = screen.getByRole('button', { name: /^Above forecast 5/ })
    expect(above).toHaveTextContent('+0.146%')
    fireEvent.click(above)
    expect(screen.getByRole('region', { name: 'First five minutes' })).toHaveTextContent('5 releases · Reconstructed minute closes')
    fireEvent.click(above)
    expect(screen.getByRole('region', { name: 'First five minutes' })).toHaveTextContent('9 releases · Sampled minute closes')
    const history = within(screen.getByRole('region', { name: 'Past releases' }))
    const dates = () => history.getAllByRole('link').map(a => a.textContent)
    expect(dates()).toHaveLength(9)
    const color = () => history.getByRole('link', { name: /Replay 2 Jul/ }).querySelector('i')?.style.backgroundColor
    const original = color()
    expect(original).toBeTruthy()
    const sort = history.getByRole('button', { name: /Sort by PLXY return/ })
    fireEvent.click(sort)
    expect(dates().at(0)).toBe('4 Sept')
    fireEvent.click(sort)
    expect(dates().at(0)).toBe('2 Jul')
    fireEvent.click(sort)
    expect(dates().at(0)).toBe('4 Dec')
    const below = screen.getByRole('button', { name: /^Below forecast 4/ })
    expect(below).toHaveTextContent(/0 up.*4 down.*Small sample/)
    fireEvent.click(below)
    expect(dates()).toEqual(['4 Dec', '2 Oct', '7 Aug', '2 Jul'])
    expect(plot).toHaveAccessibleName(/for 4 releases/)
    expect(color()).toEqual(original)
    expect(screen.getByRole('region', { name: 'First five minutes' })).toHaveTextContent(/0\.453%.*0\.000%/)
    fireEvent.keyDown(plot, { key: 'ArrowRight' })
    const ranked = [...document.querySelectorAll('.md-tooltip > div')]
    expect(ranked.map(node => node.firstElementChild?.textContent)).toEqual(['2 Oct', '4 Dec', '2 Jul', '7 Aug'])
    expect(ranked[2].querySelector('i')?.style.backgroundColor).toEqual(original)
    fireEvent.keyDown(plot, { key: 'Enter' })
    expect(screen.getByLabelText('Start minute')).toHaveValue('1')
    fireEvent.change(screen.getByLabelText('Start minute'), { target: { value: '5' } })
    expect(below).toHaveTextContent(/3 up.*1 down/)
    expect(history.getByRole('button', { name: /Sort by PLXY return/ })).toHaveTextContent('+5m → +15m')
    expect(history.getByRole('row', { name: /Replay 4 Dec/ })).toHaveTextContent('+0.024%')
    fireEvent.click(history.getByRole('button', { name: '5m risk' }))
    expect(history.getByRole('row', { name: /Replay 4 Dec/ })).toHaveTextContent(/0\.392%.*0\.000%/)
    expect(mock).toHaveBeenCalledTimes(2)
    fireEvent.click(history.getByRole('link', { name: /Replay 4 Dec/ }))
    expect(await screen.findByRole('heading', { name: 'PLXY replay' })).toBeVisible()
    expect(screen.getByRole('region', { name: 'Past releases' })).toHaveTextContent('Past releases · 8')
    expect(screen.queryByRole('link', { name: /Replay 4 Dec/ })).not.toBeInTheDocument()
  })

  it('keeps Fed actions, overlays, presser data and fixed exposure aligned as the sign changes', async () => {
    renderDesk('/macro/fomc-2026-12-09')
    const history = within(await screen.findByRole('region', { name: 'Past releases' }))
    expect(history.getAllByRole('link')).toHaveLength(5)
    const active = document.querySelector('[data-layer="active-path"]')!
    expect(active.getAttribute('stroke')).toMatch(/^url\(#.+-stroke\)$/)
    expect(screen.getByText(/All 5 decisions matched forecasts/)).toBeInTheDocument()
    const hikes = screen.getByRole('button', { name: /^Hikes/ })
    fireEvent.click(hikes)
    expect(history.getAllByRole('link')).toHaveLength(1)
    expect(history.getByRole('link')).toHaveAttribute('href', '/macro/fomc-2026-09-16')
    fireEvent.click(hikes)
    fireEvent.click(history.getByRole('button', { name: /Compare 28 Oct/ }))
    expect(document.querySelectorAll('[data-peer-slug]')).toHaveLength(1)
    expect(document.querySelector('[data-peer-slug]')).toHaveAttribute('data-peer-slug', 'fomc-2026-10-28')
    fireEvent.click(screen.getByRole('button', { name: 'Clear comparison' }))
    expect(document.querySelectorAll('[data-peer-slug]')).toHaveLength(5)
    fireEvent.click(screen.getByText('Leverage sensitivity'))
    const exposure = within(screen.getByRole('columnheader', { name: 'Long USD' }).closest('table')!)
    expect(exposure.getByRole('row', { name: /^\+15m/ })).toHaveTextContent(/\+0\.423%.*\+23\.9%.*−23\.9%/)
    expect(exposure.getByRole('row', { name: /^\+60m/ })).toHaveTextContent(/−0\.068%.*−3\.8%.*\+3\.8%/)
    fireEvent.click(screen.getByRole('button', { name: '150×' }))
    expect(exposure.getByRole('row', { name: /^\+60m/ })).toHaveTextContent(/−0\.068%.*−11\..*%.*\+11\..*%/)
    expect(screen.getByTestId('statement-presser-recap')).toHaveTextContent('Partial fade')
  })

  it('excludes overlaps and resets the complete CPI cohort', async () => {
    renderDesk('/macro/cpi-2027-01-13')
    const checkbox = await screen.findByRole('checkbox', { name: /Exclude overlaps/ })
    expect(screen.getByText(/BLS releases Real Earnings alongside CPI/)).toBeVisible()
    expect(screen.queryByText(/Overlap · BLS Real Earnings/)).toBeNull()
    const history = within(screen.getByRole('region', { name: 'Past releases' }))
    expect(history.getAllByRole('link')).toHaveLength(9)
    fireEvent.click(checkbox)
    expect(history.getAllByRole('link')).toHaveLength(8)
    expect(screen.getByRole('img')).toHaveAccessibleName(/for 8 releases/)
    fireEvent.click(screen.getByRole('button', { name: 'Reset' }))
    expect(history.getAllByRole('link')).toHaveLength(9)
  })

  it('shares the full historical pattern for upcoming payrolls even when comparing a filtered subset', async () => {
    renderDesk('/macro/nfp-2027-01-08')
    fireEvent.click(await screen.findByRole('button', { name: /^Below forecast 4/ }))
    expect(screen.getByRole('img')).toHaveAccessibleName(/for 4 releases/)
    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))
    const preview = within(await screen.findByRole('dialog')).getByRole('img')
    expect(preview).toHaveAccessibleName(/8 of 9.*USD rose on a beat or fell on a miss/i)
    const svg = decodeURIComponent(preview.getAttribute('src')!)
    expect(svg).toContain('>8 of 9</text>')
    expect(svg).not.toMatch(/leverage|Scenario Matrix|localhost|INDICATIVE GROSS/i)
    fireEvent.click(screen.getByRole('button', { name: 'Close' }))
    expect(screen.queryByRole('dialog')).toBeNull()
  })

  it('defaults to the reversal and keeps the selected horizon, preview and link in sync', async () => {
    renderDesk('/macro/fomc-2026-12-09')
    fireEvent.click(await screen.findByRole('button', { name: 'Share card' }))
    const dialog = within(await screen.findByRole('dialog'))
    const reversal = dialog.getByRole('tab', { name: 'Reversal', selected: true })
    expect(dialog.getByRole('img')).toHaveAccessibleName(/PLXY at 15 min \+0.42%.*PLXY at 60 min −0.07%/)
    fireEvent.keyDown(reversal, { key: 'End' })
    expect(dialog.getByRole('img')).toHaveAccessibleName(/PLXY \+0.03% after 90 min/)
    fireEvent.keyDown(dialog.getByRole('tab', { name: 'PLXY +90m', selected: true }), { key: 'ArrowLeft' })
    expect(dialog.getByRole('img')).toHaveAccessibleName(/PLXY −0.07% after 60 min/)
    const text = new URL(dialog.getByRole('link', { name: /Post link on X/ }).getAttribute('href')!).searchParams.get('text')
    expect(text).toContain('PLXY −0.07% after 60 min')
    expect(text).not.toContain('90 min')
    expect(decodeURIComponent(dialog.getByRole('link', { name: /Post link on X/ }).getAttribute('href')!))
      .toContain('/macro/fomc-2026-12-09?card=60m')
  })

  it('waits for Share to fetch the full release and still offers its link when unavailable', async () => {
    const asset = manifest.events.find(e => e.slug === 'nfp-2027-01-08')!.assetPath
    const fetches = renderDesk('/macro?series=nfp', asset)
    const share = await screen.findByRole('button', { name: 'Share card' })
    expect(fetches.mock.calls.some(([path]) => path === asset)).toBe(false)
    fireEvent.click(share)
    expect(share).toHaveAttribute('aria-busy', 'true')
    fireEvent.click(share)
    const dialog = within(await screen.findByRole('dialog', { name: 'Share event' }))
    expect(fetches.mock.calls.filter(([path]) => path === asset)).toHaveLength(1)
    expect(dialog.getByRole('status')).toHaveTextContent('/macro/nfp-2027-01-08')
    expect(dialog.getByRole('button', { name: 'Copy link' })).toBeVisible()
    expect(dialog.queryByRole('button', { name: 'Download PNG' })).toBeNull()
    fireEvent.click(dialog.getByRole('button', { name: 'Close' }))
    expect(share).not.toHaveAttribute('aria-busy')
  })

  it('reuses the selected replay snapshot when sharing from Events', async () => {
    const fetches = renderDesk('/macro?series=nfp&replay=nfp-2026-12-04')
    const share = await screen.findByRole('button', { name: 'Share card' })
    const asset = manifest.events.find(e => e.slug === 'nfp-2026-12-04')!.assetPath
    fireEvent.click(share)
    const dialog = within(await screen.findByRole('dialog'))
    expect(fetches.mock.calls.filter(([path]) => path === asset)).toHaveLength(1)
    expect(dialog.getByRole('img')).toHaveAccessibleName(/96k.*fell against 6 of 6/)
    fireEvent.click(dialog.getByRole('tab', { name: 'Forecast vs actual' }))
    expect(dialog.getByRole('img')).toHaveAccessibleName(/Forecast \+90k.*First print −6k/)
  })

  it('opens the shared choice if available and restores it on reopen', async () => {
    renderDesk('/macro/nfp-2026-12-04?card=move')
    fireEvent.click(await screen.findByRole('button', { name: 'Share card' }))
    const dialog = within(await screen.findByRole('dialog'))
    const tab = dialog.getByRole('tab', { name: 'Surprise + PLXY', selected: true })
    expect(dialog.getByRole('img')).toHaveAccessibleName(/96k below forecast.*PLXY −0.37%/)
    fireEvent.keyDown(tab, { key: 'Home' })
    expect(dialog.getByRole('img')).toHaveAccessibleName(/USD fell against 6 of 6/)
    fireEvent.click(dialog.getByRole('button', { name: 'Close' }))
    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))
    expect(within(await screen.findByRole('dialog')).getByRole('tab', { name: 'Surprise + PLXY', selected: true })).toBeVisible()
  })
})

describe('Joint PCE and GDP releases', () => {
  it.each(['pce', 'gdp'])('shows %s and the other print with one PLXY replay and a later Next link', async key => {
    renderDesk('/macro/' + key + '-2026-12-23')
    expect(await screen.findByRole('heading', { name: /PCE \+ GDP · PLXY replay/ })).toBeVisible()
    expect(screen.getByRole('link', { name: /Next NFP/ })).toHaveAttribute('href', '/macro/nfp-2027-01-08')
    const peer = key === 'pce' ? 'gdp' : 'pce'
    const link = screen.getByRole('link', { name: key === 'pce' ? /GDP · Third · Q3 2026/ : /PCE prices · Nov 2026/ })
    expect(link).toHaveAttribute('href', '/macro/' + peer + '-2026-12-23')
    const stage = within(screen.getByRole('group', { name: 'GDP estimate' }))
    expect(screen.getByText('Historical rank')).toBeInTheDocument()
    const advance = stage.getByRole('button', { name: /Advance/ })
    fireEvent.click(advance)
    expect(advance).toHaveAttribute('aria-pressed', 'true')
    expect(screen.queryByText('Historical rank')).toBeNull()
    expect(screen.getByRole('link', { name: /Replay 29 Oct/ })).toBeVisible()
    expect(screen.queryByRole('link', { name: /Replay 25 Nov/ })).toBeNull()
    fireEvent.click(screen.getByRole('button', { name: 'Reset' }))
    expect(screen.getByRole('link', { name: /Replay 25 Nov/ })).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Show breakdown' }))
    fireEvent.click(screen.getByRole('button', { name: 'Revisions' }))
    const table = within(screen.getByRole('table', { name: /^Revisions/ }))
    expect(table.getByRole('columnheader', { name: 'Previous' })).toBeVisible()
    if (key === 'pce') {
      fireEvent.change(screen.getByLabelText('Revision measure'), { target: { value: 'realSpending' } })
      expect(table.getByRole('row', { name: /Oct 2026/ })).toHaveTextContent(/0.0%.*−0.1%.*−0.1 pp/)
    } else {
      expect(table.getByRole('row', { name: /Private domestic demand/ })).toHaveTextContent(/5.8%.*5.5%.*−0.3 pp/)
      expect(screen.getByRole('link', { name: /Compare estimates/ })).toHaveAttribute('href',
        '/macro/gdp?a=gdp-2026-11-25&b=gdp-2026-12-23&breakdown=revisions#compare')
    }
  })

  it('reserves the paired time before release and keeps an upcoming estimate out of AI text', async () => {
    renderDesk('/macro/gdp-2027-01-28')
    expect(await screen.findByText(/Scheduled together/)).toBeVisible()
    expect(screen.getByRole('link', { name: /PCE prices · Dec 2026/ })).toHaveAttribute('href', '/macro/pce-2027-01-28')
    expect(screen.queryByRole('region', { name: 'AI summary' })).toBeNull()
  })

  it('retains the first report and makes the incomplete PLXY history explicit', async () => {
    renderDesk('/macro/pce-2026-02-20')
    expect(await screen.findByRole('region', { name: 'AI summary' })).toBeVisible()
    expect(screen.getByText('No PLXY price window was recorded for this release.')).toBeVisible()
    expect(screen.queryByRole('heading', { name: /PLXY replay/ })).toBeNull()
  })

  it('drops inconsistent GDP attribution without losing a verified release or price chart', async () => {
    renderDesk('/macro/gdp-2026-12-23', undefined, snapshot => {
      snapshot.companion!.slug = 'pce-2026-11-25'
      const report = snapshot.event.values.report
      if (report?.kind === 'gdp') report.contributions.imports *= -1
    })
    expect(await screen.findByText(/Breakdown unavailable/)).toBeVisible()
    expect(screen.queryByRole('region', { name: 'AI summary' })).toBeNull()
    expect(screen.queryByText(/Released together/)).toBeNull()
    expect(screen.getByRole('heading', { name: 'PLXY replay' })).toBeVisible()
  })
})
