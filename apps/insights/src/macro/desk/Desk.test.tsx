import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { MacroHubPage } from '../../pages/MacroHubPage'
import type { MacroManifest, MacroSeriesSnapshot } from '../types'

vi.mock('../../hooks/useProtocolContext', () => ({
  useProtocolContext: () => ({ chainId: 42161 }),
}))

// Use the checked-in assets and freeze the comparison set as future prints arrive.
const load = (path: string) => readFileSync(join('public', path), 'utf8')
const manifest = JSON.parse(load('/macro/current.json')) as MacroManifest
const cutoff = Date.parse('2026-12-27T00:00:00Z')

function renderDesk(url: string, unavailable?: string) {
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
    return new Response(load(path))
  })
  vi.stubGlobal('fetch', mock)
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  render(
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={[url]}>
        <Routes>
          <Route path="/macro" element={<MacroHubPage />} />
          <Route path="/macro/risk-scanner" element={<MacroHubPage view="risk" />} />
        </Routes>
      </MemoryRouter>
    </QueryClientProvider>,
  )
  return mock
}

afterEach(() => vi.unstubAllGlobals())

describe('Macro workspace with published PLXY data', () => {
  it('orders the tooltip by signed performance at the cursor while keeping release colors stable', async () => {
    renderDesk('/macro?series=nfp&group=all')
    const graph = await screen.findByRole('img', { name: /PLXY percentage change/ })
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
    expect(screen.getByLabelText('Start minute')).toHaveValue('5')
    fireEvent.pointerDown(graph, pointer)
    fireEvent.pointerUp(graph, pointer)
    fireEvent.click(graph, pointer)
    expect(screen.getByLabelText('Start minute')).toHaveValue('8')
  })

  it('switches forecast groups and rebases without changing the table or losing the selected minute', async () => {
    const mock = renderDesk('/macro?series=nfp&group=negative')
    const paths = await screen.findByRole('img', { name: /pre-release close through \+15m for 4 releases/ })
    expect(paths).toBeInTheDocument()
    expect(screen.getByText('Pre-release', { selector: 'button' })).toHaveAttribute('aria-pressed', 'true')
    const history = screen.getByRole('region', { name: 'Past releases' })
    expect(history).toHaveTextContent('Small sample')
    expect(history).toHaveTextContent('+0.024%')
    fireEvent.change(screen.getByRole('combobox', { name: 'Start minute' }), { target: { value: '6' } })
    fireEvent.click(within(screen.getByRole('group', { name: 'Chart baseline' })).getByText('+6m'))
    expect(paths).toHaveAccessibleName(/since \+6m through \+15m/)
    expect(history).toHaveTextContent('+6m → +15m')
    fireEvent.click(screen.getByRole('button', { name: 'All, 9 releases' }))
    expect(paths).toHaveAccessibleName(/for 9 releases/)
    expect(screen.getByText(/Median size/)).toBeInTheDocument()
    expect(mock).toHaveBeenCalledTimes(2)
  })

  it('ranks timed events, changes side and retains the exact custom scan through a replay', async () => {
    const mock = renderDesk('/macro/risk-scanner')
    const list = await screen.findByRole('group', { name: /Events ranked/ })
    const ranked = () => within(list).getAllByRole('button')
    expect(ranked()).toHaveLength(5)
    expect(ranked()[0]).toHaveTextContent(/US Payrolls.*4 \/ 9/)
    expect(mock).not.toHaveBeenCalledWith(manifest.seriesAssets.boj, expect.anything())
    fireEvent.click(screen.getByRole('button', { name: 'Short' }))
    expect(ranked()[0]).toHaveTextContent(/Fed decision.*3 \/ 6/)
    fireEvent.click(screen.getByRole('button', { name: '+60m' }))
    fireEvent.change(screen.getByLabelText('Start minute'), { target: { value: '5' } })
    fireEvent.change(screen.getByLabelText('Adverse move threshold'), { target: { value: '0.2' } })
    fireEvent.click(within(list).getByRole('button', { name: /Fed decision/ }))
    fireEvent.click(screen.getByRole('link', { name: 'See paths →' }))
    expect(await screen.findByRole('img', { name: /since \+5m through \+60m for 6 releases/ })).toBeInTheDocument()
    expect(screen.getByText(/Short USD · 0.20%/)).toBeInTheDocument()
    expect(screen.getByText(/First threshold hit/)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: /^Replay 9 Dec 2026 FOMC/ }))
    expect(screen.getByRole('heading', { name: 'FOMC · 9 Dec 2026' })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('link', { name: /Back to risk scanner/ }))
    expect(await screen.findByLabelText('Adverse move threshold')).toHaveValue('0.2')
    expect(screen.getByLabelText('Start minute')).toHaveValue('5')
    expect(screen.getByRole('button', { name: 'Short' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByRole('button', { name: /Fed decision/ })).toHaveAttribute('aria-pressed', 'true')
    fireEvent.click(screen.getByRole('link', { name: /^Replay 16 Sept 2026/ }))
    expect(screen.getByRole('heading', { name: /FOMC · 16 Sept/ })).toBeInTheDocument()
    expect(screen.getByRole('img')).toHaveAccessibleName(/since \+5m through \+60m/)
  })

  it('keeps long and short fixed as the December Fed path reverses', async () => {
    renderDesk('/macro?series=fomc&replay=fomc-2026-12-09')
    const list = await screen.findByRole('region', { name: 'Replay checkpoints' })
    expect(await within(list).findByText('1.0658')).toBeInTheDocument()
    expect(within(list).getByText('Long USD')).toBeInTheDocument()
    expect(within(list).getByText('Short USD')).toBeInTheDocument()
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

  it('flags missing scanner data and never ranks a failed series as zero risk', async () => {
    renderDesk('/macro/risk-scanner', manifest.seriesAssets.cpi)
    expect(await screen.findByRole('alert')).toHaveTextContent(/Unavailable series · CPI/)
    const list = await screen.findByRole('group', { name: /Events ranked/ })
    expect(within(list).getAllByRole('button')).toHaveLength(4)
    expect(within(list).queryByRole('button', { name: /US CPI/ })).toBeNull()
  })
})
