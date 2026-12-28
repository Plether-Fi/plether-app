import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { MacroSeriesPage } from '../../pages/MacroSeriesPage'
import type { MacroCatalystKey, MacroManifest, MacroSeriesSnapshot } from '../types'
import { breakdown, comparePair, reaction, seriesStudy, seriesTakeaway } from './series'

const load = (path: string) => readFileSync(join('public', path), 'utf8')
const manifest = JSON.parse(load('/macro/current.json')) as MacroManifest
function snapshot(key: MacroCatalystKey) {
  const snapshot = JSON.parse(load(manifest.seriesAssets[key]!)) as MacroSeriesSnapshot
  snapshot.asOf = '2026-12-24T12:30:00Z'
  return snapshot
}

function show(key: MacroCatalystKey, query = '', missing?: MacroCatalystKey) {
  const get = vi.fn(async (path: string) => {
    if (path === '/macro/current.json') return new Response(JSON.stringify(manifest), { headers: { Date: new Date(manifest.asOf).toUTCString() } })
    if (missing && path === manifest.seriesAssets[missing]) return new Response(null, { status: 503 })
    if (!Object.values(manifest.seriesAssets).includes(path)) throw new Error('Unexpected request ' + path)
    return new Response(load(path))
  })
  vi.stubGlobal('fetch', get)
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  render(<QueryClientProvider client={client}>
    <MemoryRouter initialEntries={['/macro/' + key + query]}>
      <MacroSeriesPage catalystKey={key} />
    </MemoryRouter>
  </QueryClientProvider>)
  return get
}
afterEach(() => vi.unstubAllGlobals())

describe('Macro category history', () => {
  it.each(manifest.catalysts)('keeps the published $key brief visible under the title without a toggle', async ({ key, eventBrief }) => {
    show(key)
    const header = (await screen.findByRole('heading', { level: 1 })).closest('header')!
    expect(within(header).getByText(eventBrief!.whatItMeasures, { exact: false })).toBeVisible()
    expect(header).toHaveTextContent(eventBrief!.whyItMovesUsd)
    expect(header).toHaveTextContent(eventBrief!.whipsawDrivers)
    expect(screen.queryByText(/^About /)).toBeNull()
    expect(screen.getByText('Data and sources')).toBeVisible()
  })

  it('finds equal CPI first prints independently of PLXY returns and keeps both currency baskets in date order', () => {
    const study = seriesStudy(snapshot('cpi'), new URLSearchParams())
    const [a, b] = comparePair(study.items, new URLSearchParams())!
    expect([a.row.slug, b.row.slug]).toEqual(['cpi-2026-05-12', 'cpi-2026-10-14'])
    expect(a.actual).toBe(b.actual)
    expect(a.forecast).toBe(b.forecast)
    expect(a.actual).toBe(6)
    expect(reaction(a, 15)).toBeCloseTo(-0.043, 3)
    expect(reaction(b, 15)).toBeCloseTo(0.432, 3)
    expect([breakdown(a, 15)?.higher, breakdown(b, 15)?.higher]).toEqual([1, 6])
    expect(breakdown(b, 15)?.legs[0].code).toBe('EUR')
    expect(breakdown(b, 15)?.differs).toBe(false)
    expect(breakdown(study.items.at(-1)!, 15)?.differs).toBe(true)
    expect(seriesTakeaway(study)).toContain('matched the forecast')
  })

  it('keeps archive-only dates, zero prints and incomplete paths distinct', () => {
    const data = snapshot('ppi')
    const row = data.releases.find(row => row.slug === 'ppi-2026-08-13')!
    row.overlayPoints = row.overlayPoints.filter(point => point.offsetMinutes !== 45)
    const study = seriesStudy(data, new URLSearchParams('end=60'))
    const item = study.items.find(item => item.row === row)!
    expect(item.actual).toBe(0)
    expect(study.archive.length).toBeGreaterThan(study.items.length)
    expect(reaction(item, 15)).not.toBeNull()
    expect(reaction(item, 60)).toBeNull()
    expect(breakdown(item, 60)).toBeNull()
    expect(comparePair(study.items, new URLSearchParams('a=' + row.slug + '&b=' + row.slug))![1]).not.toBe(item)
    delete row.context
    row.surprise.direction = 'unclassified'
    const legacy = seriesStudy(data, new URLSearchParams()).items.find(i => i.row === row)!
    expect(legacy.actual).toBe(0)
    expect(legacy.forecast).toBeNull()
    expect(breakdown(legacy, 15)).toBeNull()
  })

  it('joins inflation data by reference month and policy rates only as known on each ECB date', () => {
    const ppi = seriesStudy(snapshot('ppi'), new URLSearchParams(), snapshot('cpi'))
    expect(ppi.items.every(item => item.related?.row.referencePeriod === item.row.referencePeriod)).toBe(true)
    const ecb = seriesStudy(snapshot('ecb'), new URLSearchParams(), snapshot('fomc'))
    expect(ecb.items.find(i => i.row.slug === 'ecb-2026-09-10')?.related?.row.slug).toBe('fomc-2026-07-29')
    expect(seriesTakeaway(ecb)).toContain('150 bp above')
    const fed = snapshot('fomc')
    fed.publicationId = 'out-of-sync'
    expect(seriesStudy(snapshot('ecb'), new URLSearchParams(), fed).items.some(i => i.related)).toBe(false)
  })

  it('requires a valid contribution for each released window, separating observed and reconstructed values', () => {
    for (const cat of manifest.catalysts) {
      const study = seriesStudy(snapshot(cat.key), new URLSearchParams())
      for (const item of study.items.filter(i => i.date >= '2026-04-01')) {
        for (const end of study.horizons) {
          const value = reaction(item, end)
          const data = breakdown(item, end)
          expect(data?.legs.length, item.row.slug + ' at ' + end).toBe(6)
          if (item.row.evidenceLabel.startsWith('Reconstructed')) expect(data?.total).toBeCloseTo(value!, 8)
          expect(data?.legs.map(leg => Math.abs(leg.bp))).toEqual(data?.legs.map(leg => Math.abs(leg.bp)).sort((a, b) => b - a))
        }
      }
    }
  })

  it('moves the economic and price readouts together by keyboard, changes horizon and excludes overlapping releases', async () => {
    const get = show('cpi')
    const plot = await screen.findByRole('slider', { name: 'Release timeline' })
    expect(plot).toHaveAttribute('aria-valuemax', '8')
    const panel = within(screen.getByRole('region', { name: 'Selected release' }))
    expect(panel.getByText('The archived PLXY return uses different price samples.')).toBeVisible()
    fireEvent.keyDown(plot, { key: 'Home' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('10 Apr 2026'))
    fireEvent.keyDown(plot, { key: 'ArrowRight' })
    expect(panel.getByText('PLXY · +15m').parentElement).toHaveTextContent('−0.043%')
    fireEvent.keyDown(plot, { key: 'End' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('10 Dec 2026'))
    fireEvent.click(screen.getByRole('button', { name: '+60m' }))
    expect(panel.getByText('PLXY · +60m').parentElement).toHaveTextContent('+0.228%')
    fireEvent.click(screen.getByRole('checkbox', { name: 'Exclude overlaps (1)' }))
    expect(plot).toHaveAttribute('aria-valuemax', '7')
    expect(panel.getByRole('link')).toHaveAttribute('href', '/macro/cpi-2026-11-10')
    expect(get).toHaveBeenCalledTimes(2)
  })

  it('explains why the suggested pair was chosen without filtering the payroll history', async () => {
    show('nfp')
    const plot = await screen.findByRole('slider')
    expect(plot).toHaveAttribute('aria-valuemax', '8')
    expect(screen.getByText('Closest surprise in the same direction')).toBeVisible()
    expect(screen.getByLabelText('First release')).toHaveValue('nfp-2026-08-07')
    expect(screen.getByLabelText('Second release')).toHaveValue('nfp-2026-12-04')
    fireEvent.change(screen.getByLabelText('First release'), { target: { value: 'nfp-2026-11-06' } })
    expect(screen.queryByText('Closest surprise in the same direction')).toBeNull()
  })

  it('swaps duplicate choices, updates the comparison, and can restore the matched pair', async () => {
    show('cpi')
    const first = await screen.findByRole('combobox', { name: 'First release' })
    const second = screen.getByRole('combobox', { name: 'Second release' })
    expect(first).toHaveValue('cpi-2026-05-12')
    fireEvent.change(first, { target: { value: 'cpi-2026-10-14' } })
    expect(second).toHaveValue('cpi-2026-05-12')
    fireEvent.change(second, { target: { value: 'cpi-2026-11-10' } })
    expect(screen.getByText('Omitted*')).toBeVisible()
    expect(screen.getByText(/Oct 2025 lapse in appropriations/)).toBeVisible()
    fireEvent.change(second, { target: { value: 'cpi-2026-07-14' } })
    expect(screen.getByRole('link', { name: 'Open 14 Jul 2026 replay' })).toHaveAttribute('href', '/macro/cpi-2026-07-14')
    fireEvent.click(screen.getByRole('button', { name: 'Reset' }))
    expect(first).toHaveValue('cpi-2026-05-12')
    expect(second).toHaveValue('cpi-2026-10-14')
  })

  it('never invents a BoJ decision minute or substitutes a press conference for the session', async () => {
    show('boj')
    const plot = await screen.findByRole('slider')
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('Tokyo +0.035%'))
    expect(screen.getByText('02:31–04:30 UTC')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: '+15m' })).toBeNull()
    fireEvent.click(screen.getByRole('button', { name: 'Conference' }))
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('Presser +60m +0.139%'))
    expect(screen.getByRole('link', { name: /Next BoJ/ })).toHaveAttribute('href', '/macro/boj-2027-01-22')
    const study = seriesStudy(snapshot('boj'), new URLSearchParams('end=15'))
    expect(study.end).toBe('Tokyo')
    expect(study.items.every(item => reaction(item, 15) === null)).toBe(true)
  })

  it('shows the main study when the comparison source fails', async () => {
    show('ppi', '', 'cpi')
    expect(await screen.findByText(/CPI comparison is unavailable/)).toBeVisible()
    expect(screen.getByRole('slider')).toHaveAttribute('aria-valuemax', '8')
    expect(screen.getByRole('button', { name: 'Retry' })).toBeEnabled()
  })
})
