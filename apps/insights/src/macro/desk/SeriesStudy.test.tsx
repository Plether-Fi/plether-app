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

function backfill(key: MacroCatalystKey) {
  const data = snapshot(key)
  data.asOf = manifest.asOf
  // Exercise all 2026 releases regardless of today's rolling horizon.
  data.releases = data.releases.filter(row => row.slug.includes('-2026-'))
  delete data.cohortsByHorizon
  return data
}

function show(key: MacroCatalystKey, query = '', missing?: MacroCatalystKey, override?: MacroSeriesSnapshot) {
  const get = vi.fn(async (path: string) => {
    if (path === '/macro/current.json') return new Response(JSON.stringify(manifest), { headers: { Date: new Date(manifest.asOf).toUTCString() } })
    if (missing && path === manifest.seriesAssets[missing]) return new Response(null, { status: 503 })
    if (!Object.values(manifest.seriesAssets).includes(path)) throw new Error('Unexpected request ' + path)
    return new Response(override && path === manifest.seriesAssets[key] ? JSON.stringify(override) : load(path))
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
  it.each([
    ['nfp', '08-07', '12-04', '+17k', '−17k', 'Local education'],
    ['cpi', '05-12', '10-14', '0.0 pp', '0.0 pp', 'The same headline'],
    ['ppi', '06-11', '12-15', '−1.2 pp', '+1.2 pp', 'Gasoline prices'],
    ['pce', '11-25', '12-23', '−0.2 pp', '+0.2 pp', 'annual inflation'],
    ['gdp', '10-29', '12-23', '+0.9 pp', '−0.9 pp', 'fixed investment'],
    ['fomc', '06-17', '07-29', '0 bp', '0 bp', 'All three later dissenters'],
    ['ecb', '09-10', '12-17', '+25 bp', '−25 bp', 'projected growth'],
    ['boj', '09-18', '12-18', '+25 bp', '−25 bp', 'Asada and Sato'],
  ] as const)('keeps the %s comparison chronological and its signed difference in column order', async (key, a, b, delta, swapped, detail) => {
    const first = key + '-2026-' + a
    const second = key + '-2026-' + b
    const data = backfill(key)
    const records = data.aiComparisons!
    const copy = records[first + '|' + second].text
    expect(copy.toLowerCase()).toContain(detail.toLowerCase())
    show(key, '?a=' + first + '&b=' + second, undefined, data)
    const panel = await screen.findByRole('region', { name: 'AI comparison' })
    expect(panel).toHaveTextContent(copy)
    expect(panel).toHaveTextContent('= ' + delta)
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(screen.getByLabelText('First release')).toHaveValue(second)
    expect(panel).toHaveTextContent(copy)
    expect(panel).toHaveTextContent('= ' + swapped)
    fireEvent.click(within(panel).getByText('Sources and method'))
    const citations = within(panel).getAllByRole('link')
    for (const slug of [first, second]) {
      const row = data.releases.find(row => row.slug === slug)!
      expect(citations.some(link => link.getAttribute('href') === row.context?.report?.sourceUrl)).toBe(true)
    }
    const next = data.releases.find(row => row.context?.report && row.slug !== first && row.slug !== second)!
    fireEvent.change(screen.getByLabelText('Second release'), { target: { value: next.slug } })
    const changed = screen.getByRole('region', { name: 'AI comparison' })
    expect(changed).toHaveTextContent(records[[second, next.slug].sort().join('|')].text)
    expect(changed).not.toHaveTextContent(copy)
    const selected = data.releases.find(row => row.slug === second)!
    expect(within(changed).getAllByRole('link', { hidden: true }).some(link =>
      link.getAttribute('href') === selected.context?.report?.sourceUrl)).toBe(true)
  })

  it('keeps dated policy takeaways when the comparison is stale', async () => {
    const data = backfill('ecb')
    data.aiComparisons!['ecb-2026-09-10|ecb-2026-12-17'].sources[0].revision += 1
    show('ecb', '?a=ecb-2026-09-10&b=ecb-2026-12-17', undefined, data)
    expect(await screen.findByText('What changed')).toBeVisible()
    expect(screen.queryByRole('region', { name: 'AI comparison' })).toBeNull()
  })

  it.each(['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj'] as const)('keeps %s history accessible while a selected breakdown is missing', async key => {
    const data = backfill(key)
    const released = data.releases.filter(row => row.schedulingStatus === 'released')
    const [latest, previous] = released
    delete latest.context!.report
    latest.context!.details = []
    const policy = data.catalyst.category === 'central_bank'
    show(key, '?a=' + previous.slug + '&b=' + latest.slug + '&history=all', undefined, data)
    const section = within(await screen.findByRole('region', { name: policy ? 'Inside the decision' : 'Inside the release' }))
    expect(screen.queryByRole('region', { name: 'AI comparison' })).toBeNull()
    const missing = section.getByText(/^Breakdown unavailable for/)
    expect(missing).toBeVisible()
    expect(section.getAllByRole('row').length).toBeGreaterThanOrEqual(released.length)
    fireEvent.click(section.getByRole('button', { name: policy ? 'Two meetings' : 'Two releases' }))
    expect(section.queryByRole('table')).toBeNull()
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(screen.getByLabelText('First release')).toHaveValue(latest.slug)
    expect(section.getByText(/^Breakdown unavailable for/)).toHaveTextContent(missing.textContent!)
    fireEvent.click(section.getByRole('button', { name: policy ? 'All meetings' : 'All months' }))
    expect(section.getAllByRole('row').length).toBeGreaterThanOrEqual(released.length)
    if (key === 'cpi') expect(section.getByRole('button', { name: 'Trend' })).toBeVisible()
  })

  it.each(['fomc', 'ecb', 'boj'] as const)('summarizes the selected %s price window', key => {
    const data = snapshot(key)
    const leads = seriesStudy(data, new URLSearchParams()).horizons.map(end =>
      seriesTakeaway(seriesStudy(data, new URLSearchParams({ end: String(end).toLowerCase() }))))
    expect(new Set(leads).size).toBe(leads.length)
  })

  it('keeps a single filtered decision in history without including the previous meeting', async () => {
    show('ecb', '?meeting=projections&policy=hold&history=all')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getAllByRole('row')).toHaveLength(2)
    expect(report.getByRole('row', { name: /19 Mar 2026/ })).toBeVisible()
    expect(report.queryByRole('button', { name: 'Two meetings' })).toBeNull()
  })

  it('selects BoJ outlooks and dissent directions independently from the decision', () => {
    const data = snapshot('boj')
    const choose = (query: string) => seriesStudy(data, new URLSearchParams(query)).items.map(item => item.date.slice(5, 7))
    expect(choose('meeting=split')).toHaveLength(8)
    expect(choose('meeting=projections')).toEqual(['01', '04', '07', '10'])
    expect(choose('meeting=higher')).toEqual(['01', '03', '04', '07', '10'])
    expect(choose('meeting=lower&policy=hike')).toEqual(['06', '09', '12'])
    expect(choose('meeting=lower&policy=hold')).toEqual([])
  })

  it('tracks a BoJ member across absences and Board changes, with a topic-by-topic statement history', async () => {
    show('boj', '?a=boj-2026-06-16&b=boj-2026-07-31&breakdown=votes')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByRole('row', { name: /Ueda Kazuo/ })).toHaveTextContent('AbsentFor')
    expect(report.getByRole('row', { name: /Sato Ayano/ })).toHaveTextContent('Off BoardFor')
    expect(report.getByRole('row', { name: /Takata Hajime/ })).toHaveTextContent('ForAgainst · 1.25%')
    fireEvent.click(report.getByRole('button', { name: 'All meetings' }))
    fireEvent.change(report.getByLabelText('Board member'), { target: { value: 'Sato Ayano' } })
    expect(report.getAllByText(/Sato Ayano · Off Board/)).toHaveLength(4)
    expect(report.getAllByText(/Sato Ayano · Against/)).toHaveLength(2)
    fireEvent.click(report.getByRole('button', { name: 'Statement' }))
    fireEvent.change(report.getByLabelText('Statement topic'), { target: { value: 'operations' } })
    expect(report.getAllByRole('listitem')).toHaveLength(8)
    expect(report.getByText(/floating rate/)).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Records' }))
    expect(report.getAllByRole('link', { name: /^Minutes/ })).toHaveLength(7)
    expect(report.getByText('No minutes in this snapshot.')).toBeVisible()
  })

  it('compares BoJ fiscal years in either order and keeps meetings without new Outlooks separate', async () => {
    show('boj', '?a=boj-2026-07-31&b=boj-2026-09-18&breakdown=projections&year=2027')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByText(/No new Outlook on 18 Sept/)).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Latest two projections' }))
    const cpi = () => report.getByRole('row', { name: /^CPI excluding fresh food [\d.]/ })
    expect(cpi()).toHaveTextContent('+0.2 pp')
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(cpi()).toHaveTextContent('−0.2 pp')
    fireEvent.click(report.getByRole('button', { name: 'All meetings' }))
    expect(report.getByText(/No new Outlook at 4 of 8 meetings/)).toBeVisible()
    expect(report.getByRole('slider').querySelectorAll('[data-median]')).toHaveLength(12)
    expect(report.getByRole('slider').querySelectorAll('[data-actual]')).toHaveLength(1)
    fireEvent.change(report.getByLabelText('Projection measure'), { target: { value: 'gdp' } })
    expect(report.getByRole('slider').querySelectorAll('[data-median]')).toHaveLength(13)
    fireEvent.change(screen.getByLabelText('Meeting type'), { target: { value: 'projections' } })
    expect(report.queryByText(/No new Outlook/)).toBeNull()
  })

  it.each(manifest.catalysts)('keeps the published $key brief visible under the title without a toggle', async ({ key, eventBrief }) => {
    show(key)
    const header = (await screen.findByRole('heading', { level: 1 })).closest('header')!
    expect(within(header).getByText(eventBrief!.whatItMeasures, { exact: false })).toBeVisible()
    expect(header).toHaveTextContent(eventBrief!.whyItMovesUsd)
    expect(header).toHaveTextContent(eventBrief!.whipsawDrivers)
    expect(screen.queryByText(/^About /)).toBeNull()
    expect(screen.getByText('Data and sources')).toBeVisible()
  })

  it('filters ECB projection rounds independently of policy actions, overlaps and Fed votes', () => {
    const data = snapshot('ecb')
    const study = (query: string) => seriesStudy(data, new URLSearchParams(query))
    expect(study('meeting=split').items).toHaveLength(8)
    const quarterly = study('meeting=projections')
    expect(quarterly.items.map(i => i.date.slice(5, 7))).toEqual(['03', '06', '09', '12'])
    expect(quarterly.stats?.eligibleCount).toBe(3)
    expect(quarterly.items[0].forecast).toBeNull()
    expect(reaction(quarterly.items[0], 15)).toBeNull()
    expect(study('meeting=interim&policy=hike').items).toHaveLength(0)
    expect(study('meeting=projections&policy=hike&overlaps=exclude').items.map(i => i.row.slug)).toEqual(['ecb-2026-12-17'])
    expect(study('meeting=interim&overlaps=exclude').items.map(i => i.date.slice(5, 7))).toEqual(['02', '07'])
    expect(study('mix=opposed').opposedCount).toBe(0)
  })

  it('compares ECB rate histories, timing and statement topics without attributing the entire move to the decision', async () => {
    show('ecb', '?a=ecb-2026-09-10&b=ecb-2026-10-29&breakdown=rates')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(screen.getByRole('row', { name: /Nearby US data/ })).toHaveTextContent(/US PPI.*\+15m.*US GDP and income.*−45m/)
    expect(screen.getByRole('row', { name: /Before press/ })).toBeVisible()
    expect(screen.getByRole('row', { name: /EUR contribution/ })).toHaveTextContent('bp')
    expect(await screen.findByRole('row', { name: /Fed minus ECB.*125 bp.*150 bp/ })).toBeVisible()
    expect(report.getAllByRole('row')).toHaveLength(3)
    fireEvent.click(report.getByRole('button', { name: 'All meetings' }))
    expect(report.getAllByRole('row')).toHaveLength(9)
    fireEvent.click(report.getByRole('button', { name: 'Statement' }))
    fireEvent.change(report.getByLabelText('Statement topic'), { target: { value: 'purchases' } })
    expect(report.getAllByText('Unchanged')).toHaveLength(7)
    fireEvent.change(screen.getByLabelText('Meeting type'), { target: { value: 'interim' } })
    expect(report.getAllByRole('listitem')).toHaveLength(4)
    fireEvent.click(report.getByRole('button', { name: 'Briefing' }))
    expect(report.getAllByText(/Meeting account ·/)).toHaveLength(4)
    fireEvent.click(screen.getByRole('button', { name: 'hike' }))
    expect(screen.getByText('No matching releases.')).toBeVisible()
  })

  it('keeps ECB reports available without filling the policy gap if the Fed series fails', async () => {
    show('ecb', '?a=ecb-2026-09-10&b=ecb-2026-10-29&breakdown=rates', 'fomc')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getAllByRole('row')).toHaveLength(3)
    expect(screen.getByRole('row', { name: /Fed minus ECB/ })).toHaveTextContent('——')
    expect(screen.getByRole('row', { name: /Fed upper bound/ })).toHaveTextContent('——')
  })

  it('compares selected ECB vintages in either order and traces one measure across projection rounds', async () => {
    show('ecb', '?a=ecb-2026-04-30&b=ecb-2026-06-11&breakdown=projections&year=2027')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByText(/No new projections on 30 Apr/)).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Latest two projections' }))
    expect(screen.getByLabelText('First release')).toHaveValue('ecb-2026-09-10')
    expect(screen.getByLabelText('Second release')).toHaveValue('ecb-2026-12-17')
    const inflation = () => report.getByRole('row', { name: /^HICP inflation/ })
    expect(inflation()).toHaveTextContent('+0.6 pp')
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(inflation()).toHaveTextContent('−0.6 pp')
    fireEvent.click(report.getByRole('button', { name: 'All meetings' }))
    expect(report.getByText(/No new projections at 4 of 8 meetings/)).toBeVisible()
    expect(report.getByRole('slider').querySelectorAll('[data-value]')).toHaveLength(13)
    fireEvent.change(report.getByLabelText('Projection measure'), { target: { value: 'goods' } })
    expect(report.getByRole('slider').querySelectorAll('[data-value]')).toHaveLength(10)
    expect(report.getByRole('row', { name: /19 Mar 2026/ })).toHaveTextContent('—')
    fireEvent.change(screen.getByLabelText('Meeting type'), { target: { value: 'projections' } })
    expect(report.queryByText(/No new projections/)).toBeNull()
    fireEvent.change(report.getByLabelText('Projection year'), { target: { value: '2029' } })
    fireEvent.click(report.getByRole('button', { name: 'Scenarios' }))
    expect(report.getAllByText(/No alternative scenarios for 2029/)).toHaveLength(3)
    expect(report.getByRole('table')).toHaveTextContent('Severe')
  })

  it('filters policy and votes before computing PLXY statistics and keeps missing windows unpriced', () => {
    const data = snapshot('fomc')
    const study = (query: string) => seriesStudy(data, new URLSearchParams(query))
    expect(study('').items).toHaveLength(8)
    const split = study('meeting=split')
    expect(split.items).toHaveLength(5)
    expect(split.stats?.eligibleCount).toBe(3)
    expect(reaction(split.items[0], 15)).toBeNull()
    expect(split.items[0].forecast).toBeNull()
    expect(study('meeting=unanimous').items).toHaveLength(3)
    expect(study('meeting=sep').items.map(item => item.date.slice(5, 7))).toEqual(['03', '06', '09', '12'])
    expect(study('meeting=sep&policy=hike').items).toHaveLength(2)
    expect(study('meeting=split&policy=hike').items).toHaveLength(0)
    expect(study('meeting=other').items).toHaveLength(8)
  })

  it('compares dissents between holds, filters the full history and attributes later names to the minutes', async () => {
    show('fomc', '?a=fomc-2026-04-29&b=fomc-2026-07-29&breakdown=votes')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    const member = () => report.getByRole('row', { name: /Beth M. Hammack/ })
    expect(member()).toHaveTextContent(/Hold · Opposed guidance.*\+25 bp/)
    expect(report.getByText('Names of supporting voters come from the later minutes.')).toBeVisible()
    expect(screen.getByRole('row', { name: /Before press/ })).toHaveTextContent('+0.043%')
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(member()).toHaveTextContent(/\+25 bp.*Hold · Opposed guidance/)
    fireEvent.click(report.getByRole('button', { name: 'All meetings' }))
    expect(report.getByRole('table')).toHaveTextContent('28 Jan 2026')
    fireEvent.change(screen.getByLabelText('Meeting type'), { target: { value: 'split' } })
    expect(report.getByRole('button', { name: 'Selected meetings' })).toHaveAttribute('aria-pressed', 'true')
    expect(report.getAllByRole('row')).toHaveLength(6)
    fireEvent.click(report.getByRole('button', { name: 'Statement' }))
    fireEvent.change(report.getByLabelText('Statement topic'), { target: { value: 'inflation' } })
    expect(report.getAllByRole('listitem')).toHaveLength(5)
    expect(report.getByText(/higher global energy prices/)).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'hike' }))
    expect(screen.getByText('No matching releases.')).toBeVisible()
    expect(screen.queryByRole('region', { name: 'Compare releases' })).toBeNull()
  })

  it('switches to SEP dates, aligns calendar years and reverses the printed median change when the pair flips', async () => {
    show('fomc', '?a=fomc-2026-06-17&b=fomc-2026-09-16&breakdown=dots&year=2029')
    const report = within(await screen.findByRole('region', { name: 'Inside the decision' }))
    expect(report.getByText(/17 Jun 2026 SEP has no 2029/)).toBeVisible()
    expect(report.getByRole('slider').querySelectorAll('circle')).toHaveLength(17)
    expect(report.getByText('No projection')).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Latest two SEPs' }))
    expect(screen.getByLabelText('First release')).toHaveValue('fomc-2026-09-16')
    expect(screen.getByLabelText('Second release')).toHaveValue('fomc-2026-12-09')
    fireEvent.change(report.getByLabelText('Projection horizon'), { target: { value: '2027' } })
    expect(report.getByText('+0.5 pp')).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(report.getByText('−0.5 pp')).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'All meetings' }))
    expect(report.getByRole('slider').querySelectorAll('circle')).toHaveLength(73)
    expect(report.getByText(/No new projections at 4 of 8 meetings/)).toBeVisible()
    fireEvent.change(screen.getByLabelText('Meeting type'), { target: { value: 'sep' } })
    expect(screen.getByRole('slider', { name: 'Release timeline' })).toHaveAttribute('aria-valuemax', '3')
    expect(report.queryByText(/No new projections/)).toBeNull()
    expect(report.getByRole('slider').querySelectorAll('circle')).toHaveLength(73)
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
    const empty = data.releases.find(row => row.slug === 'ppi-2026-01-14')!
    delete empty.context
    empty.firstActualText = null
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
    expect(ppi.items).toHaveLength(13)
    expect(ppi.items[0].row.referencePeriod).toBe('2025-11')
    expect(ppi.items[0].related).toBeUndefined()
    expect(ppi.items.slice(1).every(item => item.related?.row.referencePeriod === item.row.referencePeriod)).toBe(true)
    const aug = ppi.items.find(item => item.row.referencePeriod === '2026-08')!
    expect(aug.row.context?.cpiAtRelease).toMatchObject({ referencePeriod: '2026-07', monthly: 1 })
    expect(aug.related?.row.slug).toBe('cpi-2026-09-11')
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
          if (cat.key === 'boj' && typeof end === 'number' && !item.row.context?.currencies) {
            expect(value).toBeTypeOf('number')
            expect(data).toBeNull()
            continue
          }
          expect(data?.legs.length, item.row.slug + ' at ' + end).toBe(6)
          if (item.row.evidenceLabel.startsWith('Reconstructed')) expect(data?.total).toBeCloseTo(value!, 8)
          expect(data?.legs.map(leg => Math.abs(leg.bp))).toEqual(data?.legs.map(leg => Math.abs(leg.bp)).sort((a, b) => b - a))
        }
      }
    }
  })

  it('keeps archive-only results selectable, moves both readouts by keyboard and changes horizon', async () => {
    const get = show('cpi')
    const plot = await screen.findByRole('slider', { name: 'Release timeline' })
    expect(plot).toHaveAttribute('aria-valuemax', '11')
    const panel = within(screen.getByRole('region', { name: 'Selected release' }))
    expect(panel.getByText('The archived PLXY return uses different price samples.')).toBeVisible()
    fireEvent.keyDown(plot, { key: 'Home' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('13 Jan 2026, Actual +0.3%, Forecast unavailable, PLXY +15m unavailable'))
    expect(panel.getByRole('link')).toHaveAttribute('href', '/macro/cpi-2026-01-13')
    for (let i = 0; i < 3; i++) fireEvent.keyDown(plot, { key: 'ArrowRight' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('10 Apr 2026'))
    fireEvent.keyDown(plot, { key: 'ArrowRight' })
    expect(panel.getByText('PLXY · +15m').parentElement).toHaveTextContent('−0.043%')
    fireEvent.keyDown(plot, { key: 'End' })
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('10 Dec 2026'))
    fireEvent.click(screen.getByRole('button', { name: '+60m' }))
    expect(panel.getByText('PLXY · +60m').parentElement).toHaveTextContent('+0.228%')
    // Real Earnings is a related publication for all 12 months.
    expect(screen.queryByRole('checkbox', { name: /Exclude overlaps/ })).toBeNull()
    expect(get).toHaveBeenCalledTimes(2)
  })

  it('excludes independent overlapping releases without changing the full archive', async () => {
    show('ppi')
    const plot = await screen.findByRole('slider')
    expect(plot).toHaveAttribute('aria-valuemax', '12')
    const filter = screen.getByRole('checkbox', { name: 'Exclude overlaps (2)' })
    fireEvent.click(filter)
    expect(plot).toHaveAttribute('aria-valuemax', '10')
    fireEvent.click(filter)
    expect(plot).toHaveAttribute('aria-valuemax', '12')
  })

  it('explains why the suggested pair was chosen without filtering the payroll history', async () => {
    show('nfp')
    const plot = await screen.findByRole('slider')
    expect(plot).toHaveAttribute('aria-valuemax', '11')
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
    expect(screen.getAllByText('Omitted*')).toHaveLength(2)
    expect(screen.getByText(/Oct 2025 base for annual comparisons/)).toBeVisible()
    fireEvent.change(second, { target: { value: 'cpi-2026-07-14' } })
    expect(screen.getByRole('link', { name: 'Open 14 Jul 2026 replay' })).toHaveAttribute('href', '/macro/cpi-2026-07-14')
    fireEvent.click(screen.getByRole('button', { name: 'Reset' }))
    expect(first).toHaveValue('cpi-2026-05-12')
    expect(second).toHaveValue('cpi-2026-10-14')
  })

  it('compares PPI sector rates without using future CPI or subtracting differently adjusted products', async () => {
    show('ppi', '?a=ppi-2026-09-10&b=ppi-2026-12-15&breakdown=final-demand')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const cells = (name: RegExp) => within(report.getByRole('row', { name })).getAllByRole('cell').map(cell => cell.textContent)
    const click = (name: string) => { fireEvent.click(report.getByRole('button', { name })) }
    expect(await screen.findByText(/11 Sept · Later/)).toBeVisible()
    const known = within(screen.getByRole('row', { name: /Latest CPI at release/ }))
    expect(known.getByRole('link', { name: /Jul 2026/ })).toHaveAttribute('href', '/macro/cpi-2026-08-12')
    expect(cells(/^Goods \+/)).toEqual(['+1.1%', '−1.4%', '−2.5 pp'])
    expect(cells(/^Construction/)).toEqual(['0.0%', '+0.1%', '+0.1 pp'])
    expect(report.queryByRole('button', { name: 'Effect' })).toBeNull()
    click('Weight')
    expect(cells(/^Goods 29/)).toEqual(['29.028%', '29.028%', '0.000 pp'])
    fireEvent.change(screen.getByLabelText('First release'), { target: { value: 'ppi-2026-01-30' } })
    expect(cells(/^Goods 29/)).toEqual(['29.686%', '29.028%', '−0.658 pp'])
    click('Products')
    click('Foods')
    expect(cells(/^Fresh and dry vegetables/)).toEqual(['NSA−20.4%', 'SA−26.6%', '—'])
    expect(cells(/^Gasoline/)).toEqual(['SA−1.0%', 'SA−15.6%', '−14.6 pp'])
    click('Annual')
    expect(cells(/^Fresh and dry vegetables/)).toEqual(['−5.9%', '+9.0%', '+14.9 pp'])
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(cells(/^Fresh and dry vegetables/)).toEqual(['+9.0%', '−5.9%', '−14.9 pp'])
    click('Inputs')
    expect(cells(/^Unprocessed goods/)[0]).toBe('+11.2%')
    click('Service watch')
    click('Monthly')
    expect(cells(/Portfolio management/)).toEqual(['NSA−0.1%', 'NSA+2.0%', '+2.1 pp'])
  })

  it('matches PPI revision ages, shows the seasonal update, and follows a single series across all months', async () => {
    show('ppi', '?a=ppi-2026-02-12&b=ppi-2026-07-15&breakdown=revisions')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const prior = report.getByRole('row', { name: /^1 month prior/ })
    expect(prior).toHaveTextContent(/Dec 2025.*\+0.5% → \+0.4%.*May 2026.*\+1.1% → \+0.6%.*−0.4 pp/)
    expect(report.getByRole('row', { name: /^12 months prior/ })).toHaveTextContent(/Jan 2025.*\+0.7% → \+0.6%/)
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(prior).toHaveTextContent(/\+0.4 pp$/)
    fireEvent.click(report.getByRole('button', { name: 'All months' }))
    expect(report.getByLabelText('Historical measure')).toHaveValue('all')
    expect(report.getByText('12 of 13 months with a later estimate')).toBeVisible()
    expect(report.getByRole('row', { name: /^Nov 2026/ })).toHaveTextContent('−0.1%——')
    expect(report.getByRole('row', { name: /^May 2026/ })).toHaveTextContent('+1.1%+0.5%−0.6 pp')
    fireEvent.click(report.getByRole('button', { name: 'May 2026' }))
    const trail = within(report.getByRole('list', { name: 'May 2026 publication history' }))
    expect(trail.getAllByRole('listitem')).toHaveLength(7)
    expect(trail.getAllByRole('listitem')[1]).toHaveTextContent(/15 Jul 2026.*\+0.6%.*−0.5 pp/)
    expect(trail.getAllByRole('listitem')[2]).toHaveTextContent(/13 Aug 2026.*\+0.5%.*−0.1 pp/)
    expect(trail.getByRole('link', { name: /15 Jul/ })).toHaveAttribute('href', '/macro/ppi-2026-07-15?breakdown=revisions')
    fireEvent.change(report.getByLabelText('Historical measure'), { target: { value: 'lag1' } })
    expect(report.getByText('12 of 13 months comparable')).toBeVisible()
    fireEvent.change(report.getByLabelText('Revision series'), { target: { value: 'trade' } })
    expect(report.getByRole('row', { name: /^Nov 2026/ })).toHaveTextContent(/−1.1 pp.*Oct 2026.*−0.2% → −1.3%/)
    expect(report.getByRole('row', { name: /^Nov 2025/ })).toHaveTextContent('First')
    expect(report.getByRole('link', { name: 'Nov 2026' })).toHaveAttribute('href', '/macro/ppi-2026-12-15?breakdown=revisions&metric=trade')
    fireEvent.click(report.getByRole('button', { name: 'Products' }))
    fireEvent.change(report.getByLabelText('Historical measure'), { target: { value: 'gasoline' } })
    expect(report.getByText('13 of 13 months reported')).toBeVisible()
    expect(report.getByRole('row', { name: /^Nov 2026/ })).toHaveTextContent('−15.6%')
    fireEvent.click(screen.getByRole('checkbox', { name: /Goods and services moved in opposite directions \(4 of 13\)/ }))
    expect(report.getByText('4 of 4 months reported')).toBeVisible()
    expect(report.getAllByRole('row')).toHaveLength(5)
    expect(report.queryByRole('link', { name: 'Mar 2026' })).toBeNull()
    fireEvent.click(report.getByRole('button', { name: 'Revisions' }))
    expect(report.getByRole('row', { name: /^Jan 2026/ })).toHaveTextContent('+0.5%+0.6%+0.1 pp')
    fireEvent.click(report.getByRole('button', { name: 'Jan 2026' }))
    const january = within(report.getByRole('list', { name: 'Jan 2026 publication history' }))
    expect(january.getByRole('link', { name: /14 Apr/ })).toHaveAttribute('href', '/macro/ppi-2026-04-14?breakdown=revisions')
    fireEvent.change(report.getByLabelText('Revision series'), { target: { value: 'trade' } })
    expect(report.getByRole('button', { name: 'Jan 2026' }).closest('tr')).toHaveTextContent('+2.5%+2.0%−0.5 pp')
  })

  it('compares matching CPI prints using two independent partitions, a common bar scale and reversible signed differences', async () => {
    show('cpi')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const leaders = within(screen.getByRole('complementary'))
    expect(leaders.getByText('Housing').parentElement).toHaveTextContent('Apr 2026Housing+0.308 pp')
    expect(leaders.getByText('Transportation').parentElement).toHaveTextContent('Sep 2026Transportation+0.419 pp')
    const gas = report.getByRole('row', { name: /Gasoline/ })
    const cells = (row: HTMLElement) => within(row).getAllByRole('cell').map(cell => cell.textContent)
    expect(cells(gas)).toEqual(['+0.198 pp', '+0.337 pp', '+0.139 pp'])
    const bars = gas.querySelectorAll<HTMLElement>('[aria-hidden=true] i')
    expect(bars).toHaveLength(2)
    expect(parseFloat(bars[0].style.width) / parseFloat(bars[1].style.width)).toBeCloseTo(198 / 337)
    expect(bars[0].style.left).toBe('50%')
    fireEvent.click(screen.getByRole('button', { name: 'Swap dates' }))
    expect(cells(gas)).toEqual(['+0.337 pp', '+0.198 pp', '−0.139 pp'])
    fireEvent.click(report.getByRole('button', { name: 'Rate' }))
    expect(cells(gas)).toEqual(['+9.1%', '+5.4%', '−3.7 pp'])
    fireEvent.click(report.getByRole('button', { name: 'Weight' }))
    expect(cells(gas)).toEqual(['3.853%', '3.573%', '−0.280 pp'])
    fireEvent.click(report.getByRole('button', { name: 'Spending' }))
    fireEvent.click(report.getByRole('button', { name: 'Effect' }))
    expect(cells(report.getByRole('row', { name: /Transportation/ }))).toEqual(['+0.419 pp', '+0.228 pp', '−0.191 pp'])
    expect(report.queryByText('Gasoline')).toBeNull()
    fireEvent.click(screen.getByRole('button', { name: 'Latest two' }))
    expect(screen.getByLabelText('First release')).toHaveValue('cpi-2026-11-10')
    expect(screen.getByLabelText('Second release')).toHaveValue('cpi-2026-12-10')
    fireEvent.click(report.getByRole('button', { name: 'Real pay' }))
    expect(cells(report.getByRole('row', { name: /Real hourly pay · y\/y/ }))).toEqual(['—', '−0.7%', '—'])
  })

  it('compares annualized rates using a separate dated vintage and shows incomplete trend windows', async () => {
    show('cpi', '?a=cpi-2026-11-10&b=cpi-2026-12-10&breakdown=trend')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    expect(report.getByText(/Index data as of .*May include revisions/)).toBeVisible()
    expect(report.getByRole('row', { name: /All items · 3m annualized/ })).toHaveTextContent(/\+5\.72%.*\+3\.72%.*−2\.00 pp/)
    expect(report.getByRole('row', { name: /Core index/ })).toHaveTextContent(/339\.900.*340\.732.*\+0\.832/)
    expect(report.getByRole('link', { name: /FRED · Core/ })).toHaveAttribute('href', 'https://fred.stlouisfed.org/data/CPILFESL')
    fireEvent.click(report.getByRole('button', { name: 'All months' }))
    expect(report.getByText('10 of 12 months available')).toBeVisible()
    fireEvent.change(report.getByRole('combobox', { name: 'Historical measure' }), { target: { value: 'core6' } })
    expect(report.getByText('7 of 12 months available')).toBeVisible()
    expect(report.getByRole('row', { name: /Apr 2026/ })).toHaveTextContent('—')
    expect(report.getByRole('row', { name: /Nov 2026/ })).toHaveTextContent('+2.76%')
  })

  it.each([
    ['nfp', 'Private and total jobs', ['2026-07', '2026-11']],
    ['cpi', 'Energy and core', ['2026-01', '2026-07', '2026-11']],
  ] as const)('filters %s by opposing economic signs independent of price or forecast coverage', async (key, label, months) => {
    const study = seriesStudy(snapshot(key), new URLSearchParams('mix=opposed'))
    expect(study.items.map(i => i.row.referencePeriod)).toEqual(months)
    show(key)
    const filter = await screen.findByRole('checkbox', { name: new RegExp(label) })
    fireEvent.click(filter)
    expect(screen.getByText(/of 12 reports with a breakdown/)).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Selected months' }))
    const report = within(screen.getByRole('region', { name: 'Inside the release' }))
    expect(report.getAllByRole('row')).toHaveLength(months.length + 1)
    fireEvent.click(filter)
    expect(report.getAllByRole('row')).toHaveLength(13)
  })

  it('compares two early BLS reports directly without adding a price, forecast or missing monthly difference', async () => {
    show('cpi', '?a=cpi-2026-01-13&b=cpi-2026-02-13&breakdown=components&metric=rate')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const insurance = report.getByRole('row', { name: /Motor vehicle insurance/ })
    expect(within(insurance).getAllByText('—')).toHaveLength(2)
    expect(screen.getByRole('link', { name: 'Open 13 Jan 2026 report' })).toHaveAttribute('href', '/macro/cpi-2026-01-13')
    expect(screen.queryByRole('region', { name: 'Dollar breadth' })).toBeNull()
  })

  it('preserves the comparison while drilling into public education, revisions and pay precision', async () => {
    show('nfp', '?a=nfp-2026-08-07&b=nfp-2026-09-04&breakdown=industries')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    for (const name of ['Government', 'Local government']) fireEvent.click(report.getByRole('button', { name }))
    const local = report.getByRole('row', { name: /Local education/ })
    expect(within(local).getAllByRole('cell').map(cell => cell.textContent)).toEqual(['−49.6k', '+41.9k', '+91.5k'])
    expect(local.querySelector<HTMLElement>('.report-bar i')?.style.right).toBe('50%')
    fireEvent.click(report.getByRole('button', { name: 'Revisions' }))
    expect(report.getByRole('row', { name: /Combined revision/ })).toHaveTextContent('−103k')
    fireEvent.click(report.getByRole('button', { name: 'Pay & hours' }))
    const monthly = report.getByRole('row', { name: /Hourly pay · m\/m/ })
    expect(within(monthly).getAllByText('—')).toHaveLength(2)
    expect(report.getByText('+$0.02')).toBeVisible()
    expect(screen.getByLabelText('First release')).toHaveValue('nfp-2026-08-07')
  })

  it('traces one CPI series across all months, excluding missing rates from coverage and keeping observed effects', async () => {
    show('cpi', '?history=insurance&breakdown=components&metric=rate')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const measure = report.getByRole('combobox', { name: 'Historical measure' })
    expect(measure).toHaveValue('insurance')
    expect(report.getAllByRole('row')).toHaveLength(13)
    expect(report.getByText('11 of 12 months reported')).toBeVisible()
    const december = report.getByRole('row', { name: /Dec 2025/ })
    expect(december).toHaveTextContent('—')
    expect(within(december).getByRole('link')).toHaveAttribute('href', '/macro/cpi-2026-01-13?breakdown=components')
    fireEvent.click(report.getByRole('button', { name: 'Effect' }))
    expect(december).toHaveTextContent('−0.012 pp')
    expect(report.getByText('12 of 12 months reported')).toBeVisible()
    fireEvent.change(measure, { target: { value: 'gasoline' } })
    expect(report.getByRole('row', { name: /Mar 2026/ })).toHaveTextContent('+0.644 pp')
    expect(report.getByRole('row', { name: /Nov 2026/ })).toHaveTextContent('−0.347 pp')
    fireEvent.click(report.getByRole('button', { name: 'Two releases' }))
    expect(report.getByRole('row', { name: /Gasoline/ })).toHaveTextContent('+0.139 pp')
  })

  it('keeps reference months and published industry changes separate in payroll history', async () => {
    show('nfp')
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    fireEvent.click(report.getByRole('button', { name: 'All months' }))
    const measure = report.getByRole('combobox', { name: 'Historical measure' })
    fireEvent.change(measure, { target: { value: 'localEducation' } })
    expect(report.getByRole('row', { name: /Jul 2026/ })).toHaveTextContent('−49.6k')
    expect(report.getByRole('row', { name: /Aug 2026/ })).toHaveTextContent('+41.9k')
    fireEvent.click(report.getByRole('button', { name: 'Revisions' }))
    fireEvent.change(measure, { target: { value: 'net' } })
    expect(report.getByRole('row', { name: /Jul 2026/ })).toHaveTextContent('−23k−103k')
  })

  it('keeps decision, Tokyo and press timings separate and falls back for day-only archives', async () => {
    show('boj')
    const plot = await screen.findByRole('slider')
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('+15m +0.011%'))
    const other = within(screen.getByRole('region', { name: 'Other BoJ windows' }))
    expect(other.getByText(/No currency split for the \+15m decision/)).toBeVisible()
    expect(other.getByRole('row', { name: /Tokyo/ })).toHaveTextContent('+0.035%')
    expect(other.getByRole('row', { name: /Conference/ })).toHaveTextContent('+0.139%')
    fireEvent.click(screen.getByRole('button', { name: 'Tokyo' }))
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('Tokyo +0.035%'))
    expect(screen.getByText('02:31–04:30 UTC')).toBeInTheDocument()
    expect(screen.getByText('JPY contribution · Tokyo')).toBeVisible()
    expect(screen.getByRole('link', { name: /Replay 18 Dec 2026 BoJ/ })).toHaveAttribute('href', '/macro/boj-2026-12-18?window=tokyo')
    fireEvent.click(screen.getByRole('button', { name: 'Conference' }))
    expect(plot).toHaveAttribute('aria-valuetext', expect.stringContaining('Presser +60m +0.139%'))
    expect(screen.getByRole('link', { name: /Next BoJ/ })).toHaveAttribute('href', '/macro/boj-2027-01-22')
    const legacy = snapshot('boj')
    for (const row of legacy.releases) {
      row.timingPrecision = 'day_only'
      row.effectiveAt = null
      if (row.context?.session) {
        row.context.currencies = row.context.session.currencies
        delete row.context.session.currencies
      }
    }
    const study = seriesStudy(legacy, new URLSearchParams('end=15'))
    expect(study.end).toBe('Tokyo')
    expect(breakdown(study.items.at(-1)!, 'Tokyo')?.legs.length).toBe(6)
    expect(study.items.every(item => reaction(item, 15) === null)).toBe(true)
  })

  it('shows the main study when the comparison source fails', async () => {
    show('ppi', '', 'cpi')
    expect(await screen.findByText(/CPI comparison is unavailable/)).toBeVisible()
    expect(screen.getByRole('slider')).toHaveAttribute('aria-valuemax', '12')
    expect(screen.getByText('Latest CPI at release')).toBeVisible()
    expect(screen.getByRole('button', { name: 'Retry' })).toBeEnabled()
  })
})

describe('Personal consumption and GDP comparisons', () => {
  it('switches from GDP revisions within a quarter to the same estimate across quarters', async () => {
    show('gdp', '?a=gdp-2026-11-25&b=gdp-2026-12-23&breakdown=revisions', undefined, backfill('gdp'))
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    const brief = screen.getByRole('region', { name: 'AI comparison' })
    expect(brief).toHaveTextContent('GDP revision · Third − Second = 0.0 pp')
    expect(report.getByRole('row', { name: /Real GDP/ })).toHaveTextContent('0.0 pp')
    expect(report.getByRole('row', { name: /Inventory change/ })).toHaveTextContent('pp')
    fireEvent.click(screen.getByRole('button', { name: 'Same estimate last quarter' }))
    expect(screen.getByLabelText('First release')).toHaveValue('gdp-2026-09-30')
    expect(brief).toHaveTextContent('Real GDP · 23 Dec − 30 Sept = +2.1 pp')
    fireEvent.click(report.getByRole('button', { name: 'All estimates' }))
    const matrix = report.getByRole('table', { name: /Real GDP by quarter and estimate/ })
    expect(within(matrix).getByRole('row', { name: /Q3 2026/ })).toHaveTextContent(/3.4%.*4.3%.*4.3%/)
    fireEvent.change(screen.getByLabelText('GDP estimate'), { target: { value: 'advance' } })
    expect(within(matrix).getByRole('row', { name: /Q1 2026/ })).toHaveTextContent(/2.0%.*—.*—/)
    expect(within(matrix).getAllByRole('link')).toHaveLength(4)
    expect(screen.getByRole('button', { name: 'Selected estimates' })).toHaveAttribute('aria-pressed', 'true')
  })

  it('shows original PCE components, rates and first-to-latest spending revisions with dated links', async () => {
    show('pce', '?a=pce-2026-11-25&b=pce-2026-12-23', undefined, backfill('pce'))
    const report = within(await screen.findByRole('region', { name: 'Inside the release' }))
    expect(report.getByRole('row', { name: /^Goods / })).toHaveTextContent('−0.17 pp')
    fireEvent.click(report.getByRole('button', { name: 'Rate' }))
    expect(report.getByRole('row', { name: /^Goods / })).toHaveTextContent('−0.6%')
    fireEvent.click(report.getByRole('button', { name: 'Spending' }))
    expect(report.getByRole('row', { name: /^Goods / })).toHaveTextContent('+0.8%')
    fireEvent.click(report.getByRole('button', { name: 'Households' }))
    expect(report.getByRole('row', { name: /Real disposable income/ })).toBeVisible()
    fireEvent.click(report.getByRole('button', { name: 'Revisions' }))
    fireEvent.change(report.getByLabelText('Revision measure'), { target: { value: 'realSpending' } })
    fireEvent.click(report.getByRole('button', { name: 'All months' }))
    expect(report.getByRole('row', { name: /Oct 2026/ })).toHaveTextContent(/0.0%.*−0.1%.*−0.1 pp/)
    expect(report.getByRole('row', { name: /Nov 2026/ })).toHaveTextContent(/—.*—/)
    fireEvent.click(report.getByRole('button', { name: 'Oct 2026' }))
    const history = within(report.getByRole('list', { name: 'Oct 2026 publication history' }))
    expect(history.getAllByRole('link')).toHaveLength(2)
    expect(history.getByRole('link', { name: /23 Dec/ })).toHaveAttribute('href',
      '/macro/pce-2026-12-23?breakdown=revisions&metric=realSpending')
  })

  it.each(['pce', 'gdp'] as const)('compares dated paths for %s without filling a missing PLXY minute', async key => {
    show(key, '?a=' + key + '-2026-11-25&b=' + key + '-2026-12-23&end=60', undefined, backfill(key))
    const panel = within(await screen.findByRole('region', { name: 'PLXY comparison' }))
    const chart = panel.getByRole('img', { name: /through \+60m for 2 releases/ })
    expect(chart.querySelectorAll('polyline:not([opacity])')).toHaveLength(2)
    fireEvent.keyDown(chart, { key: 'End' })
    expect(panel.getByRole('status')).toHaveTextContent('+60m')
    expect(panel.getByRole('status')).toHaveTextContent('25 Nov')
    expect(panel.getByRole('status')).toHaveTextContent('23 Dec')
    fireEvent.keyDown(chart, { key: 'Escape' })
    expect(panel.queryByRole('status')).toBeNull()
    fireEvent.change(screen.getByLabelText('First release'), { target: { value: key + '-2026-02-20' } })
    expect(panel.getByRole('img', { name: /through \+60m for 1 release/ })).toBeVisible()
    expect(panel.getByText('Unavailable')).toBeVisible()
    fireEvent.change(screen.getByLabelText('Second release'), { target: { value: key + '-2026-03-13' } })
    expect(panel.queryByRole('img')).toBeNull()
    expect(panel.getAllByText('Unavailable')).toHaveLength(2)
    expect(screen.getByRole('region', { name: 'AI comparison' })).toBeVisible()
  })
})
