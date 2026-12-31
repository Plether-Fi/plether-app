import { fireEvent, render, screen, within } from '@testing-library/react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { MemoryRouter, useLocation } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { WeeklyResultsPage } from './WeeklyResultsPage'
import { account, input } from '../test/divisions'
import { publishWeek } from '../divisions/engine'
import type { DivisionPublication } from '../divisions/types'
import { useI18n } from '../i18n'
import { LocaleProvider } from '../i18n/LocaleProvider'

const historyQuery = vi.hoisted(() => vi.fn())
vi.mock('../divisions/query', () => ({ useDivisionsHistory: historyQuery }))
const first = publishWeek(input(0, []), null)
const latest = publishWeek(input(1, [account(1, { displayName: 'Alice' }), account(2, { displayName: 'Bob' })]), first)
const firstCursor = String(Date.parse(first.week.startsAt) / 1000)
const latestCursor = String(Date.parse(latest.week.startsAt) / 1000)

beforeEach(() => {
  historyQuery.mockImplementation((week: string | null) => ({ data: week === firstCursor
    ? { publication: first, olderCursor: null, newerCursor: latestCursor }
    : { publication: latest, olderCursor: firstCursor, newerCursor: null },
  }))
})

function Location() { return <output aria-label="Current URL">{useLocation().search}</output> }
function show(path = '/results') { render(<MemoryRouter initialEntries={[path]}><WeeklyResultsPage /><Location /></MemoryRouter>) }

function GermanSwitch() {
  const { selectLocale } = useI18n()
  return <button onClick={() => void selectLocale('de-DE')}>Deutsch</button>
}

function showPilot(cursor: string, publication?: DivisionPublication) {
  const client = new QueryClient()
  const key = ['insights', 'divisions', 'history', cursor]
  if (publication) client.setQueryData(key, { publication, olderCursor: firstCursor, newerCursor: null })
  render(
    <MemoryRouter initialEntries={[`/results?week=${cursor}`]}>
      <QueryClientProvider client={client}>
        <LocaleProvider initial="en">
          <GermanSwitch />
          <WeeklyResultsPage />
          <Location />
        </LocaleProvider>
      </QueryClientProvider>
    </MemoryRouter>,
  )
  return { client, key }
}

describe('weekly results language switch', () => {
  it('keeps the filtered historical publication, ranking, settlement unit and cache entry', async () => {
    const { useDivisionsHistory } = await vi.importActual<typeof import('../divisions/query')>('../divisions/query')
    historyQuery.mockImplementation(useDivisionsHistory)
    const { client, key } = showPilot(latestCursor, {
      ...latest,
      scoringRelease: { router: `0x${'1'.repeat(40)}`, version: 'v1.3.1', assetSymbol: 'USDC' },
    })
    const cached = client.getQueryData(key)
    const field = screen.getByRole('searchbox', { name: 'Search results' })
    fireEvent.change(field, { target: { value: '@BOB' } })
    const table = screen.getByRole('table')
    const rank = table.querySelector('[data-field=rank]')
    expect(rank).toHaveTextContent('1')
    expect(table).toHaveTextContent('+10,000.00 mock USDC')
    expect(table).not.toHaveTextContent('Alice')
    expect(screen.getByText(/Published .*2 traders/)).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Deutsch' }))
    await screen.findByRole('heading', { name: 'Frühere Wochenergebnisse' })
    expect(screen.getByRole('heading', { name: /Woche bis 23\. Okt.*2026.*21:00 UTC/ })).toBeInTheDocument()
    expect(screen.getByText(/Veröffentlicht .*2 Trader/)).toBeInTheDocument()
    expect(screen.getByRole('searchbox', { name: 'Ergebnisse durchsuchen' })).toBe(field)
    expect(field).toHaveValue('@BOB')
    expect(screen.getByLabelText('Current URL')).toHaveTextContent(`?week=${latestCursor}`)
    expect(screen.getByRole('table')).toBe(table)
    expect(table).not.toHaveTextContent('Alice')
    expect(table).toHaveTextContent('+10.000,00 mock USDC')
    expect(table).toHaveTextContent('Eisen → Bronze')
    expect(within(table).getByRole('link', { name: `Trader ${account(2).address} anzeigen` }))
      .toHaveAttribute('href', `/divisions/wallets/${account(2).address}`)
    expect(rank).toHaveTextContent('1')
    expect(rank).toHaveAttribute('data-label', 'Rang')
    expect(table.querySelector('[data-field=return]')).toHaveAttribute('data-label', 'Wochenrendite')
    expect(table.querySelector('[data-field=return]')).toHaveTextContent(/\+10,00\s*%/)
    expect(table.querySelector('[data-field=return]')).toHaveClass('text-positive')
    expect(client.getQueryCache().getAll().map(query => query.queryKey)).toEqual([key])
    expect(client.getQueryData(key)).toBe(cached)
  })

  it('keeps empty week navigation available after switching', async () => {
    showPilot(firstCursor)
    fireEvent.click(screen.getByRole('button', { name: 'Deutsch' }))
    await screen.findByText('Keine Trader in dieser Woche')
    expect(screen.getByText(/Veröffentlicht .*0 Trader/)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Nächste Woche →' })).toHaveAttribute('href', `/results?week=${latestCursor}`)
    expect(screen.getByLabelText('Current URL')).toHaveTextContent(`?week=${firstCursor}`)
  })

  it('distinguishes zero from unavailable returns and keeps both neutral', async () => {
    const publication = publishWeek(input(1, [
      account(1, { closingEquityAssets: '100000000000' }),
      account(2, { startingEquityAssets: '0' }),
    ]), first)
    historyQuery.mockReturnValue({ data: { publication, olderCursor: firstCursor, newerCursor: null } })
    showPilot(latestCursor)
    fireEvent.click(screen.getByRole('button', { name: 'Deutsch' }))
    const table = await screen.findByRole('table', { name: /Wochenrenditen/ })
    const [zero, unavailable] = table.querySelectorAll('[data-field=return]')
    expect(zero).toHaveTextContent(/^0,00\s*%$/)
    expect(unavailable).toHaveTextContent('—')
    for (const cell of [zero, unavailable]) expect(cell).toHaveClass('text-content-secondary')
    expect(within(table).getAllByTitle('Eisen')[0].querySelector('img')).toHaveAttribute('src', '/divisions/badges/iron.svg')
  })

  it('keeps saved data and the retry action on refresh failure', async () => {
    const refetch = vi.fn()
    const publication = publishWeek(input(1, [account(1, { closingEquityAssets: '99000000000' })]), first)
    historyQuery.mockReturnValue({ data: { publication, olderCursor: firstCursor, newerCursor: null }, isError: true, refetch })
    showPilot(latestCursor)
    expect(screen.getByText(/Published .*1 trader$/)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Deutsch' }))
    await screen.findByText(/Aktualisierung fehlgeschlagen/)
    const weeklyReturn = screen.getByRole('table').querySelector('[data-field=return]')
    expect(weeklyReturn).toHaveTextContent(/-1,00\s*%/)
    expect(weeklyReturn).toHaveClass('text-negative')
    fireEvent.click(screen.getByRole('button', { name: 'Erneut versuchen' }))
    expect(refetch).toHaveBeenCalledOnce()
  })
})

describe('published weekly results', () => {
  it('opens the latest week, preserves its badges and filters wallet/Discord names', () => {
    show()
    expect(screen.getByRole('heading', { name: 'Last week’s results' })).toBeInTheDocument()
    expect(screen.getByRole('heading', { name: /Week ending 23 Oct 2026/ })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Newer week →' })).toBeDisabled()
    const table = screen.getByRole('table')
    expect(within(table).getAllByText('Bronze')).toHaveLength(2)
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: '@BOB' } })
    expect(table).toHaveTextContent('Bob')
    expect(table).not.toHaveTextContent('Alice')
    expect(screen.getByText('Alice, Bob')).toBeInTheDocument()
    expect(within(table).getByRole('link', { name: `View trader ${account(2).address}` })).toHaveAttribute('href', `/divisions/wallets/${account(2).address}`)
  })
  it('navigates older and newer weeks with bookmarkable URLs, including an empty oldest week', () => {
    show()
    fireEvent.click(screen.getByRole('link', { name: '← Older week' }))
    expect(screen.getByLabelText('Current URL')).toHaveTextContent(`?week=${firstCursor}`)
    expect(screen.getByRole('heading', { name: /Week ending 16 Oct 2026/ })).toBeInTheDocument()
    expect(screen.getByText('No traders this week')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '← Older week' })).toBeDisabled()
    fireEvent.click(screen.getByRole('link', { name: 'Newer week →' }))
    expect(screen.getByLabelText('Current URL')).toHaveTextContent(`?week=${latestCursor}`)
    expect(screen.getByRole('heading', { name: /Week ending 23 Oct 2026/ })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('link', { name: 'Latest results' }))
    expect(screen.getByRole('heading', { name: 'Last week’s results' })).toBeInTheDocument()
    expect(screen.getByLabelText('Current URL')).toBeEmptyDOMElement()
  })
  it('opens an older week directly and leaves navigation available when search finds nothing', () => {
    show(`/results?week=${firstCursor}`)
    expect(historyQuery).toHaveBeenCalledWith(firstCursor)
    expect(screen.getByText('No traders this week')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('link', { name: 'Newer week →' }))
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'missing' } })
    expect(screen.getByText('No traders found')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: '← Older week' })).toBeInTheDocument()
  })
  it('retains saved results during a failed refresh and retries', () => {
    const refetch = vi.fn()
    historyQuery.mockReturnValue({ data: { publication: latest, olderCursor: firstCursor, newerCursor: null }, isError: true, refetch })
    show()
    expect(screen.getByRole('table')).toBeInTheDocument()
    expect(screen.getByText(/Could not refresh results/)).toHaveTextContent('Could not refresh results')
    fireEvent.click(screen.getByRole('button', { name: 'Retry' }))
    expect(refetch).toHaveBeenCalledOnce()
  })
  it('distinguishes an unavailable week from a history with no publications', () => {
    historyQuery.mockReturnValue({ isError: true, error: new Error('This week has not been published.'), refetch: vi.fn() })
    show('/results?week=0')
    expect(screen.getByText('Weekly results are unavailable')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Latest results' })).toHaveAttribute('href', '/results')
    expect(screen.queryByText('No published results yet')).not.toBeInTheDocument()
  })
  it('shows an explicit pre-publication state', () => {
    historyQuery.mockReturnValue({ data: { publication: null, olderCursor: null, newerCursor: null } })
    show()
    expect(screen.getByText('No published results yet')).toBeInTheDocument()
    expect(screen.queryByRole('navigation', { name: 'Results weeks' })).not.toBeInTheDocument()
  })

  it('shows the fixed contract version without a selector and keeps historical wallet links', () => {
    const publication = { ...latest, scoringRelease: { router: `0x${'1'.repeat(40)}`, version: 'v1.3.1', assetSymbol: 'USDC' } }
    historyQuery.mockReturnValue({ data: { publication, olderCursor: firstCursor, newerCursor: null } })
    show()
    expect(screen.getByText('Contract version v1.3.1 · Fixed for this week')).toBeInTheDocument()
    expect(screen.queryByRole('combobox')).not.toBeInTheDocument()
    const table = screen.getByRole('table')
    expect(within(table).getAllByText('Bronze')).toHaveLength(2)
    expect(within(table).getAllByText(/mock USDC$/)).toHaveLength(2)
    expect(within(table).getAllByRole('link')).toHaveLength(2)
    expect(screen.getByRole('link', { name: '← Older week' })).toHaveAttribute('href', `/results?week=${firstCursor}`)
  })

  it('removes a legacy contract selector from bookmarked URLs while retaining the week', () => {
    show(`/results?week=${latestCursor}&releaseRouter=0x${'2'.repeat(40)}`)
    expect(screen.getByLabelText('Current URL')).toHaveTextContent(`?week=${latestCursor}`)
    expect(screen.getByLabelText('Current URL')).not.toHaveTextContent('releaseRouter')
    expect(historyQuery).toHaveBeenLastCalledWith(latestCursor)
    expect(screen.queryByRole('combobox')).not.toBeInTheDocument()
  })

  it('paginates large weekly standings tables and searches across all pages', () => {
    const manyAccounts = Array.from({ length: 120 }, (_, i) =>
      account(i + 1, { displayName: `Trader${String(i + 1)}` }),
    )
    const bigPub = publishWeek(input(1, manyAccounts), first)
    historyQuery.mockReturnValue({
      data: { publication: bigPub, olderCursor: firstCursor, newerCursor: null },
    })
    show()

    const table = screen.getByRole('table')
    // Header + 50 rows on page 1
    expect(within(table).getAllByRole('row')).toHaveLength(51)
    expect(screen.getByText(/Showing 1–50 of 120/i)).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Next →' }))
    expect(screen.getByText(/Showing 51–100 of 120/i)).toBeInTheDocument()

    fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'Trader120' } })
    expect(within(screen.getByRole('table')).getByText('@Trader120')).toBeInTheDocument()
    expect(screen.queryByRole('navigation', { name: 'Standings pagination' })).not.toBeInTheDocument()
  })
})
