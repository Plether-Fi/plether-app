import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter, useLocation } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { WeeklyResultsPage } from './WeeklyResultsPage'
import { account, input } from '../test/divisions'
import { publishWeek } from '../divisions/engine'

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
