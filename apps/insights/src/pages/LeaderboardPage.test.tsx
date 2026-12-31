import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { LeaderboardPage } from './LeaderboardPage'
import { chooseLanguage, LocaleHarness } from '../test/locales'
import { account, input } from '../test/divisions'
import { publishWeek } from '../divisions/engine'

const statsQuery = vi.hoisted(() => vi.fn())
const query = vi.hoisted(() => vi.fn())
const liveQuery = vi.hoisted(() => vi.fn())
const clock = vi.hoisted(() => ({ now: Date.parse('2026-10-12T12:00:00Z') }))
vi.mock('../divisions/query', () => ({ useDivisionsStats: statsQuery, useDivisions: query, useLiveDivisions: liveQuery }))
vi.mock('../hooks/useUtcNow', () => ({ useUtcNow: () => clock.now }))

beforeEach(() => {
  statsQuery.mockReturnValue({ data: { registeredWallets: 42 }, isError: false })
  clock.now = Date.parse('2026-10-12T12:00:00Z')
  query.mockReturnValue({ data: null, isLoading: false, isError: false })
  liveQuery.mockReturnValue({ data: { status: 'pending', weekStartsAt: '2026-10-11T21:00:00Z' }, isLoading: false, isError: false })
})

function show() { render(<MemoryRouter><LeaderboardPage /></MemoryRouter>) }

describe('Divisions leaderboard', () => {
  it('waits for network status before showing live controls or the archive', () => {
    liveQuery.mockReturnValue({ isLoading: true })
    const view = render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByLabelText('Loading')).toBeInTheDocument()
    expect(screen.queryByRole('link', { name: 'Link Discord and wallet' })).not.toBeInTheDocument()
    liveQuery.mockReturnValue({ data: { status: 'discontinued' }, isLoading: false })
    view.rerender(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByRole('heading', { name: /moved to Arbitrum One/ })).toBeVisible()
    expect(screen.queryByRole('searchbox')).not.toBeInTheDocument()
  })

  it('shows total Discord registrations before rankings exist, independently of search', () => {
    statsQuery.mockReturnValue({ data: { registeredWallets: 1234 } })
    show()
    const counter = screen.getByText('Wallets registered with Discord').closest('div')!
    expect(counter).toHaveTextContent('1,234')
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'missing' } })
    expect(counter).toHaveTextContent('1,234')
  })
  it('distinguishes a genuine zero registration count from loading and failed reads', () => {
    statsQuery.mockReturnValue({ data: { registeredWallets: 0 } })
    show()
    expect(screen.getByText('Wallets registered with Discord').closest('div')).toHaveTextContent('0')
  })
  it('shows unavailable and retries a failed count without blocking the leaderboard', () => {
    const refetch = vi.fn()
    statsQuery.mockReturnValue({ isError: true, refetch })
    show()
    expect(screen.getByText('Wallets registered with Discord').closest('div')).toHaveTextContent('Unavailable')
    expect(screen.getByRole('heading', { name: 'Live weekly leaderboard' })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Retry Discord registration count' }))
    expect(refetch).toHaveBeenCalledOnce()
  })

  it('shows launch rules without pretending September scores are weekly results', () => {
    show()
    expect(screen.getByRole('heading', { name: 'Plether Divisions' })).toBeInTheDocument()
    expect(screen.getByRole('heading', { name: 'Live weekly leaderboard' })).toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'Current release wallets' })).not.toBeInTheDocument()
    expect(screen.getByText(/Live weekly returns include every wallet/)).toBeInTheDocument()
    expect(screen.queryByText(/2\+ active days/)).not.toBeInTheDocument()
    expect(screen.queryByText('Total prize pool')).not.toBeInTheDocument()
    expect(screen.queryByRole('link', { name: /Enter competition/ })).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Link Discord and wallet' })).toHaveAttribute('href', '/register')
    expect(screen.getByText(/Discord role assignment is coming/)).toBeInTheDocument()
  })
  it('leads with live rankings when weekly results are unpublished', () => {
    clock.now = Date.parse('2026-10-19T12:00:00Z')
    liveQuery.mockReturnValue({ data: { status: 'ready', weekStartsAt: '2026-10-18T21:00:00Z', snapshotAt: '2026-10-19T12:00:00Z', snapshotBlock: '320000000', walletCount: 2, standings: [
      { address: '0x0000000000000000000000000000000000000001', rank: 1, weeklyReturnBps: 100, activeDays: 1 },
      { address: '0x0000000000000000000000000000000000000002', rank: 2, weeklyReturnBps: 50, activeDays: 1 },
    ] }, isLoading: false, isError: false })
    show()
    expect(screen.getByRole('heading', { name: 'Live weekly leaderboard' })).toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'Current release wallets' })).not.toBeInTheDocument()
    expect(screen.queryByText('Awaiting the first weekly publication')).not.toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'Weekly leaderboard' })).not.toBeInTheDocument()
    expect(screen.getByRole('table')).toHaveTextContent('0x0000…0001')
    expect(screen.getByRole('table')).toHaveTextContent('0x0000…0002')
  })
  it('keeps tied ranks in API order, raw filter values and wallet links while translating the table', async () => {
    const traders = ['zulu_fx', 'alpha_fx', 'idle_fx'].map((displayName, i) => account(i + 1, { displayName }))
    query.mockReturnValue({ data: publishWeek(input(0, traders), null) })
    liveQuery.mockReturnValue({ data: {
      status: 'ready', weekStartsAt: '2026-10-18T21:00:00Z', snapshotAt: '2026-10-19T12:00:00Z',
      snapshotBlock: '9007199254740993', walletCount: 3,
      standings: traders.map(({ address, displayName }, i) => ({
        address, discordUsername: displayName, rank: 1, weeklyReturnBps: 125, activeDays: i === 2 ? 1 : 2,
      })),
    } })
    render(<LocaleHarness path="/divisions"><LeaderboardPage /></LocaleHarness>)
    fireEvent.change(screen.getByLabelText('Search traders'), { target: { value: '_FX' } })
    fireEvent.change(screen.getByLabelText('Filter by tier'), { target: { value: 'Bronze' } })
    fireEvent.click(screen.getByRole('button', { name: 'Qualifying' }))
    const table = screen.getByRole('table')
    const links = () => within(table).getAllByRole('link').map(a => a.getAttribute('href'))
    const paths = links()
    expect(paths.filter(path => path?.startsWith('/divisions/wallets/'))).toEqual(
      traders.slice(0, 2).map(row => '/divisions/wallets/' + row.address),
    )
    await chooseLanguage('de-DE')
    expect(screen.getByLabelText('Trader suchen')).toHaveValue('_FX')
    expect(screen.getByRole('button', { name: 'Qualifiziert', pressed: true })).toBeInTheDocument()
    expect(screen.getByLabelText('Nach Stufe filtern')).toHaveValue('Bronze')
    expect(screen.getByText(/9\.007\.199\.254\.740\.993/)).toBeInTheDocument()
    expect(links()).toEqual(paths)
    const rows = within(table).getAllByRole('row').slice(1)
    expect(rows).toHaveLength(2)
    expect(rows[0]).toHaveTextContent('@zulu_fx')
    expect(rows[1]).toHaveTextContent('@alpha_fx')
    for (const row of rows) {
      expect(row.querySelector('[data-field=rank]')).toHaveTextContent('1')
      expect(row).toHaveTextContent('+1,25 %')
    }
    await chooseLanguage('ar-XB')
    expect(links()).toEqual(paths)
    expect(document.documentElement.dir).toBe('rtl')
  })

  it('keeps earned badges across contract upgrades without deriving tiers from live returns', () => {
    const publication = publishWeek(input(0, [account(1)]), null)
    query.mockReturnValue({ data: { ...publication, scoringRelease: { router: `0x${'1'.repeat(40)}`, version: 'v1.3.1', assetSymbol: 'USDC' } } })
    liveQuery.mockReturnValue({ data: { status: 'ready', scoringRelease: { router: `0x${'2'.repeat(40)}`, version: 'v2.0.0', assetSymbol: 'USDG' }, walletCount: 2, standings: [
      { address: account(2).address, discordUsername: null, rank: 1, weeklyReturnBps: 5000, activeDays: 5 },
      { address: account(1).address, discordUsername: 'mellboi', rank: 2, weeklyReturnBps: -100, activeDays: 0 },
    ] } })
    show()
    const table = screen.getByRole('table', { name: /Provisional weekly ranks/ })
    expect(within(table).getByRole('columnheader', { name: 'Discord handle' })).toBeInTheDocument()
    expect(within(table).getByRole('columnheader', { name: 'Current badge' })).toBeInTheDocument()
    const rows = within(table).getAllByRole('row')
    expect(rows[1]).toHaveTextContent('Not yet awarded')
    expect(rows[1]).not.toHaveTextContent('Iron')
    expect(rows[2]).toHaveTextContent('Bronze')
    expect(rows[2]).toHaveTextContent('@mellboi')
    expect(within(rows[1]).getByLabelText('Discord not linked')).toBeInTheDocument()
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: '@MELLBOI' } })
    expect(within(table).getAllByRole('row')).toHaveLength(2)
    expect(table).toHaveTextContent('@mellboi')

    // Filter by earned tier dropdown
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: '' } })
    fireEvent.change(screen.getByLabelText('Filter by tier'), { target: { value: 'Bronze' } })
    expect(within(table).getAllByRole('row')).toHaveLength(2)
    expect(table).toHaveTextContent('@mellboi')
    fireEvent.change(screen.getByLabelText('Filter by tier'), { target: { value: 'unranked' } })
    expect(within(table).getAllByRole('row')).toHaveLength(2)
    expect(table).toHaveTextContent('Not yet awarded')
  })
  it('shows Iron only after a completed week publishes it, regardless of current-week gains', () => {
    clock.now = Date.parse('2026-10-20T12:00:00Z')
    query.mockReturnValue({ data: publishWeek(input(0, [account(1, { closingEquityAssets: '99000000000' })]), null) })
    liveQuery.mockReturnValue({ data: { status: 'ready', walletCount: 1, standings: [
      { address: account(1).address, rank: 1, weeklyReturnBps: 5000, activeDays: 2 },
    ] } })
    show()
    const table = screen.getByRole('table', { name: /Provisional weekly ranks/ })
    expect(table).toHaveTextContent('Iron')
    expect(table).not.toHaveTextContent('Bronze')
    expect(screen.getByText(/Last awarded for the week ending 16 Oct 2026/)).toBeInTheDocument()
    expect(screen.getAllByRole('table')).toHaveLength(1)
    expect(screen.queryByRole('table', { name: /Published weekly percentage/ })).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Last week’s results →' })).toHaveAttribute('href', '/results')
  })

  it('does not award any badge during a trader’s first week, even with a qualifying live score', () => {
    liveQuery.mockReturnValue({ data: { status: 'ready', walletCount: 1, standings: [
      { address: account(1).address, rank: 1, weeklyReturnBps: 5000, activeDays: 5 },
    ] } })
    show()
    const table = screen.getByRole('table', { name: /Provisional weekly ranks/ })
    expect(table).toHaveTextContent('Not yet awarded')
    expect(table).not.toHaveTextContent('Iron')
    expect(table).not.toHaveTextContent('Bronze')
  })
  it('pages through all live rankings and searches across pages', () => {
    liveQuery.mockReturnValue({ data: { status: 'ready', weekStartsAt: '2026-10-18T21:00:00Z', snapshotAt: '2026-10-19T12:00:00Z', snapshotBlock: '320000000', walletCount: 101, standings: Array.from({ length: 101 }, (_, index) => ({
      address: `0x${(index + 1).toString(16).padStart(40, '0')}`, rank: index + 1, weeklyReturnBps: 100, activeDays: 1,
    })) }, isLoading: false, isError: false })
    show()
    expect(screen.getByText('101 wallets · Page 1 of 2')).toBeInTheDocument()
    expect(within(screen.getByRole('table')).getAllByRole('row')).toHaveLength(101)
    fireEvent.click(screen.getByRole('button', { name: 'Next' }))
    expect(screen.getByText('101 wallets · Page 2 of 2')).toBeInTheDocument()
    expect(within(screen.getByRole('table')).getAllByRole('row')).toHaveLength(2)
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: '0000000000000000000000000000000000000065' } })
    expect(screen.queryByText(/Page 2 of 2/)).not.toBeInTheDocument()
    expect(screen.getByRole('table')).toHaveTextContent('101')
  })


  it('keeps live rankings available if no publication can be read', () => {
    query.mockReturnValue({ isError: true, error: new Error('offline'), refetch: vi.fn() })
    liveQuery.mockReturnValue({ data: { status: 'ready', weekStartsAt: '2026-10-18T21:00:00Z', snapshotAt: '2026-10-19T12:00:00Z', snapshotBlock: '320000000', walletCount: 1, standings: [
      { address: '0x0000000000000000000000000000000000000001', rank: 1, weeklyReturnBps: 100, activeDays: 1 },
    ] }, isLoading: false, isError: false })
    show()
    expect(screen.getByRole('heading', { name: 'Live weekly leaderboard' })).toBeInTheDocument()
    expect(screen.getByRole('table')).toHaveTextContent('0x0000…0001')
    expect(screen.queryByText('offline')).not.toBeInTheDocument()
    expect(screen.getByRole('table')).toHaveTextContent('Badge unavailable')
    expect(screen.getByRole('table')).not.toHaveTextContent('Not yet awarded')
  })
  it('shows provisional current-release ranks before any weekly publication', () => {
    liveQuery.mockReturnValue({ data: { status: 'ready', weekStartsAt: '2026-10-11T21:00:00Z', snapshotAt: '2026-10-12T12:00:00Z', snapshotBlock: '321', walletCount: 2, standings: [
      { address: '0x0000000000000000000000000000000000000001', rank: 1, weeklyReturnBps: 1250, activeDays: 2 },
      { address: '0x0000000000000000000000000000000000000002', rank: null, weeklyReturnBps: null, activeDays: 1 },
    ] }, isLoading: false, isError: false })
    show()
    const table = screen.getByRole('table', { name: /Provisional weekly ranks/ })
    expect(table).toHaveTextContent('+12.50%')
    expect(table).toHaveTextContent('0x0000…0002')
    expect(within(table).getByRole('link', { name: 'View trader 0x0000000000000000000000000000000000000001' })).toHaveAttribute('href', '/divisions/wallets/0x0000000000000000000000000000000000000001')
    expect(within(table).getByRole('link', { name: 'View trader 0x0000000000000000000000000000000000000001' })).not.toHaveAttribute('target')
    expect(screen.getByText(/2 wallets/)).toBeInTheDocument()
  })
})
