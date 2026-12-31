import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { InsightsApiError } from '../api/client'
import { ARBITRUM_ONE_CHAIN_ID, ARBITRUM_SEPOLIA_CHAIN_ID } from '../utils/chain'
import { CompetitionArchivePage as LeaderboardPage } from './CompetitionArchivePage'

const apiMocks = vi.hoisted(() => ({
  DEFAULT_COMPETITION_SLUG: 'testnet-trading-2026-09',
  useArchivedCompetition: vi.fn(),
  useInsightsStatus: vi.fn(),
  useLeaderboard: vi.fn(),
}))

vi.mock('../api', async () => ({ ...apiMocks, InsightsApiError: (await import('../api/client')).InsightsApiError }))
vi.mock('../hooks/useUtcNow', () => ({ useUtcNow: () => Date.parse('2026-09-18T12:00:00Z') }))

beforeEach(() => {
  apiMocks.useArchivedCompetition.mockReturnValue({
    data: {
      id: 'competition-1',
      slug: 'testnet-trading-2026-09',
      name: 'September Testnet Trading Competition',
      status: 'live',
      startsAt: '2026-07-20T16:00:00Z',
      tradingCutoffAt: '2026-08-03T16:00:00Z',
      resultsAt: '2026-08-05T12:00:00Z',
      startingBalance: '100000000000',
      pnlEligibilityThreshold: '1000000',
      minActiveDays: 5,
      prizes: [
        { place: 1, amount: '600000000' },
        { place: 2, amount: '500000000' },
        { place: 3, amount: '400000000' },
        { place: 4, amount: '300000000' },
        { place: 5, amount: '200000000' },
      ],
      latestIndexedBlock: 123,
      latestIndexedAt: '2026-07-20T12:00:00Z',
      participantCount: 358,
    },
    isError: false,
    isLoading: false,
  })
  apiMocks.useInsightsStatus.mockReturnValue({
    data: {
      participantCount: 358,
      latestIndexedBlock: 123,
      latestIndexedAt: '2026-07-20T12:00:00Z',
    },
  })
  apiMocks.useLeaderboard.mockReturnValue({
    data: { pages: [{ standings: [], provisional: false, nextCursor: null }] },
    hasNextPage: false,
    isError: false,
    isLoading: false,
  })
})

describe('CompetitionArchivePage', () => {
  it('links to Sepolia when the September archive is missing on mainnet', () => {
    apiMocks.useArchivedCompetition.mockReturnValue({ isError: true, error: new InsightsApiError('Unknown competition', 404) })
    apiMocks.useInsightsStatus.mockReturnValue({ data: { chainId: ARBITRUM_ONE_CHAIN_ID } })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByRole('link', { name: /View Sepolia leaderboard/ })).toHaveAttribute('href', 'https://insights.sepolia.plether.com/archive/september-2026')
    expect(screen.getByRole('link', { name: 'Archived competition rules' })).toHaveAttribute('href', '/archive/september-2026/methodology')
  })

  it.each([[ARBITRUM_SEPOLIA_CHAIN_ID, 404], [ARBITRUM_ONE_CHAIN_ID, 503]])('preserves the error on chain %s for status %s', (chainId, status) => {
    apiMocks.useArchivedCompetition.mockReturnValue({ isError: true, error: new InsightsApiError('Archive unavailable', status) })
    apiMocks.useInsightsStatus.mockReturnValue({ data: { chainId } })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByRole('button', { name: 'Try again' })).toBeInTheDocument()
    expect(screen.queryByRole('link', { name: /View Sepolia/ })).not.toBeInTheDocument()
  })

  const trader = {
    address: '0x1111111111111111111111111111111111111111',
    displayName: 'Alice', rank: 1, pnl: '0', roiBps: 0, volume: '0',
    trades: 0, activeDays: 0, eligible: false, eligibilityStatus: 'pending',
    prizePlace: null, prizeAmountAssets: null, prizePlaces: [],
  }

  it.each([
    '0x505ae6017be53b8dde88cff349c873eca8dd4cb5',
    '0x07f5bdb61891a09d58e0ee2c373c287e9526386b',
  ])('replaces the ineligible entry badge on desktop and mobile for %s', (address) => {
    apiMocks.useLeaderboard.mockReturnValue({ data: { pages: [{ standings: [
      { ...trader, address, eligibilityStatus: 'ineligible' },
    ], provisional: false }] } })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    const badges = screen.getAllByText('Eligible after manual verification', { selector: 'span' })
    expect(badges).toHaveLength(2)
    for (const badge of badges) expect(badge).toHaveClass('text-positive')
    expect(screen.queryByText('Not eligible')).not.toBeInTheDocument()
  })

  it.each([
    ['2026-09-18T11:56:59Z', true],
    ['2026-09-18T11:57:00Z', false],
    ['2026-09-18T11:59:30Z', false],
  ])('uses snapshot time %s rather than indexer/fetch time for freshness', (snapshotAt, delayed) => {
    apiMocks.useLeaderboard.mockReturnValue({
      data: { pages: [{ standings: [{ ...trader, snapshotAt }], provisional: false }] },
    })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByText(/Oldest displayed snapshot/).parentElement?.querySelector('time'))
      .toHaveAttribute('dateTime', new Date(snapshotAt).toISOString())
    expect(screen.queryByText(/Insights update delayed/) !== null).toBe(delayed)
  })

  it('uses the oldest snapshot across loaded pages and ignores malformed or missing dates', () => {
    apiMocks.useLeaderboard.mockReturnValue({ data: { pages: [
      { standings: [{ ...trader, snapshotAt: '2026-09-18T11:59:30Z' }] },
      { standings: [{ ...trader, address: '0x2222222222222222222222222222222222222222', snapshotAt: '2026-09-18T11:55:00Z' }] },
      { standings: [{ ...trader, address: '0x3333333333333333333333333333333333333333', snapshotAt: 'invalid' }] },
    ] } })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByText(/Oldest displayed snapshot/).parentElement?.querySelector('time'))
      .toHaveAttribute('dateTime', '2026-09-18T11:55:00.000Z')
    expect(screen.getByText(/Insights update delayed/)).toBeInTheDocument()
  })

  it('does not label ended competitions as delayed', () => {
    const current = apiMocks.useArchivedCompetition.getMockImplementation()?.()
    apiMocks.useArchivedCompetition.mockReturnValue({ ...current, data: { ...current.data, status: 'ended' } })
    apiMocks.useLeaderboard.mockReturnValue({ data: { pages: [{ standings: [{ ...trader, snapshotAt: '2026-09-17T12:00:00Z' }] }] } })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.queryByText(/Insights update delayed/)).not.toBeInTheDocument()
  })

  it('retains cached standings and integrity warnings when refreshing fails, with an explicit retry', () => {
    const refetch = vi.fn()
    apiMocks.useLeaderboard.mockReturnValue({
      data: { pages: [{ competition: { integrityStatus: 'stale' }, standings: [trader], provisional: false }] },
      isError: true, error: new Error('offline'), refetch,
    })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getAllByRole('link', { name: '@Alice ↗' })).toHaveLength(2)
    expect(screen.getByText(/Could not refresh Insights/)).toBeInTheDocument()
    expect(screen.getByText('Integrity checks updating.')).toBeInTheDocument()
    expect(screen.queryByText(/Oldest displayed snapshot/)).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Retry refresh' }))
    expect(refetch).toHaveBeenCalledOnce()
  })

  it('still shows a blocking error when no cached data exists', () => {
    apiMocks.useLeaderboard.mockReturnValue({ isError: true, error: new Error('offline'), refetch: vi.fn() })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByText('Unable to load this data. Please try again in a moment.')).toBeInTheDocument()
    expect(screen.queryByText('offline')).not.toBeInTheDocument()
    expect(screen.queryByText(/Showing the last available snapshot/)).not.toBeInTheDocument()
  })

  it.each(['pending', 'stale'])('shows %s integrity without hiding standings', (integrityStatus) => {
    apiMocks.useLeaderboard.mockReturnValue({
      data: { pages: [{ competition: { integrityStatus }, standings: [], provisional: true, nextCursor: null }] },
      hasNextPage: false, isError: false, isLoading: false,
    })
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)
    expect(screen.getByText('Integrity checks updating.')).toBeInTheDocument()
    expect(screen.getByText(/Ranked by net P&L/)).toBeInTheDocument()
  })

  it('labels unscored traders as updating instead of showing zero activity', () => {
    apiMocks.useLeaderboard.mockReturnValue({
      data: { pages: [{ standings: [{
        address: '0x1111111111111111111111111111111111111111',
        displayName: 'Alice', rank: null, pnl: null, roiBps: null, volume: '0',
        trades: 0, activeDays: 0, eligible: false, eligibilityStatus: 'pending',
        prizePlace: null, prizeAmountAssets: null, prizePlaces: [],
      }], provisional: true, nextCursor: null }] },
      hasNextPage: false, isError: false, isLoading: false,
    })

    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)

    expect(screen.getByText(/Trading data is updating for some traders/)).toHaveAttribute('role', 'status')
    expect(screen.getByText('Updating trading data…')).toBeInTheDocument()
    const cells = within(screen.getAllByRole('row')[1]).getAllByRole('cell')
    expect(cells[4]).toHaveTextContent('—')
    expect(cells[5]).toHaveTextContent('—')
    expect(cells[6]).toHaveTextContent('— / 5')
    expect(screen.queryByText('0 active days · 0 trades')).not.toBeInTheDocument()
  })

  it.each([
    ['scheduled', 'Registered'],
    ['live', 'Registered'],
    ['ended', 'Awaiting prize review'],
    ['review', 'Awaiting prize review'],
  ])('shows the correct entry status during %s on desktop and mobile', (status, label) => {
    const current = apiMocks.useArchivedCompetition.getMockImplementation()?.()
    apiMocks.useArchivedCompetition.mockReturnValue({ ...current, data: { ...current.data, status } })
    apiMocks.useLeaderboard.mockReturnValue({
      data: { pages: [{ standings: [{
        address: '0x1111111111111111111111111111111111111111',
        displayName: 'Alice', rank: 1, pnl: '0', roiBps: 0, volume: '0',
        trades: 0, activeDays: 0, eligible: false, eligibilityStatus: 'pending',
        prizePlace: null, prizeAmountAssets: null, prizePlaces: [],
      }], provisional: true, nextCursor: null }] },
      hasNextPage: false, isError: false, isLoading: false,
    })

    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)

    expect(screen.getAllByText(label)).toHaveLength(2)
    expect(screen.queryByText('Pending review')).not.toBeInTheDocument()
    expect(screen.getByText(/Prize eligibility is reviewed after the competition ends/)).toBeInTheDocument()
    if (label === 'Registered') {
      for (const badge of screen.getAllByText(label)) {
        expect(badge).not.toHaveClass('text-brand-peach')
        expect(badge).not.toHaveClass('text-positive')
      }
    }
  })

  it('shows metrics from the archived competition metadata', () => {
    render(<MemoryRouter><LeaderboardPage /></MemoryRouter>)

    expect(screen.getByText('Registered traders').parentElement).toHaveTextContent('358')
    expect(screen.getByText('Starting balance').parentElement).toHaveTextContent('100,000.00 mock USDC')
    expect(screen.getByText('Minimum activity').parentElement).toHaveTextContent('5 active days')
    expect(screen.queryByText('Prize threshold')).not.toBeInTheDocument()
    expect(screen.getByText('Total prize pool').parentElement).toHaveTextContent('2,000.00 USDC')
    expect(screen.queryByText('5 active FX-session days')).not.toBeInTheDocument()
    expect(screen.queryByText('+1.00 mock USDC net P&L or better')).not.toBeInTheDocument()
    const prizeBreakdown = screen.getByRole('list', { name: 'Prize breakdown' })
    expect(prizeBreakdown).toHaveTextContent('#01600.00')
    expect(prizeBreakdown).toHaveTextContent('#02500.00')
    expect(prizeBreakdown).toHaveTextContent('#03400.00')
    expect(prizeBreakdown).toHaveTextContent('#04300.00')
    expect(prizeBreakdown).toHaveTextContent('#05200.00')
    expect(screen.getByRole('heading', { name: 'Be profitable over five days of trading' })).toBeInTheDocument()
    expect(screen.getByText(/Top 1,000 P&Ls/)).toBeInTheDocument()
    expect(screen.queryByText('$10')).not.toBeInTheDocument()
    expect(screen.queryByText('Example')).not.toBeInTheDocument()
  })
})
