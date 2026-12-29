import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen, waitFor } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { resolvePerpsChain } from '../utils/chain'
import { ReferralsPage } from './ReferralsPage'

const protocolContext = vi.hoisted(() => vi.fn())
const overviewQuery = vi.hoisted(() => vi.fn())
const leaderboardQuery = vi.hoisted(() => vi.fn())
const recentQuery = vi.hoisted(() => vi.fn())
const eligibilityQuery = vi.hoisted(() => vi.fn())
const generateCodeMock = vi.hoisted(() => vi.fn())
const mockSignMessage = vi.hoisted(() => vi.fn())
const mockWallet = vi.hoisted(() => ({
  configured: true,
  ready: true,
  isSelecting: false,
  connect: vi.fn(),
  selectWallet: vi.fn(),
  wallets: [] as { address: string; label: string }[],
  error: null as string | null,
  connectedAddress: undefined as string | undefined,
  isConnected: false,
  signMessage: mockSignMessage,
}))

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: protocolContext }))
vi.mock('../wallet/useRegistrationWallet', () => ({
  useRegistrationWallet: () => mockWallet,
}))
vi.mock('../api/referrals', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../api/referrals')>()),
  useReferralsOverview: overviewQuery,
  useReferralsLeaderboard: leaderboardQuery,
  useRecentReferrals: recentQuery,
  useReferralEligibility: eligibilityQuery,
  generateReferralCode: generateCodeMock,
}))

const OWNER_ADDR = `0x${'1'.repeat(40)}` as `0x${string}`
const TRADING_ADDR = `0x${'2'.repeat(40)}`
const REFEREE_ADDR = `0x${'3'.repeat(40)}`

function renderPage() {
  const qc = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  return render(
    <QueryClientProvider client={qc}>
      <MemoryRouter initialEntries={['/referrals']}>
        <ReferralsPage />
      </MemoryRouter>
    </QueryClientProvider>,
  )
}

beforeEach(() => {
  mockWallet.connectedAddress = undefined
  mockWallet.isConnected = false
  mockSignMessage.mockReset().mockResolvedValue(`0x${'a'.repeat(130)}`)
  generateCodeMock.mockReset().mockResolvedValue({
    code: 'k7m4p9x2',
    source: 'self_service',
    tradingAccount: TRADING_ADDR,
    eligibleTier: 'Silver',
    eligibleWeekStart: 1796590800,
    createdAt: '2026-12-15T00:00:00Z',
    codes: [],
  })
  protocolContext.mockReturnValue({
    chainId: 42161,
    chain: resolvePerpsChain(42161),
    releaseVersion: 'v2.3.0',
    blockNumber: '123456',
    observedAt: '2026-12-15T08:00:00Z',
  })
  overviewQuery.mockReturnValue({
    data: {
      divisionsDiscontinued: false,
      totalReferrers: 4,
      totalReferredWallets: 19,
      activeReferredTraders: 11,
      rankedReferredTraders: 5,
      silverEligibleWallets: 27,
    },
    isLoading: false,
    isError: false,
  })
  leaderboardQuery.mockReturnValue({
    data: {
      divisionsDiscontinued: false,
      rankingMetric: 'activeReferredCount',
      items: [
        {
          rank: 1,
          tradingAccount: TRADING_ADDR,
          discordUsername: 'alice_fx',
          partnerLabel: null,
          currentTier: 'Silver',
          codes: ['k7m4p9x2'],
          hasPartnerCode: false,
          referredCount: 5,
          activeReferredCount: 4,
          rankedReferredCount: 2,
          latestReferralAt: '2026-12-15T07:00:00Z',
        },
      ],
      total: 1,
      limit: 25,
      offset: 0,
    },
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
  recentQuery.mockReturnValue({
    data: {
      divisionsDiscontinued: false,
      items: [
        {
          refereeTradingAccount: REFEREE_ADDR,
          refereeDiscordUsername: 'new_trader',
          refereeTier: null,
          refereeHasTraded: true,
          referrerTradingAccount: TRADING_ADDR,
          referrerDiscordUsername: 'alice_fx',
          referrerPartnerLabel: null,
          referrerTier: 'Silver',
          code: 'k7m4p9x2',
          assignedAt: '2026-12-15T07:00:00Z',
        },
      ],
      total: 1,
      limit: 25,
      offset: 0,
    },
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
  eligibilityQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
})

describe('ReferralsPage', () => {
  it('renders KPIs, active-trader leaderboard, recent connections tab, and connect CTA', () => {
    renderPage()
    expect(screen.getByText('Silver+ Affiliates & Verified Referrals')).toBeInTheDocument()
    expect(screen.getByText('Active Traders')).toBeInTheDocument()
    expect(screen.getByText('@alice_fx')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Connect wallet' })).toBeInTheDocument()

    fireEvent.click(screen.getByRole('tab', { name: 'Recent Connections' }))
    expect(screen.getByText('@new_trader')).toBeInTheDocument()
    expect(screen.getByText('Active Trader')).toBeInTheDocument()
  })

  it('lets Silver+ connected traders sign a chain-bound EIP-191 message to generate a permanent code', async () => {
    mockWallet.connectedAddress = OWNER_ADDR
    mockWallet.isConnected = true
    eligibilityQuery.mockReturnValue({
      data: {
        ownerAddress: OWNER_ADDR,
        tradingAccount: TRADING_ADDR,
        currentTier: 'Silver',
        eligible: true,
        requiredTier: 'Silver',
        divisionsDiscontinued: false,
        codes: [],
      },
      isLoading: false,
      isError: false,
      refetch: vi.fn(),
    })

    renderPage()
    fireEvent.click(screen.getByRole('button', { name: 'Generate affiliate link' }))

    await waitFor(() => {
      expect(mockSignMessage).toHaveBeenCalledTimes(1)
    })
    const signedMsg = mockSignMessage.mock.calls[0][0] as string
    expect(signedMsg).toContain('Chain ID: 42161')
    expect(signedMsg).toContain(`Wallet: ${OWNER_ADDR}`)
    expect(generateCodeMock).toHaveBeenCalledWith(
      expect.objectContaining({
        ownerAddress: OWNER_ADDR,
        chainId: 42161,
      }),
    )
  })

  it('displays partner custom codes even when connected wallet is below Silver and shows Sepolia archive notice', () => {
    mockWallet.connectedAddress = OWNER_ADDR
    mockWallet.isConnected = true
    protocolContext.mockReturnValue({
      chainId: 421614,
      chain: resolvePerpsChain(421614),
      releaseVersion: 'v2.2.0',
      blockNumber: '999',
      observedAt: '2026-12-15T08:00:00Z',
    })
    overviewQuery.mockReturnValue({
      data: {
        divisionsDiscontinued: true,
        totalReferrers: 1,
        totalReferredWallets: 2,
        activeReferredTraders: 1,
        rankedReferredTraders: 0,
        silverEligibleWallets: 5,
      },
      isLoading: false,
      isError: false,
    })
    eligibilityQuery.mockReturnValue({
      data: {
        ownerAddress: OWNER_ADDR,
        tradingAccount: TRADING_ADDR,
        currentTier: 'Bronze',
        eligible: false,
        requiredTier: 'Silver',
        divisionsDiscontinued: true,
        codes: [
          {
            code: 'partner-vip',
            source: 'partner',
            active: true,
            partnerLabel: 'VIP Desk',
            eligibleTier: null,
            eligibleWeekStart: null,
            createdAt: '2026-12-15T00:00:00Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
      refetch: vi.fn(),
    })

    renderPage()
    expect(screen.getByText(/Arbitrum Sepolia Divisions has been archived/i)).toBeInTheDocument()
    expect(screen.getByText('partner-vip')).toBeInTheDocument()
    expect(screen.getByText('Partner · VIP Desk')).toBeInTheDocument()
    expect(screen.getByText('https://app.sepolia.plether.com/?ref=partner-vip')).toBeInTheDocument()
  })
})
