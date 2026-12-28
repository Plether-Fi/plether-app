import { render, screen, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { DEFAULT_COMPETITION_SLUG, InsightsApiError } from '../api/client'
import { ARBITRUM_ONE_CHAIN_ID } from '../utils/chain'
import { waiver } from '../test/receiptEconomics'
import { rebate } from '../test/receiptEconomics'
import { WalletPage } from './WalletPage'

const apiMocks = vi.hoisted(() => ({
  useWallet: vi.fn(),
  useInsightsStatus: vi.fn(),
}))

vi.mock('../api', async (importOriginal) => ({
  ...await importOriginal<typeof import('../api')>(),
  useWallet: apiMocks.useWallet,
  useInsightsStatus: apiMocks.useInsightsStatus,
}))

const address = '0x1111111111111111111111111111111111111111'

beforeEach(() => {
  apiMocks.useWallet.mockReturnValue({
    data: {
      competition: {
        id: 'competition-1',
        slug: 'testnet-trading-2026',
        name: 'Testnet Trading Competition',
        status: 'live',
        startsAt: '2026-07-20T16:00:00Z',
        tradingCutoffAt: '2026-08-03T16:00:00Z',
        resultsAt: '2026-08-05T12:00:00Z',
        startingBalance: '100000000000',
        pnlEligibilityThreshold: '1000000000',
        minActiveDays: 5,
        prizes: [],
        latestIndexedBlock: 123,
        latestIndexedAt: '2026-07-20T12:00:00Z',
      },
      wallet: {
        rank: 1,
        address,
        displayName: 'Trader',
        pnl: '1000000',
        realizedPnl: '1000000',
        roiBps: 1,
        volume: '1000000000',
        trades: 2,
        activeDays: 1,
        liquidations: 0,
        prizePlace: null,
        prizePlaces: [],
        prizeAmountAssets: null,
        eligible: false,
        eligibilityStatus: 'pending',
        eligibilityReasons: [],
        equity: '100001000000',
        position: null,
      },
      activity: [
        {
          id: 'open',
          execution: { ...waiver.execution, receipt: { ...waiver.execution.receipt, realizedPnlAssets: '0' } },
          type: 'Open',
          occurredAt: '2026-07-20T12:00:00Z',
          market: 'PLXY',
          side: 'long',
          size: '4412651342500',
          sizeDelta: '1',
          price: '1.03058',
          pnl: null,
          executionFee: '1765060537',
          vpi: '4854090357',
          txHash: null,
        },
        {
          id: 'close',
          execution: rebate.execution,
          type: 'Close',
          occurredAt: '2026-07-20T13:00:00Z',
          market: 'PLXY',
          side: 'long',
          size: '28200367500',
          sizeDelta: '1',
          price: '1.03090',
          pnl: '9497545',
          executionFee: '11280147',
          vpi: '-30992947',
          txHash: null,
        },
        {
          id: 'deposit',
          type: 'Deposit',
          occurredAt: '2026-07-20T14:00:00Z',
          market: null,
          side: null,
          size: '100000000',
          sizeDelta: null,
          price: null,
          pnl: null,
          executionFee: null,
          vpi: null,
          txHash: null,
        },
      ],
      activityStatus: 'live',
    },
    isError: false,
    isLoading: false,
  })

})

describe('WalletPage activity costs', () => {
  it('keeps the requested address in a missing September trader’s Sepolia link', () => {
    apiMocks.useWallet.mockReturnValue({ isError: true, error: new InsightsApiError('Unknown competition', 404) })
    apiMocks.useInsightsStatus.mockReturnValue({ data: { chainId: ARBITRUM_ONE_CHAIN_ID } })
    const path = `/competitions/${DEFAULT_COMPETITION_SLUG}/wallets/${address}`
    render(
      <MemoryRouter initialEntries={[path]}>
        <Routes><Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} /></Routes>
      </MemoryRouter>,
    )
    expect(screen.getByRole('link', { name: /View trader on Sepolia/ })).toHaveAttribute('href', `https://insights.sepolia.plether.com${path}`)
  })

  it('shows manual fee-share approval while retaining cash-prize ineligibility', () => {
    const current = apiMocks.useWallet.getMockImplementation()?.()
    const approvedAddress = '0x505ae6017be53b8dde88cff349c873eca8dd4cb5'
    apiMocks.useWallet.mockReturnValue({ ...current, data: {
      ...current.data,
      competition: { ...current.data.competition, slug: 'testnet-trading-2026-09', status: 'review' },
      wallet: { ...current.data.wallet, address: approvedAddress, displayName: 'nightpuper',
        eligible: false, eligibilityStatus: 'ineligible', eligibilityReasons: ['2 of 5 active days'] },
    } })
    render(
      <MemoryRouter initialEntries={[`/competitions/testnet-trading-2026-09/wallets/${approvedAddress}`]}>
        <Routes><Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} /></Routes>
      </MemoryRouter>,
    )
    expect(screen.getByRole('heading', { name: 'Eligible after manual verification' })).toBeInTheDocument()
    expect(screen.queryByText('Not eligible')).not.toBeInTheDocument()
    expect(screen.getByText('Cash-prize eligibility:').parentElement).toHaveTextContent('2 of 5 active days')
    expect(screen.queryByText('Prize eligible')).not.toBeInTheDocument()
  })

  it.each([
    ['live', 'pending', false, 'Registered'],
    ['review', 'pending', false, 'Awaiting prize review'],
    ['review', 'under_review', false, 'Prize review in progress'],
    ['final', 'eligible', true, 'Prize eligible'],
    ['final', 'ineligible', false, 'Not eligible'],
  ])('distinguishes registration and prize review for %s / %s', (status, eligibilityStatus, eligible, label) => {
    const current = apiMocks.useWallet.getMockImplementation()?.()
    apiMocks.useWallet.mockReturnValue({ ...current, data: {
      ...current.data,
      competition: { ...current.data.competition, status },
      wallet: { ...current.data.wallet, eligibilityStatus, eligible },
    } })
    render(
      <MemoryRouter initialEntries={[`/competitions/testnet-trading-2026/wallets/${address}`]}>
        <Routes><Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} /></Routes>
      </MemoryRouter>,
    )
    expect(screen.getByText(label)).toBeInTheDocument()
    expect(screen.queryByText('Pending review')).not.toBeInTheDocument()
    if (status === 'live') {
      expect(screen.getByText('Registration is complete. Prize eligibility will be reviewed after the competition ends.')).toBeInTheDocument()
    }
  })

  it('shows assessed receipt fees and explicit VPI labels on desktop and mobile', () => {
    render(
      <MemoryRouter initialEntries={[`/competitions/testnet-trading-2026/wallets/${address}`]}>
        <Routes>
          <Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} />
        </Routes>
      </MemoryRouter>,
    )

    const [headerRow, openRow, closeRow, depositRow] = screen.getAllByRole('row')
    expect(within(headerRow).getByText('Protocol fee assessed')).toBeInTheDocument()
    expect(within(openRow).getByText('1,105.09 USDG')).toBeInTheDocument()
    expect(within(openRow).getByText('Charge 6,708.30 USDG')).toHaveClass('text-brand-orange')
    expect(within(closeRow).getByText('866.45 USDG')).toBeInTheDocument()
    expect(within(closeRow).getByText('Rebate 1,755.48 USDG')).toHaveClass('text-positive')
    expect(within(depositRow).queryByText('866.45 USDG')).not.toBeInTheDocument()
    expect(screen.getAllByText('Fee deducted from rebate').length).toBeGreaterThanOrEqual(2)
    expect(screen.queryByText('Trade breakdown')).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'View breakdown' })).not.toBeInTheDocument()
    expect(screen.queryByRole('checkbox')).not.toBeInTheDocument()
  })

  it('explains that live activity is intentionally omitted after finalization', () => {
    const current = apiMocks.useWallet.getMockImplementation()?.()
    apiMocks.useWallet.mockReturnValue({
      ...current,
      data: {
        ...current.data,
        activity: [],
        activityStatus: 'omitted_after_finalization',
      },
    })

    render(
      <MemoryRouter initialEntries={[`/competitions/testnet-trading-2026/wallets/${address}`]}>
        <Routes>
          <Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} />
        </Routes>
      </MemoryRouter>,
    )

    expect(screen.getByText('Activity history archived')).toBeInTheDocument()
    expect(screen.getByText(/immutable final standing/i)).toBeInTheDocument()
  })
})
