import { fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { InsightsApiError } from '../api/client'
import { resolvePerpsChain } from '../utils/chain'
import { chooseLanguage, LocaleHarness } from '../test/locales'
import { AccountPage } from './AccountPage'

const protocolContext = vi.hoisted(() => vi.fn())
const transactionQuery = vi.hoisted(() => vi.fn())
const walletSummaryQuery = vi.hoisted(() => vi.fn())
const walletExposureQuery = vi.hoisted(() => vi.fn())
const walletEventsQuery = vi.hoisted(() => vi.fn())
const walletReferralsQuery = vi.hoisted(() => vi.fn())
const fadRiskQuery = vi.hoisted(() => vi.fn())
const protocolManifestQuery = vi.hoisted(() => vi.fn())
const liquidityAttributionQuery = vi.hoisted(() => vi.fn())
const liveDivisionsQuery = vi.hoisted(() => vi.fn())
const divisionsQuery = vi.hoisted(() => vi.fn())

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: protocolContext }))
vi.mock('../api', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../api')>()),
  useTransaction: transactionQuery,
  useWalletSummary: walletSummaryQuery,
  useWalletExposure: walletExposureQuery,
  useWalletEvents: walletEventsQuery,
  useWalletReferrals: walletReferralsQuery,
  useMarketFadRisk: fadRiskQuery,
  useProtocolManifest: protocolManifestQuery,
  useLiquidityAttribution: liquidityAttributionQuery,
}))
vi.mock('../divisions/query', () => ({
  useLiveDivisions: liveDivisionsQuery,
  useDivisions: divisionsQuery,
}))

const testAccount = `0x${'a'.repeat(40)}`

beforeEach(() => {
  fadRiskQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
  protocolManifestQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
  liquidityAttributionQuery.mockReturnValue({
    data: {
      range: '7d',
      intervalSeconds: 3600,
      deployment: {
        chainId: 421614,
        housePool: `0x${'1'.repeat(40)}`,
        seniorVault: `0x${'2'.repeat(40)}`,
        juniorVault: `0x${'b'.repeat(40)}`,
      },
      coverage: { start: 1795690000, end: 1795695000, complete: true },
      senior: {
        apy7d: null,
        return7d: null,
        points: [
          {
            timestamp: 1795695000,
            blockNumber: '332884800',
            markFresh: true,
            sharePrice: '1020000000000000000',
            totalAssets: '100000000000',
            totalSupply: '98039215686274',
          },
        ],
      },
      junior: {
        apy7d: null,
        return7d: null,
        points: [
          {
            timestamp: 1795695000,
            blockNumber: '332884800',
            markFresh: true,
            sharePrice: '1050000000000000000',
            totalAssets: '200000000000',
            totalSupply: '190476190476190',
          },
        ],
      },
    },
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
  walletEventsQuery.mockReturnValue({
    data: {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-26T12:10:00Z',
      events: [],
      hasMore: false,
      nextCursor: null,
    },
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
  walletExposureQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
  walletReferralsQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
  protocolContext.mockReturnValue({
    chainId: 421614,
    chain: resolvePerpsChain(421614),
    releaseVersion: 'v2.0.0',
    blockNumber: '332885000',
    observedAt: '2026-11-26T12:10:00Z',
  })
  liveDivisionsQuery.mockReturnValue({
    data: {
      status: 'ready',
      weekStartsAt: '2026-11-23T00:00:00Z',
      snapshotAt: '2026-11-26T12:05:00Z',
      standings: [
        {
          address: testAccount,
          discordUsername: 'alice_fx',
          rank: 3,
          weeklyReturnBps: 450,
          activeDays: 3,
        },
      ],
    },
    isLoading: false,
    isError: false,
  })
  divisionsQuery.mockReturnValue({
    data: {
      week: { startsAt: '2026-11-16T00:00:00Z', closesAt: '2026-11-23T00:00:00Z', publishesAt: '2026-11-23T00:05:00Z' },
      publishedAt: '2026-11-23T00:05:00Z',
      standings: [
        {
          address: testAccount,
          displayName: 'alice_fx',
          rank: 2,
          tier: 'gold',
          weeklyPnlAssets: '420000000',
          adjustedEquityAssets: '10420000000',
          activeDays: 4,
          qualifying: true,
          previousTier: 'silver',
          movement: 'promoted',
          nonQualifyingWeeks: 0,
        },
      ],
    },
    isLoading: false,
    isError: false,
  })
  walletSummaryQuery.mockReturnValue({
    data: {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      account: testAccount,
      observedAt: '2026-11-26T12:10:00Z',
      identity: { discordUsername: 'alice_fx', isDivisionsLinked: true },
      ledgerAvailable: true,
      ledger: {
        settlementBalanceAssets: '1000000000',
        freeSettlementAssets: '800000000',
        activePositionMarginAssets: '200000000',
        otherLockedMarginAssets: '0',
        committedMarginAssets: '0',
        executionBountyReserveAssets: '500000',
        traderClaimBalanceAssets: '0',
        pendingOrderCount: 0,
        accountEquityAssets: '1050000000',
        freeBuyingPowerAssets: '800000000',
        netEquityAssets: '1050000000',
        hasPosition: true,
        position: {
          market: 'PLXY-PERP',
          side: 'long',
          size: '500000000000000000000',
          marginAssets: '200000000',
          entryPrice: '104500000000000000000',
          unrealizedPnlAssets: '50000000',
          liquidatable: false,
        },
      },
      performance: {
        totalTrades: 12,
        opensCount: 6,
        closesCount: 6,
        liquidationsCount: 0,
        volumeAssets: '500000000000',
        realizedPnlAssets: '420000000',
        activeDays: 4,
        firstActivityAt: '2026-11-18T10:00:00Z',
        lastActivityAt: '2026-11-26T11:50:00Z',
      },
      balanceHistory: [
        {
          occurredAt: '2026-11-18T10:00:00Z',
          timestamp: 1794996000,
          blockNumber: '331000000',
          balanceAssets: '580000000',
          eventType: 'Deposit',
          source: 'transfer',
        },
        {
          occurredAt: '2026-11-26T12:10:00Z',
          timestamp: 1795695000,
          blockNumber: '332885000',
          balanceAssets: '1000000000',
          netEquityAssets: '1050000000',
          eventType: 'Live',
          source: 'ledger',
        },
      ],
      activity: [
        {
          id: '0x1:0',
          activityType: 'Open',
          orderId: '501',
          side: 'long',
          price: '104500000000000000000',
          sizeDelta: '500000000000000000000',
          amountAssets: '50000000000',
          pnlAssets: null,
          vpiAssets: '1200000',
          latencySeconds: 3,
          execution: {
            orderId: '501',
            protocolVersion: 'v1.2.3',
            status: 'complete',
            receipt: {
              realizedPnlAssets: '0',
              executionFeeAssets: '250000',
              vpiAssets: '1200000',
              carryAssets: '0',
              frozenSpreadAssets: '0',
              executionBountyAssets: '100000',
              preSettlementBalanceAssets: '50000000000',
              postSettlementBalanceAssets: '49998450000',
              preTraderClaimBalanceAssets: '0',
              postTraderClaimBalanceAssets: '0',
              executionNotionalAssets: '50000000000',
              postPositionSize: '500000000000000000000',
              postPositionMarginAssets: '10000000000',
            },
            settlements: [],
          },
          txHash: `0x${'1'.repeat(64)}`,
          blockNumber: '332884000',
          occurredAt: '2026-11-26T11:50:00Z',
        },
      ],
      protections: {
        indexedThroughBlock: '332884900',
        items: [
          {
            protectionId: '77',
            parentOrderId: '501',
            statusName: 'Armed',
            triggeredLegName: 'TakeProfit',
            takeProfitTriggerPrice: '94000000',
            stopLossTriggerPrice: '97000000',
            updatedBlock: '332884500',
          },
        ],
      },
      lp: {
        balances: [
          {
            tranche: 'junior',
            vaultAddress: `0x${'b'.repeat(40)}`,
            shareBalance: '1250500000000',
            unclaimedDepositShares: '0',
            withdrawalEscrowShares: '0',
            totalAttributedShares: '1250500000000',
            observedBlock: '332884900',
          },
        ],
        requestStates: [
          {
            tranche: 'junior',
            vaultAddress: `0x${'b'.repeat(40)}`,
            requestId: '14',
            pendingDepositAssets: '500000000',
            claimableDepositAssets: '0',
            claimableDepositShares: '0',
            refundableDepositAssets: '0',
            pendingRedeemShares: '0',
            refundableRedeemShares: '0',
            redeemRefundPending: false,
            isActive: true,
            observedBlock: '332884900',
          },
        ],
        requestEvents: [],
      },
      divisionsHistory: [
        {
          weekStart: 1794787200,
          closingBlock: '330000000',
          weekStartsAt: '2026-11-16T00:00:00Z',
          weekClosesAt: '2026-11-23T00:00:00Z',
          publishedAt: '2026-11-23T00:05:00Z',
          displayName: 'alice_fx',
          rank: 2,
          tier: 'gold',
          previousTier: 'silver',
          movement: 'promoted',
          weeklyPnlAssets: '420000000',
          adjustedEquityAssets: '10420000000',
          activeDays: 4,
          qualifying: true,
        },
      ],
    },
    isLoading: false,
    isError: false,
  })
})

function renderAt(path: string) {
  render(
    <MemoryRouter initialEntries={[path]}>
      <Routes>
        <Route path="/wallets/:address" element={<AccountPage />} />
      </Routes>
    </MemoryRouter>,
  )
}

describe('AccountPage (Stage 3 Public Trading Account Inspector)', () => {
  it('shows only the linked fill for legacy links when transaction indexing is unavailable', () => {
    const txHash = '0x' + '1'.repeat(64)
    const id = txHash + ':55'
    const summary = walletSummaryQuery().data
    const event = { ...summary.activity[0], id }
    walletSummaryQuery.mockReturnValue({ data: { ...summary, activity: [...Array(30).fill(summary.activity[0]), event] } })
    transactionQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true })
    renderAt(`/wallets/${testAccount}?trade=${encodeURIComponent(id)}`)
    expect(screen.getByRole('heading', { name: 'Trade receipt' })).toBeVisible()
    expect(screen.getByRole('region', { name: 'Shared selection' })).toHaveTextContent('Executed notional 50,000.00 USDG')
    expect(screen.queryByText('@alice_fx')).toBeNull()
  })

  it('never falls back to the full account for a missing receipt or another wallet’s log', () => {
    const txHash = '0x' + '1'.repeat(64)
    const id = txHash + ':12'
    transactionQuery.mockReturnValue({ data: { events: [{ ...walletSummaryQuery().data.activity[0],
      account: '0x' + '2'.repeat(40), id }] } })
    renderAt(`/wallets/${testAccount}?trade=${encodeURIComponent(id)}`)
    expect(screen.getByText('Trade receipt unavailable')).toBeVisible()
    expect(screen.queryByText('@alice_fx')).toBeNull()
  })

  it('does not expose the new position or account total on an expired position permalink', () => {
    renderAt(`/wallets/${testAccount}?card=position&position=closed`)
    expect(screen.getByRole('link', { name: /View position lifecycle/ })).toHaveAttribute('href', `/wallets/${testAccount}/positions/closed`)
    expect(screen.queryByText('@alice_fx')).toBeNull()
    expect(screen.queryByRole('button', { name: 'Share card' })).toBeNull()
  })

  it('renders live margin health, trades with transaction receipt links, protections, LP shares, and Divisions history', async () => {
    renderAt(`/wallets/${testAccount}`)
    expect(screen.getByRole('heading', { name: '@alice_fx' })).toBeInTheDocument()
    expect(screen.getByRole('navigation', { name: 'Breadcrumb' })).toBeInTheDocument()
    expect(screen.getByRole('navigation', { name: 'Account views' })).toBeInTheDocument()
    expect(screen.queryByText('Live Divisions standing')).not.toBeInTheDocument()
    expect(screen.getByText('LONG · 500.00 PLXY')).toBeInTheDocument()
    expect(screen.getByText(/^Directional realized PnL \(/).parentElement).toHaveTextContent('+420.00 USDG')
    expect(screen.getByText('Wallet balance history')).toBeInTheDocument()
    expect(screen.getByLabelText('Collateral allocation')).toBeInTheDocument()
    expect(screen.getByText('20.0% locked')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '7D' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '30D' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '90D' })).toBeInTheDocument()

    // Open share card studio from header — the account overview is primary, never duplicating Divisions Rank
    fireEvent.click(screen.getAllByRole('button', { name: 'Share card' })[0])
    expect(await screen.findByRole('dialog', { name: 'Share card' })).toBeInTheDocument()
    expect(screen.getByRole('tab', { name: 'Overview' })).toHaveAttribute('aria-selected', 'true')
    expect(screen.getByRole('tab', { name: 'Open position' })).toBeInTheDocument()
    expect(screen.queryByRole('tab', { name: 'Divisions Rank' })).not.toBeInTheDocument()
    await waitFor(() => { expect(screen.getByRole('dialog')).toHaveFocus() })
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('dialog')).toBeNull()

    // Switch to Trades tab and verify tx hash link navigates directly to receipt breakdown
    fireEvent.click(screen.getByRole('tab', { name: /^Trades\b/i }))
    const tradeTable = screen.getByRole('table', { name: /Trading Account activity/i })
    expect(screen.getByText(/Directional realized PnL excludes fees, VPI and adjustments/)).toBeInTheDocument()
    expect(within(tradeTable).getByText('Charge −1.20 USDG')).toHaveClass('text-negative')
    expect(screen.getByRole('tab', { name: /^Overview/i })).toHaveClass('hover:border-interactive/50')
    expect(screen.getByRole('button', { name: 'Closes' })).toHaveClass('hover:border-interactive/50')
    expect(within(tradeTable).queryByRole('link', { name: 'View breakdown' })).not.toBeInTheDocument()
    const txLink = within(tradeTable).getByRole('link', { name: '0x1111…1111' })
    expect(txLink).toHaveAttribute('href', `/tx/0x${'1'.repeat(64)}?log=0`)

    // Switch to Protections tab
    fireEvent.click(screen.getByRole('tab', { name: /^Protections\b/i }))
    expect(screen.getByText('#77')).toBeInTheDocument()
    expect(screen.getByText('TakeProfit')).toBeInTheDocument()

    // Switch to LP Vaults tab
    fireEvent.click(screen.getByRole('tab', { name: /^LP Vaults\b/i }))
    expect(screen.getAllByText('Junior Vault').length).toBeGreaterThanOrEqual(2)
    expect(screen.getAllByText('1,250.50 shares').length).toBeGreaterThanOrEqual(2)
    expect(screen.getAllByText('≈ 1,313.03 USDG').length).toBeGreaterThanOrEqual(2)
    expect(screen.getByText('1.0500 USDG/share')).toBeInTheDocument()
    expect(screen.getByText('#14')).toBeInTheDocument()

    // Switch to Divisions tab
    fireEvent.click(screen.getByRole('tab', { name: /^Divisions\b/i }))
    expect(screen.getByText('#2')).toBeInTheDocument()
    expect(screen.getByText('promoted')).toBeInTheDocument()
  })

  it('translates historical tier IDs and movement without changing the raw standing', async () => {
    const summary = walletSummaryQuery()
    const week = { ...summary.data.divisionsHistory[0], tier: 'silver' }
    walletSummaryQuery.mockReturnValue({ ...summary, data: { ...summary.data, divisionsHistory: [week] } })
    render(
      <LocaleHarness path={`/wallets/${testAccount}?tab=divisions`}>
        <Routes>
          <Route path="/wallets/:address" element={<AccountPage />} />
        </Routes>
      </LocaleHarness>,
    )
    expect(screen.getByRole('cell', { name: 'Silver' })).toBeVisible()
    await chooseLanguage('de-DE')
    expect(screen.getByRole('cell', { name: 'Silber' })).toBeVisible()
    expect(screen.getByRole('cell', { name: 'Aufgestiegen' })).toBeVisible()
    expect(screen.getByRole('cell', { name: '#2' })).toBeVisible()
    expect(week.tier).toBe('silver')
  })

  it('selects the Exposure tab directly when navigated with ?tab=exposure', () => {
    renderAt(`/wallets/${testAccount}?tab=exposure`)
    expect(screen.getByRole('tab', { name: /^Exposure\b/i })).toHaveAttribute('aria-selected', 'true')
    expect(screen.getByRole('tab', { name: /^Overview$/i })).toHaveAttribute('aria-selected', 'false')
  })

  it('rejects invalid addresses cleanly without calling the inspector', () => {
    renderAt('/wallets/not-an-address')
    expect(screen.getByText('Invalid Trading Account address')).toBeInTheDocument()
  })

  it('fails closed gracefully when Stage 3 summary endpoint returns 404 while preserving live Divisions standing', () => {
    walletSummaryQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Not found', 404),
    })
    renderAt(`/wallets/${testAccount}`)
    expect(screen.getByText(/Connected backend does not serve Stage 3 Account Summary yet/i)).toBeInTheDocument()
    expect(screen.getByRole('heading', { name: '@alice_fx' })).toBeInTheDocument()
    expect(screen.getAllByText('Unavailable').length).toBeGreaterThanOrEqual(4)
  })

  it('displays accountEquityAssets (not open-position netEquityAssets) when the account has free collateral and no open position', () => {
    const base = walletSummaryQuery.mock.results[0]?.value ?? walletSummaryQuery()
    walletSummaryQuery.mockReturnValue({
      ...base,
      data: {
        ...base.data,
        ledger: {
          ...base.data.ledger,
          settlementBalanceAssets: '99900000000',
          freeSettlementAssets: '99900000000',
          activePositionMarginAssets: '0',
          accountEquityAssets: '99900000000',
          freeBuyingPowerAssets: '99900000000',
          netEquityAssets: '0',
          hasPosition: false,
          position: null,
        },
      },
    })
    renderAt(`/wallets/${testAccount}`)
    const headline = screen.getByText('Net Account Equity').parentElement
    expect(headline).not.toBeNull()
    expect(within(headline!).getByText('99,900.00 USDG')).toBeInTheDocument()
  })

  it('shows linked Smart Wallet address, Kernel v4 switcher link, and external wallet USDG balance for an owner EOA', () => {
    const smartWallet = `0x${'c'.repeat(40)}`
    const base = walletSummaryQuery.mock.results[0]?.value ?? walletSummaryQuery()
    walletSummaryQuery.mockReturnValue({
      ...base,
      data: {
        ...base.data,
        identity: {
          ...base.data.identity,
          smartWalletAddress: smartWallet,
          ownerAddress: testAccount,
        },
        walletSettlementBalanceAssets: '100000000',
      },
    })
    renderAt(`/wallets/${testAccount}`)
    const switcher = screen.getByRole('navigation', { name: 'Account views' })
    expect(within(switcher).getByRole('link', { name: 'Kernel v4' })).toHaveAttribute(
      'href',
      `/trading-accounts/${smartWallet}`,
    )
    expect(screen.getByText('Smart Wallet (Kernel v4):')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Margin ledger' })).toHaveAttribute(
      'href',
      `/wallets/${smartWallet}`,
    )
    expect(screen.getByText(/Wallet balance \(outside Perps\):/i)).toBeInTheDocument()
    expect(screen.getByText('100.00 USDG')).toBeInTheDocument()
  })

  it('displays USDG valuations for unclaimed deposit shares, claimable request shares, and combined multi-tranche totals', () => {
    const base = walletSummaryQuery.mock.results[0]?.value ?? walletSummaryQuery()
    walletSummaryQuery.mockReturnValue({
      ...base,
      data: {
        ...base.data,
        lp: {
          balances: [
            {
              tranche: 'junior',
              vaultAddress: `0x${'b'.repeat(40)}`,
              shareBalance: '0',
              unclaimedDepositShares: '84977920000000',
              withdrawalEscrowShares: '0',
              totalAttributedShares: '84977920000000',
              observedBlock: '532002071',
            },
            {
              tranche: 'senior',
              vaultAddress: `0x${'2'.repeat(40)}`,
              shareBalance: '10000000000000',
              unclaimedDepositShares: '0',
              withdrawalEscrowShares: '0',
              totalAttributedShares: '10000000000000',
              observedBlock: '532002071',
            },
          ],
          requestStates: [
            {
              tranche: 'junior',
              vaultAddress: `0x${'b'.repeat(40)}`,
              requestId: '499137',
              pendingDepositAssets: '0',
              claimableDepositAssets: '0',
              claimableDepositShares: '34977920000000',
              refundableDepositAssets: '0',
              pendingRedeemShares: '0',
              refundableRedeemShares: '0',
              redeemRefundPending: false,
              isActive: true,
              observedBlock: '532002071',
            },
            {
              tranche: 'junior',
              vaultAddress: `0x${'b'.repeat(40)}`,
              requestId: '499118',
              pendingDepositAssets: '0',
              claimableDepositAssets: '0',
              claimableDepositShares: '45000000000000',
              refundableDepositAssets: '0',
              pendingRedeemShares: '5000000000000',
              refundableRedeemShares: '0',
              redeemRefundPending: false,
              isActive: true,
              observedBlock: '532002071',
            },
          ],
          requestEvents: [],
        },
      },
    })

    renderAt(`/wallets/${testAccount}?tab=lp`)

    // LP position value chart renders with timeframe controls
    expect(screen.getByRole('heading', { name: 'Attributed LP shares value' })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: '30D' }))
    expect(liquidityAttributionQuery).toHaveBeenLastCalledWith('30d', {
      enabled: true,
      keepPrevious: true,
    })

    const balancesTable = screen.getByRole('table', {
      name: /Attributed Senior and Junior vault share balances/i,
    })

    // Junior: 84,977.92 * 1.05 = 89,226.816 -> 89,226.82 USDG
    expect(within(balancesTable).getAllByText('84,977.92 shares')).toHaveLength(2)
    expect(within(balancesTable).getAllByText('≈ 89,226.82 USDG')).toHaveLength(2)
    expect(within(balancesTable).getByText('1.0500 USDG/share')).toBeInTheDocument()

    // Senior: 10,000.00 * 1.02 = 10,200.00 USDG
    expect(within(balancesTable).getAllByText('10,000.00 shares')).toHaveLength(2)
    expect(within(balancesTable).getAllByText('≈ 10,200.00 USDG')).toHaveLength(2)
    expect(within(balancesTable).getByText('1.0200 USDG/share')).toBeInTheDocument()

    // Combined multi-tranche header total + chart latest: 89,226.816 + 10,200 = 99,426.816 -> 99,426.82 USDG
    expect(screen.getAllByText('≈ 99,426.82 USDG').length).toBeGreaterThanOrEqual(2)

    // Async request claimable & pending redeem share values
    expect(screen.getByText('34,977.92 shares')).toBeInTheDocument()
    expect(screen.getByText('≈ 36,726.82 USDG')).toBeInTheDocument()
    expect(screen.getByText('45,000.00 shares')).toBeInTheDocument()
    expect(screen.getByText('≈ 47,250.00 USDG')).toBeInTheDocument()
    expect(screen.getByText('5,000.00 shares')).toBeInTheDocument()
    expect(screen.getByText('≈ 5,250.00 USDG')).toBeInTheDocument()
  })

  it('keeps LP share counts visible and notes unavailable share prices when attribution telemetry fails', () => {
    liquidityAttributionQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Upstream unavailable', 503),
      refetch: vi.fn(),
    })

    renderAt(`/wallets/${testAccount}?tab=lp`)
    expect(screen.getAllByText('1,250.50 shares').length).toBeGreaterThanOrEqual(2)
    expect(screen.getByText('Share price unavailable')).toBeInTheDocument()
    expect(screen.queryByText(/≈ .* USDG/)).not.toBeInTheDocument()
  })

  it('displays header Referred by metadata and verified referrals in the Referrals tab', () => {
    const referrerAddr = `0x${'c'.repeat(40)}`
    const refereeAddr = `0x${'d'.repeat(40)}`
    walletReferralsQuery.mockReturnValue({
      data: {
        account: testAccount,
        divisionsDiscontinued: false,
        referredBy: {
          tradingAccount: referrerAddr,
          discordUsername: 'mentor_fx',
          partnerLabel: null,
          currentTier: 'Gold',
          code: 'k7m4p9x2',
          assignedAt: '2026-12-10T10:00:00Z',
        },
        affiliate: {
          eligible: true,
          requiredTier: 'Silver',
          currentTier: 'Silver',
          codes: [
            {
              code: 'mycode88',
              source: 'self_service',
              active: true,
              partnerLabel: null,
              eligibleTier: 'Silver',
              eligibleWeekStart: 1796590800,
              createdAt: '2026-12-12T00:00:00Z',
            },
          ],
          totalReferred: 1,
          activeReferred: 1,
          rankedReferred: 0,
        },
        referrals: {
          items: [
            {
              tradingAccount: refereeAddr,
              discordUsername: 'invited_trader',
              currentTier: null,
              hasTraded: true,
              code: 'mycode88',
              assignedAt: '2026-12-14T12:00:00Z',
            },
          ],
          total: 1,
          limit: 25,
          offset: 0,
        },
      },
      isLoading: false,
      isError: false,
      error: null,
      refetch: vi.fn(),
    })

    renderAt(`/wallets/${testAccount}?tab=referrals`)
    expect(screen.getAllByText('@mentor_fx').length).toBeGreaterThanOrEqual(2)
    expect(screen.getByText('Referrer · 1 referred')).toBeInTheDocument()
    expect(screen.getByText('@invited_trader')).toBeInTheDocument()
    expect(screen.getByText('Active Trader')).toBeInTheDocument()
  })
})
