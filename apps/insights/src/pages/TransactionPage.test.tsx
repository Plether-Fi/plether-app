import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import {
  InsightsApiError,
  TX_INDEXING_WAIT_TIMEOUT_MS,
  type ProtocolTradeRecord,
  type TransactionDetailsResponse,
  type TransactionRouteState,
} from '../api'
import { LocaleProvider } from '../i18n/LocaleProvider'
import type { Locale } from '../i18n/locales'
import { TransactionPage } from './TransactionPage'

const txQuery = vi.fn()
const txTraceQuery = vi.fn()
const walletExposureQuery = vi.fn()

vi.mock('../api', async () => {
  const actual = await vi.importActual<typeof import('../api')>('../api')
  return {
    ...actual,
    useTransaction: (...args: unknown[]) => txQuery(...args),
    useTransactionTrace: (...args: unknown[]) => txTraceQuery(...args),
    useProtocolManifest: () => ({ data: undefined, isLoading: false, isError: false }),
    useWalletExposure: (...args: unknown[]) => walletExposureQuery(...args),
  }
})

vi.mock('../contracts/registry', () => ({
  useContractAbiBundle: () => ({ data: null, isLoading: false, isError: false }),
  collectProtocolErrorAbi: () => [],
}))

vi.mock('../hooks/useProtocolContext', () => ({
  useProtocolContext: () => ({
    chainId: 421614,
    releaseVersion: 'v2.0.0',
    latestBlock: '332919707',
    latestIndexedAt: '2026-11-26T15:34:00Z',
    healthy: true,
    isLoading: false,
    isError: false,
  }),
}))

const sampleTxHash = `0x${'a'.repeat(64)}`
const sampleAccount = `0x${'1'.repeat(40)}`
const sampleKeeper = `0x${'9'.repeat(40)}`

const closeEvent: ProtocolTradeRecord = {
  id: `${sampleTxHash}:14`,
  activityType: 'Close',
  account: sampleAccount,
  orderId: '501',
  side: 'long',
  price: '101.25',
  sizeDelta: '500000000000000000000',
  amountAssets: '50000000000',
  pnlAssets: '1250000000',
  vpiAssets: '1250000',
  frozenCloseSpreadAssets: null,
  oracleFrozen: false,
  latencySeconds: 3,
  keeperBountyAssets: null,
  execution: {
    orderId: '501',
    protocolVersion: 'v1.2.3',
    status: 'complete',
    receipt: {
      realizedPnlAssets: '1250000000',
      executionFeeAssets: '2000000',
      vpiAssets: '1250000',
      carryAssets: '0',
      frozenSpreadAssets: '0',
      executionBountyAssets: '100000',
      preSettlementBalanceAssets: '10000000000',
      postSettlementBalanceAssets: '16246650000',
      preTraderClaimBalanceAssets: '0',
      postTraderClaimBalanceAssets: '0',
      executionNotionalAssets: '50625000000',
      postPositionSize: '0',
      postPositionMarginAssets: '0',
    },
    settlements: [],
  },
  txHash: sampleTxHash,
  blockNumber: '332919707',
  occurredAt: '2026-11-26T15:34:00Z',
}

const openEvent: ProtocolTradeRecord = {
  ...closeEvent,
  id: `${sampleTxHash}:8`,
  activityType: 'Open',
  orderId: '500',
  pnlAssets: null,
  execution: {
    ...closeEvent.execution!,
    orderId: '500',
    receipt: {
      ...closeEvent.execution!.receipt,
      realizedPnlAssets: '0',
      postPositionSize: '500000000000000000000',
      postPositionMarginAssets: '5000000000',
      preSettlementBalanceAssets: '15000000000',
      postSettlementBalanceAssets: '9996650000',
    },
  },
}

const sampleTxResponse: TransactionDetailsResponse = {
  network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
  txHash: sampleTxHash,
  blockNumber: '332919707',
  occurredAt: '2026-11-26T15:34:00Z',
  executorAddress: sampleKeeper,
  events: [openEvent, closeEvent],
}

function renderTx(entry: string | { pathname: string; search?: string; state?: TransactionRouteState }, locale: Locale = 'en') {
  render(
    <MemoryRouter initialEntries={[entry]}>
      <LocaleProvider initial={locale}>
        <Routes>
          <Route path="/tx/:txHash" element={<TransactionPage />} />
        </Routes>
      </LocaleProvider>
    </MemoryRouter>,
  )
}

beforeEach(() => {
  txQuery.mockReset()
  txQuery.mockReturnValue({
    data: sampleTxResponse,
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
  txTraceQuery.mockReset()
  txTraceQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
  })
  walletExposureQuery.mockReset()
  walletExposureQuery.mockReturnValue({
    data: {
      positions: [
        {
          positionId: `pos-${sampleTxHash}:8`,
          market: 'PLXY-PERP',
          status: 'closed',
          side: 'long',
          openedAt: '2026-11-26T15:30:00Z',
          closedAt: '2026-11-26T15:34:00Z',
          durationSeconds: 240,
          entryPrice: '98800000',
          exitPrice: '98750000',
          currentSize: '0',
          peakSize: '500000000000000000000',
          peakNotionalAssets: '50000000000',
          peakMarginAssets: '10000000000',
          entryLeverageX100: 500,
          maxLeverageX100: 500,
          currentLeverageX100: 0,
          realizedPnlAssets: '1250000000',
          unrealizedPnlAssets: '0',
          netPnlAssets: '1250000000',
          roiBps: 1250,
          totalFeesAssets: '1500000',
          totalVpiAssets: '1250000',
          totalKeeperBountyAssets: '0',
          mfePnlAssets: '1500000000',
          mfeBps: 1500,
          mfePrice: '98600000',
          mfeOccurredAt: '2026-11-26T15:32:00Z',
          maePnlAssets: '-100000000',
          maeBps: -100,
          maePrice: '98900000',
          maeOccurredAt: '2026-11-26T15:31:00Z',
          liquidationPrice: null,
          closestLiquidationBps: 1800,
          closestLiquidationAt: '2026-11-26T15:31:00Z',
          currentLiquidationBps: null,
          liquidatable: false,
          fillCount: 2,
          scaleInCount: 0,
          partialCloseCount: 0,
          marginAddCount: 0,
          openTxHash: sampleTxHash,
          closeTxHash: sampleTxHash,
          openOrderId: '500',
        },
      ],
      exposureTimeline: [],
    },
    isLoading: false,
    isError: false,
  })
})

afterEach(() => {
  vi.useRealTimers()
  vi.restoreAllMocks()
})

describe('TransactionPage', () => {
  it('renders full execution breakdown, account link, executor, and switches between multiple events', async () => {
    renderTx(`/tx/${sampleTxHash}?log=14`)

    expect(screen.queryByText('Verified execution receipt')).not.toBeInTheDocument()
    expect(screen.getByText(sampleTxHash)).toBeInTheDocument()
    expect(screen.getByText('Protocol fee assessed')).toBeInTheDocument()
    const directional = screen.getByText('Directional realized PnL').parentElement
    expect(directional).toHaveTextContent('+1,250.00 USDG')
    expect(directional).toHaveTextContent('Before fees, VPI & adjustments')
    expect(screen.getByText('Gross VPI charge').parentElement).toHaveTextContent('−1.250000 USDG')
    expect(screen.getByText('Actual account change')).toBeInTheDocument()
    expect(screen.getByText('Fully closed')).toBeInTheDocument()
    const closeShareBtn = screen.getByRole('button', { name: 'Share card' })
    expect(closeShareBtn).toBeInTheDocument()
    fireEvent.click(closeShareBtn)
    expect(await screen.findByAltText(/Closed long.*Directional P&L.*2.47% on executed notional/)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Post link on X/ })).toHaveAttribute('href', expect.stringContaining('%3Flog%3D14'))
    await waitFor(() => { expect(screen.getByRole('dialog')).toHaveFocus() })
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('dialog')).toBeNull()
    expect(screen.getByRole('link', { name: '0x1111…1111' })).toHaveAttribute(
      'href',
      `/wallets/${sampleAccount}`,
    )
    expect(screen.getByRole('link', { name: '0x9999…9999' })).toHaveAttribute(
      'href',
      `/keepers/${sampleKeeper}`,
    )
    expect(
      screen.queryByRole('link', { name: `View ${sampleKeeper} on Arbiscan` }),
    ).not.toBeInTheDocument()
    expect(
      screen.queryByRole('button', { name: `Copy ${sampleAccount}` }),
    ).not.toBeInTheDocument()

    // Direct links to the matched position lifecycle
    const expectedPositionPath = `/wallets/${sampleAccount}/positions/${encodeURIComponent(`pos-${sampleTxHash}:8`)}`
    expect(screen.getByRole('link', { name: 'Position lifecycle →' })).toHaveAttribute(
      'href',
      expectedPositionPath,
    )
    expect(screen.getByRole('link', { name: 'View full position lifecycle →' })).toHaveAttribute(
      'href',
      expectedPositionPath,
    )

    // Verify only the primary tx Arbiscan link is rendered (no duplicate or metadata-row Arbiscan buttons)
    const arbiscanHrefs = screen
      .getAllByRole('link')
      .map((el) => el.getAttribute('href') ?? '')
      .filter((href) => href.includes('arbiscan.io'))
    expect(arbiscanHrefs).toEqual([`https://sepolia.arbiscan.io/tx/${sampleTxHash}`])

    // Switch to the first event (#1 Open · log 8)
    fireEvent.click(screen.getByRole('button', { name: /#1 Open/i }))
    expect(screen.getByText('Open / increase')).toBeInTheDocument()
    const openShareBtn = screen.getByRole('button', { name: 'Share card' })
    expect(openShareBtn).toBeInTheDocument()
    fireEvent.click(openShareBtn)
    expect(await screen.findByAltText(/Opened long.*Executed notional/)).toBeInTheDocument()
    await waitFor(() => { expect(screen.getByRole('dialog')).toHaveFocus() })
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('dialog')).toBeNull()
  })

  it('hydrates immediately from router state even if the backend tx endpoint returns 404', () => {
    txQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Not found', 404),
    })

    renderTx({
      pathname: `/tx/${sampleTxHash}`,
      search: '?log=14',
      state: {
        trade: closeEvent,
        chainId: 421614,
        releaseVersion: 'v2.0.0',
        from: '/execution',
        fromLabel: 'Back to Execution',
      },
    })

    expect(screen.queryByText('Verified execution receipt')).not.toBeInTheDocument()
    expect(screen.getByText('Protocol fee assessed')).toBeInTheDocument()
    const breadcrumb = screen.getByRole('navigation', { name: 'Breadcrumb' })
    expect(within(breadcrumb).getByRole('link', { name: 'Execution' })).toHaveAttribute(
      'href',
      '/execution',
    )
  })

  it('rejects malformed tx hashes cleanly', () => {
    renderTx('/tx/not-a-tx-hash')
    expect(screen.getByText('Invalid transaction hash')).toBeInTheDocument()
  })

  it('waits for indexing on 404 before falling back to the not-indexed state and supports keep waiting', () => {
    vi.useFakeTimers()
    const refetch = vi.fn().mockResolvedValue({})
    txQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Not found', 404, 'NOT_FOUND'),
      refetch,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(txQuery).toHaveBeenLastCalledWith(sampleTxHash, { pollWhileNotFound: true })
    expect(screen.getByText('Waiting for transaction to be indexed')).toBeInTheDocument()
    expect(
      screen.queryByText('No Plether Perps execution indexed for this transaction'),
    ).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Arbiscan/i })).toHaveAttribute(
      'href',
      `https://sepolia.arbiscan.io/tx/${sampleTxHash}`,
    )

    act(() => {
      vi.advanceTimersByTime(5_000)
    })
    expect(screen.getByText('Checking automatically · 5s')).toBeInTheDocument()

    act(() => {
      vi.advanceTimersByTime(TX_INDEXING_WAIT_TIMEOUT_MS - 5_000)
    })
    expect(
      screen.getByText('No Plether Perps execution indexed for this transaction'),
    ).toBeInTheDocument()
    expect(txQuery).toHaveBeenLastCalledWith(sampleTxHash, { pollWhileNotFound: false })
    expect(screen.getByRole('link', { name: /Arbiscan/i })).toHaveAttribute(
      'href',
      `https://sepolia.arbiscan.io/tx/${sampleTxHash}`,
    )

    fireEvent.click(screen.getByRole('button', { name: 'Keep waiting' }))
    expect(refetch).toHaveBeenCalledTimes(1)
    expect(screen.getByText('Waiting for transaction to be indexed')).toBeInTheDocument()
    expect(txQuery).toHaveBeenLastCalledWith(sampleTxHash, { pollWhileNotFound: true })
  })

  it('transitions smoothly from waiting for indexing to the full transaction breakdown once indexed', () => {
    txQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Not found', 404, 'NOT_FOUND'),
      refetch: vi.fn(),
    })

    const { rerender } = render(
      <MemoryRouter initialEntries={[`/tx/${sampleTxHash}`]}>
        <Routes>
          <Route path="/tx/:txHash" element={<TransactionPage />} />
        </Routes>
      </MemoryRouter>,
    )

    expect(screen.getByText('Waiting for transaction to be indexed')).toBeInTheDocument()

    txQuery.mockReturnValue({
      data: sampleTxResponse,
      isLoading: false,
      isError: false,
      error: null,
      refetch: vi.fn(),
    })

    rerender(
      <MemoryRouter initialEntries={[`/tx/${sampleTxHash}`]}>
        <Routes>
          <Route path="/tx/:txHash" element={<TransactionPage />} />
        </Routes>
      </MemoryRouter>,
    )

    expect(screen.queryByText('Waiting for transaction to be indexed')).not.toBeInTheDocument()
    expect(screen.getByText(sampleTxHash)).toBeInTheDocument()
    expect(screen.getByText('Protocol fee assessed')).toBeInTheDocument()
  })

  it('pauses the indexing wait timeout while the browser tab is hidden', () => {
    vi.useFakeTimers()
    let visibility: DocumentVisibilityState = 'hidden'
    vi.spyOn(document, 'visibilityState', 'get').mockImplementation(() => visibility)

    txQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Not found', 404, 'NOT_FOUND'),
      refetch: vi.fn(),
    })

    renderTx(`/tx/${sampleTxHash}`)
    expect(screen.getByText('Waiting for transaction to be indexed')).toBeInTheDocument()

    act(() => {
      vi.advanceTimersByTime(TX_INDEXING_WAIT_TIMEOUT_MS + 10_000)
    })
    expect(screen.getByText('Waiting for transaction to be indexed')).toBeInTheDocument()

    visibility = 'visible'
    act(() => {
      vi.advanceTimersByTime(TX_INDEXING_WAIT_TIMEOUT_MS)
    })
    expect(
      screen.getByText('No Plether Perps execution indexed for this transaction'),
    ).toBeInTheDocument()
  })

  it('shows an error state immediately for non-404 transaction errors instead of waiting', () => {
    const refetch = vi.fn().mockResolvedValue({})
    txQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Internal server error', 500),
      refetch,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('Unable to load transaction receipt')).toBeInTheDocument()
    expect(screen.queryByText('Waiting for transaction to be indexed')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Try again' }))
    expect(refetch).toHaveBeenCalledTimes(1)
  })

  it('renders protocol-level batch finalization manifest, Pyth oracle window, and event trace even with zero trade fills', () => {
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'batch_finalization',
        blockNumber: '333079617',
        occurredAt: '2026-11-27T06:22:10Z',
        executorAddress: sampleKeeper,
        batchSummary: {
          totalOrders: 2,
          executedOrders: 1,
          failedOrExpiredOrders: 1,
          uniqueAccounts: 2,
          minLatencySeconds: 2,
          medianLatencySeconds: 3,
          maxLatencySeconds: 4,
          totalVpiAssets: '12500000',
          oracleMinPublishTime: '2026-11-27T06:22:08Z',
          oracleMaxPublishTime: '2026-11-27T06:22:09Z',
          oracleSpreadSeconds: 1,
          oraclePrice: '1054110000000000000',
          oracleFrozen: false,
        },
        finalizedOrders: [
          {
            orderId: '901',
            account: sampleAccount,
            side: 'long',
            commitTxHash: `0x${'2'.repeat(64)}`,
            commitBlock: '333079609',
            commitAt: '2026-11-27T06:22:08Z',
            latencySeconds: 2,
            latencyBlocks: 8,
            terminalStatus: 'Executed',
            terminalReason: 'Executed',
            failureReason: null,
            failedConstraint: null,
            executionMode: 'live',
            executionPrice: '1054120000000000000',
            oraclePrice: '1054110000000000000',
            oracleFrozen: false,
            vpiAssets: '12500000',
            frozenCloseSpreadAssets: null,
          },
          {
            orderId: '902',
            account: `0x${'3'.repeat(40)}`,
            side: 'short',
            commitTxHash: `0x${'4'.repeat(64)}`,
            commitBlock: '333079580',
            commitAt: '2026-11-27T06:22:06Z',
            latencySeconds: 4,
            latencyBlocks: 37,
            terminalStatus: 'Expired',
            terminalReason: 'Expired',
            failureReason: '2',
            failedConstraint: 'SLIPPAGE_OR_TTL',
            executionMode: 'live',
            executionPrice: null,
            oraclePrice: '1054110000000000000',
            oracleFrozen: false,
            vpiAssets: null,
            frozenCloseSpreadAssets: null,
          },
        ],
        protocolEvents: [
          {
            logIndex: 11,
            contractAddress: `0x${'5'.repeat(40)}`,
            eventName: 'OrderFinalized',
            account: sampleAccount,
            orderId: '901',
            side: 'long',
            data: { status: '2', terminalReason: 'Executed' },
          },
        ],
        lpSettlement: null,
        events: [],
      },
      isLoading: false,
      isError: false,
      error: null,
    })

    renderTx(`/tx/${sampleTxHash}`)
    expect(screen.getByText('Batch finalization manifest (2 orders)')).toBeInTheDocument()
    expect(screen.getByText('1/2 executed')).toBeInTheDocument()
    expect(screen.getAllByText('SLIPPAGE_OR_TTL').length).toBeGreaterThanOrEqual(1)
    expect(screen.getByText('On-chain protocol event trace (1)')).toBeInTheDocument()
    expect(screen.getByText('OrderFinalized')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'JSON' }))
    expect(screen.getByText(/"terminalReason": "Executed"/)).toBeInTheDocument()
  })

  it('matches batch orders via execution.orderId when activity.orderId is null, shows Viewing ↑, and switches fill on Inspect fill click', () => {
    const scrollSpy = vi.fn()
    Element.prototype.scrollIntoView = scrollSpy

    txQuery.mockReturnValue({
      data: {
        ...sampleTxResponse,
        events: [
          { ...openEvent, orderId: null },
          { ...closeEvent, orderId: null },
        ],
        finalizedOrders: [
          {
            orderId: '500',
            account: sampleAccount,
            side: 'long',
            commitTxHash: null,
            commitBlock: '332919700',
            commitAt: '2026-11-26T15:33:55Z',
            latencySeconds: 2,
            latencyBlocks: 7,
            terminalStatus: 'Executed',
            terminalReason: 'Executed',
            failureReason: null,
            failedConstraint: null,
            executionMode: 'live',
            executionPrice: '94740000',
            oraclePrice: '94740000',
            oracleFrozen: false,
            vpiAssets: '1250000',
            frozenCloseSpreadAssets: null,
          },
          {
            orderId: '501',
            account: sampleAccount,
            side: 'long',
            commitTxHash: null,
            commitBlock: '332919701',
            commitAt: '2026-11-26T15:33:56Z',
            latencySeconds: 3,
            latencyBlocks: 6,
            terminalStatus: 'Executed',
            terminalReason: 'Executed',
            failureReason: null,
            failedConstraint: null,
            executionMode: 'live',
            executionPrice: '94700000',
            oraclePrice: '94700000',
            oracleFrozen: false,
            vpiAssets: '1250000',
            frozenCloseSpreadAssets: null,
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}?log=14`)

    // Order #501 (Close, log 14) is active -> shows Viewing ↑, while Order #500 shows Inspect fill
    expect(screen.getByRole('button', { name: 'Viewing ↑' })).toBeInTheDocument()
    const inspectBtn = screen.getByRole('button', { name: 'Inspect fill' })
    fireEvent.click(inspectBtn)

    // Switches to Order #500 (Open) and scrolls back up to the breakdown
    expect(screen.getByText('Open / increase')).toBeInTheDocument()
    expect(scrollSpy).toHaveBeenCalledTimes(1)
  })

  it('renders LP Vault Activity and Sponsored UserOperation metadata when present without trade fills', () => {
    const userOpHash = `0x${'e'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'lp_vault_tx',
        blockNumber: '333100123',
        occurredAt: '2026-11-28T12:00:00Z',
        executorAddress: sampleKeeper,
        finalizedOrders: [],
        protocolEvents: [
          {
            logIndex: 4,
            contractAddress: '0x1234000000000000000000000000000000005678',
            eventName: 'DepositRequest',
            account: sampleAccount,
            orderId: null,
            side: null,
            data: { requestId: '7', rawAmount: '500000000' },
          },
        ],
        sponsoredOperation: {
          userOpHash,
          sender: sampleAccount,
          blockNumber: '333100123',
          success: true,
          actualGasCostWei: '150000000000000',
          maxCostWei: '300000000000000',
          occurredAt: '2026-11-28T12:00:00Z',
        },
        events: [],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getAllByText('LP Vault Activity').length).toBeGreaterThanOrEqual(1)
    expect(screen.getByText('Sponsored UserOperation')).toBeInTheDocument()
    expect(screen.getByText('DepositRequest')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /0xeeee/i })).toHaveAttribute(
      'href',
      `/sponsored?op=${encodeURIComponent(userOpHash)}`,
    )
  })

  it('links liquidation execution prices to the resolved oracle update ID instead of /latest', () => {
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'liquidation',
        blockNumber: '334145757',
        occurredAt: '2026-12-01T10:06:02Z',
        executorAddress: sampleKeeper,
        batchSummary: null,
        finalizedOrders: [],
        protocolEvents: [],
        lpSettlement: null,
        events: [
          {
            id: `${sampleTxHash}:15`,
            activityType: 'Liquidated',
            account: sampleAccount,
            orderId: null,
            side: 'long',
            price: '94410358',
            oracleUpdateId: '2068119',
            sizeDelta: '19550700000000000000000000',
            amountAssets: '9205359898',
            pnlAssets: null,
            keeperBountyAssets: '9205359898',
            txHash: sampleTxHash,
            blockNumber: '334145757',
            occurredAt: '2026-12-01T10:06:02Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    const priceLinks = screen.getAllByRole('link', { name: '1.0559' })
    expect(priceLinks).toHaveLength(2)
    for (const link of priceLinks) {
      expect(link).toHaveAttribute('href', '/oracle/updates/2068119')
    }
  })

  it('does not link historical execution prices to /oracle/updates/latest when oracleUpdateId is unresolved', () => {
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'liquidation',
        blockNumber: '334145757',
        occurredAt: '2026-12-01T10:06:02Z',
        executorAddress: sampleKeeper,
        batchSummary: null,
        finalizedOrders: [],
        protocolEvents: [],
        lpSettlement: null,
        events: [
          {
            id: `${sampleTxHash}:15`,
            activityType: 'Liquidated',
            account: sampleAccount,
            orderId: null,
            side: 'long',
            price: '94410358',
            oracleUpdateId: null,
            sizeDelta: '19550700000000000000000000',
            amountAssets: '9205359898',
            pnlAssets: null,
            keeperBountyAssets: '9205359898',
            txHash: sampleTxHash,
            blockNumber: '334145757',
            occurredAt: '2026-12-01T10:06:02Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.queryByRole('link', { name: '1.0559' })).not.toBeInTheDocument()
    expect(screen.getAllByText('1.0559')).toHaveLength(2)
  })

  it('renders rich liquidation timing, fee-share split, maintenance breach, and 6-decimal settlement reconciliation', () => {
    const openTxHash = `0x${'b'.repeat(64)}`
    const treasuryAddr = `0x${'c'.repeat(40)}`
    const housePoolAddr = `0x${'d'.repeat(40)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'liquidation',
        blockNumber: '334145757',
        occurredAt: '2026-12-01T10:06:02Z',
        executorAddress: sampleKeeper,
        batchSummary: null,
        liquidationBatch: {
          totalItems: 2,
          liquidatedCount: 1,
          skippedSolventCount: 1,
          skippedNoPositionCount: 0,
          failedCount: 0,
          totalKeeperBountyAssets: '9205359898',
          items: [
            {
              index: 0,
              account: sampleAccount,
              result: 'Liquidated',
              keeperBountyAssets: '9205359898',
            },
            {
              index: 1,
              account: `0x${'2'.repeat(40)}`,
              result: 'SkippedSolvent',
              keeperBountyAssets: '0',
            },
          ],
        },
        finalizedOrders: [],
        protocolEvents: [],
        lpSettlement: null,
        events: [
          {
            id: `${sampleTxHash}:15`,
            activityType: 'Liquidated',
            account: sampleAccount,
            orderId: null,
            side: 'long',
            price: '94410358',
            oracleUpdateId: '2068119',
            sizeDelta: '19550700000000000000000000',
            amountAssets: '9205359898',
            pnlAssets: null,
            keeperBountyAssets: '9205359898',
            liquidation: {
              timing: {
                positionOpenedAt: '2026-11-30T15:28:33Z',
                positionOpenBlock: '333933827',
                positionOpenTxHash: openTxHash,
                positionOpenOrderId: '14',
                holdDurationSeconds: 67049,
                holdBlocks: 211930,
                firstBreachOracleUpdateId: '2068119',
                firstBreachMinPublishTime: '2026-12-01T10:05:58Z',
                firstBreachMaxPublishTime: '2026-12-01T10:05:58Z',
                firstBreachBasketPrice: '94409640',
                firstBreachTriggerKind: 'basket_mark',
                breachToExecutionOracleSeconds: 0,
                breachToLiquidationSeconds: 4,
                breachingUpdatesCount: 1,
                priorSolventOracleUpdateId: '2068118',
                priorSolventMaxPublishTime: '2026-12-01T10:05:53Z',
                priorSolventBasketPrice: '94405077',
                oracleUpdateId: '2068119',
                oracleMinPublishTime: '2026-12-01T10:05:58Z',
                oracleMaxPublishTime: '2026-12-01T10:05:58Z',
                oracleFetchedAt: '2026-12-01T10:05:59Z',
                oracleSpreadSeconds: 0,
                oracleBasketPrice: '94409640',
                oracleToLiquidationSeconds: 4,
                publishToFetchSeconds: 1,
                fetchToLiquidationSeconds: 3,
                liquidationStalenessLimitSeconds: 15,
                stalenessBudgetUsedBps: 2667,
                adverseConfidenceDeltaRaw: '718',
                adverseConfidenceBps: 0.07,
                adverseConfidenceMultiplierBps: 2500,
              },
              position: {
                entryPrice: '94169108',
                entryNotionalAssets: '18410719797756',
                liquidationNotionalAssets: '18457885861506',
                liquidationThresholdPrice: '94407065',
                entryMarginAssets: '99935519574',
                entryLeverageX100: 18422,
                priceMoveBps: -22.8,
                maintenanceMarginBps: 10,
                maintenanceMarginAssets: '18457885861',
                preLiquidationEquityAssets: '17813336862',
                maintenanceShortfallAssets: '644548999',
                scaleInCount: 0,
                partialCloseCount: 0,
                marginAddCount: 0,
              },
              feeShare: {
                source: 'receipt_verified',
                totalChargeAssets: '18410719797',
                effectiveChargeBps: 9.97,
                keeperBountyAssets: '9205359898',
                lpFeeShareAssets: '9205359899',
                protocolTreasuryFeeAssets: '0',
                keeperShareBps: 5000,
                lpShareBps: 5000,
                protocolShareBps: 0,
                keeperAddress: sampleKeeper,
                protocolTreasuryAddress: treasuryAddr,
                housePoolAddress: housePoolAddr,
                policyLiquidationChargeBps: 10,
                policyMinimumChargeAssets: '1000000',
                policyKeeperShareBps: 5000,
                policyProtocolShareBps: 0,
                policyLpShareBps: 5000,
              },
              settlement: {
                receiptAvailable: true,
                activeMarginUnlockedAssets: '66936561240',
                liquidationReserveUnlockedAssets: '18410719797',
                otherLockedMarginUnlockedAssets: '0',
                totalMarginUnlockedAssets: '85347281037',
                carryRealizedAssets: '1957160628',
                carryFromFreeBalanceAssets: '0',
                carryFromMarginAssets: '1957160628',
                remainingUnsettledCarryAssets: '0',
                directionalPnlAssets: '-47166063750',
                housePoolTotalInflowAssets: '56371423649',
                vpiOrOtherClawbackAssets: '0',
                badDebtAssets: '0',
                totalDebitedAssets: '67533944175',
                netAccountChangeAssets: '-67533944175',
                returnedToFreeBalanceAssets: '17813336862',
                freeBalanceSeizedAssets: '0',
              },
              batch: {
                isBatch: true,
                batchIndex: 0,
                totalItems: 2,
                liquidatedCount: 1,
                skippedSolventCount: 1,
                skippedNoPositionCount: 0,
                failedCount: 0,
                result: 'Liquidated',
              },
            },
            txHash: sampleTxHash,
            blockNumber: '334145757',
            occurredAt: '2026-12-01T10:06:02Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}?log=15`)

    // Hero displays full liquidated notional (NOT the 9.21K USDG keeper bounty)
    expect(screen.getByText('Liquidated Exposure')).toBeInTheDocument()
    expect(screen.getByText('18,457,885.86 USDG')).toBeInTheDocument()
    expect(screen.queryByText('9.21K USDG')).not.toBeInTheDocument()
    expect(screen.getAllByText('Quantity liquidated').length).toBeGreaterThanOrEqual(2)
    expect(screen.queryByText('Quantity added')).not.toBeInTheDocument()
    expect(screen.getByText('Liquidated (Flat)')).toBeInTheDocument()

    // Timing timeline & staleness budget (first breaching oracle update -> execution mark -> liquidation)
    expect(
      screen.getByText('First Breach Mark → Execution Mark → Liquidated On-Chain'),
    ).toBeInTheDocument()
    expect(screen.getByText('Became Liquidatable')).toBeInTheDocument()
    expect(screen.getByText('Same update')).toBeInTheDocument()
    expect(screen.getAllByText('1st breach tick').length).toBeGreaterThanOrEqual(1)
    expect(screen.getByText('Reaction 4s')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: '1.05595 (-5s)' })).toHaveAttribute(
      'href',
      '/oracle/updates/2068118',
    )
    expect(screen.getByText(/Liquidation Oracle Staleness Budget/i)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Opened #14' })).toHaveAttribute(
      'href',
      `/tx/${openTxHash}`,
    )

    // Fee share split & 6-decimal reconciliation
    expect(screen.getByText('Liquidation Penalty & Fee Share')).toBeInTheDocument()
    expect(screen.getByText('Receipt verified')).toBeInTheDocument()
    expect(screen.getByText('Keeper 50.00%')).toBeInTheDocument()
    expect(screen.getByText('HousePool LPs 50.00%')).toBeInTheDocument()
    expect(screen.getByText('Treasury 0.00%')).toBeInTheDocument()
    expect(screen.getByText('Liquidation reserve unlocked (bucket #3)')).toBeInTheDocument()
    expect(screen.getByText('Equity returned to free balance')).toBeInTheDocument()
    expect(screen.getByText('None (0.00 USDG)')).toBeInTheDocument()

    // Multi-account liquidation batch manifest
    expect(
      screen.getByText('Liquidation batch manifest (2 accounts evaluated)'),
    ).toBeInTheDocument()
    expect(screen.getByText('SkippedSolvent')).toBeInTheDocument()
  })

  it('degrades liquidation settlement cleanly when on-chain receipt logs are unavailable', () => {
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'liquidation',
        blockNumber: '334145757',
        occurredAt: '2026-12-01T10:06:02Z',
        executorAddress: sampleKeeper,
        events: [
          {
            id: `${sampleTxHash}:15`,
            activityType: 'Liquidated',
            account: sampleAccount,
            orderId: null,
            side: 'long',
            price: '94410358',
            oracleUpdateId: '2068119',
            sizeDelta: '19550700000000000000000000',
            amountAssets: '9205359898',
            pnlAssets: null,
            keeperBountyAssets: '9205359898',
            liquidation: {
              timing: {
                positionOpenedAt: null,
                positionOpenBlock: null,
                positionOpenTxHash: null,
                positionOpenOrderId: null,
                holdDurationSeconds: null,
                holdBlocks: null,
                oracleUpdateId: '2068119',
                oracleMinPublishTime: '2026-12-01T10:05:58Z',
                oracleMaxPublishTime: '2026-12-01T10:05:58Z',
                oracleFetchedAt: null,
                oracleSpreadSeconds: 0,
                oracleBasketPrice: '94409640',
                oracleToLiquidationSeconds: 4,
                publishToFetchSeconds: null,
                fetchToLiquidationSeconds: null,
                liquidationStalenessLimitSeconds: 15,
                stalenessBudgetUsedBps: 2667,
                adverseConfidenceDeltaRaw: '718',
                adverseConfidenceBps: 0.68,
                adverseConfidenceMultiplierBps: 2500,
              },
              position: {
                entryPrice: null,
                entryNotionalAssets: null,
                liquidationNotionalAssets: '18457885861506',
                entryMarginAssets: null,
                entryLeverageX100: null,
                priceMoveBps: null,
                maintenanceMarginBps: 10,
                maintenanceMarginAssets: '18457885861',
                preLiquidationEquityAssets: null,
                maintenanceShortfallAssets: null,
                scaleInCount: 0,
                partialCloseCount: 0,
                marginAddCount: 0,
              },
              feeShare: {
                source: 'policy_derived',
                totalChargeAssets: '18410719796',
                effectiveChargeBps: 9.97,
                keeperBountyAssets: '9205359898',
                lpFeeShareAssets: '9205359898',
                protocolTreasuryFeeAssets: '0',
                keeperShareBps: 5000,
                lpShareBps: 5000,
                protocolShareBps: 0,
                keeperAddress: sampleKeeper,
                protocolTreasuryAddress: null,
                housePoolAddress: `0x${'d'.repeat(40)}`,
                policyLiquidationChargeBps: 10,
                policyMinimumChargeAssets: '1000000',
                policyKeeperShareBps: 5000,
                policyProtocolShareBps: 0,
                policyLpShareBps: 5000,
              },
              settlement: {
                receiptAvailable: false,
                activeMarginUnlockedAssets: null,
                liquidationReserveUnlockedAssets: null,
                otherLockedMarginUnlockedAssets: null,
                totalMarginUnlockedAssets: null,
                carryRealizedAssets: null,
                carryFromFreeBalanceAssets: null,
                carryFromMarginAssets: null,
                remainingUnsettledCarryAssets: null,
                directionalPnlAssets: null,
                housePoolTotalInflowAssets: null,
                vpiOrOtherClawbackAssets: null,
                badDebtAssets: null,
                totalDebitedAssets: null,
                netAccountChangeAssets: null,
                returnedToFreeBalanceAssets: null,
                freeBalanceSeizedAssets: null,
              },
              batch: null,
            },
            txHash: sampleTxHash,
            blockNumber: '334145757',
            occurredAt: '2026-12-01T10:06:02Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('18,457,885.86 USDG')).toBeInTheDocument()
    expect(screen.getByText('Policy-derived split')).toBeInTheDocument()
    expect(
      screen.getByText(/Full on-chain receipt logs were unavailable for this request/i),
    ).toBeInTheDocument()
    expect(screen.queryByText('Liquidation reserve unlocked (bucket #3)')).not.toBeInTheDocument()
  })

  it.each([
    ['en', 'Margin Collateral Added', '+5,000.00 USDG', '20.00×', '10.00×', '+4.24% (+424 bps)', '-0.25% (-25 bps)'],
    ['tr-TR', 'Eklenen pozisyon teminatı', '+5.000,00 USDG', '20,00×', '10,00×', '+%4,24 (+424 bp)', '-%0,25 (-25 bp)'],
  ] as const)('shows added margin, leverage and signed safety buffers in %s without trade placeholders', async (
    locale, title, amount, before, after, gained, initial,
  ) => {
    const openTxHash = `0x${'c'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'protocol_tx',
        blockNumber: '334200100',
        occurredAt: '2026-12-01T11:00:00Z',
        executorAddress: sampleAccount,
        finalizedOrders: [],
        protocolEvents: [],
        lpSettlement: null,
        events: [
          {
            id: `${sampleTxHash}:6`,
            activityType: 'Add margin',
            account: sampleAccount,
            orderId: null,
            side: 'long',
            price: null,
            sizeDelta: null,
            amountAssets: '5000000000',
            pnlAssets: null,
            marginAction: {
              kind: 'add_margin',
              positionId: 'pos-14',
              side: 'long',
              positionSize: '100000000000000000000000',
              entryPrice: '94000000',
              entryNotionalAssets: '100000000000',
              addedMarginAssets: '5000000000',
              marginBeforeAssets: '5000000000',
              marginAfterAssets: '10000000000',
              leverageBeforeX100: 2000,
              leverageAfterX100: 1000,
              liquidationPriceBefore: '98500000',
              liquidationPriceAfter: '103000000',
              liquidationBufferBeforeBps: -25,
              liquidationBufferAfterBps: 399,
              liquidationBufferGainedBps: 424,
              openTxHash,
              openOrderId: '14',
            },
            txHash: sampleTxHash,
            blockNumber: '334200100',
            occurredAt: '2026-12-01T11:00:00Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`, locale)

    expect(await screen.findByText(title)).toBeInTheDocument()
    expect(screen.getByText(amount)).toBeInTheDocument()
    expect(screen.getAllByText(before).length).toBeGreaterThanOrEqual(1)
    expect(screen.getAllByText(after).length).toBeGreaterThanOrEqual(1)
    expect(screen.getAllByText(gained).length).toBeGreaterThanOrEqual(1)
    expect(screen.getAllByText(initial, { exact: false }).length).toBeGreaterThanOrEqual(1)
    expect(screen.queryByText('Executed Exposure')).not.toBeInTheDocument()
    expect(screen.queryByText('Execution Price')).not.toBeInTheDocument()
  })

  it('renders Clearinghouse Deposit hero AND Sponsored UserOperation gas utilization bar on mixed AA deposit tx', () => {
    const userOpHash = `0x${'f'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'sponsored_tx',
        blockNumber: '334200200',
        occurredAt: '2026-12-01T11:05:00Z',
        executorAddress: sampleKeeper,
        finalizedOrders: [],
        protocolEvents: [],
        sponsoredOperation: {
          userOpHash,
          sender: sampleAccount,
          blockNumber: '334200200',
          success: true,
          actualGasCostWei: '150000000000000',
          maxCostWei: '300000000000000',
          gasUtilizationBps: 5000,
          gasSavedWei: '150000000000000',
          occurredAt: '2026-12-01T11:05:00Z',
        },
        events: [
          {
            id: `${sampleTxHash}:3`,
            activityType: 'Deposit',
            account: sampleAccount,
            orderId: null,
            side: null,
            price: null,
            sizeDelta: null,
            amountAssets: '25000000000',
            pnlAssets: null,
            marginAction: {
              kind: 'funding',
              direction: 'deposit',
              amountAssets: '25000000000',
              payer: sampleAccount,
              asset: 'USDG',
              totalDepositsThroughTxAssets: '50000000000',
              totalWithdrawalsThroughTxAssets: '10000000000',
              netDepositsThroughTxAssets: '40000000000',
              fundingTxCount: 3,
            },
            txHash: sampleTxHash,
            blockNumber: '334200200',
            occurredAt: '2026-12-01T11:05:00Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('Clearinghouse Deposit')).toBeInTheDocument()
    expect(screen.getByText('+25,000.00 USDG')).toBeInTheDocument()
    expect(screen.getByText('+40,000.00 USDG')).toBeInTheDocument()
    expect(screen.getByText('Sponsored UserOperation')).toBeInTheDocument()
    expect(screen.getByText('0.000150 ETH')).toBeInTheDocument()
    expect(screen.getByText('50.0%')).toBeInTheDocument()
    expect(screen.queryByText('Executed Exposure')).not.toBeInTheDocument()
  })

  it('renders Order Commit panel with forward finalization link and oracle link', () => {
    const finTxHash = `0x${'d'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'order_commit',
        blockNumber: '334200300',
        occurredAt: '2026-12-01T11:10:00Z',
        executorAddress: sampleAccount,
        finalizedOrders: [],
        committedOrders: [
          {
            orderId: '812',
            account: sampleAccount,
            side: 'long',
            commitBlock: '334200300',
            commitAt: '2026-12-01T11:10:00Z',
            terminalTxHash: finTxHash,
            terminalBlock: '334200308',
            terminalAt: '2026-12-01T11:10:02Z',
            terminalStatus: 'Executed',
            terminalReason: 'Executed',
            failureReason: null,
            failedConstraint: null,
            executionMode: 'live',
            executionPrice: '94410000',
            oraclePrice: '94410000',
            oracleUpdateId: '2068119',
            oracleFrozen: false,
            latencySeconds: 2,
            latencyBlocks: 8,
            orderProtections: null,
          },
        ],
        protocolEvents: [],
        events: [],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getAllByText('Order Commit').length).toBeGreaterThanOrEqual(1)
    expect(screen.getByText('Order committed (#812)')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /1\.0559/i })).toHaveAttribute(
      'href',
      '/oracle/updates/2068119',
    )
  })

  it('renders TP/SL Protection price ladder, trigger oracle link, and linked orders', () => {
    const openTxHash = `0x${'a'.repeat(64)}`
    const closeTxHash = `0x${'b'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'protection_tx',
        blockNumber: '334200400',
        occurredAt: '2026-12-01T11:15:00Z',
        executorAddress: sampleKeeper,
        finalizedOrders: [],
        protectionActions: [
          {
            logIndex: 9,
            eventName: 'PositionProtectionTriggered',
            account: sampleAccount,
            protectionId: '77',
            status: 'Triggered',
            triggeredLeg: 'TakeProfit',
            takeProfitTriggerPrice: '93000000',
            stopLossTriggerPrice: '96000000',
            triggerMarkPrice: '92950000',
            triggerPublishTime: '2026-12-01T11:14:58Z',
            triggerOracleUpdateId: '2068250',
            triggerBountyAssets: '2500000',
            armedBlock: '334100000',
            updatedBlock: '334200400',
            parentOrderId: '501',
            parentOrderTxHash: openTxHash,
            parentEntryPrice: '94500000',
            parentSide: 'long',
            linkedOrderId: '599',
            linkedOrderTxHash: closeTxHash,
            linkedOrderStatus: 'Executed',
            linkedExecutionPrice: '92950000',
          },
        ],
        protocolEvents: [],
        events: [],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('Protection #77')).toBeInTheDocument()
    expect(screen.getByText('HIT')).toBeInTheDocument()
    expect(screen.getByText('2.50 USDG')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /1\.0705/i })).toHaveAttribute(
      'href',
      '/oracle/updates/2068250',
    )
    expect(screen.getByRole('link', { name: 'Order #501' })).toHaveAttribute(
      'href',
      `/tx/${openTxHash}`,
    )
    expect(screen.getByRole('link', { name: 'Order #599' })).toHaveAttribute(
      'href',
      `/tx/${closeTxHash}`,
    )
  })

  it('renders structured LP Vault Activity cards, enriched LP Epoch Settlement snapshot, and Expired Order failure diagnosis', () => {
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'lp_settlement',
        blockNumber: '334200500',
        occurredAt: '2026-12-01T11:20:00Z',
        executorAddress: sampleKeeper,
        lpSettlement: {
          epoch: 18,
          status: 'confirmed_success',
          signerAddress: sampleKeeper,
          confirmationDepth: 12,
          createdAt: '2026-12-01T11:19:50Z',
          confirmedAt: '2026-12-01T11:20:00Z',
          settlementLatencySeconds: 10,
          seniorDepositAssets: '50000000000',
          seniorRedeemAssets: '10000000000',
          juniorDepositAssets: '20000000000',
          juniorRedeemAssets: '5000000000',
          netSeniorFlowAssets: '40000000000',
          netJuniorFlowAssets: '15000000000',
          netTotalFlowAssets: '55000000000',
          totalGrossFlowAssets: '85000000000',
          seniorBacklog: false,
          juniorBacklog: false,
          entriesDeferred: false,
          vaultSnapshot: {
            blockNumber: '334200500',
            observedAt: '2026-12-01T11:20:00Z',
            markFresh: true,
            seniorTotalAssets: '750000000000',
            juniorTotalAssets: '250000000000',
            totalPoolAssets: '1000000000000',
            seniorShareBps: 7500,
            seniorSharePriceWad: '1025000000000000000',
            juniorSharePriceWad: '1084000000000000000',
          },
        },
        lpVaultActions: [
          {
            logIndex: 4,
            vaultAddress: '0x1111111111111111111111111111111111111111',
            tranche: 'senior',
            actionKind: 'deposit_request',
            eventName: 'DepositRequest',
            requestId: '18',
            assetsAmount: '50000000000',
            sharesAmount: null,
            owner: sampleAccount,
            controller: sampleAccount,
            from: null,
            to: null,
          },
          {
            logIndex: 5,
            vaultAddress: '0x2222222222222222222222222222222222222222',
            tranche: 'junior',
            actionKind: 'shares_minted',
            eventName: 'SharesMinted',
            requestId: null,
            assetsAmount: null,
            sharesAmount: '1250500000000',
            owner: sampleAccount,
            controller: null,
            from: '0x0000000000000000000000000000000000000000',
            to: sampleAccount,
          },
        ],
        finalizedOrders: [
          {
            orderId: '905',
            account: sampleAccount,
            side: 'short',
            commitTxHash: `0x${'e'.repeat(64)}`,
            commitBlock: '334200450',
            commitAt: '2026-12-01T11:19:40Z',
            latencySeconds: 20,
            latencyBlocks: 50,
            terminalStatus: 'Expired',
            terminalReason: 'Expired',
            failureReason: 'SLIPPAGE_OR_TTL',
            failedConstraint: 'SLIPPAGE_OR_TTL',
            executionMode: 'live',
            executionPrice: null,
            oraclePrice: '94410000',
            oracleUpdateId: '2068300',
            oracleFrozen: false,
            vpiAssets: null,
            frozenCloseSpreadAssets: null,
          },
        ],
        protocolEvents: [],
        events: [],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('LP Epoch Settlement (#18)')).toBeInTheDocument()
    expect(screen.getByText('HousePool Tranche State at Settlement')).toBeInTheDocument()
    expect(screen.getByText('1,000,000.00 USDG')).toBeInTheDocument()
    expect(screen.getByText('75.0% Sr / 25.0% Jr')).toBeInTheDocument()
    expect(screen.getByText('senior Tranche')).toBeInTheDocument()
    expect(screen.getByText('1,250.50 shares')).toBeInTheDocument()
    expect(screen.getByText('Why Order #905 did not fill')).toBeInTheDocument()
    expect(
      screen.getByText('Oracle mark breached the order price or slippage bound'),
    ).toBeInTheDocument()
  })

  it('renders both English explanation and original Solidity error for a reverted sponsored UserOperation', () => {
    const userOpHash = `0x${'f'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'sponsored_tx',
        blockNumber: '333100125',
        occurredAt: '2026-12-01T20:43:28Z',
        finalizedOrders: [],
        protocolEvents: [],
        sponsoredOperation: {
          userOpHash,
          sender: sampleAccount,
          blockNumber: '333100125',
          success: false,
          actualGasCostWei: '87135752933240',
          maxCostWei: '300000000000000',
          occurredAt: '2026-12-01T20:43:28Z',
          contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
          revertSelector: '0x12345678',
          revertMessage: 'Max slippage was too tight against the current onchain mark price.',
          finality: 'observed',
        },
        events: [],
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('Reverted (awaiting finality)')).toBeInTheDocument()
    expect(
      screen.getByText('Max slippage was too tight against the current onchain mark price.'),
    ).toBeInTheDocument()
    expect(
      screen.getByText('CfdOrderPolicyEvaluator__SlippageToleranceTooTight'),
    ).toBeInTheDocument()
  })

  it('auto-loads and renders Execution Call Trace with revert path for a reverted UserOperation', () => {
    const userOpHash = `0x${'f'.repeat(64)}`
    txQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        txHash: sampleTxHash,
        txKind: 'sponsored_tx',
        blockNumber: '333100125',
        occurredAt: '2026-12-01T20:43:28Z',
        finalizedOrders: [],
        protocolEvents: [],
        sponsoredOperation: {
          userOpHash,
          sender: sampleAccount,
          blockNumber: '333100125',
          success: false,
          actualGasCostWei: '87135752933240',
          maxCostWei: '300000000000000',
          occurredAt: '2026-12-01T20:43:28Z',
          contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
          revertSelector: '0x37831a80',
          revertMessage: "Max slippage is too tight against the protocol's on-chain mark price.",
          finality: 'observed',
        },
        events: [],
      },
      isLoading: false,
      isError: false,
    })
    txTraceQuery.mockReturnValue({
      data: {
        txHash: sampleTxHash,
        available: true,
        truncated: false,
        frameCount: 2,
        reason: null,
        root: {
          type: 'CALL',
          from: sampleKeeper,
          to: '0x433709009b8330fda32311df1c2afa402ed8d009',
          value: '0x0',
          gas: '0x100000',
          gasUsed: '0x40000',
          input: '0x765e827f',
          output: null,
          error: null,
          revertReason: null,
          contractError: null,
          revertSelector: null,
          revertMessage: null,
          calls: [
            {
              type: 'STATICCALL',
              from: sampleAccount,
              to: '0x412266d9a467150dd0ec645d12e62e116c2109b8',
              value: null,
              gas: '0x40000',
              gasUsed: '0x12000',
              input: '0x03f52f09',
              output: '0x37831a800000000000000000000000000000000000000000000000000000000005ee4d200000000000000000000000000000000000000000000000000000000005f21db0',
              error: 'execution reverted',
              revertReason: null,
              contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
              revertSelector: '0x37831a80',
              revertMessage: "Max slippage is too tight against the protocol's on-chain mark price.",
              calls: [],
            },
          ],
        },
      },
      isLoading: false,
      isError: false,
    })

    renderTx(`/tx/${sampleTxHash}`)

    expect(screen.getByText('Execution Call Trace')).toBeInTheDocument()
    expect(screen.getByText('2 frames · Revert found')).toBeInTheDocument()
    expect(screen.getByText('Revert Root Cause')).toBeInTheDocument()
  })
})
