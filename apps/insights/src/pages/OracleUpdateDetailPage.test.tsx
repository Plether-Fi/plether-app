import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { render, screen } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { describe, expect, it } from 'vitest'
import type { OracleUpdateDetailResponse } from '../api'
import { OracleUpdateDetailPage } from './OracleUpdateDetailPage'

const MOCK_DETAIL: OracleUpdateDetailResponse = {
  network: {
    chainId: 421614,
    releaseVersion: 'v1.4.2',
    settlementAssetSymbol: 'USDG',
  },
  observedAt: '2026-11-27T21:14:10Z',
  update: {
    id: '48219',
    source: 'backend_hermes_latest_v2',
    status: 'admitted',
    minPublishTime: '2026-11-27T21:14:02Z',
    maxPublishTime: '2026-11-27T21:14:03Z',
    fetchedAt: '2026-11-27T21:14:04Z',
    spreadSeconds: 1,
    lagSeconds: 2,
    vaaCount: 6,
    basketPrice: '94589000',
    displayPriceCap: '200000000',
    reconstructedBasketPrice: '94589000',
    reconstructionDiffRaw: 0,
    previousBasketPrice: '94631000',
    displayDeltaBps: 4,
    reference24hId: '48120',
    reference24hBasketPrice: '95032000',
    reference24hMaxPublishTime: '2026-11-26T21:14:00Z',
    displayChange24hBps: 42,
    maxComponentConfidenceBps: 5,
    totalTargetWeightBps: 10000,
    totalEffectiveShareBps: 10000,
  },
  navigation: {
    previousId: '48218',
    nextId: '48220',
    previousMaxPublishTime: '2026-11-27T21:13:58Z',
    nextMaxPublishTime: '2026-11-27T21:14:07Z',
  },
  thresholds: {
    maxComponentDivergenceSeconds: 5,
    orderStalenessLimitSeconds: 15,
    liquidationStalenessLimitSeconds: 30,
    maxConfidenceRatioBps: 50,
    adverseConfidenceMultiplierBps: 15000,
    displayPriceCap: '200000000',
  },
  admissionChecks: [
    {
      key: 'six_feed_signature',
      label: '6-feed Pyth signature & completeness',
      status: 'passed',
      threshold: '6/6 FX feeds signed',
      currentValue: '6/6 feeds',
      rejections24h: 0,
      description: 'All 6 PLXY FX feeds verified together',
    },
  ],
  components: [
    {
      symbol: 'EUR/USD',
      feedSymbol: 'EUR/USD',
      feedId: '0xa995d00bb36a63cef7fd2c287dc105fc8f3d93779f062f09551b0af3e81ec30b',
      price: '108620000',
      rawPrice: '108620000',
      confidence: '42000',
      confidenceBps: 4,
      confidenceExceeded: false,
      exponent: -8,
      publishTime: '2026-11-27T21:14:02Z',
      driftFromMinSeconds: 0,
      weightBps: 5760,
      basePrice: '117500000',
      contribution: '53247080',
      effectiveShareBps: 5629,
      changeFromBaseBps: -756,
      inverted: false,
    },
  ],
  settledOrders: [
    {
      orderId: '9042',
      account: '0x1111111111111111111111111111111111111111',
      side: 'long',
      status: 'Executed',
      txHash: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
      executionPrice: '94587000',
      executionOraclePrice: '94589000',
      commitTimestamp: '2026-11-27T21:14:01Z',
      terminalTimestamp: '2026-11-27T21:14:05Z',
    },
  ],
}

describe('OracleUpdateDetailPage', () => {
  it('renders basket pie chart, component breakdown, and settled orders', () => {
    const queryClient = new QueryClient({
      defaultOptions: { queries: { enabled: false, retry: false } },
    })
    queryClient.setQueryData(['insights', 'oracle', 'update', '48219'], MOCK_DETAIL)

    render(
      <QueryClientProvider client={queryClient}>
        <MemoryRouter initialEntries={['/oracle/updates/48219']}>
          <Routes>
            <Route path="/oracle/updates/:id" element={<OracleUpdateDetailPage />} />
          </Routes>
        </MemoryRouter>
      </QueryClientProvider>,
    )

    expect(screen.getByRole('heading', { name: '1.05411 PLXY' })).toBeInTheDocument()
    expect(screen.getByText('+4.0 bps vs prev')).toBeInTheDocument()
    const changeBadges = screen.getAllByText('▲ 0.42%')
    expect(changeBadges).toHaveLength(1)
    expect(changeBadges[0]).toHaveAttribute('title', '24h change (ref 1.04968)')
    expect(screen.getByRole('link', { name: '1.04968 (#48120)' })).toHaveAttribute(
      'href',
      '/oracle/updates/48120',
    )
    expect(screen.getByText('PLXY Currency Basket Composition')).toBeInTheDocument()
    expect(screen.getByText('Exact sum match')).toBeInTheDocument()
    expect(screen.getByRole('columnheader', { name: 'Uncertainty (±)' })).toBeInTheDocument()
    expect(screen.getByText('Basket Uncertainty (±)')).toBeInTheDocument()
    expect(screen.getByText('±2.3 bps')).toBeInTheDocument()
    expect(screen.getByText('±4.0 bps')).toBeInTheDocument()
    expect(screen.getByText('Basket: ±2.25 bps')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: '0xa995d00b…1ec30b' })).toHaveAttribute(
      'href',
      '/oracle/feeds/0xa995d00bb36a63cef7fd2c287dc105fc8f3d93779f062f09551b0af3e81ec30b',
    )
    expect(screen.getByText('#9042')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: '← Prev #48218' })).toHaveAttribute(
      'href',
      '/oracle/updates/48218',
    )
    expect(screen.getByRole('link', { name: 'Next #48220 →' })).toHaveAttribute(
      'href',
      '/oracle/updates/48220',
    )
  })

  it('renders liquidations settled with the oracle update even when settledOrders is empty', () => {
    const liqTxHash = '0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617'
    const queryClient = new QueryClient({
      defaultOptions: { queries: { enabled: false, retry: false } },
    })
    queryClient.setQueryData(['insights', 'oracle', 'update', '2068119'], {
      ...MOCK_DETAIL,
      update: {
        ...MOCK_DETAIL.update,
        id: '2068119',
        basketPrice: '94409640',
      },
      settledOrders: [],
      settledLiquidations: [
        {
          account: '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6',
          side: 'long',
          liquidationPrice: '94410358',
          sizeDelta: '19550700000000000000000000',
          keeperBountyAssets: '9205359898',
          txHash: liqTxHash,
          blockNumber: '334145757',
          logIndex: 15,
          occurredAt: '2026-12-01T10:06:02Z',
        },
      ],
    })

    render(
      <QueryClientProvider client={queryClient}>
        <MemoryRouter initialEntries={['/oracle/updates/2068119']}>
          <Routes>
            <Route path="/oracle/updates/:id" element={<OracleUpdateDetailPage />} />
          </Routes>
        </MemoryRouter>
      </QueryClientProvider>,
    )

    expect(screen.getByText('On-chain Liquidations (1)')).toBeInTheDocument()
    expect(screen.getByText('1 liquidation')).toBeInTheDocument()
    expect(screen.getByText('Liquidated')).toBeInTheDocument()
    expect(screen.getByText('9,205.36 USDG')).toBeInTheDocument()
    expect(screen.getAllByText('1.0559 PLXY').length).toBeGreaterThanOrEqual(2)
    expect(screen.getByRole('link', { name: '0x8ebd…4617' })).toHaveAttribute(
      'href',
      `/tx/${liqTxHash}?log=15`,
    )
    expect(
      screen.queryByText(/No orders or liquidations settled on this oracle update/i),
    ).not.toBeInTheDocument()
  })
})
