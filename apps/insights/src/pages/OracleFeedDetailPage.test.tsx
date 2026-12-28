import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { describe, expect, it } from 'vitest'
import type { OracleFeedDetailResponse } from '../api'
import { OracleFeedDetailPage } from './OracleFeedDetailPage'

const JPY_FEED_ID = '0xef2c98c804ba503c6a707e38be4dfbb16683775f195b091252bf24693042fd52'

const MOCK_FEED_DETAIL: OracleFeedDetailResponse = {
  network: {
    chainId: 421614,
    releaseVersion: 'v2.2.0',
    settlementAssetSymbol: 'USDG',
  },
  observedAt: '2026-12-11T09:02:00Z',
  feed: {
    symbol: 'JPY/USD',
    feedSymbol: 'USD/JPY',
    pythSymbol: 'FX.USD/JPY',
    feedId: JPY_FEED_ID,
    historyChannel: 'real_time',
    inverted: true,
    weightBps: 1360,
    basePrice: '638000',
    exponent: -3,
    pythRegistryUrl: `https://docs.pyth.network/pro/price-feed-ids?search=${JPY_FEED_ID}`,
    pythMetadataUrl: `https://pyth.dourolabs.app/hermes/v2/price_feeds/${JPY_FEED_ID}`,
    pythContractAddress: '0x0B73614636C855Bf23F342F307FB981A3e47f42B',
    pletherOracleAddress: '0x1111111111111111111111111111111111111111',
  },
  latest: {
    updateId: '48219',
    source: 'backend_hermes_latest_v2',
    publishTime: '2026-12-11T09:01:58Z',
    fetchedAt: '2026-12-11T09:01:59Z',
    ageSeconds: 2,
    driftFromMinSeconds: 0,
    rawPrice: '161059',
    price: '620890',
    confidence: '48',
    confidenceBps: 0.3,
    basketImpactBps: 0.04,
    contribution: '13235000',
    effectiveShareBps: 1415,
    changeFromBaseBps: -268,
    change24hBps: 42,
    reference24hPrice: '618290',
    reference24hRawPrice: '161736',
    basketPrice: '94589000',
    aggregateBasketUncertaintyBps: 0.3,
    vaaCount: 1,
    latestUpdateDataHex: '0x504e415501000000deadbeef',
    settlementTxHash: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
  },
  stats24h: {
    sampleCount: 3,
    minPrice: '618290',
    maxPrice: '621500',
    minRawPrice: '160900',
    maxRawPrice: '161736',
    medianConfidenceBps: 0.3,
    p95ConfidenceBps: 0.8,
    maxConfidenceBps: 0.9,
    maxBasketImpactBps: 0.13,
    avgDriftSeconds: 0.3,
    maxDriftSeconds: 1,
    laggingLegCount: 1,
    confidenceRejections24h: 0,
    divergenceRejections24h: 1,
  },
  thresholds: {
    maxComponentDivergenceSeconds: 5,
    orderStalenessLimitSeconds: 15,
    liquidationStalenessLimitSeconds: 30,
    maxConfidenceRatioBps: 25,
    adverseConfidenceMultiplierBps: 2500,
  },
  history24h: [
    {
      timestamp: '2026-12-10T09:00:00Z',
      rawPrice: '161736',
      price: '618290',
      confidence: '50',
      confidenceBps: 0.3,
      basketImpactBps: 0.04,
      exponent: -3,
    },
    {
      timestamp: '2026-12-10T21:00:00Z',
      rawPrice: '161320',
      price: '619886',
      confidence: '145',
      confidenceBps: 0.9,
      basketImpactBps: 0.13,
      exponent: -3,
    },
    {
      timestamp: '2026-12-11T09:01:58Z',
      rawPrice: '161059',
      price: '620890',
      confidence: '48',
      confidenceBps: 0.3,
      basketImpactBps: 0.04,
      exponent: -3,
    },
  ],
  recentUpdates: [
    {
      updateId: '48219',
      source: 'backend_hermes_latest_v2',
      publishTime: '2026-12-11T09:01:58Z',
      fetchedAt: '2026-12-11T09:01:59Z',
      driftFromMinSeconds: 0,
      rawPrice: '161059',
      price: '620890',
      confidence: '48',
      confidenceBps: 0.3,
      basketImpactBps: 0.04,
      exponent: -3,
      basketPrice: '94589000',
      vaaCount: 1,
      ordersSettledCount: 2,
      settlementTxHash: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
    },
    {
      updateId: '48218',
      source: 'backend_hermes_latest_v2',
      publishTime: '2026-12-11T09:01:54Z',
      fetchedAt: '2026-12-11T09:01:55Z',
      driftFromMinSeconds: 1,
      rawPrice: '161070',
      price: '620848',
      confidence: '48',
      confidenceBps: 0.3,
      basketImpactBps: 0.04,
      exponent: -3,
      basketPrice: '94584000',
      vaaCount: 1,
      ordersSettledCount: 0,
      settlementTxHash: null,
    },
  ],
  allFeeds: [
    {
      symbol: 'EUR/USD',
      feedSymbol: 'EUR/USD',
      feedId: '0xa995d00bb36a63cef7fd2c287dc105fc8f3d93779f062f09551b0af3e81ec30b',
      weightBps: 5760,
      inverted: false,
    },
    {
      symbol: 'JPY/USD',
      feedSymbol: 'USD/JPY',
      feedId: JPY_FEED_ID,
      weightBps: 1360,
      inverted: true,
    },
  ],
}

describe('OracleFeedDetailPage', () => {
  function renderFeed(data: OracleFeedDetailResponse) {
    const queryClient = new QueryClient({
      defaultOptions: { queries: { enabled: false, retry: false } },
    })
    queryClient.setQueryData(['insights', 'oracle', 'feed', JPY_FEED_ID], data)

    render(
      <QueryClientProvider client={queryClient}>
        <MemoryRouter initialEntries={[`/oracle/feeds/${JPY_FEED_ID}`]}>
          <Routes>
            <Route path="/oracle/feeds/:feedId" element={<OracleFeedDetailPage />} />
          </Routes>
        </MemoryRouter>
      </QueryClientProvider>,
    )
  }

  it('keeps persisted prices neutral when the feed has no freshness policy', () => {
    renderFeed({
      ...MOCK_FEED_DETAIL,
      latest: { ...MOCK_FEED_DETAIL.latest, ageSeconds: 53331 },
      thresholds: { ...MOCK_FEED_DETAIL.thresholds, orderStalenessLimitSeconds: null },
    })

    expect(screen.getByText('Persisted · 14h 48m old')).toHaveClass('text-neutral-info')
    expect(screen.getByText('±0.3 bps uncertainty')).toHaveClass('text-neutral-info')
    expect(screen.getByText('+0.42% (24h)')).toHaveClass('text-positive')
  })

  it('uses the order staleness limit to flag stale feeds', () => {
    renderFeed({
      ...MOCK_FEED_DETAIL,
      latest: { ...MOCK_FEED_DETAIL.latest, ageSeconds: 16 },
    })

    expect(screen.getByText('Stale · 16s old')).toHaveClass('text-warning')
  })

  it('steps through the same spot and uncertainty readings by touch and keyboard', () => {
    renderFeed(MOCK_FEED_DETAIL)
    const chart = screen.getByRole('slider', { name: /spot price and uncertainty chart/i })
    chart.getBoundingClientRect = () => new DOMRect(30, 0, 360, 260)
    fireEvent.pointerDown(chart, { pointerType: 'touch', clientX: 35 })
    expect(chart.getAttribute('aria-valuetext')).toContain('USD/JPY 161.736, ±0.3 bps')
    fireEvent.pointerMove(chart, { pointerType: 'touch', clientX: 210 })
    expect(chart.getAttribute('aria-valuetext')).toContain('USD/JPY 161.320, ±0.9 bps')
    fireEvent.keyDown(chart, { key: 'End' })
    expect(chart.getAttribute('aria-valuetext')).toContain('USD/JPY 161.059, ±0.3 bps')
    fireEvent.keyDown(chart, { key: 'ArrowLeft' })
    expect(chart.getAttribute('aria-valuetext')).toContain('USD/JPY 161.320, ±0.9 bps')
  })

  it('renders Pyth feed identity, raw/normalized toggle, charts, proof verifier, and recent updates', () => {
    renderFeed(MOCK_FEED_DETAIL)

    expect(screen.getByText('Pyth FX Feed · FX.USD/JPY')).toBeInTheDocument()
    expect(screen.getByText('Inverted → JPY/USD')).toBeInTheDocument()
    expect(screen.getByRole('heading', { name: /161\.059/ })).toBeInTheDocument()
    expect(screen.getByText(JPY_FEED_ID)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Verify on Pyth Registry ↗' })).toHaveAttribute(
      'href',
      MOCK_FEED_DETAIL.feed.pythRegistryUrl,
    )
    expect(screen.getByRole('link', { name: 'Latest Update #48219 →' })).toHaveAttribute(
      'href',
      '/oracle/updates/48219',
    )
    expect(screen.getAllByText('Basket: ±0.04 bps')).toHaveLength(2)
    expect(screen.getByText('0x504e415501000000deadbeef')).toBeInTheDocument()
    expect(screen.getAllByRole('link', { name: '0xaaaa…aaaa' })).toHaveLength(2)
    expect(
      screen.getByRole('link', {
        name: 'View 0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa on Arbiscan',
      }),
    ).toHaveAttribute(
      'href',
      'https://sepolia.arbiscan.io/tx/0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
    )
    expect(
      screen.getByRole('link', {
        name: 'View 0x0B73614636C855Bf23F342F307FB981A3e47f42B on Arbiscan',
      }),
    ).toHaveAttribute(
      'href',
      'https://sepolia.arbiscan.io/address/0x0B73614636C855Bf23F342F307FB981A3e47f42B',
    )
    expect(screen.getByText('Off-chain (Hermes)')).toBeInTheDocument()

    // Toggle to normalized orientation
    fireEvent.click(screen.getByRole('button', { name: 'Normalized (JPY/USD)' }))
    expect(screen.getByRole('heading', { name: /0\.00621/ })).toBeInTheDocument()
  })
})
