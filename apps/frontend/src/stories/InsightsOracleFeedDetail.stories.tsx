import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import type { OracleFeedDetailResponse, OracleFeedHistoryPoint } from '../../../insights/src/api/oracle'
import { OracleFeedDetailPage } from '../../../insights/src/pages/OracleFeedDetailPage'
import './InsightsPositionBreakdown.css'

const ALL_FEEDS = [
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
    feedId: '0xef2c98c804ba503c6a707e38be4dfbb16683775f195b091252bf24693042fd52',
    weightBps: 1360,
    inverted: true,
  },
  {
    symbol: 'GBP/USD',
    feedSymbol: 'GBP/USD',
    feedId: '0x84c2dde9633d93d1bcad84e7dc41c9d56578b7ec52fabedc1f335d673df0a7c1',
    weightBps: 1190,
    inverted: false,
  },
  {
    symbol: 'CAD/USD',
    feedSymbol: 'USD/CAD',
    feedId: '0x3112b03a41c910ed446852aacf67118cb1bec67b2cd0b9a214c58cc0eaa2ecca',
    weightBps: 910,
    inverted: true,
  },
  {
    symbol: 'SEK/USD',
    feedSymbol: 'USD/SEK',
    feedId: '0x8ccb376aa871517e807358d4e3cf0bc7fe4950474dbe6c9ffc21ef64e43fc676',
    weightBps: 420,
    inverted: true,
  },
  {
    symbol: 'CHF/USD',
    feedSymbol: 'USD/CHF',
    feedId: '0x0b1e3297e69f162877b577b0d6a47a0d63b2392bc8499e6540da4187a63e28f8',
    weightBps: 360,
    inverted: true,
  },
]

function buildFxHistory({
  count,
  endIso,
  baseRaw,
  exponent,
  inverted,
  shareBps,
  waveAmp,
  driftAmp,
  confBpsAt,
}: {
  count: number
  endIso: string
  baseRaw: number
  exponent: number
  inverted: boolean
  shareBps: number
  waveAmp: number
  driftAmp: number
  confBpsAt: (i: number) => number
}): OracleFeedHistoryPoint[] {
  const endMs = Date.parse(endIso)
  const stepMs = 30 * 60 * 1000
  const startMs = endMs - (count - 1) * stepMs
  return Array.from({ length: count }, (_, i) => {
    const frac = i / Math.max(1, count - 1)
    const rawFloat =
      baseRaw + Math.sin(i * 0.42) * waveAmp + (frac - 0.5) * driftAmp + Math.cos(i * 0.9) * (waveAmp * 0.3)
    const rawInt = Math.round(rawFloat * 10 ** Math.abs(exponent))
    const normFloat = inverted ? 1 / rawFloat : rawFloat
    const normInt = Math.round(normFloat * 1e8)
    const confBps = Number(confBpsAt(i).toFixed(1))
    const confInt = Math.max(1, Math.round((rawInt * confBps) / 10_000))
    const impact = Number(((confBps * shareBps) / 10_000).toFixed(2))
    return {
      timestamp: new Date(startMs + i * stepMs).toISOString(),
      rawPrice: String(rawInt),
      price: String(normInt),
      confidence: String(confInt),
      confidenceBps: confBps,
      basketImpactBps: impact,
      exponent,
    }
  })
}

const SAMPLE_VAA_HEX =
  '0x504e415501000000033801000000040d002f8b7d4c6e91a3b2c0d1e2f30415263748596a7b8c9d0e1f2a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f80'

const JPY_HISTORY_BASE = buildFxHistory({
  count: 48,
  endIso: '2026-12-11T09:01:58Z',
  baseRaw: 161.18,
  exponent: -3,
  inverted: true,
  shareBps: 1415,
  waveAmp: 0.38,
  driftAmp: -0.45,
  confBpsAt: (i) => {
    if (i === 18 || i === 19) return 1.1
    if (i === 33) return 0.9
    return 0.3 + ((i * 7) % 4) * 0.1
  },
})

const JPY_HISTORY: OracleFeedHistoryPoint[] = [
  ...JPY_HISTORY_BASE.slice(0, -1),
  {
    timestamp: '2026-12-11T09:01:58Z',
    rawPrice: '161059',
    price: '620890',
    confidence: '48',
    confidenceBps: 0.3,
    basketImpactBps: 0.04,
    exponent: -3,
  },
]

function historyBounds(points: readonly OracleFeedHistoryPoint[]) {
  const norms = points.map((p) => Number(p.price))
  const raws = points.map((p) => Number(p.rawPrice))
  return {
    minPrice: String(Math.min(...norms)),
    maxPrice: String(Math.max(...norms)),
    minRawPrice: String(Math.min(...raws)),
    maxRawPrice: String(Math.max(...raws)),
  }
}

const JPY_BOUNDS = historyBounds(JPY_HISTORY)

const USD_JPY_FEED: OracleFeedDetailResponse = {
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
    feedId: ALL_FEEDS[1].feedId,
    historyChannel: 'real_time',
    inverted: true,
    weightBps: 1360,
    basePrice: '638000',
    exponent: -3,
    pythRegistryUrl: `https://docs.pyth.network/pro/price-feed-ids?search=${ALL_FEEDS[1].feedId}`,
    pythMetadataUrl: `https://pyth.dourolabs.app/hermes/v2/price_feeds/${ALL_FEEDS[1].feedId}`,
    pythContractAddress: '0x0B73614636C855Bf23F342F307FB981A3e47f42B',
    pletherOracleAddress: '0x2d6B7a8b4f903349f2f9E2E2B7A3B0D1F4C8E901',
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
    change24hBps: 31,
    reference24hPrice: '618971',
    reference24hRawPrice: '161558',
    basketPrice: '94589000',
    aggregateBasketUncertaintyBps: 0.3,
    vaaCount: 1,
    latestUpdateDataHex: SAMPLE_VAA_HEX,
    settlementTxHash: '0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617',
  },
  stats24h: {
    sampleCount: JPY_HISTORY.length,
    ...JPY_BOUNDS,
    medianConfidenceBps: 0.4,
    p95ConfidenceBps: 0.9,
    maxConfidenceBps: 1.1,
    maxBasketImpactBps: 0.16,
    avgDriftSeconds: 0.2,
    maxDriftSeconds: 1,
    laggingLegCount: 6,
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
  history24h: JPY_HISTORY,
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
      ordersSettledCount: 3,
      settlementTxHash: '0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617',
    },
    {
      updateId: '48218',
      source: 'backend_hermes_latest_v2',
      publishTime: '2026-12-11T09:01:54Z',
      fetchedAt: '2026-12-11T09:01:55Z',
      driftFromMinSeconds: 1,
      rawPrice: '161072',
      price: '620840',
      confidence: '64',
      confidenceBps: 0.4,
      basketImpactBps: 0.06,
      exponent: -3,
      basketPrice: '94584200',
      vaaCount: 1,
      ordersSettledCount: 0,
      settlementTxHash: null,
    },
    {
      updateId: '48217',
      source: 'backend_hermes_reveal_v2',
      publishTime: '2026-12-11T09:01:49Z',
      fetchedAt: '2026-12-11T09:01:51Z',
      driftFromMinSeconds: 0,
      rawPrice: '161041',
      price: '620960',
      confidence: '48',
      confidenceBps: 0.3,
      basketImpactBps: 0.04,
      exponent: -3,
      basketPrice: '94592100',
      vaaCount: 1,
      ordersSettledCount: 1,
      settlementTxHash: '0x3a4f7c12d9b8e04156a7c2f90e1d4b8a7c6e5f4d3b2a1908f7e6d5c4b3a29100',
    },
    {
      updateId: '48216',
      source: 'backend_hermes_latest_v2',
      publishTime: '2026-12-11T09:01:44Z',
      fetchedAt: '2026-12-11T09:01:45Z',
      driftFromMinSeconds: 1,
      rawPrice: '161095',
      price: '620751',
      confidence: '97',
      confidenceBps: 0.6,
      basketImpactBps: 0.08,
      exponent: -3,
      basketPrice: '94579800',
      vaaCount: 1,
      ordersSettledCount: 0,
      settlementTxHash: null,
    },
  ],
  allFeeds: ALL_FEEDS,
}

const SEK_HISTORY_BASE = buildFxHistory({
  count: 48,
  endIso: '2026-12-11T09:01:58Z',
  baseRaw: 10.42,
  exponent: -5,
  inverted: true,
  shareBps: 397,
  waveAmp: 0.06,
  driftAmp: 0.08,
  confBpsAt: (i) => {
    if (i >= 10 && i <= 14) return 18.5 + (i - 10) * 1.9
    if (i === 28 || i === 29) return 21.4
    if (i === 47) return 19.8
    return 1.2 + ((i * 5) % 6) * 0.6
  },
})

const SEK_HISTORY: OracleFeedHistoryPoint[] = [
  ...SEK_HISTORY_BASE.slice(0, -1),
  {
    timestamp: '2026-12-11T09:01:58Z',
    rawPrice: '1042053',
    price: '9596441',
    confidence: '2063',
    confidenceBps: 19.8,
    basketImpactBps: 0.79,
    exponent: -5,
  },
]

const SEK_BOUNDS = historyBounds(SEK_HISTORY)

const USD_SEK_VOLATILE_FEED: OracleFeedDetailResponse = {
  ...USD_JPY_FEED,
  feed: {
    symbol: 'SEK/USD',
    feedSymbol: 'USD/SEK',
    pythSymbol: 'FX.USD/SEK',
    feedId: ALL_FEEDS[4].feedId,
    historyChannel: 'fixed_rate@200ms',
    inverted: true,
    weightBps: 420,
    basePrice: '10860000',
    exponent: -5,
    pythRegistryUrl: `https://docs.pyth.network/pro/price-feed-ids?search=${ALL_FEEDS[4].feedId}`,
    pythMetadataUrl: `https://pyth.dourolabs.app/hermes/v2/price_feeds/${ALL_FEEDS[4].feedId}`,
    pythContractAddress: '0x0B73614636C855Bf23F342F307FB981A3e47f42B',
    pletherOracleAddress: '0x2d6B7a8b4f903349f2f9E2E2B7A3B0D1F4C8E901',
  },
  latest: {
    ...USD_JPY_FEED.latest,
    updateId: '48219',
    driftFromMinSeconds: 2,
    rawPrice: '1042053',
    price: '9596441',
    confidence: '2063',
    confidenceBps: 19.8,
    basketImpactBps: 0.79,
    contribution: '3711000',
    effectiveShareBps: 397,
    changeFromBaseBps: -1163,
    change24hBps: -84,
    reference24hPrice: '9677700',
    reference24hRawPrice: '1033303',
    aggregateBasketUncertaintyBps: 1.9,
  },
  stats24h: {
    sampleCount: SEK_HISTORY.length,
    ...SEK_BOUNDS,
    medianConfidenceBps: 2.4,
    p95ConfidenceBps: 22.3,
    maxConfidenceBps: 26.1,
    maxBasketImpactBps: 1.04,
    avgDriftSeconds: 1.4,
    maxDriftSeconds: 4,
    laggingLegCount: 21,
    confidenceRejections24h: 0,
    divergenceRejections24h: 3,
  },
  history24h: SEK_HISTORY,
  recentUpdates: [
    {
      updateId: '48219',
      source: 'backend_hermes_latest_v2',
      publishTime: '2026-12-11T09:01:58Z',
      fetchedAt: '2026-12-11T09:01:59Z',
      driftFromMinSeconds: 2,
      rawPrice: '1042053',
      price: '9596441',
      confidence: '2063',
      confidenceBps: 19.8,
      basketImpactBps: 0.79,
      exponent: -5,
      basketPrice: '94589000',
      vaaCount: 1,
      ordersSettledCount: 2,
      settlementTxHash: '0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617',
    },
    {
      updateId: '48218',
      source: 'backend_hermes_latest_v2',
      publishTime: '2026-12-11T09:01:54Z',
      fetchedAt: '2026-12-11T09:01:55Z',
      driftFromMinSeconds: 3,
      rawPrice: '1041890',
      price: '9597942',
      confidence: '1480',
      confidenceBps: 14.2,
      basketImpactBps: 0.56,
      exponent: -5,
      basketPrice: '94584200',
      vaaCount: 1,
      ordersSettledCount: 0,
      settlementTxHash: null,
    },
    {
      updateId: '48217',
      source: 'backend_hermes_reveal_v2',
      publishTime: '2026-12-11T09:01:49Z',
      fetchedAt: '2026-12-11T09:01:51Z',
      driftFromMinSeconds: 1,
      rawPrice: '1041720',
      price: '9599509',
      confidence: '260',
      confidenceBps: 2.5,
      basketImpactBps: 0.1,
      exponent: -5,
      basketPrice: '94592100',
      vaaCount: 1,
      ordersSettledCount: 1,
      settlementTxHash: '0x3a4f7c12d9b8e04156a7c2f90e1d4b8a7c6e5f4d3b2a1908f7e6d5c4b3a29100',
    },
  ],
}

function OracleFeedHarness({ data }: { data: OracleFeedDetailResponse }) {
  const queryClient = useMemo(() => {
    const client = new QueryClient({
      defaultOptions: {
        queries: {
          enabled: false,
          retry: false,
          staleTime: Infinity,
          gcTime: Infinity,
        },
      },
    })
    client.setQueryData(['insights', 'status'], {
      network: data.network,
      observedAt: data.observedAt,
    })
    client.setQueryData(['insights', 'divisions', 'live'], null)
    client.setQueryData(['insights', 'oracle', 'feed', data.feed.feedId.toLowerCase()], data)
    return client
  }, [data])

  return (
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[`/oracle/feeds/${data.feed.feedId}`]}>
        <div className="min-h-screen bg-[#0d0a0c] p-4 text-[#f5efe9] sm:p-8">
          <div className="mx-auto max-w-6xl">
            <Routes>
              <Route path="/oracle/feeds/:feedId" element={<OracleFeedDetailPage />} />
            </Routes>
          </div>
        </div>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta: Meta<typeof OracleFeedHarness> = {
  title: 'Insights/Oracle — Pyth Feed Detail',
  component: OracleFeedHarness,
  parameters: {
    layout: 'fullscreen',
    backgrounds: { default: 'dark' },
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const UsdJpyInvertedFeed: Story = {
  args: {
    data: USD_JPY_FEED,
  },
}

export const UsdSekVolatileFeed: Story = {
  args: {
    data: USD_SEK_VOLATILE_FEED,
  },
}
