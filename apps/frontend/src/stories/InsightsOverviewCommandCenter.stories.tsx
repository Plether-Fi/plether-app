import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo } from 'react'
import { MemoryRouter } from 'react-router-dom'
import { expect, fireEvent, within } from 'storybook/test'
import { OverviewPage } from '../../../insights/src/pages/OverviewPage'
import { InsightsPreviewLayout } from './InsightsPreviewLayout'

const SAMPLE_TX_1 = '0x5faa91c3481a9f0c2e4182b6f174d33a9032bc01a7e2c9a18d71c002f3aa406a'
const SAMPLE_TX_2 = '0x8d651c6c3592e10a566f221becf3d1e1dea33dc0dc8dfffc72946e57840b0443'
const SAMPLE_TX_3 = '0x4b019c8e120f481209fa8b651cc20a89340928af1298ce010293ab12de007720'
const SAMPLE_TX_4 = '0x71cc81ab920e411209fa8b651cc20a89340928af1298ce010293ab12de00391a'
const SAMPLE_TX_5 = '0x29de11f0382a711209fa8b651cc20a89340928af1298ce010293ab12de00880c'

const WALLET_1 = '0x099bc618da2be91ff3d07dac86eddb7d3f6a19ef'
const WALLET_2 = '0x94d23c1a2b4c5d6e7f8091a2b3c4d5e6f708192a'
const WALLET_3 = '0x44f912a8c7e091b23d81234567890abcdef033bc'
const WALLET_4 = '0x0fee91a8c7e091b23d81234567890abcdef0192a'
const WALLET_5 = '0x77b122a8c7e091b23d81234567890abcdef0901e'

function SeededOverview({ degraded = false }: { degraded?: boolean }) {
  const client = useMemo(() => {
    const qc = new QueryClient({
      defaultOptions: {
        queries: {
          retry: false,
          staleTime: Infinity,
          refetchInterval: false,
          refetchOnMount: false,
          refetchOnWindowFocus: false,
          refetchOnReconnect: false,
        },
      },
    })

    qc.setQueryData(['insights', 'status'], {
      healthy: !degraded,
      latestIndexedBlock: 333510952,
      latestIndexedAt: '2026-11-28T22:24:30Z',
      chainId: 421614,
    })

    qc.setQueryData(['insights', 'overview'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      headBlock: '333510952',
      execution: {
        orders24h: 2073,
        executed24h: degraded ? 1941 : 2068,
        fillRate24hBps: degraded ? 9363 : 9976,
        latencyP50Seconds: degraded ? 5 : 2,
        latencyP95Seconds: degraded ? 14 : 4,
      },
      liquidity: {
        latestEpoch: 148,
        readiness: degraded ? 'degraded' : 'healthy',
        confirmedSettlements24h: 24,
      },
      sponsored: {
        configured: true,
        stack: 'kernel',
        enabled: !degraded,
        ops24h: 842,
        successRate24hBps: degraded ? 9420 : 9952,
      },
      protocol: {
        releaseVersion: 'v2.0.0',
        deploymentBlock: '320000000',
        pinnedContracts: 14,
      },
      infra: {
        overallStatus: degraded ? 'degraded' : 'healthy',
        dbReachable: true,
        dbPingLatencyMs: 4,
        rpcReachable: true,
        rpcLatencyMs: degraded ? 142 : 18,
        healthyServices: degraded ? 8 : 9,
        totalServices: 9,
        awsControlPlaneAvailable: true,
      },
    })

    qc.setQueryData(['insights', 'oracle', 'health'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      overallStatus: degraded ? 'frozen' : 'healthy',
      regime: degraded ? 'Frozen' : 'Live',
      live: {
        latestUpdateId: '2043883',
        basketPrice: '94740000',
        onChainMarkPrice: '94740000',
        spreadSeconds: degraded ? 4 : 1,
      },
      summary24h: {
        admittedUpdates: 4210,
        admissionRateBps: degraded ? 9640 : 9992,
      },
      components: [
        { symbol: 'EUR/USD', feedId: 'eur', confidenceExceeded: false },
        { symbol: 'JPY/USD', feedId: 'jpy', confidenceExceeded: degraded },
        { symbol: 'GBP/USD', feedId: 'gbp', confidenceExceeded: false },
        { symbol: 'CAD/USD', feedId: 'cad', confidenceExceeded: false },
        { symbol: 'SEK/USD', feedId: 'sek', confidenceExceeded: false },
        { symbol: 'CHF/USD', feedId: 'chf', confidenceExceeded: false },
      ],
    })

    qc.setQueryData(['insights', 'market', 'exposure'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      currentMarkPrice: '94740000',
      markObservedAt: '2026-11-28T22:24:28Z',
      summary: {
        longOpenInterestAssets: '119550000000000',
        shortOpenInterestAssets: '105460000000000',
        totalOpenInterestAssets: '225010000000000',
        netSkewAssets: '14090000000000',
        longShareBps: 5313,
        shortShareBps: 4687,
        openPositionCount: 18,
        longCount: 10,
        shortCount: 8,
        avgLeverageX100: 840,
      },
      positions: [],
    })

    qc.setQueryData(['insights', 'market', 'fad-risk'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      observedBlock: '333510952',
      markPrice: '94740000',
      calendar: {
        regime: degraded ? 'fad_runway' : 'live',
        fadWindow: degraded,
        oracleFrozen: false,
        secondsUntilNextFad: degraded ? 0 : 51720,
      },
      summary: {
        totalOpenPositions: 18,
        liquidatableNowCount: degraded ? 1 : 0,
        wouldLiquidateCount: degraded ? 2 : 0,
        criticalCount: degraded ? 1 : 0,
        atRiskCount: 0,
        safeCount: degraded ? 14 : 18,
        endangeredCount: degraded ? 4 : 0,
        totalEndangeredNotionalAssets: degraded ? '18450000000000' : '0',
      },
    })

    qc.setQueryData(['insights', 'liquidity', 'efficiency'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      summary: {
        poolTvlAssets: '266610000000000',
        seniorTvlAssets: '40100000000000',
        juniorTvlAssets: '226510000000000',
        volume24hAssets: '176320000000000',
        volume7dAssets: '1968240000000000',
        fees24hAssets: '88160000000',
        turnover24hX100: 66,
        annualizedFeeYield7dBps: 5344,
        grossOiToPoolBps: 8440,
      },
    })

    qc.setQueryData(['insights', 'liquidity', 'solvency'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      observedBlock: '333510952',
      solvency: {
        poolTotalAssets: '266610000000000',
        solvencyCoverageBps: degraded ? 11800 : 24500,
        freeLiquidityShareBps: degraded ? 3840 : 8420,
      },
      waterfall: {
        seniorPrincipalAssets: '40100000000000',
        juniorPrincipalAssets: '226510000000000',
      },
      custodyAudit: {
        custodyBalanced: true,
      },
    })

    qc.setQueryData(['insights', 'treasury', 'overview'], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-28T22:24:30Z',
      holdings: { totalUsdgAssets: '1250000000000' },
      profitOverview: {
        window24h: {
          volumeAssets: '176320000000000',
          executionFeeAssessedAssets: '88160000000',
          effectiveFeeBps: 5,
        },
        window7d: { volumeAssets: '1968240000000000' },
      },
    })

    qc.setQueryData(['insights', 'execution', 'trades', 5], {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      trades: [
        {
          id: `${SAMPLE_TX_1}:14`,
          activityType: 'Close',
          account: WALLET_1,
          side: 'short',
          amountAssets: '49801190000',
          pnlAssets: '-112470000',
          txHash: SAMPLE_TX_1,
          blockNumber: '333510952',
          occurredAt: '2026-11-28T22:24:30Z',
        },
        {
          id: `${SAMPLE_TX_2}:8`,
          activityType: 'Open',
          account: WALLET_2,
          side: 'long',
          amountAssets: '125000000000',
          pnlAssets: null,
          txHash: SAMPLE_TX_2,
          blockNumber: '333510912',
          occurredAt: '2026-11-28T22:21:14Z',
        },
        {
          id: `${SAMPLE_TX_3}:22`,
          activityType: 'Close',
          account: WALLET_3,
          side: 'long',
          amountAssets: '84200000000',
          pnlAssets: '2418900000',
          txHash: SAMPLE_TX_3,
          blockNumber: '333510844',
          occurredAt: '2026-11-28T22:18:02Z',
        },
        {
          id: `${SAMPLE_TX_4}:5`,
          activityType: 'Open',
          account: WALLET_4,
          side: 'short',
          amountAssets: '60000000000',
          pnlAssets: null,
          txHash: SAMPLE_TX_4,
          blockNumber: '333510790',
          occurredAt: '2026-11-28T22:14:49Z',
        },
        {
          id: `${SAMPLE_TX_5}:19`,
          activityType: 'Liquidated',
          account: WALLET_5,
          side: 'long',
          amountAssets: '31500000000',
          pnlAssets: '-4820000000',
          txHash: SAMPLE_TX_5,
          blockNumber: '333510710',
          occurredAt: '2026-11-28T22:09:11Z',
        },
      ],
    })

    qc.setQueryData(['insights', 'divisions', 'live', 'summary'], {
      status: 'ready',
      scoringRelease: { version: 'v2.0.0', assetSymbol: 'USDG' },
      weekStartsAt: '2026-11-22T21:00:00Z',
      snapshotAt: '2026-11-28T22:24:30Z',
      snapshotBlock: '333510952',
      walletCount: 48,
      topStandings: [
        { address: WALLET_2, discordUsername: 'alice_fx', rank: 1, weeklyReturnBps: 1842, activeDays: 5 },
        { address: WALLET_3, discordUsername: 'macro_zen', rank: 2, weeklyReturnBps: 1210, activeDays: 4 },
        { address: WALLET_4, discordUsername: 'dxy_whale', rank: 3, weeklyReturnBps: 845, activeDays: 4 },
        { address: WALLET_1, discordUsername: null, rank: 4, weeklyReturnBps: 412, activeDays: 3 },
        { address: WALLET_5, discordUsername: 'pip_hunter', rank: 5, weeklyReturnBps: -185, activeDays: 2 },
      ],
    })

    qc.setQueryData(['insights', 'divisions'], {
      week: {
        startsAt: '2026-11-15T21:00:00Z',
        closesAt: '2026-11-22T21:00:00Z',
        publishesAt: '2026-11-23T00:00:00Z',
      },
      publishedAt: '2026-11-23T00:05:00Z',
      standings: [
        { address: WALLET_2, tier: 'diamond' },
        { address: WALLET_3, tier: 'gold' },
        { address: WALLET_4, tier: 'silver' },
        { address: WALLET_1, tier: 'bronze' },
        { address: WALLET_5, tier: 'iron' },
      ],
    })

    return qc
  }, [degraded])

  return (
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={['/']}>
        <InsightsPreviewLayout>
          <OverviewPage />
        </InsightsPreviewLayout>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta: Meta = {
  title: 'Insights/Overview Command Center',
  parameters: {
    layout: 'fullscreen',
    backgrounds: { default: 'dark' },
  },
}

export default meta

export const LiveHealthyProtocol: StoryObj = {
  render: () => <SeededOverview />,
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    const page = view.getByRole('main')
    const getColor = () => getComputedStyle(page).getPropertyValue('--color-app-bg')
    const plum = getColor()
    const menu = within(view.getByRole('banner')).getByRole('button', { name: /^(Settings|Open navigation menu)$/ })
    await fireEvent.click(menu)
    const toggle = view.getByRole('button', { name: 'Switch to Ivory theme' })
    await fireEvent.click(toggle)
    await expect(toggle).toHaveAccessibleName('Switch to Plum theme')
    await expect(getColor()).not.toBe(plum)
    await fireEvent.click(toggle)
    await expect(getColor()).toBe(plum)
    await fireEvent.click(menu)
  },
}

export const FadWarningAndDegraded: StoryObj = {
  render: () => <SeededOverview degraded />,
}
