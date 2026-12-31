import { render, screen, within } from '@testing-library/react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { OverviewPage } from './OverviewPage'
import { ARBITRUM_ONE_CHAIN_ID } from '../utils/chain'
import { account, input } from '../test/divisions'
import { publishWeek } from '../divisions/engine'
import { LocaleProvider } from '../i18n/LocaleProvider'

const statusQuery = vi.hoisted(() => vi.fn())
const overviewQuery = vi.hoisted(() => vi.fn())
const oracleQuery = vi.hoisted(() => vi.fn())
const marketExposureQuery = vi.hoisted(() => vi.fn())
const fadRiskQuery = vi.hoisted(() => vi.fn())
const efficiencyQuery = vi.hoisted(() => vi.fn())
const solvencyQuery = vi.hoisted(() => vi.fn())
const degradedRiskQuery = vi.hoisted(() => vi.fn())
const treasuryQuery = vi.hoisted(() => vi.fn())
const tradesQuery = vi.hoisted(() => vi.fn())
const liveQuery = vi.hoisted(() => vi.fn())
const publicationQuery = vi.hoisted(() => vi.fn())

vi.mock('../api', async () => {
  const actual = await vi.importActual<typeof import('../api')>('../api')
  return {
    ...actual,
    useInsightsStatus: statusQuery,
    useOverview: overviewQuery,
    useOracleHealth: oracleQuery,
    useMarketExposure: marketExposureQuery,
    useMarketFadRisk: fadRiskQuery,
    useLiquidityEfficiency: efficiencyQuery,
    useLiquiditySolvency: solvencyQuery,
    useLiquidityDegradedRisk: degradedRiskQuery,
    useTreasuryOverview: treasuryQuery,
    useExecutionTrades: tradesQuery,
  }
})
vi.mock('../divisions/query', () => ({
  useLiveDivisionsSummary: liveQuery,
  useDivisions: publicationQuery,
}))

const idleEmpty = { data: undefined, isLoading: false, isError: false, error: null }

beforeEach(() => {
  statusQuery.mockReturnValue({
    data: {
      healthy: true,
      latestIndexedBlock: 325000000,
      latestIndexedAt: '2026-11-26T10:00:00Z',
      chainId: 421614,
    },
    isLoading: false,
    isError: false,
  })
  overviewQuery.mockReturnValue(idleEmpty)
  oracleQuery.mockReturnValue(idleEmpty)
  marketExposureQuery.mockReturnValue(idleEmpty)
  fadRiskQuery.mockReturnValue(idleEmpty)
  efficiencyQuery.mockReturnValue(idleEmpty)
  solvencyQuery.mockReturnValue(idleEmpty)
  degradedRiskQuery.mockReturnValue(idleEmpty)
  treasuryQuery.mockReturnValue(idleEmpty)
  tradesQuery.mockReturnValue(idleEmpty)
  publicationQuery.mockReturnValue({
    data: publishWeek(input(0, [account(1)]), null),
    isLoading: false,
    isError: false,
  })
  liveQuery.mockReturnValue({
    data: {
      status: 'ready',
      scoringRelease: { router: `0x${'2'.repeat(40)}`, version: 'v2.0.0', assetSymbol: 'USDG' },
      weekStartsAt: '2026-11-22T21:00:00Z',
      snapshotAt: '2026-11-26T10:00:00Z',
      snapshotBlock: '325000042',
      walletCount: 2,
      topStandings: [
        { address: account(1).address, discordUsername: 'alice', rank: 1, weeklyReturnBps: 1450, activeDays: 3 },
        { address: account(2).address, discordUsername: null, rank: 2, weeklyReturnBps: -250, activeDays: 2 },
      ],
    },
    isLoading: false,
    isError: false,
  })
})

function show() {
  render(
    <MemoryRouter>
      <OverviewPage />
    </MemoryRouter>,
  )
}

async function showGerman(client?: QueryClient) {
  render(
    <MemoryRouter>
      <LocaleProvider initial="de-DE">
        {client ? <QueryClientProvider client={client}><OverviewPage /></QueryClientProvider> : <OverviewPage />}
      </LocaleProvider>
    </MemoryRouter>,
  )
  return within(await screen.findByRole('region', { name: 'Protokoll in Echtzeit' }))
}

describe('OverviewPage (Executive Protocol Command Center)', () => {
  it('localizes a cached mark, plural rules, chart labels and activity cells without changing trade links', async () => {
    const txHash = `0x${'d'.repeat(64)}`
    oracleQuery.mockReturnValue({
      data: {
        overallStatus: 'stale', regime: 'Unknown', live: { basketPrice: '94743619', ageSeconds: 52937 },
        summary24h: { admittedUpdates: 1234, admissionRateBps: 9905 }, components: [],
      },
    })
    marketExposureQuery.mockReturnValue({
      data: { summary: { openPositionCount: 1, longOpenInterestAssets: '3000000', shortOpenInterestAssets: '1000000' } },
    })
    tradesQuery.mockReturnValue({
      data: {
        trades: [{
          id: `${txHash}:14`, txHash, account: account(1).address, activityType: 'Close', side: 'short',
          amountAssets: '1234500000', pnlAssets: '-1', occurredAt: '2026-11-26T21:58:00Z',
        }],
      },
    })
    const bar = await showGerman()
    expect(bar.getByText('Veraltet')).toBeVisible()
    expect(bar.getByText('PLXY-Markpreis')).toBeVisible()
    expect(bar.getByText('1,05256')).toBeVisible()
    expect(bar.getByText('14 Std. 42 Min. alt')).toBeVisible()
    expect(screen.getByText('1 offene Position')).toBeVisible()
    const split = screen.getByRole('img', { name: /Open Interest nach Richtung: Long 75,0\s%, Short 25,0\s%/ })
    expect(split.firstElementChild).toHaveStyle({ width: '75.00%' })
    const trades = within(screen.getByRole('table', { name: 'Zuletzt ausgeführte PLXY-PERP-Trades' }))
    expect(trades.getByRole('link', { name: '0xdddd…dddd' })).toHaveAttribute('href', `/tx/${txHash}?log=14`)
    expect(trades.getByText('Schließung')).toBeVisible()
    expect(trades.getByText('1,23 Tsd. USDG')).toHaveAttribute('data-label', 'Betrag')
    expect(trades.getByText('-0,000001 USDG').closest('td')).toHaveAttribute('data-label', 'GuV')
    expect(screen.getByText('+14,50 %')).toHaveAttribute('data-label', 'Wochenrendite')
  })

  it('translates Macro replay metadata from stable source fields and keeps the event slug', async () => {
    const client = new QueryClient()
    client.setQueryData(['insights', 'macro', 'manifest'], {
      fetchedAtMs: Date.parse('2026-12-15T00:00:00Z'), serverClockOffsetMs: 0,
      manifest: { features: { enabled: true }, events: [{
        slug: 'cpi-2026-12-10', catalyst: 'cpi', referencePeriod: '2026-11', schedulingStatus: 'scheduled',
        effectiveAt: '2026-12-10T13:30:00Z', activeWindowRevision: 1, return15mPct: 0.125,
      }] },
    })
    await showGerman(client)
    expect(screen.getByText('US-Verbraucherpreisindex (CPI) · November 2026')).toBeVisible()
    expect(screen.getByText(/13:30 UTC · \+15 Min\. \+0,13 %/)).toBeVisible()
    expect(screen.getByRole('link', { name: 'Wiedergabe →' })).toHaveAttribute('href', '/macro/cpi-2026-12-10')
  })

  it('renders live command bar, deep links, and Divisions leaders without row copy buttons', () => {
    show()
    expect(screen.getByRole('heading', { name: /Plether Insights/i })).toBeInTheDocument()
    // A ready Divisions snapshot and a healthy competition indexer cannot
    // substitute for missing protocol observations.
    const bar = within(screen.getByRole('region', { name: 'Live protocol command bar' }))
    expect(bar.queryByText(/#325,000,042|#325,000,000|v2.0.0/)).not.toBeInTheDocument()
    expect(bar.getByText('Telemetry unavailable')).toBeVisible()

    const table = screen.getByRole('table', { name: /Top live weekly Divisions traders/ })
    expect(within(table).getByText('@alice')).toBeInTheDocument()
    expect(within(table).getByText('+14.50%')).toBeInTheDocument()
    expect(within(table).getByRole('link', { name: '@alice' })).toHaveAttribute(
      'href',
      `/wallets/${account(1).address}`,
    )
    expect(within(table).queryByRole('button', { name: /Copy/i })).not.toBeInTheDocument()
  })

  it('labels the pool fallback and pairs its block with its own observation time', () => {
    solvencyQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
        observedBlock: '332945119', observedAt: '2026-11-26T22:00:00Z',
        solvency: {}, waterfall: {}, custodyAudit: {},
      },
    })
    show()
    const bar = within(screen.getByRole('region', { name: 'Live protocol command bar' }))
    expect(bar.getByText('Pool block & release')).toBeVisible()
    expect(bar.getByText('#332,945,119')).toBeVisible()
    expect(bar.getByTitle(/26 Nov 2026, 22:00 UTC/)).toBeVisible()
  })

  it('hydrates all 4 command-center bands when protocol, oracle, solvency, treasury, and trade endpoints respond', () => {
    overviewQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        headBlock: '332945120',
        execution: {
          orders24h: 2073,
          executed24h: 2068,
          fillRate24hBps: 9976,
          latencyP50Seconds: 2,
          latencyP95Seconds: 4,
        },
        liquidity: {
          latestEpoch: 148,
          readiness: 'healthy',
          confirmedSettlements24h: 24,
        },
        sponsored: {
          configured: true,
          stack: 'kernel',
          enabled: true,
          ops24h: 842,
          successRate24hBps: 9952,
        },
        protocol: {
          releaseVersion: 'v2.0.0',
          deploymentBlock: '320000000',
          pinnedContracts: 30,
        },
        infra: {
          overallStatus: 'healthy',
          dbReachable: true,
          dbPingLatencyMs: 4,
          rpcReachable: true,
          rpcLatencyMs: 11,
          healthyServices: 9,
          totalServices: 9,
          awsControlPlaneAvailable: true,
        },
      },
      isLoading: false,
      isError: false,
    })

    oracleQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        overallStatus: 'healthy',
        regime: 'Live',
        live: {
          latestUpdateId: '1843991',
          basketPrice: '94740000',
          onChainMarkPrice: '94740000',
          spreadSeconds: 1,
        },
        summary24h: {
          admittedUpdates: 4210,
          admissionRateBps: 9992,
        },
        components: [
          { symbol: 'EUR/USD', feedId: 'eur', confidenceExceeded: false },
          { symbol: 'JPY/USD', feedId: 'jpy', confidenceExceeded: false },
          { symbol: 'GBP/USD', feedId: 'gbp', confidenceExceeded: false },
        ],
      },
      isLoading: false,
      isError: false,
    })

    marketExposureQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        currentMarkPrice: '94740000',
        markObservedAt: '2026-11-26T21:59:55Z',
        summary: {
          longOpenInterestAssets: '75000000000',
          shortOpenInterestAssets: '25000000000',
          totalOpenInterestAssets: '100000000000',
          netSkewAssets: '50000000000',
          longShareBps: 7500,
          shortShareBps: 2500,
          openPositionCount: 3,
          longCount: 2,
          shortCount: 1,
          avgLeverageX100: 750,
        },
        positions: [],
      },
      isLoading: false,
      isError: false,
    })

    fadRiskQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        observedBlock: '332945120',
        markPrice: '94740000',
        calendar: {
          regime: 'live',
          fadWindow: false,
          oracleFrozen: false,
          secondsUntilNextFad: 51720,
        },
        summary: {
          totalOpenPositions: 3,
          liquidatableNowCount: 0,
          wouldLiquidateCount: 0,
          criticalCount: 0,
          atRiskCount: 0,
          safeCount: 3,
          endangeredCount: 0,
          totalEndangeredNotionalAssets: '0',
        },
      },
      isLoading: false,
      isError: false,
    })

    efficiencyQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        summary: {
          poolTvlAssets: '266610000000000',
          seniorTvlAssets: '40000000000000',
          juniorTvlAssets: '226610000000000',
          volume24hAssets: '176320000000000',
          volume7dAssets: '1968240000000000',
          fees24hAssets: '88160000000',
          turnover24hX100: 66,
          annualizedFeeYield7dBps: 5344,
        },
      },
      isLoading: false,
      isError: false,
    })

    solvencyQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        observedBlock: '332945120',
        solvency: {
          poolTotalAssets: '266610000000000',
          solvencyCoverageBps: 24500,
          freeLiquidityShareBps: 8420,
        },
        waterfall: {
          seniorPrincipalAssets: '40000000000000',
          juniorPrincipalAssets: '226610000000000',
        },
        custodyAudit: {
          custodyBalanced: true,
        },
      },
      isLoading: false,
      isError: false,
    })

    treasuryQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-26T22:00:00Z',
        holdings: { totalUsdgAssets: '1250000000000' },
        profitOverview: {
          window24h: {
            volumeAssets: '176320000000000',
            executionFeeAssessedAssets: '88160000000',
            effectiveFeeBps: 5,
          },
          window7d: { volumeAssets: '1968240000000000' },
        },
      },
      isLoading: false,
      isError: false,
    })

    const txHash = `0x${'c'.repeat(64)}`
    tradesQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        trades: [
          {
            id: `${txHash}:14`,
            activityType: 'Close',
            account: account(1).address,
            side: 'long',
            amountAssets: '50000000000',
            pnlAssets: '1250000000',
            txHash,
            blockNumber: '332945110',
            occurredAt: '2026-11-26T21:58:00Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    show()
    // Band 1: Live mark, block, FAD countdown, workers
    expect(screen.getByText('1.0526')).toBeInTheDocument()
    expect(screen.getByText('#332,945,120')).toBeInTheDocument()
    expect(screen.getByText('in 14h 22m')).toBeInTheDocument()
    expect(screen.getByText('9/9 workers')).toBeInTheDocument()
    expect(screen.getByText(/RPC 11 ms · DB 4 ms/)).toBeInTheDocument()

    // Band 2: Markets & Solvency
    expect(screen.getByText('Keeper batch settlement')).toHaveRole('definition')
    expect(screen.getByText('Audit reserves →').closest('dd')).toHaveRole('definition')
    expect(screen.getByText('176.32M USDG')).toBeInTheDocument()
    expect(screen.getByText('100.00K USDG')).toBeInTheDocument()
    expect(screen.getByText(/Long 75\.0%/)).toBeInTheDocument()
    expect(screen.getByText(/Short 25\.0%/)).toBeInTheDocument()
    expect(screen.getByText('99.76%')).toBeInTheDocument()
    expect(screen.getByText('266.61M USDG')).toBeInTheDocument()
    expect(screen.getByText('2.45×')).toBeInTheDocument()
    expect(screen.getByText('✓ Custody balanced')).toBeInTheDocument()
    expect(screen.getByText('88.16K USDG')).toBeInTheDocument()
    expect(screen.getByText('1.25M USDG')).toBeInTheDocument()

    // Band 3: Operational health strip
    expect(screen.getByText('99.92%')).toBeInTheDocument()
    expect(screen.getByText('EUR')).toBeInTheDocument()
    expect(screen.getByText('Epoch #148')).toBeInTheDocument()
    expect(screen.getByText('30 pinned')).toBeInTheDocument()
    expect(screen.getByText('842 ops')).toBeInTheDocument()

    // Band 4: Latest executed trades with Age -> Tx in columns #1-#2 and zero copy icons
    const tradeTable = screen.getByRole('table', { name: /Latest executed PLXY-PERP trades/i })
    const headers = within(tradeTable)
      .getAllByRole('columnheader')
      .map((el) => el.textContent)
    expect(headers.slice(0, 2)).toEqual(['Age', 'Tx'])
    expect(within(tradeTable).getByRole('link', { name: '0xcccc…cccc' })).toHaveAttribute(
      'href',
      `/tx/${txHash}?log=14`,
    )
    expect(within(tradeTable).queryByRole('button', { name: /Copy/i })).not.toBeInTheDocument()
  })

  it('adapts network labels automatically for Arbitrum One', () => {
    statusQuery.mockReturnValue({
      data: {
        healthy: true,
        latestIndexedBlock: 400000000,
        latestIndexedAt: '2026-11-26T10:00:00Z',
        chainId: ARBITRUM_ONE_CHAIN_ID,
      },
      isLoading: false,
      isError: false,
    })
    show()
    expect(screen.getAllByText(/Arbitrum One/).length).toBeGreaterThanOrEqual(1)
  })

  it('shows FX Closed during weekend oracle freeze and resolves Close trade notional from receipt', () => {
    oracleQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        observedAt: '2026-11-29T08:00:00Z',
        overallStatus: 'frozen',
        regime: 'Frozen',
        live: { basketPrice: '94499000', onChainMarkPrice: '94499000', spreadSeconds: 0 },
        summary24h: {
          admittedUpdates: 0,
          admissionRateBps: 0,
          staleMarketClosedPolls: 3012,
        },
        components: [{ symbol: 'EUR/USD', feedId: 'eur', confidenceExceeded: false }],
      },
      isLoading: false,
      isError: false,
    })

    const txHash = `0x${'d'.repeat(64)}`
    tradesQuery.mockReturnValue({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
        trades: [
          {
            id: `${txHash}:9`,
            activityType: 'Close',
            account: account(1).address,
            side: 'short',
            amountAssets: null,
            pnlAssets: '-112470000',
            execution: {
              orderId: '68074',
              protocolVersion: 'v2.0.0',
              status: 'complete',
              receipt: { executionNotionalAssets: '49801190000' },
              settlements: [],
            },
            txHash,
            blockNumber: '333510952',
            occurredAt: '2026-11-29T07:28:00Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
    })

    show()
    expect(screen.getByText('FX Closed')).toBeInTheDocument()
    expect(screen.getByText(/3,012 market-closed polls/)).toBeInTheDocument()
    expect(screen.queryByText('0.00%')).not.toBeInTheDocument()
    expect(screen.getByText('49.80K USDG')).toBeInTheDocument()
  })

  it('labels a cached mark with its age and avoids a risk verdict when no positions were assessed', () => {
    oracleQuery.mockReturnValue({
      data: {
        network: { chainId: ARBITRUM_ONE_CHAIN_ID },
        overallStatus: 'stale',
        regime: 'Unknown',
        live: { basketPrice: '92651117', spreadSeconds: 0, ageSeconds: 52937 },
        summary24h: { admittedUpdates: 6219, admissionRateBps: 5719 },
        components: [],
      },
    })
    fadRiskQuery.mockReturnValue({
      data: { calendar: { secondsUntilNextFad: 32825 }, summary: { totalOpenPositions: 0, endangeredCount: 0 } },
    })
    show()
    expect(screen.getByText('PLXY Mark')).toBeInTheDocument()
    expect(screen.getAllByText('Stale')).toHaveLength(2)
    expect(screen.getByText('14h 42m old')).toBeInTheDocument()
    expect(screen.getByText('No positions assessed')).toBeInTheDocument()
    expect(screen.queryByText('0 at risk')).not.toBeInTheDocument()
    expect(screen.queryByText('None flagged in this scan')).not.toBeInTheDocument()
  })

  it('shows explicit unavailable states instead of fake zeros when telemetry fails', () => {
    statusQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true })
    liveQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true })
    publicationQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true })
    tradesQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true })
    show()
    expect(screen.getByText('Telemetry unavailable')).toBeInTheDocument()
    expect(screen.getAllByText('Unavailable').length).toBeGreaterThanOrEqual(4)
    expect(screen.getByText('Trade tape unavailable')).toBeInTheDocument()
    expect(screen.queryByText('None flagged in this scan')).not.toBeInTheDocument()
  })
})
