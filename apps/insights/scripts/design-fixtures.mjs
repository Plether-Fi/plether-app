// Synthetic API responses for local screenshots. Vite resolves the test builders'
// TypeScript imports. Never import these from the shipped app.
import { publishWeek } from '../src/divisions/engine.ts'
import { tradingWeek } from '../src/divisions/rules.ts'
import { account, input } from '../src/test/divisions.ts'
import { replayPosition } from '../src/test/positionAttribution.ts'

export const fixtureDate = '2026-12-23T16:30:00Z'
const observedAt = '2026-12-23T16:29:55Z'
const headBlock = '332945120'
const network = { chainId: 42161, releaseVersion: 'v2.3.0', settlementAssetSymbol: 'USDG' }
const scoringRelease = { router: `0x${'2'.repeat(40)}`, version: network.releaseVersion, assetSymbol: 'USDG' }
const accounts = ['cobalt', 'kai_fx', null, 'northwind', 'lima', 'macro_desk'].map((displayName, i) =>
  account(i + 1, { displayName, closingEquityAssets: String((113 - i * 3) * 1e9) }),
)
const standings = accounts.map(({ address, displayName }, i) => ({
  address, discordUsername: displayName, rank: i + 1, weeklyReturnBps: 1450 - 379 * i, activeDays: 3 - i % 3,
}))
const live = {
  status: 'ready', scoringRelease, weekStartsAt: tradingWeek(Date.parse(fixtureDate)).startsAt,
  snapshotAt: observedAt, snapshotBlock: headBlock, walletCount: standings.length,
}

// Use the same weekly publication rules and schema as the app and its tests.
let previous = null
for (let week = 0; week < 10; week++) previous = publishWeek(input(week, accounts), previous)
const publication = { ...previous, scoringRelease }

const replay = replayPosition()
const positionPath = `/wallets/${replay.account}/positions/${replay.position.positionId}`
const common = {
  [positionPath]: replay,
  '/status': { healthy: true, chainId: network.chainId, latestIndexedBlock: Number(headBlock), latestIndexedAt: observedAt },
  '/divisions/current': publication,
  '/divisions/registrations/session': {
    registration: {
      status: 'in_progress', expiresAt: '2026-12-23T17:00:00Z',
      steps: { discord: 'pending', wallet: 'pending', completed: false },
    },
  },
  '/divisions/live': { ...live, standings },
  '/divisions/live/summary': { ...live, topStandings: standings.slice(0, 5) },
  '/divisions/history': { publication, olderCursor: null, newerCursor: null },
  '/divisions/stats': { registeredWallets: 1264 },
}

// These fields cover the overview cards only. Other routes need their own full payloads.
const overview = {
  '/overview': {
    network, observedAt, headBlock,
    execution: { orders24h: 2073, fillRate24hBps: 9976, latencyP50Seconds: 2, latencyP95Seconds: 4 },
    liquidity: { latestEpoch: 148, readiness: 'healthy', confirmedSettlements24h: 24 },
    sponsored: { configured: true, stack: 'kernel', enabled: true, ops24h: 842, successRate24hBps: 9952 },
    protocol: { releaseVersion: network.releaseVersion, pinnedContracts: 30 },
    infra: { overallStatus: 'healthy', dbPingLatencyMs: 4, rpcReachable: true, rpcLatencyMs: 11, healthyServices: 9, totalServices: 9 },
  },
  '/oracle/health': {
    network, observedAt, overallStatus: 'healthy', regime: 'Live',
    live: { basketPrice: '94740000', spreadSeconds: 1 },
    summary24h: { admittedUpdates: 4210, admissionRateBps: 9992 },
    components: ['EUR', 'JPY', 'GBP', 'CAD', 'SEK', 'CHF'].map(feedId => ({ feedId, symbol: `${feedId}/USD`, confidenceExceeded: false })),
  },
  '/market/exposure': {
    summary: {
      longOpenInterestAssets: '75000000000', shortOpenInterestAssets: '25000000000', totalOpenInterestAssets: '100000000000',
      openPositionCount: 34, avgLeverageX100: 750,
    },
  },
  '/market/fad-risk': { calendar: { secondsUntilNextFad: 51720 }, summary: { totalOpenPositions: 34, endangeredCount: 0 } },
  '/liquidity/efficiency': {
    summary: { volume24hAssets: '176320000000000', volume7dAssets: '1968240000000000', turnover24hX100: 66, annualizedFeeYield7dBps: 5344 },
  },
  '/liquidity/solvency': {
    solvency: { poolTotalAssets: '266610000000000', solvencyCoverageBps: 24500, freeLiquidityShareBps: 8420 },
    waterfall: { seniorPrincipalAssets: '40000000000000', juniorPrincipalAssets: '226610000000000' },
    custodyAudit: { custodyBalanced: true },
  },
  '/liquidity/degraded-risk': {
    pool: { degradedMode: false, headroomAssets: '4500000000000' },
    summary: { singleTriggerCount: 0, nearTriggerCount: 0, collectiveExceedsHeadroom: false },
  },
  '/treasury/overview': {
    holdings: { totalUsdgAssets: '1250000000000' },
    profitOverview: { window24h: { executionFeeAssessedAssets: '88160000000', effectiveFeeBps: 5 } },
  },
  '/execution/trades': {
    trades: standings.slice(0, 5).map(({ address, rank }, i) => ({
      id: String(rank), account: address, txHash: `0x${String(rank).repeat(64)}`,
      activityType: i % 2 ? 'Open' : 'Close', side: i < 3 ? 'long' : 'short',
      amountAssets: String(rank * 5e9), pnlAssets: i % 2 ? null : String((3 - i) * 1e8),
      occurredAt: new Date(Date.parse(observedAt) - i * 60000).toISOString(),
    })),
  },
}

// Fit the full set of half-hour intervals into the narrowest phone viewport.
function oracleWindow(windowSeconds, bucketSeconds) {
  const at = i => new Date(Date.parse(fixtureDate) - (windowSeconds - i * bucketSeconds) * 1000).toISOString()
  const timeline = Array.from({ length: windowSeconds / bucketSeconds }, (_, i) => ({
    bucketStart: at(i), bucketEnd: at(i + 1), status: 'healthy',
    admittedCount: bucketSeconds / 30, latestCount: bucketSeconds / 30, revealCount: 0,
    rejectedCount: 0, staleCount: 0, highSpreadCount: 0, maxSpreadSeconds: 1, maxLagSeconds: 2,
  }))
  return { windowSeconds, bucketSeconds, timeline }
}
const oracle = {
  '/overview': overview['/overview'],
  '/market/fad-risk': {
    ...overview['/market/fad-risk'], thresholds: { fadMarginBps: 2000 },
    calendar: { upcomingWindows: [], scheduledClosures: [], fadRunwaySeconds: 3600, fadWindow: false, oracleFrozen: false },
  },
  '/oracle/health': {
    ...overview['/oracle/health'],
    live: { ...overview['/oracle/health'].live, latestUpdateId: '512', latestPublishTime: observedAt, ageSeconds: 5 },
    thresholds: { maxComponentDivergenceSeconds: 5, maxConfidenceRatioBps: 50, displayPriceCap: '200000000' },
    summary24h: {
      admittedUpdates: 2880, latestAdmittedUpdates: 2880, revealAdmittedUpdates: 0, rejectedUpdates: 0,
      staleMarketClosedPolls: 0, admissionRateBps: 10000, maxSpreadSeconds: 1, maxLagSeconds: 2,
    },
    windows: { window1h: oracleWindow(3600, 120), window24h: oracleWindow(86400, 1800) },
    components: overview['/oracle/health'].components.map((component, i) => ({
      ...component, feedSymbol: component.symbol, publishTime: observedAt, driftFromMinSeconds: 0,
      price: '100000000', rawPrice: '100000000', exponent: -8, confidenceBps: 5, confidence: '50000',
      weightBps: [5760, 1360, 1190, 910, 420, 360][i], inverted: false,
    })),
    admissionChecks: [{
      label: 'Component publish-time divergence', key: 'publish_time_divergence', status: 'passed',
      threshold: '≤ 5s', currentValue: '1s', rejections24h: 0, description: 'All six feeds are within the time limit.',
    }],
    rejectionBreakdown: [], recentRejections: [],
  },
}

// Include real table structure, unequal values, a low balance and missing data.
const keepers = [75, 25].map((executions24h, i) => ({
  address: accounts[i].address, roles: [i ? 'lp_settlement' : 'order_execution'],
  executions24h, shareBps: executions24h * 100, latencyP50Seconds: 2, latencyP95Seconds: 7,
  ethBalanceWei: i ? null : '5000000000000000', bountiesEarnedAssets: i ? '0' : '1500000',
  lastActiveBlock: String(Number(headBlock) - i), lastActiveAt: observedAt,
}))
const keeperData = {
  '/overview': overview['/overview'],
  '/keepers/status': {
    network, observedAt, keepers,
    summary: { activeKeepers24h: 2, executions24h: 100, latencyP50Seconds: 2, latencyP95Seconds: 7, bountiesPaid24hAssets: '1500000' },
  },
  '/keepers/activity': {
    network, observedAt,
    activity: keepers.map((keeper, i) => ({
      role: keeper.roles[0], keeperAddress: keeper.address, txHash: `0x${String(i + 1).repeat(64)}`,
      blockNumber: keeper.lastActiveBlock, occurredAt: observedAt, latencySeconds: i ? 7 : 2,
      bountyAssets: keeper.bountiesEarnedAssets,
    })),
  },
}

export function fixtureData(pathname, routePath = '/') {
  const endpoint = pathname.replace(/^\/api\/insights\/v1\//, '/')
  // Macro reads the chain from the overview. Event prices come from the published archive.
  if (endpoint === '/overview' && (routePath === '/macro' || routePath.startsWith('/macro/'))) {
    return overview[endpoint]
  }
  const page = { '/': overview, [positionPath]: overview, '/keepers': keeperData, '/oracle': oracle }[routePath]
  return common[endpoint] ?? page?.[endpoint]
}
