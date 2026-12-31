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
// One close and its settlement receipt appear on four different reports.
const exit = replay.events.at(-1)
const wallet = `/wallets/${replay.account}`
const receipt = `/tx/${exit.txHash}`
const trade = {
  ...exit, id: `${exit.txHash}:2`, account: replay.account, identity: replay.identity,
  side: replay.position.side, amountAssets: '10000000000', latencySeconds: 2,
  oracleFrozen: false, frozenCloseSpreadAssets: null, keeperBountyAssets: null,
  execution: replay.attribution.fills.exit.execution,
}
const latency = { sampleCount: 1, p50: 2, p95: 2, p99: 2, max: 2 }
const recent = { network, observedAt: exit.occurredAt }
const events = { ...recent, events: [], hasMore: false, nextCursor: null }
export const analytics = {
  wallet, receipt, positionPath,
  data: {
    '/execution/quality': {
      ...recent, cohortEndAt: exit.occurredAt, volume24hAssets: trade.amountAssets, pendingOrderQueue: 0,
      orderReliability: [], executionLatency: { seconds: latency, blocks: latency },
      protections: {
        indexedThroughBlock: trade.blockNumber, activeProtections: 0, triggered24h: 0, created24h: 0,
        cancelled24h: 0, expired24h: 0,
      },
      liquidations: {
        indexedThroughBlock: trade.blockNumber, updatedAt: exit.occurredAt,
        watchedCandidates: 0, liquidations24h: 0, bountiesPaid24hAssets: '0',
      },
    },
    '/execution/trades': { network, trades: [trade] },
    '/execution/events': events,
    [wallet + '/events']: events,
    [wallet + '/summary']: {
      ...recent, account: replay.account, identity: replay.identity, ledgerAvailable: false, ledger: null,
      performance: {
        totalTrades: 2, opensCount: 1, closesCount: 1, liquidationsCount: 0, activeDays: 1,
        volumeAssets: '20000000000', realizedPnlAssets: exit.pnlAssets,
        firstActivityAt: replay.events[0].occurredAt, lastActivityAt: exit.occurredAt,
      },
      balanceHistory: [], divisionsHistory: [], activity: [trade],
      protections: { indexedThroughBlock: trade.blockNumber, items: [] },
      lp: { balances: [], requestStates: [], requestEvents: [] },
    },
    [receipt]: {
      network, txHash: trade.txHash, blockNumber: trade.blockNumber, occurredAt: trade.occurredAt,
      executorAddress: replay.account, events: [trade],
    },
  },
}

// The same public address ties together a weekly result, a live mark, a
// referral and a finalized archive row. No real wallet is needed for review.
const trader = accounts[0].address
const divisionWallet = '/divisions/wallets/' + trader
const competition = {
  slug: 'testnet-trading-2026-09', name: 'September Testnet Trading Competition', status: 'final',
  startsAt: '2026-09-13T21:00:00Z', tradingCutoffAt: '2026-09-25T21:00:00Z', resultsAt: '2026-09-28T12:00:00Z',
  startingBalance: '100000000000', minActiveDays: 5, participantCount: standings.length, eligibleCount: 3,
  prizes: [600, 500, 400, 300, 200].map((amount, i) => ({ place: i + 1, amount: String(amount * 1e6) })),
}
const competitionPath = '/competitions/' + competition.slug
const archiveWallet = competitionPath + '/wallets/' + trader
const archived = standings.map(({ address, discordUsername, rank, weeklyReturnBps }, i) => ({
  address, displayName: discordUsername, rank, pnl: String(weeklyReturnBps * 1e7), roiBps: weeklyReturnBps,
  equity: String((10000 + weeklyReturnBps) * 1e7), volume: '2836200000000', trades: 81 - i, liquidations: 0,
  realizedPnl: String(weeklyReturnBps * 1e7), activeDays: 7 - i, snapshotAt: competition.tradingCutoffAt,
  eligible: i < 3, eligibilityStatus: i < 3 ? 'eligible' : 'pending', meetsActiveDaysRequirement: i < 3,
  prizePlace: i < 3 ? rank : null, prizeAmountAssets: i < 3 ? competition.prizes[i].amount : null,
}))
function divisionWeek(week, pnl, isLive) {
  const equity = String(100e9 + pnl)
  return {
    weekStart: Date.parse(week.startsAt) / 1000, weekStartsAt: week.startsAt, weekClosesAt: week.closesAt,
    baselineBlock: isLive ? '332690121' : publication.source.baselineBlock.number,
    cutoffBlock: isLive ? headBlock : publication.source.closingBlock.number, cutoffAt: isLive ? observedAt : week.closesAt,
    releaseVersion: scoringRelease.version, assetSymbol: scoringRelease.assetSymbol, activeWeekdays: [true, true, isLive, false, false],
    activity: {
      tradesCount: 5, opensCount: 3, closesCount: 2, liquidationsCount: 0, volumeAssets: '1252818000000',
      realizedPnlAssets: String(pnl - 1e9), depositsAssets: '0', withdrawalsAssets: '0',
    },
    equityBridge: {
      startingEquityAssets: '100000000000', depositsAssets: '0', withdrawalsAssets: '0', adjustedEquityAssets: '100000000000',
      cutoffEquityAssets: equity, weeklyPnlAssets: String(pnl), pendingCarryAssets: '0',
    },
    cutoffSnapshot: {
      settlementBalanceAssets: String(Number(equity) - 1e9), freeSettlementAssets: String(Number(equity) - 11e9),
      activePositionMarginAssets: '10000000000', otherLockedMarginAssets: '0', committedMarginAssets: '0',
      executionBountyReserveAssets: '0', traderClaimBalanceAssets: '0', pendingOrderCount: 0, accountEquityAssets: equity,
      freeBuyingPowerAssets: String(Number(equity) - 11e9), netEquityAssets: equity, pendingCarryAssets: '0',
      economicEquityAssets: equity, hasPosition: true,
      position: {
        market: 'PLXY', side: 'long', size: '100000000000000000000000', marginAssets: '10000000000',
        entryPrice: '93743619', unrealizedPnlAssets: '1000000000', liquidatable: false,
      },
    },
  }
}
const publishedWeek = divisionWeek(publication.week, 13e9, false)
const affiliate = {
  tradingAccount: trader, discordUsername: 'cobalt', currentTier: publication.standings[0].tier, partnerLabel: null,
}
const referral = {
  tradingAccount: accounts[1].address, discordUsername: 'kai_fx', currentTier: 'Silver',
  hasTraded: true, code: 'COBALT', assignedAt: observedAt,
}
const referrals = { divisionsDiscontinued: false, total: 1, limit: 25, offset: 0 }
export const identity = {
  trader, divisionWallet, archiveWallet,
  data: {
    [divisionWallet]: {
      network, account: trader, observedAt, identity: { discordUsername: 'cobalt', isDivisionsLinked: true },
      liveWeek: divisionWeek(tradingWeek(Date.parse(fixtureDate)), 14.5e9, true), publishedWeek,
      history: [{
        ...publication.standings[0], weekStart: publishedWeek.weekStart, closingBlock: publishedWeek.cutoffBlock,
        weekStartsAt: publishedWeek.weekStartsAt, weekClosesAt: publishedWeek.weekClosesAt, publishedAt: publication.publishedAt,
      }],
    },
    ['/wallets/' + trader + '/referrals']: {
      account: trader, divisionsDiscontinued: false, referredBy: null,
      affiliate: {
        currentTier: affiliate.currentTier, eligible: true, requiredTier: 'Silver',
        codes: [{ code: referral.code, source: 'self_service', active: true, createdAt: observedAt }],
        totalReferred: 1, activeReferred: 1, rankedReferred: 1,
      },
      referrals: { ...referrals, items: [referral] },
    },
    '/referrals/overview': {
      divisionsDiscontinued: false, totalReferrers: 1, totalReferredWallets: 1,
      activeReferredTraders: 1, rankedReferredTraders: 1, silverEligibleWallets: 2,
    },
    '/referrals/leaderboard': {
      ...referrals, rankingMetric: 'referredCount', items: [{
        ...affiliate, rank: 1, codes: [referral.code], hasPartnerCode: false,
        referredCount: 1, activeReferredCount: 1, rankedReferredCount: 1, latestReferralAt: observedAt,
      }],
    },
    '/referrals/recent': {
      ...referrals, items: [{
        refereeTradingAccount: referral.tradingAccount, refereeDiscordUsername: referral.discordUsername, refereeTier: referral.currentTier,
        refereeHasTraded: true, referrerTradingAccount: trader, referrerDiscordUsername: affiliate.discordUsername,
        referrerPartnerLabel: null, referrerTier: affiliate.currentTier, code: referral.code, assignedAt: observedAt,
      }],
    },
    [competitionPath + '/leaderboard']: { competition, standings: archived, provisional: false, nextCursor: null },
    [archiveWallet]: { competition, wallet: archived[0], activity: null, activityStatus: 'omitted_after_finalization' },
  },
}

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
  const page = { '/': overview, '/referrals': overview, [positionPath]: overview, '/keepers': keeperData, '/oracle': oracle }[routePath]
  return common[endpoint] ?? identity.data[endpoint] ?? page?.[endpoint]
}
