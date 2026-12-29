import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo, type ReactNode } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import type { OnchainEventsResponse } from '../../../insights/src/api/events'
import type {
  RecentReferralsPayload,
  ReferralEligibilityPayload,
  ReferralLeaderboardPayload,
  ReferralOverviewPayload,
  WalletReferralsPayload,
} from '../../../insights/src/api/referrals'
import type { WalletSummaryResponse } from '../../../insights/src/api/wallets'
import { AffiliateLinkPanel } from '../../../insights/src/components/AffiliateLinkPanel'
import { Layout } from '../../../insights/src/components/Layout'
import { ShareCardModal, type ShareCardOption } from '../../../insights/src/components/ShareCardModal'
import type { LiveDivisions, LiveDivisionsSummary } from '../../../insights/src/divisions/query'
import type { DivisionPublication } from '../../../insights/src/divisions/types'
import { AccountPage } from '../../../insights/src/pages/AccountPage'
import { DivisionsWalletPage } from '../../../insights/src/pages/DivisionsWalletPage'
import { ReferralsPage } from '../../../insights/src/pages/ReferralsPage'
import { RegistrationWalletContext } from '../../../insights/src/wallet/context'
import './InsightsPositionBreakdown.css'

const OWNER_ADDRESS = '0x8888888888888888888888888888888888888888' as const
const ALPHA_ACCOUNT = '0x1111111111111111111111111111111111111111'
const PARTNER_ACCOUNT = '0x2222222222222222222222222222222222222222'
const SILVER_ACCOUNT = '0x3333333333333333333333333333333333333333'
const MENTOR_ACCOUNT = '0x4444444444444444444444444444444444444444'
const REFEREE_ACTIVE_1 = '0x5555555555555555555555555555555555555555'
const REFEREE_ACTIVE_2 = '0x6666666666666666666666666666666666666666'
const REFEREE_SIGNED_ONLY = '0x7777777777777777777777777777777777777777'

const FRESH_UPDATED_AT = Date.now() + 86_400_000

const SAMPLE_OVERVIEW: ReferralOverviewPayload = {
  divisionsDiscontinued: false,
  totalReferrers: 28,
  totalReferredWallets: 194,
  activeReferredTraders: 118,
  rankedReferredTraders: 54,
  silverEligibleWallets: 62,
}

const SAMPLE_LEADERBOARD: ReferralLeaderboardPayload = {
  divisionsDiscontinued: false,
  rankingMetric: 'active_referred_traders',
  total: 3,
  limit: 25,
  offset: 0,
  items: [
    {
      rank: 1,
      tradingAccount: PARTNER_ACCOUNT,
      discordUsername: 'alphadesk_ops',
      partnerLabel: 'Alpha Desk',
      currentTier: 'Diamond',
      codes: ['alpha-desk', 'D9R4K2M7'],
      hasPartnerCode: true,
      referredCount: 52,
      activeReferredCount: 39,
      rankedReferredCount: 19,
      latestReferralAt: '2026-12-15T08:12:00Z',
    },
    {
      rank: 2,
      tradingAccount: ALPHA_ACCOUNT,
      discordUsername: 'alpha_trader',
      partnerLabel: null,
      currentTier: 'Gold',
      codes: ['K7M3P9Q2'],
      hasPartnerCode: false,
      referredCount: 34,
      activeReferredCount: 24,
      rankedReferredCount: 12,
      latestReferralAt: '2026-12-15T06:40:00Z',
    },
    {
      rank: 3,
      tradingAccount: SILVER_ACCOUNT,
      discordUsername: 'fx_momentum',
      partnerLabel: null,
      currentTier: 'Silver',
      codes: ['P4N8T6W3'],
      hasPartnerCode: false,
      referredCount: 19,
      activeReferredCount: 11,
      rankedReferredCount: 5,
      latestReferralAt: '2026-12-14T22:15:00Z',
    },
  ],
}

const SAMPLE_RECENT: RecentReferralsPayload = {
  divisionsDiscontinued: false,
  total: 3,
  limit: 25,
  offset: 0,
  items: [
    {
      refereeTradingAccount: REFEREE_ACTIVE_1,
      refereeDiscordUsername: 'macro_scalper',
      refereeTier: 'Silver',
      refereeHasTraded: true,
      referrerTradingAccount: ALPHA_ACCOUNT,
      referrerDiscordUsername: 'alpha_trader',
      referrerPartnerLabel: null,
      referrerTier: 'Gold',
      code: 'K7M3P9Q2',
      assignedAt: '2026-12-15T08:45:00Z',
    },
    {
      refereeTradingAccount: REFEREE_ACTIVE_2,
      refereeDiscordUsername: 'eurusd_desk',
      refereeTier: 'Bronze',
      refereeHasTraded: true,
      referrerTradingAccount: PARTNER_ACCOUNT,
      referrerDiscordUsername: 'alphadesk_ops',
      referrerPartnerLabel: 'Alpha Desk',
      referrerTier: 'Diamond',
      code: 'alpha-desk',
      assignedAt: '2026-12-15T07:10:00Z',
    },
    {
      refereeTradingAccount: REFEREE_SIGNED_ONLY,
      refereeDiscordUsername: null,
      refereeTier: null,
      refereeHasTraded: false,
      referrerTradingAccount: ALPHA_ACCOUNT,
      referrerDiscordUsername: 'alpha_trader',
      referrerPartnerLabel: null,
      referrerTier: 'Gold',
      code: 'K7M3P9Q2',
      assignedAt: '2026-12-15T05:32:00Z',
    },
  ],
}

const SAMPLE_WALLET_REFERRALS: WalletReferralsPayload = {
  account: ALPHA_ACCOUNT,
  divisionsDiscontinued: false,
  referredBy: {
    tradingAccount: MENTOR_ACCOUNT,
    discordUsername: 'genesis_mentor',
    partnerLabel: null,
    currentTier: 'Diamond',
    code: 'M8Q2V5X9',
    assignedAt: '2026-11-18T14:20:00Z',
  },
  affiliate: {
    eligible: true,
    requiredTier: 'Silver',
    currentTier: 'Gold',
    codes: [
      {
        code: 'K7M3P9Q2',
        source: 'self_service',
        active: true,
        partnerLabel: null,
        eligibleTier: 'Silver',
        eligibleWeekStart: 1796590800,
        createdAt: '2026-12-01T10:00:00Z',
      },
    ],
    totalReferred: 4,
    activeReferred: 3,
    rankedReferred: 2,
  },
  referrals: {
    total: 4,
    limit: 25,
    offset: 0,
    items: [
      {
        tradingAccount: REFEREE_ACTIVE_1,
        discordUsername: 'macro_scalper',
        currentTier: 'Silver',
        hasTraded: true,
        code: 'K7M3P9Q2',
        assignedAt: '2026-12-15T08:45:00Z',
      },
      {
        tradingAccount: REFEREE_ACTIVE_2,
        discordUsername: 'eurusd_desk',
        currentTier: 'Bronze',
        hasTraded: true,
        code: 'K7M3P9Q2',
        assignedAt: '2026-12-13T16:12:00Z',
      },
      {
        tradingAccount: SILVER_ACCOUNT,
        discordUsername: 'fx_momentum',
        currentTier: 'Silver',
        hasTraded: true,
        code: 'K7M3P9Q2',
        assignedAt: '2026-12-09T11:30:00Z',
      },
      {
        tradingAccount: REFEREE_SIGNED_ONLY,
        discordUsername: null,
        currentTier: null,
        hasTraded: false,
        code: 'K7M3P9Q2',
        assignedAt: '2026-12-15T05:32:00Z',
      },
    ],
  },
}

const SAMPLE_WALLET_SUMMARY: WalletSummaryResponse = {
  network: {
    chainId: 42161,
    releaseVersion: 'v2.3.0',
    settlementAssetSymbol: 'USDG',
  },
  account: ALPHA_ACCOUNT,
  observedAt: '2026-12-15T09:00:00Z',
  identity: {
    discordUsername: 'alpha_trader',
    isDivisionsLinked: true,
  },
  walletSettlementBalanceAssets: '18250000000',
  ledgerAvailable: true,
  ledger: {
    settlementBalanceAssets: '45200000000',
    freeSettlementAssets: '31200000000',
    activePositionMarginAssets: '14000000000',
    otherLockedMarginAssets: '0',
    committedMarginAssets: '0',
    executionBountyReserveAssets: '2000000',
    traderClaimBalanceAssets: '0',
    pendingOrderCount: 0,
    accountEquityAssets: '47850000000',
    freeBuyingPowerAssets: '33850000000',
    netEquityAssets: '47850000000',
    hasPosition: false,
    position: null,
  },
  performance: {
    totalTrades: 42,
    opensCount: 21,
    closesCount: 21,
    liquidationsCount: 0,
    volumeAssets: '1850000000000',
    realizedPnlAssets: '6420000000',
    activeDays: 5,
    firstActivityAt: '2026-11-18T15:00:00Z',
    lastActivityAt: '2026-12-15T08:15:00Z',
  },
  balanceHistory: [],
  activity: [],
  protections: {
    indexedThroughBlock: '541200100',
    items: [],
  },
  lp: {
    balances: [],
    requestStates: [],
    requestEvents: [],
  },
  divisionsHistory: [],
}

const SAMPLE_DIVISIONS_PUBLICATION: DivisionPublication = {
  version: 1,
  scoringRelease: {
    router: '0x9999999999999999999999999999999999999999',
    version: 'v2.3.0',
    assetSymbol: 'USDG',
  },
  source: {
    baselineBlock: { number: '539100000', hash: `0x${'a'.repeat(64)}` },
    closingBlock: { number: '541200000', hash: `0x${'b'.repeat(64)}` },
  },
  week: {
    startsAt: '2026-12-06T21:00:00Z',
    closesAt: '2026-12-11T21:00:00Z',
    publishesAt: '2026-12-14T09:00:00Z',
  },
  publishedAt: '2026-12-14T09:00:00Z',
  standings: [
    {
      address: ALPHA_ACCOUNT,
      displayName: 'alpha_trader',
      tier: 'Gold',
      previousTier: 'Silver',
      movement: 'promoted',
      nonQualifyingWeeks: 0,
      rank: 4,
      weeklyPnlAssets: '2840000000',
      adjustedEquityAssets: '20000000000',
      activeDays: 4,
      qualifying: true,
    },
  ],
  announcement: {
    tradersOfTheWeek: [PARTNER_ACCOUNT],
    promotions: [{ address: ALPHA_ACCOUNT, tier: 'Gold' }],
    diamondRoster: [PARTNER_ACCOUNT],
  },
}

const SAMPLE_LIVE_DIVISIONS: LiveDivisions = {
  status: 'ready',
  scoringRelease: {
    router: '0x9999999999999999999999999999999999999999',
    version: 'v2.3.0',
    assetSymbol: 'USDG',
  },
  weekStartsAt: '2026-12-13T21:00:00Z',
  snapshotAt: '2026-12-15T09:00:00Z',
  snapshotBlock: '541200100',
  walletCount: 2,
  standings: [
    {
      address: PARTNER_ACCOUNT,
      discordUsername: 'alphadesk_ops',
      rank: 1,
      weeklyReturnBps: 1840,
      activeDays: 2,
    },
    {
      address: ALPHA_ACCOUNT,
      discordUsername: 'alpha_trader',
      rank: 2,
      weeklyReturnBps: 915,
      activeDays: 2,
    },
  ],
}

const SAMPLE_LIVE_SUMMARY: LiveDivisionsSummary = {
  status: 'ready',
  scoringRelease: SAMPLE_LIVE_DIVISIONS.scoringRelease,
  weekStartsAt: SAMPLE_LIVE_DIVISIONS.weekStartsAt,
  snapshotAt: SAMPLE_LIVE_DIVISIONS.snapshotAt,
  snapshotBlock: SAMPLE_LIVE_DIVISIONS.snapshotBlock,
  walletCount: SAMPLE_LIVE_DIVISIONS.walletCount,
  topStandings: SAMPLE_LIVE_DIVISIONS.standings,
}

interface StoryInsightsFrameProps {
  initialPath: string
  chainId?: number
  connectedOwner?: `0x${string}` | null
  eligibility?: ReferralEligibilityPayload
  overview?: ReferralOverviewPayload
  leaderboard?: ReferralLeaderboardPayload
  recent?: RecentReferralsPayload
  walletReferrals?: WalletReferralsPayload
  withLayout?: boolean
  children: ReactNode
}

function StoryInsightsFrame({
  initialPath,
  chainId = 42161,
  connectedOwner = OWNER_ADDRESS,
  eligibility,
  overview = SAMPLE_OVERVIEW,
  leaderboard = SAMPLE_LEADERBOARD,
  recent = SAMPLE_RECENT,
  walletReferrals = SAMPLE_WALLET_REFERRALS,
  withLayout = false,
  children,
}: StoryInsightsFrameProps) {
  const queryClient = useMemo(() => {
    const qc = new QueryClient({
      defaultOptions: {
        queries: {
          enabled: false,
          retry: false,
          staleTime: Number.POSITIVE_INFINITY,
          gcTime: Number.POSITIVE_INFINITY,
          refetchInterval: false,
          refetchOnMount: false,
          refetchOnWindowFocus: false,
          refetchOnReconnect: false,
        },
      },
    })

    const opts = { updatedAt: FRESH_UPDATED_AT }
    qc.setQueryData(
      ['insights', 'status'],
      {
        healthy: true,
        latestIndexedBlock: 541200100,
        latestIndexedAt: '2026-12-15T09:00:00Z',
        chainId,
      },
      opts,
    )
    qc.setQueryData(
      ['insights', 'overview'],
      {
        network: {
          chainId,
          releaseVersion: 'v2.3.0',
          settlementAssetSymbol: 'USDG',
        },
        headBlock: 541200100,
        observedAt: '2026-12-15T09:00:00Z',
      },
      opts,
    )
    qc.setQueryData(['insights', 'divisions'], SAMPLE_DIVISIONS_PUBLICATION, opts)
    qc.setQueryData(['insights', 'divisions', 'live'], SAMPLE_LIVE_DIVISIONS, opts)
    qc.setQueryData(['insights', 'divisions', 'live', 'summary'], SAMPLE_LIVE_SUMMARY, opts)
    qc.setQueryData(['insights', 'referrals', 'overview'], overview, opts)
    qc.setQueryData(['insights', 'referrals', 'leaderboard', 25, 0, ''], leaderboard, opts)
    qc.setQueryData(['insights', 'referrals', 'recent', 25, 0], recent, opts)
    qc.setQueryData(
      ['insights', 'wallets', ALPHA_ACCOUNT, 50],
      { ...SAMPLE_WALLET_SUMMARY, network: { ...SAMPLE_WALLET_SUMMARY.network, chainId } },
      opts,
    )
    qc.setQueryData(
      ['insights', 'referrals', 'wallet', ALPHA_ACCOUNT, 25, 0],
      walletReferrals,
      opts,
    )
    qc.setQueryData(
      ['insights', 'referrals', 'wallet', ALPHA_ACCOUNT, 5, 0],
      walletReferrals,
      opts,
    )
    const emptyEvents: OnchainEventsResponse = {
      network: { chainId, releaseVersion: 'v2.3.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-12-15T09:00:00Z',
      events: [],
      hasMore: false,
      nextCursor: null,
    }
    qc.setQueryData(
      ['insights', 'wallets', ALPHA_ACCOUNT, 'events', 'all', '', null, 10],
      emptyEvents,
      opts,
    )
    if (connectedOwner && eligibility) {
      qc.setQueryData(
        ['insights', 'referrals', 'eligibility', connectedOwner.toLowerCase()],
        eligibility,
        opts,
      )
    }
    return qc
  }, [chainId, connectedOwner, eligibility, leaderboard, overview, recent, walletReferrals])

  const registrationWallet = useMemo(
    () => ({
      configured: true,
      ready: true,
      isSelecting: false,
      connect: () => undefined,
      selectWallet: () => undefined,
      wallets: connectedOwner
        ? [{ address: connectedOwner, label: 'Owner Wallet' }]
        : [],
      error: null,
      connectedAddress: connectedOwner ?? undefined,
      isConnected: Boolean(connectedOwner),
      signMessage: async () => `0x${'a'.repeat(130)}`,
    }),
    [connectedOwner],
  )

  return (
    <QueryClientProvider client={queryClient}>
      <RegistrationWalletContext.Provider value={registrationWallet}>
        <MemoryRouter initialEntries={[initialPath]}>
          {withLayout ? (
            <Layout>{children}</Layout>
          ) : (
            <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-8">
              <div className="mx-auto max-w-6xl">{children}</div>
            </div>
          )}
        </MemoryRouter>
      </RegistrationWalletContext.Provider>
    </QueryClientProvider>
  )
}

const meta: Meta = {
  title: 'Insights/Referral Program',
  parameters: {
    layout: 'fullscreen',
  },
}

export default meta
type Story = StoryObj

export const ReferralsHubMainnet: Story = {
  name: 'Referrals Hub (Mainnet + Nav + Active Leaderboard)',
  render: () => (
    <StoryInsightsFrame
      initialPath="/referrals"
      withLayout
      chainId={42161}
      eligibility={{
        ownerAddress: OWNER_ADDRESS,
        tradingAccount: ALPHA_ACCOUNT,
        currentTier: 'Gold',
        eligible: true,
        requiredTier: 'Silver',
        divisionsDiscontinued: false,
        codes: [
          {
            code: 'K7M3P9Q2',
            source: 'self_service',
            active: true,
            partnerLabel: null,
            eligibleTier: 'Silver',
            eligibleWeekStart: 1796590800,
            createdAt: '2026-12-01T10:00:00Z',
          },
        ],
      }}
    >
      <ReferralsPage />
    </StoryInsightsFrame>
  ),
}

export const ReferralsHubSepoliaArchive: Story = {
  name: 'Referrals Hub (Sepolia Discontinued Archive Banner)',
  render: () => (
    <StoryInsightsFrame
      initialPath="/referrals"
      withLayout
      chainId={421614}
      overview={{ ...SAMPLE_OVERVIEW, divisionsDiscontinued: true }}
      leaderboard={{ ...SAMPLE_LEADERBOARD, divisionsDiscontinued: true }}
      recent={{ ...SAMPLE_RECENT, divisionsDiscontinued: true }}
      eligibility={{
        ownerAddress: OWNER_ADDRESS,
        tradingAccount: ALPHA_ACCOUNT,
        currentTier: 'Silver',
        eligible: true,
        requiredTier: 'Silver',
        divisionsDiscontinued: true,
        codes: [
          {
            code: 'K7M3P9Q2',
            source: 'self_service',
            active: true,
            partnerLabel: null,
            eligibleTier: 'Silver',
            eligibleWeekStart: 1796590800,
            createdAt: '2026-12-01T10:00:00Z',
          },
        ],
      }}
    >
      <ReferralsPage />
    </StoryInsightsFrame>
  ),
}

export const AffiliatePanelSilverReadyToGenerate: Story = {
  name: 'Affiliate Panel — Silver+ Ready to Generate',
  render: () => (
    <StoryInsightsFrame
      initialPath="/referrals"
      chainId={42161}
      eligibility={{
        ownerAddress: OWNER_ADDRESS,
        tradingAccount: ALPHA_ACCOUNT,
        currentTier: 'Gold',
        eligible: true,
        requiredTier: 'Silver',
        divisionsDiscontinued: false,
        codes: [],
      }}
    >
      <AffiliateLinkPanel chainId={42161} />
    </StoryInsightsFrame>
  ),
}

export const AffiliatePanelPartnerAndSelfService: Story = {
  name: 'Affiliate Panel — Partner + Permanent Silver+ Codes',
  render: () => (
    <StoryInsightsFrame
      initialPath="/referrals"
      chainId={42161}
      eligibility={{
        ownerAddress: OWNER_ADDRESS,
        tradingAccount: PARTNER_ACCOUNT,
        currentTier: 'Diamond',
        eligible: true,
        requiredTier: 'Silver',
        divisionsDiscontinued: false,
        codes: [
          {
            code: 'alpha-desk',
            source: 'partner',
            active: true,
            partnerLabel: 'Alpha Desk',
            eligibleTier: null,
            eligibleWeekStart: null,
            createdAt: '2026-11-28T12:00:00Z',
          },
          {
            code: 'D9R4K2M7',
            source: 'self_service',
            active: true,
            partnerLabel: null,
            eligibleTier: 'Silver',
            eligibleWeekStart: 1796590800,
            createdAt: '2026-12-01T10:00:00Z',
          },
        ],
      }}
    >
      <AffiliateLinkPanel chainId={42161} />
    </StoryInsightsFrame>
  ),
}

export const AffiliatePanelBronzeLocked: Story = {
  name: 'Affiliate Panel — Bronze Locked (Needs Silver)',
  render: () => (
    <StoryInsightsFrame
      initialPath="/referrals"
      chainId={42161}
      eligibility={{
        ownerAddress: OWNER_ADDRESS,
        tradingAccount: SILVER_ACCOUNT,
        currentTier: 'Bronze',
        eligible: false,
        requiredTier: 'Silver',
        divisionsDiscontinued: false,
        codes: [],
      }}
    >
      <AffiliateLinkPanel chainId={42161} />
    </StoryInsightsFrame>
  ),
}

export const AffiliatePanelDisconnected: Story = {
  name: 'Affiliate Panel — Disconnected Wallet',
  render: () => (
    <StoryInsightsFrame
      initialPath="/referrals"
      chainId={42161}
      connectedOwner={null}
    >
      <AffiliateLinkPanel chainId={42161} />
    </StoryInsightsFrame>
  ),
}

export const AccountPageReferralsTab: Story = {
  name: 'Wallet Profile — Referrals Tab & Header Pills',
  render: () => (
    <StoryInsightsFrame
      initialPath={`/wallets/${ALPHA_ACCOUNT}?tab=referrals`}
      chainId={42161}
    >
      <Routes>
        <Route path="/wallets/:address" element={<AccountPage />} />
      </Routes>
    </StoryInsightsFrame>
  ),
}

export const DivisionsWalletWithReferralLinks: Story = {
  name: 'Divisions Profile — Referral Unlock CTA & Attribution',
  render: () => (
    <StoryInsightsFrame
      initialPath={`/divisions/wallets/${ALPHA_ACCOUNT}`}
      chainId={42161}
    >
      <Routes>
        <Route path="/divisions/wallets/:address" element={<DivisionsWalletPage />} />
      </Routes>
    </StoryInsightsFrame>
  ),
}

const REFERRAL_SHARE_CARDS: ShareCardOption[] = [
  {
    id: 'division-gold',
    label: 'Badge',
    data: {
      kind: 'division',
      traderLabel: '@alpha_trader',
      account: ALPHA_ACCOUNT,
      networkName: 'Arbitrum One',
      tier: 'Gold',
      rank: 4,
      weeklyReturnLabel: '+14.20%',
      weeklyPnlAssets: '2840000000',
      activeDays: 4,
      qualifying: true,
      weekStart: 1796590800,
      movement: 'promoted',
      weekLabel: 'Ended 11 Dec 2026',
      provisional: false,
    },
  },
  {
    id: 'position-long',
    label: 'Position',
    data: {
      kind: 'position',
      traderLabel: '@alpha_trader',
      account: ALPHA_ACCOUNT,
      networkName: 'Arbitrum One',
      releaseVersion: 'v2.3.0',
      market: 'PLXY-PERP',
      side: 'long',
      observedAt: '2026-12-11T21:00:00Z',
      marginAssets: '6000000000',
      unrealizedPnlAssets: '1480000000',
      liquidatable: false,
    },
  },
  {
    id: 'account-summary',
    label: 'Account',
    data: {
      kind: 'account',
      traderLabel: '@alpha_trader',
      account: ALPHA_ACCOUNT,
      networkName: 'Arbitrum One',
      releaseVersion: 'v2.3.0',
      accountBalanceAssets: '47850000000',
      realizedPnlAssets: '6420000000',
      volumeAssets: '1850000000000',
      totalTrades: 42,
      activeDays: 5,
      observedAt: '2026-12-11T21:00:00Z',
    },
  },
]

export const ShareCardStudioWithReferral: Story = {
  name: 'Share Card Studio — With Referral Link',
  render: () => (
    <StoryInsightsFrame
      initialPath={`/wallets/${ALPHA_ACCOUNT}`}
      chainId={42161}
      eligibility={{
        ownerAddress: OWNER_ADDRESS,
        tradingAccount: ALPHA_ACCOUNT,
        currentTier: 'Gold',
        eligible: true,
        requiredTier: 'Silver',
        divisionsDiscontinued: false,
        codes: [
          {
            code: 'K7M3P9Q2',
            source: 'self_service',
            active: true,
            partnerLabel: null,
            eligibleTier: 'Silver',
            eligibleWeekStart: 1796590800,
            createdAt: '2026-12-01T10:00:00Z',
          },
          {
            code: 'alpha-desk',
            source: 'partner',
            active: true,
            partnerLabel: 'Alpha Desk',
            eligibleTier: null,
            eligibleWeekStart: null,
            createdAt: '2026-11-28T12:00:00Z',
          },
        ],
      }}
    >
      <ShareCardModal
        cards={REFERRAL_SHARE_CARDS}
        referralCodes={SAMPLE_WALLET_REFERRALS.affiliate.codes}
        shareOrigin="https://insights.plether.com"
        defaultOpen
      />
    </StoryInsightsFrame>
  ),
}

export const ShareCardStudioLoggedOut: Story = {
  name: 'Share Card Studio — Logged Out (Unlock Guide)',
  render: () => (
    <StoryInsightsFrame
      initialPath={`/wallets/${ALPHA_ACCOUNT}`}
      chainId={42161}
      connectedOwner={null}
    >
      <ShareCardModal
        cards={REFERRAL_SHARE_CARDS}
        defaultOpen
      />
    </StoryInsightsFrame>
  ),
}
