import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo, useState } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import {
  liquidityKeys,
  type LiquidityAttributionRange,
  type LiquidityAttributionResponse,
  type VaultHistoryPoint,
} from '../../../insights/src/api/liquidity'
import type {
  AccountVaultBalance,
  AccountVaultRequestEvent,
  AccountVaultRequestState,
  WalletSummaryResponse,
} from '../../../insights/src/api/wallets'
import { LpPositionValueChart } from '../../../insights/src/components/LpPositionValueChart'
import { AccountPage } from '../../../insights/src/pages/AccountPage'
import './InsightsPositionBreakdown.css'

const DEMO_ACCOUNT = '0x8f4c12a9e3b7d045c6a12e8f94d3b01c7e5a92b4'
const HOUSE_POOL = '0x5a10000000000000000000000000000000000001'
const SENIOR_VAULT = '0x5a10000000000000000000000000000000000002'
const JUNIOR_VAULT = '0x5a10000000000000000000000000000000000003'
const END_EPOCH_SECONDS = Math.floor(Date.parse('2026-12-10T10:00:00Z') / 1000)

function buildVaultHistorySeries(
  range: LiquidityAttributionRange,
): LiquidityAttributionResponse {
  const hours = range === '7d' ? 168 : range === '30d' ? 720 : 2160
  const startTs = END_EPOCH_SECONDS - hours * 3600
  const endBlock = 532_002_000
  const blocksPerHour = 14_400

  const seniorPoints: VaultHistoryPoint[] = []
  const juniorPoints: VaultHistoryPoint[] = []

  const seniorStart = range === '7d' ? 1.0204 : range === '30d' ? 1.0112 : 0.9965
  const seniorEnd = 1.0242
  const juniorStart = range === '7d' ? 1.0412 : range === '30d' ? 1.0125 : 0.978
  const juniorEnd = 1.0588

  for (let i = 0; i <= hours; i += 1) {
    const progress = i / hours
    const ts = startTs + i * 3600
    const blockNumber = String(endBlock - (hours - i) * blocksPerHour)

    const seniorWave = Math.sin(progress * Math.PI * 5) * 0.0004
    const juniorWave =
      Math.sin(progress * Math.PI * 6) * 0.0042 +
      Math.cos(progress * Math.PI * 13) * 0.0018

    const seniorPrice =
      i === hours
        ? seniorEnd
        : Math.max(0.9, seniorStart + (seniorEnd - seniorStart) * progress + seniorWave)
    const juniorPrice =
      i === hours
        ? juniorEnd
        : Math.max(0.8, juniorStart + (juniorEnd - juniorStart) * progress + juniorWave)

    seniorPoints.push({
      timestamp: ts,
      blockNumber,
      markFresh: true,
      sharePrice: BigInt(Math.round(seniorPrice * 1e6) * 1e12).toString(),
      totalAssets: '615000000000',
      totalSupply: '600468658465143',
    })

    juniorPoints.push({
      timestamp: ts,
      blockNumber,
      markFresh: true,
      sharePrice: BigInt(Math.round(juniorPrice * 1e6) * 1e12).toString(),
      totalAssets: '245000000000',
      totalSupply: '231394030978466',
    })
  }

  return {
    range,
    intervalSeconds: 3600,
    deployment: {
      chainId: 421614,
      housePool: HOUSE_POOL,
      seniorVault: SENIOR_VAULT,
      juniorVault: JUNIOR_VAULT,
    },
    coverage: {
      start: startTs,
      end: END_EPOCH_SECONDS,
      complete: true,
    },
    senior: {
      apy7d: 7.42,
      return7d: 0.37,
      points: seniorPoints,
    },
    junior: {
      apy7d: 28.4,
      return7d: 1.69,
      points: juniorPoints,
    },
  }
}

const ATTRIBUTION_BY_RANGE: Record<LiquidityAttributionRange, LiquidityAttributionResponse> = {
  '7d': buildVaultHistorySeries('7d'),
  '30d': buildVaultHistorySeries('30d'),
  '90d': buildVaultHistorySeries('90d'),
}

const JUNIOR_ONLY_BALANCES: AccountVaultBalance[] = [
  {
    tranche: 'junior',
    vaultAddress: JUNIOR_VAULT,
    shareBalance: '0',
    unclaimedDepositShares: '84977920000000',
    withdrawalEscrowShares: '0',
    totalAttributedShares: '84977920000000',
    observedBlock: '532002071',
  },
]

const MULTI_TRANCHE_BALANCES: AccountVaultBalance[] = [
  {
    tranche: 'senior',
    vaultAddress: SENIOR_VAULT,
    shareBalance: '50000000000000',
    unclaimedDepositShares: '0',
    withdrawalEscrowShares: '5000000000000',
    totalAttributedShares: '55000000000000',
    observedBlock: '532002071',
  },
  ...JUNIOR_ONLY_BALANCES,
]

const SAMPLE_REQUEST_STATES: AccountVaultRequestState[] = [
  {
    tranche: 'junior',
    vaultAddress: JUNIOR_VAULT,
    requestId: '499137',
    pendingDepositAssets: '0',
    claimableDepositAssets: '36500000000',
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
    vaultAddress: JUNIOR_VAULT,
    requestId: '499118',
    pendingDepositAssets: '0',
    claimableDepositAssets: '46800000000',
    claimableDepositShares: '45000000000000',
    refundableDepositAssets: '0',
    pendingRedeemShares: '0',
    refundableRedeemShares: '0',
    redeemRefundPending: false,
    isActive: true,
    observedBlock: '532002071',
  },
  {
    tranche: 'junior',
    vaultAddress: JUNIOR_VAULT,
    requestId: '499116',
    pendingDepositAssets: '0',
    claimableDepositAssets: '5200000000',
    claimableDepositShares: '5000000000000',
    refundableDepositAssets: '0',
    pendingRedeemShares: '0',
    refundableRedeemShares: '0',
    redeemRefundPending: false,
    isActive: true,
    observedBlock: '532002071',
  },
]

const MULTI_TRANCHE_REQUEST_STATES: AccountVaultRequestState[] = [
  ...SAMPLE_REQUEST_STATES,
  {
    tranche: 'senior',
    vaultAddress: SENIOR_VAULT,
    requestId: '499140',
    pendingDepositAssets: '15000000000',
    claimableDepositAssets: '0',
    claimableDepositShares: '0',
    refundableDepositAssets: '0',
    pendingRedeemShares: '5000000000000',
    refundableRedeemShares: '0',
    redeemRefundPending: false,
    isActive: true,
    observedBlock: '532002071',
  },
]

const SAMPLE_REQUEST_EVENTS: AccountVaultRequestEvent[] = [
  {
    tranche: 'junior',
    vaultAddress: JUNIOR_VAULT,
    eventName: 'DepositRequest',
    requestId: '499137',
    rawAmount: '36500000000',
    txHash: `0x${'a'.repeat(64)}`,
    blockNumber: '531840000',
    occurredAt: new Date((END_EPOCH_SECONDS - 14 * 3600) * 1000).toISOString(),
  },
  {
    tranche: 'junior',
    vaultAddress: JUNIOR_VAULT,
    eventName: 'DepositRequest',
    requestId: '499118',
    rawAmount: '46800000000',
    txHash: `0x${'b'.repeat(64)}`,
    blockNumber: '531420000',
    occurredAt: new Date((END_EPOCH_SECONDS - 42 * 3600) * 1000).toISOString(),
  },
  {
    tranche: 'junior',
    vaultAddress: JUNIOR_VAULT,
    eventName: 'DepositRequest',
    requestId: '499116',
    rawAmount: '5200000000',
    txHash: `0x${'c'.repeat(64)}`,
    blockNumber: '531120000',
    occurredAt: new Date((END_EPOCH_SECONDS - 96 * 3600) * 1000).toISOString(),
  },
]

function buildWalletSummary(
  balances: AccountVaultBalance[],
  requestStates: AccountVaultRequestState[],
  requestEvents: AccountVaultRequestEvent[],
): WalletSummaryResponse {
  return {
    network: {
      chainId: 421614,
      releaseVersion: 'v2.2.0',
      settlementAssetSymbol: 'USDG',
    },
    account: DEMO_ACCOUNT,
    observedAt: '2026-12-10T10:15:00Z',
    identity: {
      discordUsername: 'lp_whale',
      isDivisionsLinked: true,
    },
    walletSettlementBalanceAssets: '12450000000',
    ledgerAvailable: true,
    ledger: {
      settlementBalanceAssets: '0',
      freeSettlementAssets: '0',
      activePositionMarginAssets: '0',
      otherLockedMarginAssets: '0',
      committedMarginAssets: '0',
      executionBountyReserveAssets: '0',
      traderClaimBalanceAssets: '0',
      pendingOrderCount: 0,
      accountEquityAssets: '0',
      freeBuyingPowerAssets: '0',
      netEquityAssets: '0',
      hasPosition: false,
      position: null,
    },
    performance: {
      totalTrades: 0,
      opensCount: 0,
      closesCount: 0,
      liquidationsCount: 0,
      volumeAssets: '0',
      realizedPnlAssets: '0',
      activeDays: 0,
      firstActivityAt: null,
      lastActivityAt: null,
    },
    balanceHistory: [],
    activity: [],
    protections: {
      indexedThroughBlock: '532002071',
      items: [],
    },
    lp: {
      balances,
      requestStates,
      requestEvents,
    },
    divisionsHistory: [],
  }
}

function AccountLpVaultsCanvas({
  multiTranche = false,
  standaloneChart = false,
}: {
  multiTranche?: boolean
  standaloneChart?: boolean
}) {
  const [chartRange, setChartRange] = useState<LiquidityAttributionRange>('7d')
  const balances = multiTranche ? MULTI_TRANCHE_BALANCES : JUNIOR_ONLY_BALANCES
  const requestStates = multiTranche ? MULTI_TRANCHE_REQUEST_STATES : SAMPLE_REQUEST_STATES

  const client = useMemo(() => {
    const qc = new QueryClient({
      defaultOptions: {
        queries: {
          enabled: false,
          retry: false,
          staleTime: Number.POSITIVE_INFINITY,
          refetchInterval: false,
          refetchOnMount: false,
          refetchOnWindowFocus: false,
          refetchOnReconnect: false,
        },
      },
    })
    qc.setQueryData(['insights', 'status'], {
      healthy: true,
      latestIndexedBlock: 532002071,
      latestIndexedAt: '2026-12-10T10:15:00Z',
      chainId: 421614,
    })
    qc.setQueryData(['insights', 'divisions', 'live', 'summary'], {
      status: 'ready',
      scoringRelease: { version: 'v2.2.0', assetSymbol: 'USDG' },
      weekStartsAt: '2026-12-07T00:00:00Z',
      snapshotAt: '2026-12-10T10:15:00Z',
      snapshotBlock: '532002071',
      walletCount: 48,
      topStandings: [],
    })
    qc.setQueryData(
      ['insights', 'wallets', DEMO_ACCOUNT, 50],
      buildWalletSummary(balances, requestStates, SAMPLE_REQUEST_EVENTS),
    )
    qc.setQueryData(liquidityKeys.attribution('7d'), ATTRIBUTION_BY_RANGE['7d'])
    qc.setQueryData(liquidityKeys.attribution('30d'), ATTRIBUTION_BY_RANGE['30d'])
    qc.setQueryData(liquidityKeys.attribution('90d'), ATTRIBUTION_BY_RANGE['90d'])
    return qc
  }, [balances, requestStates])

  return (
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={[`/wallets/${DEMO_ACCOUNT}?tab=lp`]}>
        <div className="min-h-screen bg-app-bg p-6 text-content-primary">
          <div className="mx-auto max-w-7xl">
            {standaloneChart ? (
              <LpPositionValueChart
                balances={balances}
                requestEvents={SAMPLE_REQUEST_EVENTS}
                attribution={ATTRIBUTION_BY_RANGE[chartRange]}
                range={chartRange}
                onRangeChange={setChartRange}
                assetSymbol="USDG"
              />
            ) : (
              <Routes>
                <Route path="/wallets/:address" element={<AccountPage />} />
              </Routes>
            )}
          </div>
        </div>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta: Meta<typeof AccountLpVaultsCanvas> = {
  title: 'Insights/Account LP Vaults — Shares Valuation & Chart',
  component: AccountLpVaultsCanvas,
  parameters: { layout: 'fullscreen' },
}

export default meta
type Story = StoryObj<typeof meta>

export const JuniorVaultUnclaimedShares: Story = {
  name: 'LP Vaults Tab (Junior Unclaimed + Active Requests)',
  args: {
    multiTranche: false,
    standaloneChart: false,
  },
}

export const MultiTrancheSeniorAndJunior: Story = {
  name: 'LP Vaults Tab (Senior + Junior Combined)',
  args: {
    multiTranche: true,
    standaloneChart: false,
  },
}

export const StandalonePositionValueChart: Story = {
  name: 'LP Shares Value Chart Only (Senior + Junior)',
  args: {
    multiTranche: true,
    standaloneChart: true,
  },
}
