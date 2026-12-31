import {
  Fragment,
  memo,
  useEffect,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type KeyboardEvent,
  type ReactNode,
} from 'react'
import { formatUnits, parseUnits, zeroAddress, type Address } from 'viem'
import { getAccount } from '@wagmi/core'
import { useAccount, useChainId, useConfig, useReadContract, useReadContracts } from 'wagmi'
import { Link, useParams } from 'react-router-dom'
import { trackVaultsEvent } from '../analytics/perps'
import { useSettingsStore } from '../stores/settingsStore'
import {
  usePerpsVaultHistory,
  type VaultHistory,
  type VaultHistoryPoint,
  type VaultHistoryTranche,
} from '../api'
import { VaultAssetChart } from '../components/VaultAssetChart'
import { PerpsDeploymentPending } from '../components/PerpsDeploymentPending'
import { JuniorVaultReturnBreakdownSection } from '../components/JuniorVaultReturnBreakdown'
import { TokenInput } from '../components/TokenInput'
import { PerpsPoolLiquidityDetails } from '../components/PerpsPoolLiquidityDetails'
import { JuniorMarketExposure } from '../components/JuniorMarketExposure'
import { TrancheMark } from '../components/TrancheMark'
import {
  Alert,
  Badge,
  Button,
  DocsLink,
  INFO_TOOLTIP_TRIGGER_CLASS_NAME,
  InfoTooltip,
  InsightsLinkButton,
  Modal,
  ModalActions,
  ModalSection,
  ModalStatusCard,
  ModalStepList,
  ModalStepper,
  Spinner,
  TokenAmount,
  TokenLabel,
  Tooltip,
  TransactionHashLink,
  type ModalStepItem,
  type TooltipDocsLink,
} from '../components/ui'
import { DOCS_LINKS } from '../config/docs'
import {
  getInsightsProtocolContractDetailUrl,
  getInsightsTxUrl,
  getInsightsWalletUrl,
} from '../utils/insights'
import { useWalletActions } from '../wallet/useWalletActions'
import {
  ERC20_ABI,
  PERPS_CFD_ENGINE_ABI,
  PERPS_HOUSE_POOL_ABI,
  PERPS_PUBLIC_LENS_ABI,
  TRANCHE_VAULT_READ_ABI,
} from '../contracts/abis'
import {
  PERPS_SETTLEMENT_TOKEN_LABEL,
  PERPS_RELEASE_IS_DEPLOYED,
  PERPS_ARBITRUM_SEPOLIA,
  PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
} from '../contracts/perpsAddresses'
import { PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import {
  decodePendingTrancheState,
  decodePoolLiquidityView,
  decodeProtocolStatusView,
  decodeTrancheQueueView,
  decodeTrancheView,
} from '../contracts/vaultViewAdapters'
import { useSwitchToArbitrumSepolia } from '../hooks/useSwitchToArbitrumSepolia'
import {
  useVaultActivity,
  type VaultActivityTranche,
  type VaultHolderDistribution,
  type VaultOverviewActivityItem,
} from '../hooks/useVaultActivity'
import {
  useVaultRequests,
  type VaultDepositRequest,
  type VaultRedeemRequest,
} from '../hooks/useVaultRequests'
import { useVaultTransactions } from '../hooks/useVaultTransactions'
import { useLiveNowSeconds } from '../hooks/useLiveNowSeconds'
import { useHydrated } from '../hooks/useHydrated'
import { calculatePerpsPoolCapital } from '../utils/perpsPoolCapital'
import { calculateSeniorDepositUsage } from '../utils/seniorDepositUsage'
import { VAULT_TRANCHES as TRANCHES, type TrancheDefinition, type TrancheId } from './vaultTranches'

type DetailSectionId = 'overview' | 'market-exposure' | 'performance' | 'position' | 'activity'
type ActionMode = 'deposit' | 'withdraw'
type DataStatus = 'live' | 'partial' | 'syncing' | 'unavailable'

type VaultRequestAction =
  | { kind: 'cancel-deposit'; requestId: bigint; assets: bigint }
  | { kind: 'recover-deposit'; requestId: bigint; assets: bigint }
  | { kind: 'claim-deposit'; requestId: bigint; shares: bigint }
  | { kind: 'redeem-claimable-deposit'; requestId: bigint; shares: bigint }
  | { kind: 'cancel-withdrawal'; requestId: bigint; shares: bigint }
  | { kind: 'claim-withdrawal'; requestId: bigint; shares: bigint; assets: bigint }
  | { kind: 'reclaim-withdrawal'; requestId: bigint; shares: bigint }

const DEFAULT_STICKY_HEADER_HEIGHT_PX = 144
const SECTION_NAV_HEIGHT_PX = 56
const STICKY_ELEMENT_GAP_PX = 16

function useStickyHeaderHeight() {
  const [height, setHeight] = useState(DEFAULT_STICKY_HEADER_HEIGHT_PX)

  useEffect(() => {
    const header = document.querySelector<HTMLElement>('[data-app-sticky-header]')
    if (!header) return

    const updateHeight = () => {
      const measuredHeight = Math.ceil(header.getBoundingClientRect().height)
      if (measuredHeight > 0) {
        setHeight((currentHeight) => (
          currentHeight === measuredHeight ? currentHeight : measuredHeight
        ))
      }
    }

    updateHeight()
    window.addEventListener('resize', updateHeight)

    const resizeObserver = typeof ResizeObserver === 'undefined'
      ? undefined
      : new ResizeObserver(updateHeight)
    resizeObserver?.observe(header)

    return () => {
      window.removeEventListener('resize', updateHeight)
      resizeObserver?.disconnect()
    }
  }, [])

  return height
}

interface ContractResult {
  status: 'failure' | 'success'
  result?: unknown
}

interface ShareValueFactor {
  label: string
  tooltip: string
  docsLink: TooltipDocsLink
}

const SENIOR_SHARE_VALUE_FACTORS: {
  increase: ShareValueFactor[]
  reduce: ShareValueFactor[]
} = {
  increase: [
    {
      label: 'Targeted return funded by Junior',
      tooltip: 'The Senior target coupon transfers available Junior principal to Senior. It is capped by what Junior can fund, and any unpaid amount does not accrue as debt.',
      docsLink: DOCS_LINKS.poolLiquidity,
    },
    {
      label: 'Recovery of earlier Senior losses',
      tooltip: 'After Senior has been impaired, future reconciled LP-owned value restores it toward its protected high-water mark before Junior receives residual value.',
      docsLink: DOCS_LINKS.poolLiquidity,
    },
    {
      label: 'Frozen-price withdrawal surcharges',
      tooltip: 'When an eligible withdrawal is funded using the permitted stored price while the oracle is frozen, the surcharge stays in Senior and benefits the remaining shares. It does not go to Plether or a keeper.',
      docsLink: DOCS_LINKS.withdrawLiquidity,
    },
  ],
  reduce: [
    {
      label: 'Trader profits and rebates after Junior is exhausted',
      tooltip: 'Junior absorbs reconciled pool losses first. Senior principal falls only for the remainder left after Junior reaches zero.',
      docsLink: DOCS_LINKS.poolLiquidity,
    },
    {
      label: 'Liquidation shortfalls and bad debt after Junior is exhausted',
      tooltip: 'Senior is exposed only when a reconciled loss is larger than the Junior principal available to absorb it.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Oracle, contract, or USDG losses after Junior is exhausted',
      tooltip: 'A failure affects Senior share value only when it causes a recognized pool loss that remains after Junior has been exhausted.',
      docsLink: DOCS_LINKS.lpRisks,
    },
  ],
}

const JUNIOR_SHARE_VALUE_FACTORS: {
  increase: ShareValueFactor[]
  reduce: ShareValueFactor[]
} = {
  increase: [
    {
      label: 'Collectible marked and collected trader losses',
      tooltip: `A collateral-capped collectible marked loss can increase accounting value before collection. Once collected, it also adds physical ${PERPS_SETTLEMENT_TOKEN_LABEL} to the pool.`,
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Carry paid by traders to LPs',
      tooltip: 'Carry compensates LPs for keeping bounded payout capacity available while a position remains open. It counts as LP value when realized and collected.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Positive VPI and paid frozen-close spreads',
      tooltip: 'Positive VPI charges traders for increasing directional imbalance. A paid frozen-close spread compensates LPs for eligible closes while the oracle is frozen.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'LP share of collected liquidation fees',
      tooltip: 'The liquidation keeper receives the bounty. The remaining collected liquidation charge is LP-owned and follows the waterfall, restoring any Senior impairment before Junior receives the residual.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Residual LP-owned revenue',
      tooltip: 'Reconciled LP-owned value first restores an impaired Senior tranche toward its protected high-water mark. The remaining ordinary value becomes Junior principal.',
      docsLink: DOCS_LINKS.poolLiquidity,
    },
    {
      label: 'Frozen-price withdrawal surcharges',
      tooltip: 'When an eligible withdrawal is funded using the permitted stored price while the oracle is frozen, the surcharge stays in Junior and benefits the remaining shares. It does not go to Plether or a keeper.',
      docsLink: DOCS_LINKS.withdrawLiquidity,
    },
  ],
  reduce: [
    {
      label: 'Trader profits paid or owed',
      tooltip: 'Marked trader profits reduce distributable LP value as liabilities even before they are paid. Funded payouts and trader claims remain senior to both vaults.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'VPI rebates funded by the pool',
      tooltip: 'When VPI favors the trader, the funded rebate is a liquidity-pool cost and can reduce Junior value through the waterfall.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Senior targeted return',
      tooltip: 'The coupon reallocates available Junior principal to Senior. It is capped by what Junior can fund, but it can reduce Junior to zero.',
      docsLink: DOCS_LINKS.poolLiquidity,
    },
    {
      label: 'Liquidation shortfalls and bad debt',
      tooltip: 'Junior absorbs reconciled pool losses before Senior. Uncollectible marked trader losses that were never counted as LP value are written off rather than charged to Junior.',
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Annual maintenance fee dilution',
      tooltip: `The fee is paid by adding fee shares to effective Junior supply. This dilutes each existing holder without transferring ${PERPS_SETTLEMENT_TOKEN_LABEL} out of Junior principal.`,
      docsLink: DOCS_LINKS.lpReturns,
    },
    {
      label: 'Oracle, contract, or USDG losses',
      tooltip: 'These failures reduce share value only when they cause a recognized loss. As the first-loss tranche, Junior absorbs that loss before Senior.',
      docsLink: DOCS_LINKS.lpRisks,
    },
  ],
}

const VAULT_GOVERNANCE_TIMELOCKS = [
  {
    mechanism: 'Pool risk settings',
    delay: '72 hours',
    effect: 'Changes to the Senior target rate, deposit limits, temporary pricing fees, and price-data requirements.',
  },
  {
    mechanism: 'Junior fee settings',
    delay: '72 hours',
    effect: 'Changes to the Junior annual fee or the wallet that receives it.',
  },
  {
    mechanism: 'Trading and pricing settings',
    delay: '72 hours',
    effect: 'Changes to market pricing inputs and trade processing that can affect hourly vault processing.',
  },
] as const

interface PoolSnapshot {
  longOpenInterest?: bigint
  shortOpenInterest?: bigint
  totalAssets?: bigint
  freeAssets?: bigint
  withdrawalReservedAssets?: bigint
  pendingRecapitalizationAssets?: bigint
  pendingTradingRevenueAssets?: bigint
  seniorPrincipalAssets?: bigint
  juniorPrincipalAssets?: bigint
  pendingSeniorPrincipalAssets?: bigint
  pendingJuniorPrincipalAssets?: bigint
  seniorHighWaterMarkAssets?: bigint
  currentTerminalDeficitAssets?: bigint
  markFresh?: boolean
  oracleFrozen?: boolean
  degradedMode?: boolean
  seniorImpaired?: boolean
  seniorImpairmentGapAssets?: bigint
  seniorPoolWithdrawCapAssets?: bigint
  juniorPoolWithdrawCapAssets?: bigint
  maxSeniorExposureAssets?: bigint
  maxSeniorShareBps?: bigint
  seniorRateBps?: bigint
  seniorDepositCapacityAssets?: bigint
  reservedSeniorDepositAssets?: bigint
  minTrancheDepositAssets?: bigint
  markPrice?: bigint
}

interface TrancheLiveData {
  totalAssets?: bigint
  totalSupply?: bigint
  effectiveTotalSupply?: bigint
  pendingMaintenanceFeeShares?: bigint
  maintenanceFeeAprBps?: bigint
  maintenanceFeeRecipient?: Address
  userShares?: bigint
  maxRequestDeposit?: bigint
  maxRequestRedeem?: bigint
  withdrawalCooldownEndsAt?: bigint
  allowance?: bigint
  currentEpoch?: bigint
  nextRequestEpoch?: bigint
  nextRequestCutoffTime?: bigint
  depositBacklog?: boolean
  redeemBacklog?: boolean
  settlementLive?: boolean
  poolPaused?: boolean
  lpEpochSettlementPaused?: boolean
  frozenLpFeeBps?: bigint
  depositEnabled?: boolean
  withdrawEnabled?: boolean
  poolWithdrawCapAssets?: bigint
  sharePrice?: number
  hasCoreData: boolean
  hasDepositData: boolean
  hasUserData: boolean
}

interface VaultsSnapshot {
  status: DataStatus
  pool: PoolSnapshot
  walletAssets?: bigint
  hasLivePoolData: boolean
  tranches: Record<TrancheId, TrancheLiveData>
  refresh: () => void
}

interface VaultActivityViewState {
  holders: VaultHolderDistribution[]
  activity: VaultOverviewActivityItem[]
  isLoading: boolean
  isError: boolean
  isStale?: boolean
}

interface VaultRequestsViewState {
  depositRequests: VaultDepositRequest[]
  redeemRequests: VaultRedeemRequest[]
  isLoading: boolean
  discoveryError: boolean
  discoveryStale: boolean
  refresh: () => void
}

const ASSETS_DECIMALS = 6
const SHARE_DECIMALS = 9
const LENS_SHARE_PRICE_DECIMALS = 18 + ASSETS_DECIMALS - SHARE_DECIMALS
const SHARE_PRICE_PROBE = 10n ** 27n
const SEVEN_DAYS_SECONDS = 7 * 24 * 60 * 60
const VAULT_EPOCH_DURATION_SECONDS = 60 * 60
const VAULT_PERFORMANCE_CHART_COLOR = '#FFAB96'
const DEPOSIT_PROBE_ACCOUNT = '0x000000000000000000000000000000000000dEaD' as Address

function getCurrentHourEpoch(): bigint {
  return BigInt(Math.floor(Date.now() / 3_600_000))
}

function readResult(data: readonly ContractResult[] | undefined, index: number): unknown {
  const item = data?.[index]
  if (item?.status !== 'success') return undefined
  return item.result
}

function tupleValue(value: unknown, index: number, key: string): unknown {
  if (value && typeof value === 'object' && key in value) {
    return (value as Record<string, unknown>)[key]
  }

  if (Array.isArray(value)) {
    return value[index]
  }

  return undefined
}

function asBigInt(value: unknown): bigint | undefined {
  return typeof value === 'bigint' ? value : undefined
}

function calculateSharePrice(
  totalAssets: bigint | undefined,
  totalSupply: bigint | undefined
): number | undefined {
  if (totalAssets === undefined || totalSupply === undefined || totalSupply === 0n) {
    return undefined
  }
  const assets = Number(formatUnits(totalAssets, ASSETS_DECIMALS))
  const shares = Number(formatUnits(totalSupply, SHARE_DECIMALS))
  return shares > 0 ? assets / shares : undefined
}

function calculateConvertedSharePrice(convertedAssets: bigint | undefined): number | undefined {
  if (convertedAssets === undefined) return undefined
  const assets = Number(formatUnits(convertedAssets, ASSETS_DECIMALS))
  const shares = Number(formatUnits(SHARE_PRICE_PROBE, SHARE_DECIMALS))
  return Number.isFinite(assets) && shares > 0 ? assets / shares : undefined
}

function calculateLensSharePrice(sharePrice: bigint | undefined): number | undefined {
  if (sharePrice === undefined) return undefined
  const value = Number(formatUnits(sharePrice, LENS_SHARE_PRICE_DECIMALS))
  return Number.isFinite(value) ? value : undefined
}

function useVaultsSnapshot(address: Address | undefined): VaultsSnapshot {
  const readAccount = address ?? zeroAddress
  const depositReceiver = address ?? DEPOSIT_PROBE_ACCOUNT
  const [inferredCurrentEpoch, setInferredCurrentEpoch] = useState(getCurrentHourEpoch)
  useEffect(() => {
    const interval = window.setInterval(() => {
      setInferredCurrentEpoch(getCurrentHourEpoch())
    }, 60_000)
    return () => { window.clearInterval(interval) }
  }, [])
  const { data, isLoading, refetch } = useReadContracts({
    // Fit the vault snapshot reads into a single Multicall3 eth_call rather than
    // splitting across multiple RPC round-trips.
    batchSize: 2048,
    contracts: [
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'getPoolLiquidityView',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'totalAssets',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'totalSupply',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'balanceOf',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'maxRequestDeposit',
        args: [depositReceiver],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'maxRequestRedeem',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'totalAssets',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'totalSupply',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'balanceOf',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'maxRequestDeposit',
        args: [depositReceiver],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'maxRequestRedeem',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.settlementToken,
        abi: ERC20_ABI,
        functionName: 'balanceOf',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.settlementToken,
        abi: ERC20_ABI,
        functionName: 'allowance',
        args: [readAccount, PERPS_ARBITRUM_SEPOLIA.seniorVault],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.settlementToken,
        abi: ERC20_ABI,
        functionName: 'allowance',
        args: [readAccount, PERPS_ARBITRUM_SEPOLIA.juniorVault],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'getRequestEpochWindow',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'getRequestEpochWindow',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'convertToAssets',
        args: [SHARE_PRICE_PROBE],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'convertToAssets',
        args: [SHARE_PRICE_PROBE],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        abi: PERPS_PUBLIC_LENS_ABI,
        functionName: 'getProtocolStatus',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
        abi: PERPS_CFD_ENGINE_ABI,
        functionName: 'sides',
        args: [0n],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
        abi: PERPS_CFD_ENGINE_ABI,
        functionName: 'sides',
        args: [1n],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
        abi: PERPS_CFD_ENGINE_ABI,
        functionName: 'riskParams',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        abi: PERPS_PUBLIC_LENS_ABI,
        functionName: 'getSeniorTranche',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        abi: PERPS_PUBLIC_LENS_ABI,
        functionName: 'getJuniorTranche',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        abi: PERPS_PUBLIC_LENS_ABI,
        functionName: 'getTrancheQueues',
        args: [true],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        abi: PERPS_PUBLIC_LENS_ABI,
        functionName: 'getTrancheQueues',
        args: [false],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'getPendingTrancheState',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'maxSeniorExposureAssets',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'maxSeniorShareBps',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'getSeniorDepositCapacity',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'reservedSeniorDepositAssets',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'areSeniorDepositReservationsWithinLimits',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'minTrancheDepositAssets',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'lastDepositTime',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'DEPOSIT_COOLDOWN',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'lastDepositTime',
        args: [readAccount],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'DEPOSIT_COOLDOWN',
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: PERPS_ARBITRUM_SEPOLIA.housePool,
        abi: PERPS_HOUSE_POOL_ABI,
        functionName: 'seniorRateBps',
      },
    ],
    query: {
      refetchInterval: 60_000,
      staleTime: 15_000,
    },
  })

  return useMemo(() => {
    const results = data as readonly ContractResult[] | undefined
    const poolView = decodePoolLiquidityView(readResult(results, 0))
    const directSeniorAssets = asBigInt(readResult(results, 1))
    const directSeniorSupply = asBigInt(readResult(results, 2))
    const seniorUserShares = asBigInt(readResult(results, 3))
    const seniorMaxRequestDeposit = asBigInt(readResult(results, 4))
    const seniorMaxRequestRedeem = asBigInt(readResult(results, 5))
    const directJuniorAssets = asBigInt(readResult(results, 6))
    const directJuniorSupply = asBigInt(readResult(results, 7))
    const juniorUserShares = asBigInt(readResult(results, 8))
    const juniorMaxRequestDeposit = asBigInt(readResult(results, 9))
    const juniorMaxRequestRedeem = asBigInt(readResult(results, 10))
    const walletAssets = asBigInt(readResult(results, 11))
    const seniorAllowance = asBigInt(readResult(results, 12))
    const juniorAllowance = asBigInt(readResult(results, 13))
    const seniorRequestWindow = readResult(results, 14)
    const juniorRequestWindow = readResult(results, 15)
    const seniorConvertedAssets = asBigInt(readResult(results, 16))
    const juniorConvertedAssets = asBigInt(readResult(results, 17))
    const protocolStatus = decodeProtocolStatusView(readResult(results, 18))
    const bullSide = readResult(results, 19)
    const bearSide = readResult(results, 20)
    const seniorTranche = decodeTrancheView(readResult(results, 22))
    const juniorTranche = decodeTrancheView(readResult(results, 23))
    const seniorQueue = decodeTrancheQueueView(readResult(results, 24))
    const juniorQueue = decodeTrancheQueueView(readResult(results, 25))
    const pendingTrancheState = decodePendingTrancheState(readResult(results, 26))
    const maxSeniorExposureAssets = asBigInt(readResult(results, 27))
    const maxSeniorShareBps = asBigInt(readResult(results, 28))
    const seniorDepositCapacityAssets = asBigInt(readResult(results, 29))
    const reservedSeniorDepositAssets = asBigInt(readResult(results, 30))
    const minTrancheDepositAssets = asBigInt(readResult(results, 32))
    const seniorLastDepositTime = asBigInt(readResult(results, 33))
    const seniorWithdrawalCooldown = asBigInt(readResult(results, 34))
    const juniorLastDepositTime = asBigInt(readResult(results, 35))
    const juniorWithdrawalCooldown = asBigInt(readResult(results, 36))
    const seniorRateBps = asBigInt(readResult(results, 37))
    const totalAssets = poolView?.totalAssets
    const freeAssets = poolView?.freeAssets
    const withdrawalReservedAssets = poolView?.withdrawalReservedAssets
    const pendingRecapitalizationAssets = poolView?.pendingRecapitalizationAssets
    const pendingTradingRevenueAssets = poolView?.pendingTradingRevenueAssets
    const seniorPrincipalAssets = poolView?.seniorPrincipalAssets
    const juniorPrincipalAssets = poolView?.juniorPrincipalAssets
    const seniorHighWaterMarkAssets = poolView?.seniorHighWaterMarkAssets
    const currentTerminalDeficitAssets = poolView?.currentTerminalDeficitAssets
    const markFresh = poolView?.markFresh
    const oracleFrozen = poolView?.oracleFrozen
    const degradedMode = poolView?.degradedMode
    const seniorAssets = seniorTranche?.totalAssets ?? directSeniorAssets
    const seniorSupply = seniorTranche?.totalShares ?? directSeniorSupply
    const juniorAssets = juniorTranche?.totalAssets ?? directJuniorAssets
    const juniorSupply = juniorTranche?.totalShares ?? directJuniorSupply
    const markPrice = protocolStatus?.lastMarkPrice
    const seniorCurrentEpoch = seniorQueue?.currentEpoch ?? inferredCurrentEpoch
    const juniorCurrentEpoch = juniorQueue?.currentEpoch ?? inferredCurrentEpoch
    const seniorNextRequestEpoch = seniorQueue?.nextRequestEpoch
      ?? asBigInt(tupleValue(seniorRequestWindow, 0, 'nextRequestEpoch'))
    const juniorNextRequestEpoch = juniorQueue?.nextRequestEpoch
      ?? asBigInt(tupleValue(juniorRequestWindow, 0, 'nextRequestEpoch'))
    const seniorNextRequestCutoffTime = seniorQueue?.nextRequestCutoffTime
      ?? asBigInt(tupleValue(seniorRequestWindow, 1, 'nextRequestCutoffTime'))
    const juniorNextRequestCutoffTime = juniorQueue?.nextRequestCutoffTime
      ?? asBigInt(tupleValue(juniorRequestWindow, 1, 'nextRequestCutoffTime'))
    const seniorPoolWithdrawCapAssets = pendingTrancheState?.maxSeniorWithdrawAssets
      ?? seniorTranche?.maxWithdrawAssets
    const juniorPoolWithdrawCapAssets = pendingTrancheState?.maxJuniorWithdrawAssets
      ?? juniorTranche?.maxWithdrawAssets
    const bullOpenInterest = asBigInt(tupleValue(bullSide, 1, 'openInterest'))
    const bearOpenInterest = asBigInt(tupleValue(bearSide, 1, 'openInterest'))
    const seniorImpaired = seniorPrincipalAssets !== undefined
      && seniorHighWaterMarkAssets !== undefined
      ? seniorPrincipalAssets < seniorHighWaterMarkAssets
      : undefined
    const seniorImpairmentGapAssets = seniorImpaired
      && seniorPrincipalAssets !== undefined
      && seniorHighWaterMarkAssets !== undefined
      ? seniorHighWaterMarkAssets - seniorPrincipalAssets
      : seniorImpaired === false
        ? 0n
        : undefined
    const hasLivePoolData = [
      totalAssets,
      freeAssets,
      withdrawalReservedAssets,
      pendingRecapitalizationAssets,
      pendingTradingRevenueAssets,
      seniorPrincipalAssets,
      juniorPrincipalAssets,
      seniorHighWaterMarkAssets,
      markFresh,
      oracleFrozen,
      degradedMode,
    ].every((value) => value !== undefined)
    const hasSeniorCoreData = seniorAssets !== undefined
      && seniorSupply !== undefined
      && seniorMaxRequestDeposit !== undefined
      && seniorMaxRequestRedeem !== undefined
    const hasJuniorCoreData = juniorAssets !== undefined
      && juniorSupply !== undefined
      && juniorMaxRequestDeposit !== undefined
      && juniorMaxRequestRedeem !== undefined
    const hasAnyLiveData = results?.some((result) => result.status === 'success') ?? false
    const hasCompleteLiveSnapshot = hasLivePoolData && hasSeniorCoreData && hasJuniorCoreData

    return {
      status: hasCompleteLiveSnapshot
        ? 'live'
        : isLoading
          ? 'syncing'
          : hasAnyLiveData
            ? 'partial'
            : 'unavailable',
      pool: {
        longOpenInterest: bullOpenInterest,
        shortOpenInterest: bearOpenInterest,
        totalAssets,
        freeAssets,
        withdrawalReservedAssets,
        pendingRecapitalizationAssets,
        pendingTradingRevenueAssets,
        seniorPrincipalAssets,
        juniorPrincipalAssets,
        pendingSeniorPrincipalAssets: pendingTrancheState?.seniorPrincipalAssets,
        pendingJuniorPrincipalAssets: pendingTrancheState?.juniorPrincipalAssets,
        seniorHighWaterMarkAssets,
        currentTerminalDeficitAssets,
        markFresh,
        oracleFrozen,
        degradedMode,
        seniorImpaired,
        seniorImpairmentGapAssets,
        seniorPoolWithdrawCapAssets,
        juniorPoolWithdrawCapAssets,
        maxSeniorExposureAssets,
        maxSeniorShareBps,
        seniorRateBps,
        seniorDepositCapacityAssets,
        reservedSeniorDepositAssets,
        minTrancheDepositAssets,
        markPrice,
      },
      walletAssets,
      hasLivePoolData,
      tranches: {
        senior: {
          totalAssets: seniorAssets,
          totalSupply: seniorSupply,
          effectiveTotalSupply: seniorTranche?.effectiveTotalShares,
          pendingMaintenanceFeeShares: seniorTranche?.pendingMaintenanceFeeShares,
          maintenanceFeeAprBps: seniorTranche?.maintenanceFeeAprBps,
          maintenanceFeeRecipient: seniorTranche?.maintenanceFeeRecipient,
          userShares: seniorUserShares,
          maxRequestDeposit: seniorMaxRequestDeposit,
          maxRequestRedeem: seniorMaxRequestRedeem,
          withdrawalCooldownEndsAt: seniorLastDepositTime !== undefined
            && seniorLastDepositTime > 0n
            && seniorWithdrawalCooldown !== undefined
            && seniorWithdrawalCooldown > 0n
            ? seniorLastDepositTime + seniorWithdrawalCooldown
            : undefined,
          allowance: seniorAllowance,
          currentEpoch: seniorCurrentEpoch,
          nextRequestEpoch: seniorNextRequestEpoch,
          nextRequestCutoffTime: seniorNextRequestCutoffTime,
          depositBacklog: seniorQueue?.depositBacklog,
          redeemBacklog: seniorQueue?.redeemBacklog,
          settlementLive: seniorQueue?.settlementLive,
          poolPaused: seniorQueue?.poolPaused,
          lpEpochSettlementPaused: seniorQueue?.lpEpochSettlementPaused
            ?? protocolStatus?.lpEpochSettlementPaused,
          frozenLpFeeBps: seniorTranche?.frozenLpFeeBps,
          depositEnabled: seniorTranche?.depositEnabled,
          withdrawEnabled: seniorTranche?.withdrawEnabled,
          poolWithdrawCapAssets: seniorPoolWithdrawCapAssets,
          sharePrice: calculateLensSharePrice(seniorTranche?.sharePrice)
            ?? calculateConvertedSharePrice(seniorConvertedAssets)
            ?? calculateSharePrice(seniorAssets, seniorSupply),
          hasCoreData: hasSeniorCoreData,
          hasDepositData: seniorAllowance !== undefined,
          hasUserData: seniorUserShares !== undefined && seniorMaxRequestRedeem !== undefined,
        },
        junior: {
          totalAssets: juniorAssets,
          totalSupply: juniorSupply,
          effectiveTotalSupply: juniorTranche?.effectiveTotalShares,
          pendingMaintenanceFeeShares: juniorTranche?.pendingMaintenanceFeeShares,
          maintenanceFeeAprBps: juniorTranche?.maintenanceFeeAprBps,
          maintenanceFeeRecipient: juniorTranche?.maintenanceFeeRecipient,
          userShares: juniorUserShares,
          maxRequestDeposit: juniorMaxRequestDeposit,
          maxRequestRedeem: juniorMaxRequestRedeem,
          withdrawalCooldownEndsAt: juniorLastDepositTime !== undefined
            && juniorLastDepositTime > 0n
            && juniorWithdrawalCooldown !== undefined
            && juniorWithdrawalCooldown > 0n
            ? juniorLastDepositTime + juniorWithdrawalCooldown
            : undefined,
          allowance: juniorAllowance,
          currentEpoch: juniorCurrentEpoch,
          nextRequestEpoch: juniorNextRequestEpoch,
          nextRequestCutoffTime: juniorNextRequestCutoffTime,
          depositBacklog: juniorQueue?.depositBacklog,
          redeemBacklog: juniorQueue?.redeemBacklog,
          settlementLive: juniorQueue?.settlementLive,
          poolPaused: juniorQueue?.poolPaused,
          lpEpochSettlementPaused: juniorQueue?.lpEpochSettlementPaused
            ?? protocolStatus?.lpEpochSettlementPaused,
          frozenLpFeeBps: juniorTranche?.frozenLpFeeBps,
          depositEnabled: juniorTranche?.depositEnabled,
          withdrawEnabled: juniorTranche?.withdrawEnabled,
          poolWithdrawCapAssets: juniorPoolWithdrawCapAssets,
          sharePrice: calculateLensSharePrice(juniorTranche?.sharePrice)
            ?? calculateConvertedSharePrice(juniorConvertedAssets)
            ?? calculateSharePrice(juniorAssets, juniorSupply),
          hasCoreData: hasJuniorCoreData,
          hasDepositData: juniorAllowance !== undefined,
          hasUserData: juniorUserShares !== undefined && juniorMaxRequestRedeem !== undefined,
        },
      },
      refresh: () => {
        void refetch()
      },
    }
  }, [data, inferredCurrentEpoch, isLoading, refetch])
}

const COMPACT_NUMBER_FORMATTER = new Intl.NumberFormat('en-US', {
  notation: 'compact',
  maximumFractionDigits: 3,
})
const FULL_ASSETS_FORMATTERS = new Map<number, Intl.NumberFormat>()
function getFullAssetsFormatter(maximumFractionDigits: number): Intl.NumberFormat {
  let formatter = FULL_ASSETS_FORMATTERS.get(maximumFractionDigits)
  if (!formatter) {
    formatter = new Intl.NumberFormat('en-US', {
      minimumFractionDigits: Math.min(2, maximumFractionDigits),
      maximumFractionDigits,
    })
    FULL_ASSETS_FORMATTERS.set(maximumFractionDigits, formatter)
  }
  return formatter
}
const FULL_SHARES_FORMATTER = new Intl.NumberFormat('en-US', {
  maximumFractionDigits: 4,
})
const POSITION_EXACT_FORMATTER = new Intl.NumberFormat('en-US', {
  maximumFractionDigits: 2,
})
const ESTIMATED_SHARES_FORMATTER = new Intl.NumberFormat('en-US', {
  maximumFractionDigits: 6,
})
const HISTORY_SHARE_PRICE_FORMATTER = new Intl.NumberFormat('en-US', {
  minimumFractionDigits: 4,
  maximumFractionDigits: 6,
})
const CHART_DATE_FORMATTER = new Intl.DateTimeFormat('en-US', {
  month: 'short',
  day: 'numeric',
})
const CHART_TIMESTAMP_FORMATTER = new Intl.DateTimeFormat('en-US', {
  month: 'short',
  day: 'numeric',
  hour: '2-digit',
  minute: '2-digit',
})
const ACTIVITY_DATE_FORMATTER = new Intl.DateTimeFormat('en-US', {
  month: 'short',
  day: 'numeric',
  year: 'numeric',
  hour: 'numeric',
  minute: '2-digit',
})
const REOPEN_TIME_FORMATTER = new Intl.DateTimeFormat('en-US', {
  weekday: 'long',
  month: 'short',
  day: 'numeric',
  hour: 'numeric',
  minute: '2-digit',
  timeZoneName: 'short',
})

function formatCompactAssets(amount: bigint | undefined): string {
  if (amount === undefined) return '--'
  const value = Number(formatUnits(amount, ASSETS_DECIMALS))
  return COMPACT_NUMBER_FORMATTER.format(value)
}

function formatFullAssets(amount: bigint | undefined, maximumFractionDigits = 2): string {
  if (amount === undefined) return '--'
  const value = Number(formatUnits(amount, ASSETS_DECIMALS))
  return getFullAssetsFormatter(maximumFractionDigits).format(value)
}

function formatCompactUsd(amount: bigint | undefined): ReactNode {
  const formatted = formatCompactAssets(amount)
  return formatted === '--' ? formatted : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatted} />
}

function formatFullUsd(amount: bigint | undefined, maximumFractionDigits = 2): ReactNode {
  const formatted = formatFullAssets(amount, maximumFractionDigits)
  return formatted === '--' ? formatted : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatted} />
}

function formatVaultLimit(amount: bigint | undefined): ReactNode {
  if (amount === undefined) return '--'
  if (amount >= 2n ** 255n) return 'No fixed limit'
  return formatFullUsd(amount)
}

function secondsUntilNextVaultEpoch(nowMs = Date.now()): number {
  const nowSeconds = Math.floor(nowMs / 1_000)
  const secondsIntoEpoch = nowSeconds % VAULT_EPOCH_DURATION_SECONDS
  return secondsIntoEpoch === 0
    ? VAULT_EPOCH_DURATION_SECONDS
    : VAULT_EPOCH_DURATION_SECONDS - secondsIntoEpoch
}

function formatEpochCountdown(totalSeconds: number): string {
  const minutes = Math.floor(totalSeconds / 60)
  const seconds = totalSeconds % 60
  return `${String(minutes).padStart(2, '0')}:${String(seconds).padStart(2, '0')}`
}

function useWithdrawalCooldownRemaining(endsAt: bigint | undefined): number {
  const stopAtSeconds = endsAt === undefined ? undefined : Number(endsAt)
  const nowSeconds = useLiveNowSeconds(1_000, endsAt !== undefined, stopAtSeconds)
  if (stopAtSeconds === undefined) return 0
  return Math.max(0, stopAtSeconds - nowSeconds)
}

function WithdrawalCooldownCountdown({ remainingSeconds }: { remainingSeconds: number }) {
  return (
    <time
      dateTime={`PT${String(remainingSeconds)}S`}
      aria-label={`${String(remainingSeconds)} seconds until withdrawals are available`}
      className="font-mono font-semibold tabular-nums text-brand-peach"
    >
      {formatEpochCountdown(remainingSeconds)}
    </time>
  )
}

function formatShares(amount: bigint | undefined): string {
  if (amount === undefined) return '--'
  const value = Number(formatUnits(amount, SHARE_DECIMALS))
  return FULL_SHARES_FORMATTER.format(value)
}

function formatCompactShares(amount: bigint | undefined): string {
  if (amount === undefined) return '--'
  const value = Number(formatUnits(amount, SHARE_DECIMALS))
  return COMPACT_NUMBER_FORMATTER.format(value)
}

function formatPositionValue(value: number | undefined): ReactNode {
  if (value === undefined) return '--'
  const exactAmount = POSITION_EXACT_FORMATTER.format(value)
  const compactAmount = COMPACT_NUMBER_FORMATTER.format(value)

  return (
    <span title={`${exactAmount} ${PERPS_SETTLEMENT_TOKEN_LABEL}`} aria-label={`${exactAmount} ${PERPS_SETTLEMENT_TOKEN_LABEL}`}>
      <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={compactAmount} />
    </span>
  )
}

function formatPositionShares(amount: bigint | undefined, token: string): ReactNode {
  if (amount === undefined) return '--'
  const exactAmount = formatShares(amount)
  return (
    <span title={`${exactAmount} ${token}`} aria-label={`${exactAmount} ${token}`}>
      <TokenAmount amount={formatCompactShares(amount)} token={token} />
    </span>
  )
}

function formatSharePrice(value: number | undefined): ReactNode {
  if (value === undefined) return '--'
  return <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={value.toFixed(4)} />
}

interface VaultChartPoint {
  timestamp: number
  blockNumber: string
  markFresh: boolean
  sharePrice: number
}

interface CompleteVaultPerformance {
  apy7d: number
  return7d: number
  periodStart: number
  periodEnd: number
  points: VaultChartPoint[]
}

function formatSignedPercent(value: number): string {
  const percent = value * 100
  const rounded = Math.abs(percent) < 0.005 ? 0 : percent
  const sign = rounded > 0 ? '+' : ''
  return `${sign}${rounded.toFixed(2)}%`
}

function formatHistorySharePrice(value: number): ReactNode {
  return <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={HISTORY_SHARE_PRICE_FORMATTER.format(value)} />
}

function performanceTone(value: number): 'default' | 'positive' | 'negative' {
  if (Math.abs(value) < 0.00005) return 'default'
  return value > 0 ? 'positive' : 'negative'
}

function performanceValueClassName(value: number): string {
  const tone = performanceTone(value)
  if (tone === 'positive') return 'text-positive'
  if (tone === 'negative') return 'text-brand-orange'
  return 'text-content-primary'
}

function normalizeHistoryPoints(points: VaultHistoryPoint[]): VaultChartPoint[] {
  const byTimestamp = new Map<number, VaultChartPoint>()

  points.forEach((point) => {
    let sharePrice: number
    try {
      sharePrice = Number(formatUnits(BigInt(point.sharePrice), 18))
    } catch {
      return
    }
    if (!Number.isFinite(point.timestamp) || !Number.isFinite(sharePrice) || sharePrice < 0) return
    byTimestamp.set(point.timestamp, {
      timestamp: point.timestamp,
      blockNumber: point.blockNumber,
      markFresh: point.markFresh,
      sharePrice,
    })
  })

  return [...byTimestamp.values()].sort((left, right) => left.timestamp - right.timestamp)
}

function historyMatchesConfiguredDeployment(history: VaultHistory): boolean {
  return history.deployment.chainId === PERPS_ARBITRUM_SEPOLIA_CHAIN_ID
    && history.deployment.housePool.toLowerCase() === PERPS_ARBITRUM_SEPOLIA.housePool.toLowerCase()
    && history.deployment.seniorVault.toLowerCase() === PERPS_ARBITRUM_SEPOLIA.seniorVault.toLowerCase()
    && history.deployment.juniorVault.toLowerCase() === PERPS_ARBITRUM_SEPOLIA.juniorVault.toLowerCase()
}

function getCompleteVaultPerformance(
  history: VaultHistory | undefined,
  trancheId: TrancheId
): CompleteVaultPerformance | undefined {
  if (history?.range !== '7d'
    || !history.coverage.complete
    || !historyMatchesConfiguredDeployment(history)
    || history.coverage.start === null
    || history.coverage.end === null) {
    return undefined
  }

  const tranche: VaultHistoryTranche = history[trancheId]
  if (tranche.apy7d === null || tranche.return7d === null) return undefined
  const points = normalizeHistoryPoints(tranche.points)
  if (points.length < 2 || points[0].sharePrice <= 0) return undefined

  return {
    apy7d: tranche.apy7d,
    return7d: tranche.return7d,
    periodStart: history.coverage.start,
    periodEnd: history.coverage.end,
    points,
  }
}

function parseAssets(value: string): bigint {
  try {
    return value.trim() ? parseUnits(value, ASSETS_DECIMALS) : 0n
  } catch {
    return 0n
  }
}

function getDepositMode(liveData: TrancheLiveData): string {
  if (liveData.poolPaused === true) return 'Safety pause active'
  if (liveData.depositEnabled === false) return 'Deposits paused'
  if (liveData.maxRequestDeposit === undefined) {
    return 'Deposit status unavailable'
  }
  if (liveData.maxRequestDeposit > 0n) {
    return 'Open for deposits'
  }
  return 'No deposit capacity right now'
}

interface DepositUnavailableStatus {
  reason: string
  availability: string
}

const HOUR_MILLISECONDS = 60 * 60 * 1_000
const NEW_YORK_MARKET_TIME = new Intl.DateTimeFormat('en-US', {
  timeZone: 'America/New_York',
  weekday: 'short',
  hour: '2-digit',
  minute: '2-digit',
  hourCycle: 'h23',
})

function newYorkMarketParts(timestamp: number): {
  weekday: string
  hour: number
  minute: number
} {
  const parts = Object.fromEntries(
    NEW_YORK_MARKET_TIME.formatToParts(new Date(timestamp)).map((part) => [part.type, part.value])
  )
  return {
    weekday: parts.weekday,
    hour: Number(parts.hour),
    minute: Number(parts.minute),
  }
}

function scheduledOracleReopenTime(now = Date.now()): number | undefined {
  const current = newYorkMarketParts(now)
  const inRecurringWeekendClosure = current.weekday === 'Sat'
    || (current.weekday === 'Fri' && current.hour >= 17)
    || (current.weekday === 'Sun' && current.hour < 17)

  if (!inRecurringWeekendClosure) return undefined

  const firstWholeHour = Math.floor(now / HOUR_MILLISECONDS) * HOUR_MILLISECONDS
  for (let offset = 1; offset <= 72; offset += 1) {
    const candidate = firstWholeHour + offset * HOUR_MILLISECONDS
    const parts = newYorkMarketParts(candidate)
    if (parts.weekday === 'Sun' && parts.hour === 17 && parts.minute === 0) {
      return candidate
    }
  }

  return undefined
}

function formatReopenTime(timestamp: number): string {
  return REOPEN_TIME_FORMATTER.format(new Date(timestamp))
}

function getDepositUnavailableStatus(
  tranche: TrancheDefinition,
  liveData: TrancheLiveData,
  pool: PoolSnapshot
): DepositUnavailableStatus {
  if (liveData.poolPaused === true) {
    return {
      reason: 'New deposits have been paused as a safety measure.',
      availability: 'There is no automatic reopening time. Deposits return when the safety pause is lifted.',
    }
  }

  if (pool.oracleFrozen === true) {
    const reopenTime = scheduledOracleReopenTime()
    return {
      reason: 'The live FX market is closed, so new vault shares cannot be priced safely.',
      availability: reopenTime === undefined
        ? 'After the market reopens and a fresh price is available.'
        : `After ${formatReopenTime(reopenTime)} and the first fresh live price is published.`,
    }
  }

  if ((pool.currentTerminalDeficitAssets ?? 0n) > 0n) {
    return {
      reason: 'The shared trading pool has an unresolved shortfall, so it cannot accept new deposits.',
      availability: 'After the shortfall is resolved and balances are verified. There is no fixed reopening time.',
    }
  }

  if (pool.degradedMode === true) {
    return {
      reason: 'Extra safety restrictions are active, which blocks new vault deposits.',
      availability: 'After normal operation resumes and balances are verified. There is no fixed reopening time.',
    }
  }

  if (pool.markFresh === false) {
    return {
      reason: 'The latest market price is too old to price a new vault deposit safely.',
      availability: 'After fresh market pricing is available. This is normally automatic, but no exact time is guaranteed.',
    }
  }

  if (pool.seniorImpaired === true) {
    return {
      reason: 'The Senior vault has unrecovered losses, so new deposits are paused.',
      availability: 'After the Senior vault recovers those losses and balances are verified. There is no fixed reopening time.',
    }
  }

  if (tranche.id === 'senior' && liveData.maxRequestDeposit === 0n) {
    return {
      reason: 'The Senior vault has reached its current deposit limit.',
      availability: 'When existing capacity is released, more Junior capital is added, or the deposit limit is raised.',
    }
  }

  if (tranche.id === 'junior' && liveData.maxRequestDeposit === 0n) {
    return {
      reason: 'The Junior vault is currently closed to new deposits due to the share-price entry floor or share supply limit.',
      availability: 'When Junior share price recovers above the entry floor or additional share capacity is available.',
    }
  }

  if (liveData.maxRequestDeposit === undefined || liveData.depositEnabled === undefined) {
    return {
      reason: 'The app cannot currently verify the vault\'s live deposit limit.',
      availability: 'After the live data connection recovers and the vault reports that deposits are open.',
    }
  }

  return {
    reason: 'The shared trading pool is not ready to accept new vault deposits.',
    availability: 'After its balances are verified and deposits reopen. There is no fixed reopening time.',
  }
}

interface WithdrawalUnavailableStatus {
  variant: 'info' | 'warning'
  title: string
  body: ReactNode
}

function getWithdrawalUnavailableStatus({
  tranche,
  liveData,
  withdrawalCooldownActive,
  withdrawalCooldownRemaining,
  depositRequests,
  redeemRequests,
  claimableDepositShares,
  directRedeemableDepositShares,
  claimableDepositCooldownRemaining,
}: {
  tranche: TrancheDefinition
  liveData: TrancheLiveData
  withdrawalCooldownActive: boolean
  withdrawalCooldownRemaining: number
  depositRequests: VaultDepositRequest[]
  redeemRequests: VaultRedeemRequest[]
  claimableDepositShares: bigint
  directRedeemableDepositShares: bigint
  claimableDepositCooldownRemaining: number
}): WithdrawalUnavailableStatus {
  if (withdrawalCooldownActive) {
    return {
      variant: 'warning',
      title: 'Withdrawal cooldown active',
      body: (
        <>
          You can request a withdrawal in{' '}
          <WithdrawalCooldownCountdown remainingSeconds={withdrawalCooldownRemaining} />.{' '}
          Claimed deposit shares preserve the timestamp from activation. Shares returned by a
          cancelled or refunded withdrawal restart the cooldown for your entire {tranche.name} position.
        </>
      ),
    }
  }

  if (liveData.userShares === 0n) {
    if (directRedeemableDepositShares > 0n) {
      return {
        variant: 'info',
        title: 'Your shares are ready in Pending activity',
        body: (
          <>
            Your wallet holds 0 {tranche.token}, while{' '}
            {formatPositionShares(directRedeemableDepositShares, tranche.token)} from a processed
            deposit is ready in Pending activity. Open Pending activity below to queue a direct
            withdrawal or move shares to your wallet.
          </>
        ),
      }
    }

    if (claimableDepositShares > 0n) {
      if (claimableDepositCooldownRemaining > 0) {
        return {
          variant: 'warning',
          title: 'Deposit shares in cooldown',
          body: (
            <>
              Your wallet holds 0 {tranche.token}, while{' '}
              {formatPositionShares(claimableDepositShares, tranche.token)} is waiting in Pending
              activity. You can queue a withdrawal in{' '}
              <WithdrawalCooldownCountdown remainingSeconds={claimableDepositCooldownRemaining} />.{' '}
              Moving shares to your wallet from Pending activity won’t restart the cooldown.
            </>
          ),
        }
      }

      if (liveData.withdrawEnabled === false) {
        return {
          variant: 'warning',
          title: 'Withdrawals are temporarily unavailable',
          body: 'New withdrawal requests are currently paused. Your settled shares remain in Pending activity.',
        }
      }

      return {
        variant: 'info',
        title: 'Your shares are in Pending activity',
        body: (
          <>
            Your wallet holds 0 {tranche.token}, while{' '}
            {formatPositionShares(claimableDepositShares, tranche.token)} is waiting in Pending
            activity. Open Pending activity below to move shares to your wallet or check withdrawal
            availability.
          </>
        ),
      }
    }

    if (depositRequests.some((request) => request.pendingAssets > 0n)) {
      return {
        variant: 'info',
        title: 'Deposit awaiting hourly processing',
        body: (
          <>
            Your wallet holds 0 {tranche.token} because your deposit has not been processed yet.
            You can review or cancel pending deposits before the hourly cutoff in Pending activity
            below.
          </>
        ),
      }
    }

    if (depositRequests.some((request) => request.refundableAssets > 0n)) {
      return {
        variant: 'info',
        title: 'No wallet shares to withdraw',
        body: (
          <>
            Your wallet holds 0 {tranche.token}. Open Pending activity below to return refundable{' '}
            {PERPS_SETTLEMENT_TOKEN_LABEL} from your deposit to your wallet.
          </>
        ),
      }
    }

    if (redeemRequests.some((request) => (
      request.pendingShares > 0n
      || request.refundableShares > 0n
      || request.claimableAssets > 0n
    ))) {
      return {
        variant: 'info',
        title: 'No shares left in your wallet',
        body: (
          <>
            Your wallet holds 0 {tranche.token}. Open Pending activity below to track your
            withdrawal or move ready {PERPS_SETTLEMENT_TOKEN_LABEL} to your wallet.
          </>
        ),
      }
    }

    if (liveData.withdrawEnabled === false) {
      return {
        variant: 'warning',
        title: 'Withdrawals are temporarily unavailable',
        body: 'New withdrawal requests are currently paused for this vault.',
      }
    }

    return {
      variant: 'info',
      title: 'No wallet shares to withdraw',
      body: (
        <>
          You don’t currently hold any {tranche.token} shares in your wallet. Deposit{' '}
          {PERPS_SETTLEMENT_TOKEN_LABEL} first to receive vault shares.
        </>
      ),
    }
  }

  if (liveData.withdrawEnabled === false) {
    return {
      variant: 'warning',
      title: 'Withdrawals are temporarily unavailable',
      body: 'New withdrawal requests are currently paused for this vault.',
    }
  }

  return {
    variant: 'warning',
    title: 'Withdrawals are temporarily unavailable',
    body: 'None of your shares are currently available to withdraw.',
  }
}

function formatAddress(address: Address): string {
  return `${address.slice(0, 6)}...${address.slice(-4)}`
}

function StatLabel({
  children,
  tooltip,
}: {
  children: string
  tooltip?: ReactNode
}) {
  return (
    <dt className="flex items-center gap-1.5 text-xs font-medium uppercase tracking-[0.14em] text-content-secondary">
      <span>{children}</span>
      {tooltip ? (
        <Tooltip title={children} content={tooltip} className="max-w-72 whitespace-normal">
          <span
            aria-label={`${children} details`}
            className={`${INFO_TOOLTIP_TRIGGER_CLASS_NAME} normal-case tracking-normal`}
            tabIndex={0}
          >
            i
          </span>
        </Tooltip>
      ) : null}
    </dt>
  )
}

function PoolStat({
  label,
  value,
  subvalue,
  tooltip,
  valueClassName = 'text-content-primary',
  stackedOnMobile = false,
  startsTabletRow = false,
}: {
  label: string
  value: ReactNode
  subvalue?: ReactNode
  tooltip?: ReactNode
  valueClassName?: string
  stackedOnMobile?: boolean
  startsTabletRow?: boolean
}) {
  const separatorClassName = stackedOnMobile
    ? startsTabletRow
      ? 'sm:border-l-0 sm:pl-0 lg:border-l lg:border-brand-border/25 lg:pl-4'
      : 'sm:border-l sm:border-brand-border/25 sm:pl-4 sm:first:border-l-0 sm:first:pl-0'
    : 'border-l border-brand-border/25 pl-4 first:border-l-0 first:pl-0 max-lg:odd:border-l-0 max-lg:odd:pl-0'

  return (
    <div className={`min-w-0 ${separatorClassName}`}>
      <StatLabel tooltip={tooltip}>{label}</StatLabel>
      <dd className={`mt-2 font-semibold ${stackedOnMobile ? 'text-2xl' : 'text-lg min-[25rem]:text-2xl'} ${valueClassName}`}>{value}</dd>
      {subvalue ? <dd className="mt-1 text-xs text-content-secondary">{subvalue}</dd> : null}
    </div>
  )
}

function VaultEpochCountdown({
  fixedRemainingSeconds,
}: {
  fixedRemainingSeconds?: number
} = {}) {
  const [liveRemainingSeconds, setLiveRemainingSeconds] = useState(() => (
    secondsUntilNextVaultEpoch()
  ))

  useEffect(() => {
    if (fixedRemainingSeconds !== undefined) return undefined

    const interval = window.setInterval(() => {
      setLiveRemainingSeconds(secondsUntilNextVaultEpoch())
    }, 1_000)

    return () => {
      window.clearInterval(interval)
    }
  }, [fixedRemainingSeconds])

  // Never publish the build machine's countdown as the current epoch.
  const hydrated = useHydrated()
  if (!hydrated && fixedRemainingSeconds === undefined) {
    return <span className="font-mono tabular-nums">--:--</span>
  }
  const remainingSeconds = fixedRemainingSeconds ?? liveRemainingSeconds

  return (
    <time
      dateTime={`PT${String(remainingSeconds)}S`}
      aria-label={`${String(remainingSeconds)} seconds until the next hourly processing time`}
      className="font-mono tabular-nums"
    >
      {formatEpochCountdown(remainingSeconds)}
    </time>
  )
}


function chartYDomain(points: VaultChartPoint[]): { min: number; max: number } {
  const prices = points.map((point) => point.sharePrice)
  const minimum = Math.min(...prices)
  const maximum = Math.max(...prices)
  if (minimum !== maximum) {
    const padding = (maximum - minimum) * 0.12
    return { min: Math.max(0, minimum - padding), max: maximum + padding }
  }

  const padding = Math.max(Math.abs(minimum) * 0.005, 0.000001)
  return { min: Math.max(0, minimum - padding), max: maximum + padding }
}

function chartReturnDomain(points: VaultChartPoint[], startingPrice: number): { min: number; max: number } {
  const returns = points.map((point) => point.sharePrice / startingPrice - 1)
  const minimum = Math.min(0, ...returns)
  const maximum = Math.max(0, ...returns)

  if (minimum === maximum) {
    return { min: -0.00005, max: 0.00005 }
  }

  return {
    min: minimum < 0 ? minimum * 1.12 : 0,
    max: maximum > 0 ? maximum * 1.12 : 0,
  }
}

function chartPointX(timestamp: number, start: number, end: number, left: number, width: number) {
  if (end <= start) return left
  return left + ((timestamp - start) / (end - start)) * width
}

function chartPointY(value: number, min: number, max: number, top: number, height: number) {
  if (max <= min) return top + height / 2
  return top + (1 - (value - min) / (max - min)) * height
}

const MINI_CHART_WIDTH = 600
const MINI_CHART_HEIGHT = 132
const MINI_CHART_PLOT = { left: 8, right: 60, top: 8, bottom: 26 } as const
const MINI_CHART_PLOT_WIDTH = MINI_CHART_WIDTH - MINI_CHART_PLOT.left - MINI_CHART_PLOT.right
const MINI_CHART_PLOT_HEIGHT = MINI_CHART_HEIGHT - MINI_CHART_PLOT.top - MINI_CHART_PLOT.bottom

const MiniPerformanceChart = memo(function MiniPerformanceChart({
  trancheName,
  performance,
}: {
  trancheName: string
  performance: CompleteVaultPerformance
}) {
  const [activeIndex, setActiveIndex] = useState<number | null>(null)
  const width = MINI_CHART_WIDTH
  const height = MINI_CHART_HEIGHT
  const plot = MINI_CHART_PLOT
  const plotWidth = MINI_CHART_PLOT_WIDTH
  const plotHeight = MINI_CHART_PLOT_HEIGHT
  const { domainStart, domain, coordinates, path, yTicks, xTicks } = useMemo(() => {
    const start = performance.periodEnd - SEVEN_DAYS_SECONDS
    const startPrice = performance.points[0].sharePrice
    const nextDomain = chartReturnDomain(performance.points, startPrice)
    const nextCoordinates = performance.points.map((point) => ({
      point,
      x: chartPointX(point.timestamp, start, performance.periodEnd, plot.left, plotWidth),
      y: chartPointY(point.sharePrice / startPrice - 1, nextDomain.min, nextDomain.max, plot.top, plotHeight),
    }))
    const nextPath = nextCoordinates.map(({ x, y }, index) => (
      `${index === 0 ? 'M' : 'L'} ${x.toFixed(2)} ${y.toFixed(2)}`
    )).join(' ')
    return {
      domainStart: start,
      domain: nextDomain,
      coordinates: nextCoordinates,
      path: nextPath,
      yTicks: [nextDomain.max, (nextDomain.min + nextDomain.max) / 2, nextDomain.min],
      xTicks: [start, start + SEVEN_DAYS_SECONDS / 2, performance.periodEnd],
    }
  }, [performance, plot.left, plot.top, plotHeight, plotWidth])
  const last = coordinates[coordinates.length - 1]
  const active = activeIndex === null ? undefined : coordinates[activeIndex]
  const activeTooltipPosition = active
    ? chartTooltipPosition(active.x, active.y, width, height)
    : undefined

  function selectNearestPoint(clientX: number, element: SVGSVGElement) {
    const bounds = element.getBoundingClientRect()
    const viewBoxX = bounds.width > 0
      ? ((clientX - bounds.left) / bounds.width) * width
      : clientX
    let nearestIndex = 0
    let nearestDistance = Number.POSITIVE_INFINITY
    coordinates.forEach(({ x }, index) => {
      const distance = Math.abs(x - viewBoxX)
      if (distance < nearestDistance) {
        nearestDistance = distance
        nearestIndex = index
      }
    })
    setActiveIndex(nearestIndex)
  }

  return (
    <div className="relative h-[8.25rem] overflow-hidden">
      <svg
        viewBox="0 0 600 132"
        className="h-[8.25rem] w-full"
        preserveAspectRatio="none"
        aria-label={`${trancheName} seven-day share price chart`}
        role="img"
        onPointerMove={(event) => {
          selectNearestPoint(event.clientX, event.currentTarget)
        }}
        onPointerLeave={() => {
          setActiveIndex(null)
        }}
      >
        <title>{trancheName} {PERPS_SETTLEMENT_TOKEN_LABEL} share price over the last seven days</title>
        {yTicks.map((tick) => {
          const y = chartPointY(tick, domain.min, domain.max, plot.top, plotHeight)
          return (
            <g key={tick}>
              <line
                x1={plot.left}
                y1={y}
                x2={width - plot.right}
                y2={y}
                stroke="rgba(255,171,150,0.12)"
                strokeWidth="1"
              />
              <text
                data-vault-chart-y-tick
                x={width - plot.right + 7}
                y={y + 3.5}
                fill="rgba(244,235,239,0.62)"
                fontSize="9.5"
                textAnchor="start"
              >
                {formatSignedPercent(tick)}
              </text>
            </g>
          )
        })}
        <line
          data-vault-chart-axis="y"
          x1={width - plot.right}
          y1={plot.top}
          x2={width - plot.right}
          y2={plot.top + plotHeight}
          stroke="rgba(255,171,150,0.32)"
          strokeWidth="1"
        />
        <line
          data-vault-chart-axis="x"
          x1={plot.left}
          y1={plot.top + plotHeight}
          x2={width - plot.right}
          y2={plot.top + plotHeight}
          stroke="rgba(255,171,150,0.32)"
          strokeWidth="1"
        />
        {xTicks.map((tick, index) => (
          <text
            key={tick}
            x={chartPointX(tick, domainStart, performance.periodEnd, plot.left, plotWidth)}
            y={height - 7}
            fill="rgba(244,235,239,0.62)"
            fontSize="9.5"
            textAnchor={index === 0 ? 'start' : index === xTicks.length - 1 ? 'end' : 'middle'}
          >
            {CHART_DATE_FORMATTER.format(new Date(tick * 1_000))}
          </text>
        ))}
        <path
          data-vault-performance-series
          d={path}
          fill="none"
          stroke={VAULT_PERFORMANCE_CHART_COLOR}
          strokeLinecap="round"
          strokeLinejoin="round"
          strokeWidth="2.5"
          vectorEffect="non-scaling-stroke"
        />
        <circle cx={last.x} cy={last.y} r="3" fill={VAULT_PERFORMANCE_CHART_COLOR} />
        {active ? (
          <g aria-hidden="true">
            <line
              x1={active.x}
              y1={plot.top}
              x2={active.x}
              y2={plot.top + plotHeight}
              stroke={VAULT_PERFORMANCE_CHART_COLOR}
              strokeDasharray="3 4"
              strokeOpacity="0.65"
            />
            <circle
              cx={active.x}
              cy={active.y}
              r="4"
              fill={VAULT_PERFORMANCE_CHART_COLOR}
              stroke="#2A0613"
              strokeWidth="2"
            />
          </g>
        ) : null}
      </svg>
      {active && activeTooltipPosition ? (
        <div
          data-vault-chart-tooltip
          data-placement={activeTooltipPosition.placement}
          className="pointer-events-none absolute z-10 min-w-36 max-w-[calc(100%-1rem)] border border-brand-border/40 bg-app-bg px-2.5 py-2 shadow-xl"
          style={{
            left: activeTooltipPosition.left,
            top: activeTooltipPosition.top,
            transform: activeTooltipPosition.transform,
          }}
          role="status"
          aria-live="polite"
        >
          <p className="text-[9px] font-semibold uppercase tracking-[0.1em] text-content-secondary">
            {formatChartTimestamp(active.point.timestamp)}
          </p>
          <p className="mt-1 text-xs font-semibold text-content-primary">
            {formatHistorySharePrice(active.point.sharePrice)}
          </p>
        </div>
      ) : null}
    </div>
  )
})

function TrancheCard({
  tranche,
  liveData,
  performance,
  historyLoading,
}: {
  tranche: TrancheDefinition
  liveData: TrancheLiveData
  performance?: CompleteVaultPerformance
  historyLoading: boolean
}) {
  const showPerformance = performance !== undefined || historyLoading
  return (
    <Link
      to={`/vaults/${tranche.id}`}
      aria-label={`View ${tranche.name}`}
      className="group block h-full border border-brand-border/30 bg-surface-panel transition-colors hover:border-brand-peach/70 focus-visible:border-brand-peach focus-visible:outline-none"
    >
      <article className="flex h-full flex-col">
        <div className="flex items-start gap-4 border-b border-brand-border/25 panel-padding">
          <div className="flex min-w-0 items-start gap-3">
            <TrancheMark tranche={tranche} size="md" />
            <div className="min-w-0">
              <p className="text-xs font-semibold uppercase tracking-[0.16em] text-content-secondary">
                {tranche.eyebrow}
              </p>
              <h2 className="mt-1 text-2xl font-semibold text-content-primary">{tranche.name}</h2>
            </div>
          </div>
        </div>

        <div className="flex-1 space-y-5 panel-padding">
          <p className="min-h-12 text-sm leading-6 text-content-secondary">
            {tranche.shortDescription}
          </p>

          <dl className={`grid gap-x-3 gap-y-2 ${showPerformance
            ? 'grid-cols-3 max-sm:[&_dd]:min-h-11 max-sm:[&_dd>span]:flex-col'
            : 'grid-cols-2'}`}>
            <div className="row-span-2 grid grid-rows-subgrid">
              <dt
                className="text-xs font-medium uppercase tracking-[0.14em] text-content-secondary"
                title="The current total value of this vault, including gains and losses."
              >
                Vault value
              </dt>
              <dd className="text-base font-semibold text-content-primary sm:text-xl">
                {formatCompactUsd(liveData.totalAssets)}
              </dd>
            </div>
            {showPerformance ? (
              <div className="row-span-2 grid grid-rows-subgrid">
                <dt
                  className="text-xs font-medium uppercase tracking-[0.14em] text-content-secondary"
                  title="Annualized return calculated from the last seven days of vault share-price history."
                >
                  7d APY
                </dt>
                <dd className={`text-base font-semibold sm:text-xl ${performance ? performanceValueClassName(performance.apy7d) : 'text-content-secondary'}`}>
                  {performance ? formatSignedPercent(performance.apy7d) : '--'}
                </dd>
              </div>
            ) : null}
            <div className="row-span-2 grid grid-rows-subgrid">
              <dt
                className="text-xs font-medium uppercase tracking-[0.14em] text-content-secondary"
                title="The current value of one vault share."
              >
                Share price
              </dt>
              <dd className="text-base font-semibold text-content-primary sm:text-xl">
                {formatSharePrice(liveData.sharePrice)}
              </dd>
            </div>
          </dl>

          {showPerformance ? (
            <div className="border-y border-brand-border/20 py-2">
              {performance ? (
                <>
                  <MiniPerformanceChart trancheName={tranche.name} performance={performance} />
                  <span className="sr-only">
                    {tranche.name} seven-day share price changed {formatSignedPercent(performance.return7d)},
                    with a realized APY of {formatSignedPercent(performance.apy7d)}.
                  </span>
                </>
              ) : (
                <div aria-hidden="true" className="h-[8.25rem] bg-brand-border/5" />
              )}
            </div>
          ) : null}

          <dl className="grid grid-cols-[6.5rem_minmax(0,1fr)] gap-x-4 gap-y-3">
            {tranche.featureItems.map((item) => (
              <div key={item.label} className="contents">
                <dt className="pt-0.5 text-[10px] font-semibold uppercase tracking-[0.14em] text-content-secondary">
                  {item.label}
                </dt>
                <dd className="text-sm leading-5 text-content-secondary">{item.text}</dd>
              </div>
            ))}
            <div className="contents">
              <dt className="pt-0.5 text-[10px] font-semibold uppercase tracking-[0.14em] text-content-secondary">
                Fee
              </dt>
              <dd className="text-sm leading-5 text-content-secondary">
                {tranche.id === 'senior'
                  ? 'Zero fees'
                  : liveData.maintenanceFeeAprBps === undefined
                    ? '--'
                    : `${(Number(liveData.maintenanceFeeAprBps) / 100).toFixed(2)}% annual maintenance fee, paid by issuing new shares`}
              </dd>
            </div>
          </dl>
        </div>

        <div className="flex items-center justify-between border-t border-brand-border/25 panel-padding-x py-4 text-sm font-semibold text-content-primary transition-colors group-hover:text-brand-peach group-focus-visible:text-brand-peach">
          <span className="button-underline-label">
            View {tranche.name}
          </span>
          <span className="material-symbols-outlined">
            arrow_forward
          </span>
        </div>
      </article>
    </Link>
  )
}

const VAULT_ACTIVITY_PAGE_SIZE = 5

function AddressAvatar({ address }: { address: Address }) {
  const seed = Number.parseInt(address.slice(2, 8), 16)
  const colors = ['#FFAB96', '#FF5738', '#29F29A', '#FFE07D']
  const firstColor = colors[seed % colors.length]
  const secondColor = colors[Math.floor(seed / colors.length) % colors.length]

  return (
    <span
      aria-hidden="true"
      className="inline-block size-7 shrink-0 rounded-full border border-brand-border/40"
      style={{
        background: `conic-gradient(${firstColor} 0 25%, ${secondColor} 0 50%, ${firstColor} 0 75%, ${secondColor} 0)`,
      }}
    />
  )
}

function DistributionRing({
  percentage,
  large = false,
  tone = 'default',
  children,
}: {
  percentage: number
  large?: boolean
  tone?: 'default' | 'warning' | 'danger'
  children?: ReactNode
}) {
  const boundedPercentage = Math.max(0, Math.min(100, percentage))
  const color = tone === 'danger' ? '#FF572D' : tone === 'warning' ? '#F7D977' : '#FFAB96'
  return (
    <span
      aria-hidden="true"
      className={`inline-flex shrink-0 items-center justify-center rounded-full ${large ? 'size-28' : 'size-7'}`}
      style={{
        background: `conic-gradient(${color} ${String(boundedPercentage)}%, rgba(255, 171, 150, 0.16) 0)`,
      }}
    >
      <span className={`inline-flex items-center justify-center rounded-full bg-surface-panel ${large ? 'size-20' : 'size-4'}`}>
        {children}
      </span>
    </span>
  )
}

function ActivityPager({
  currentPage,
  pageCount,
  label,
  onPageChange,
}: {
  currentPage: number
  pageCount: number
  label: string
  onPageChange: (page: number) => void
}) {
  if (pageCount <= 1) return null
  return (
    <nav className="flex items-center justify-center gap-3 border-t border-brand-border/20 px-4 py-3" aria-label={label}>
      <button
        type="button"
        className="inline-flex size-9 items-center justify-center border border-brand-border/35 text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-35"
        disabled={currentPage === 0}
        aria-label="Previous page"
        onClick={() => { onPageChange(currentPage - 1) }}
      >
        <span className="material-symbols-outlined text-lg">arrow_back</span>
      </button>
      <span className="min-w-20 text-center text-xs text-content-secondary">
        {currentPage + 1} of {pageCount}
      </span>
      <button
        type="button"
        className="inline-flex size-9 items-center justify-center border border-brand-border/35 text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-35"
        disabled={currentPage >= pageCount - 1}
        aria-label="Next page"
        onClick={() => { onPageChange(currentPage + 1) }}
      >
        <span className="material-symbols-outlined text-lg">arrow_forward</span>
      </button>
    </nav>
  )
}

function formatActivityDate(timestamp: string): string {
  const date = new Date(timestamp)
  if (Number.isNaN(date.getTime())) return '--'
  return ACTIVITY_DATE_FORMATTER.format(date)
}

function activityAmount(activity: VaultOverviewActivityItem): ReactNode {
  if (activity.amountAssets !== undefined) {
    const amount = formatFullAssets(activity.amountAssets, 2)
    return (
      <span
        title={activity.amountIsEstimate ? `Current ${PERPS_SETTLEMENT_TOKEN_LABEL} estimate; the final value is set when this withdrawal is processed.` : undefined}
        className="inline-flex items-baseline gap-1"
      >
        {activity.amountIsEstimate ? <span aria-hidden="true">≈</span> : null}
        <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={amount} />
      </span>
    )
  }
  if (activity.shares !== undefined) {
    return <TokenAmount amount={formatShares(activity.shares)} token={activity.tranche === 'senior' ? 'psLP' : 'pjLP'} />
  }
  return '--'
}

function ActivityTypeLabel({ activity }: { activity: VaultOverviewActivityItem }) {
  const isDeposit = activity.kind === 'deposit'
  return (
    <span className="inline-flex items-center gap-2 font-medium text-content-primary">
      <span className={`material-symbols-outlined text-lg ${isDeposit ? 'text-positive' : 'text-brand-orange'}`}>
        {isDeposit ? 'south_west' : 'north_east'}
      </span>
      {isDeposit ? 'Deposit submitted' : 'Withdrawal submitted'}
    </span>
  )
}

function VaultActivitySection({
  assetHistory,
  assetHistoryLoading,
  assetHistoryError,
  holders,
  activity,
  tranche,
  scrollMarginTop,
  isLoading,
  isError,
  isStale,
}: {
  assetHistory?: VaultHistory
  assetHistoryLoading?: boolean
  assetHistoryError?: boolean
  holders: VaultHolderDistribution[]
  activity: VaultOverviewActivityItem[]
  tranche: VaultActivityTranche
  scrollMarginTop?: number
  isLoading: boolean
  isError: boolean
  isStale?: boolean
}) {
  const [holderPage, setHolderPage] = useState(0)
  const [activityPage, setActivityPage] = useState(0)
  const trancheName = tranche === 'senior' ? 'Senior' : 'Junior'
  const scopedHolders = useMemo(() => {
    const attributedHolders = holders.flatMap((holder) => {
      const currentNavAssets = tranche === 'senior'
        ? holder.seniorNavAssets
        : holder.juniorNavAssets
      const attributedPercentage = tranche === 'senior'
        ? holder.seniorShareOfAttributedValue
        : holder.juniorShareOfAttributedValue
      return currentNavAssets > 0n ? [{ ...holder, currentNavAssets, attributedPercentage }] : []
    })
    const attributedNavAssets = attributedHolders.reduce(
      (total, holder) => total + holder.currentNavAssets,
      0n,
    )

    return attributedHolders.map((holder) => ({
      ...holder,
      shareOfVaultNav: holder.attributedPercentage ?? (
        attributedNavAssets > 0n
          ? Number(holder.currentNavAssets * 1_000_000n / attributedNavAssets) / 10_000
          : 0
      ),
    })).sort((left, right) => (
      left.currentNavAssets > right.currentNavAssets
        ? -1
        : left.currentNavAssets < right.currentNavAssets ? 1 : 0
    ))
  }, [holders, tranche])
  const scopedActivity = useMemo(() => (
    activity.filter((item) => item.tranche === tranche)
  ), [activity, tranche])
  const holderPageCount = Math.max(1, Math.ceil(scopedHolders.length / VAULT_ACTIVITY_PAGE_SIZE))
  const safeHolderPage = Math.min(holderPage, holderPageCount - 1)
  const pagedHolders = scopedHolders.slice(
    safeHolderPage * VAULT_ACTIVITY_PAGE_SIZE,
    (safeHolderPage + 1) * VAULT_ACTIVITY_PAGE_SIZE,
  )
  const activityPageCount = Math.max(1, Math.ceil(scopedActivity.length / VAULT_ACTIVITY_PAGE_SIZE))
  const safeActivityPage = Math.min(activityPage, activityPageCount - 1)
  const pagedActivity = scopedActivity.slice(
    safeActivityPage * VAULT_ACTIVITY_PAGE_SIZE,
    (safeActivityPage + 1) * VAULT_ACTIVITY_PAGE_SIZE,
  )

  return (
    <section
      id="activity"
      data-vault-detail-section="activity"
      aria-labelledby="vault-activity-heading"
      style={{ scrollMarginTop }}
    >
      <div className="mb-4">
        <p className="text-xs font-semibold uppercase tracking-[0.18em] text-content-secondary">
          Vault activity
        </p>
        <h2 id="vault-activity-heading" className="mt-1 text-2xl font-semibold text-content-primary">
          Holders and recent activity
        </h2>
      </div>

      <div className="space-y-6">
        <VaultAssetChart
          tranche={tranche}
          history={assetHistory && historyMatchesConfiguredDeployment(assetHistory) ? assetHistory : undefined}
          isLoading={assetHistoryLoading}
          isError={assetHistoryError}
        />
        {isStale ? (
          <p className="border border-brand-orange/40 bg-brand-orange/10 px-4 py-3 text-sm text-content-secondary">
            Vault activity is temporarily stale. The last confirmed holder and request data remains visible while the backend catches up.
          </p>
        ) : null}
        <div className="border border-brand-border/30 bg-surface-panel">
          <div className="flex flex-col gap-2 border-b border-brand-border/25 panel-padding sm:flex-row sm:items-start sm:justify-between">
            <div>
              <h3 className="text-lg font-semibold text-content-primary">Holder distribution</h3>
              <p className="mt-1 max-w-2xl text-sm leading-5 text-content-secondary">
                Share of the {trancheName} Vault represented by shares held in each wallet or
                attributed to its deposit and withdrawal requests. Pending and refundable redeem
                shares remain attributed until they become an asset claim; deposits awaiting
                settlement and refundable deposit assets are not included.
              </p>
            </div>
            <span className="text-xs text-content-secondary">Largest wallet positions</span>
          </div>

          {isLoading && scopedHolders.length === 0 ? (
            <div className="flex min-h-36 items-center justify-center"><Spinner /></div>
          ) : scopedHolders.length === 0 ? (
            <p className="panel-padding text-sm text-content-secondary">
              {isError ? 'Holder data is temporarily unavailable.' : 'No attributed vault share positions are available yet.'}
            </p>
          ) : (
            <>
              <div className="hidden overflow-x-auto md:block">
                <table className="w-full min-w-[44rem] border-collapse text-left">
                  <caption className="sr-only">Vault holder distribution</caption>
                  <thead className="text-xs uppercase tracking-[0.12em] text-content-secondary">
                    <tr>
                      <th scope="col" className="panel-padding-x py-3 font-medium">Holder</th>
                      <th scope="col" className="panel-padding-x py-3 font-medium">Current value</th>
                      <th scope="col" className="panel-padding-x py-3 font-medium">% of attributed value</th>
                    </tr>
                  </thead>
                  <tbody>
                    {pagedHolders.map((holder) => (
                      <tr key={holder.address} className="border-t border-brand-border/20">
                        <td className="panel-padding-x py-4">
                          <a
                            href={getInsightsWalletUrl(holder.address, 'lp')}
                            target="_blank"
                            rel="noopener"
                            className="group inline-flex items-center gap-3 text-sm font-medium text-content-primary transition-colors hover:text-brand-peach"
                          >
                            <AddressAvatar address={holder.address} />
                            <span className="button-underline-label">{formatAddress(holder.address)}</span>
                          </a>
                        </td>
                        <td className="panel-padding-x py-4 text-sm font-semibold text-content-primary">
                          <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatFullAssets(holder.currentNavAssets, 2)} />
                        </td>
                        <td className="panel-padding-x py-4">
                          <span className="inline-flex items-center gap-3 text-sm font-semibold text-content-primary">
                            <DistributionRing percentage={holder.shareOfVaultNav} />
                            {holder.shareOfVaultNav.toFixed(2)}%
                          </span>
                        </td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>

              <ul className="divide-y divide-brand-border/20 md:hidden">
                {pagedHolders.map((holder) => (
                  <li key={holder.address} className="space-y-4 panel-padding">
                    <a
                      href={getInsightsWalletUrl(holder.address, 'lp')}
                      target="_blank"
                      rel="noopener"
                      className="group inline-flex items-center gap-3 text-sm font-medium text-content-primary transition-colors hover:text-brand-peach"
                    >
                      <AddressAvatar address={holder.address} />
                      <span className="button-underline-label">{formatAddress(holder.address)}</span>
                    </a>
                    <div className="flex items-end justify-between gap-4">
                      <div>
                        <p className="text-[10px] uppercase tracking-[0.12em] text-content-secondary">Current value</p>
                        <p className="mt-1 font-semibold text-content-primary"><TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatFullAssets(holder.currentNavAssets, 2)} /></p>
                      </div>
                      <span className="inline-flex items-center gap-2 text-sm font-semibold text-content-primary">
                        <DistributionRing percentage={holder.shareOfVaultNav} />
                        {holder.shareOfVaultNav.toFixed(2)}%
                      </span>
                    </div>
                  </li>
                ))}
              </ul>
              <ActivityPager
                currentPage={safeHolderPage}
                pageCount={holderPageCount}
                label="Holder distribution pages"
                onPageChange={setHolderPage}
              />
            </>
          )}
        </div>

        <div className="border border-brand-border/30 bg-surface-panel">
          <div className="flex flex-col gap-4 border-b border-brand-border/25 panel-padding sm:flex-row sm:items-center sm:justify-between">
            <div>
              <h3 className="text-lg font-semibold text-content-primary">Recent deposits and withdrawals</h3>
              <p className="mt-1 text-sm text-content-secondary">The latest activity submitted to the {trancheName} Vault.</p>
            </div>
            <span className="inline-flex items-center gap-2 text-xs text-content-secondary">
              <span className="material-symbols-outlined text-base">calendar_today</span>
              Latest submissions
            </span>
          </div>

          {isLoading && scopedActivity.length === 0 ? (
            <div className="flex min-h-36 items-center justify-center"><Spinner /></div>
          ) : pagedActivity.length === 0 ? (
            <p className="panel-padding text-sm text-content-secondary">
              {isError ? 'Recent activity is temporarily unavailable.' : `No ${trancheName} Vault activity found yet.`}
            </p>
          ) : (
            <>
              <div className="hidden overflow-x-auto lg:block">
                <table className="w-full min-w-[62rem] border-collapse text-left">
                  <caption className="sr-only">Recent vault activity</caption>
                  <thead className="text-xs uppercase tracking-[0.12em] text-content-secondary">
                    <tr>
                      <th scope="col" className="panel-padding-x py-3 font-medium">Date</th>
                      <th scope="col" className="panel-padding-x py-3 font-medium">Type</th>
                      <th scope="col" className="panel-padding-x py-3 font-medium">Amount</th>
                      <th scope="col" className="panel-padding-x py-3 font-medium">User</th>
                      <th scope="col" className="panel-padding-x py-3 font-medium">Transaction</th>
                    </tr>
                  </thead>
                  <tbody>
                    {pagedActivity.map((item) => (
                      <tr key={item.id} className="border-t border-brand-border/20 text-sm">
                        <td className="whitespace-nowrap panel-padding-x py-4 text-content-secondary">{formatActivityDate(item.timestamp)}</td>
                        <td className="whitespace-nowrap panel-padding-x py-4"><ActivityTypeLabel activity={item} /></td>
                        <td className="whitespace-nowrap panel-padding-x py-4 font-semibold text-content-primary">{activityAmount(item)}</td>
                        <td className="panel-padding-x py-4">
                          <a
                            href={getInsightsWalletUrl(item.account, 'lp')}
                            target="_blank"
                            rel="noopener"
                            className="group inline-flex items-center gap-2 text-content-primary transition-colors hover:text-brand-peach"
                          >
                            <AddressAvatar address={item.account} />
                            <span className="button-underline-label">{formatAddress(item.account)}</span>
                          </a>
                        </td>
                        <td className="panel-padding-x py-4 whitespace-nowrap">
                          <TransactionHashLink
                            hash={item.transactionHash}
                            href={getInsightsTxUrl(item.transactionHash)}
                            size="sm"
                            tone="secondary"
                          />
                        </td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>

              <ul className="divide-y divide-brand-border/20 lg:hidden">
                {pagedActivity.map((item) => (
                  <li key={item.id} className="space-y-4 panel-padding">
                    <div className="flex items-start justify-between gap-4">
                      <ActivityTypeLabel activity={item} />
                    </div>
                    <div className="flex items-baseline justify-between gap-4">
                      <span className="text-xs text-content-secondary">Amount</span>
                      <span className="font-semibold text-content-primary">{activityAmount(item)}</span>
                    </div>
                    <div className="flex items-center justify-between gap-4 border-t border-brand-border/20 pt-3 text-xs">
                      <span className="text-content-secondary">{formatActivityDate(item.timestamp)}</span>
                      <TransactionHashLink
                        hash={item.transactionHash}
                        href={getInsightsTxUrl(item.transactionHash)}
                        size="xs"
                        tone="secondary"
                      />
                    </div>
                  </li>
                ))}
              </ul>
              <ActivityPager
                currentPage={safeActivityPage}
                pageCount={activityPageCount}
            label="Recent activity pages"
                onPageChange={setActivityPage}
              />
            </>
          )}
        </div>
      </div>
    </section>
  )
}

export function VaultsOverview({
  snapshot,
  history,
  historyLoading = false,
  epochCountdownSeconds,
}: {
  snapshot: VaultsSnapshot
  history?: VaultHistory
  historyLoading?: boolean
  epochCountdownSeconds?: number
}) {
  const pool = snapshot.pool
  const seniorPerformance = useMemo(
    () => getCompleteVaultPerformance(history, 'senior'),
    [history],
  )
  const juniorPerformance = useMemo(
    () => getCompleteVaultPerformance(history, 'junior'),
    [history],
  )
  const poolCapital = calculatePerpsPoolCapital({
    juniorPrincipalAssets: pool.juniorPrincipalAssets,
    seniorPrincipalAssets: pool.seniorPrincipalAssets,
    seniorHighWaterMarkAssets: pool.seniorHighWaterMarkAssets,
  })
  const freeLiquidityRatio = pool.totalAssets !== undefined
    && pool.totalAssets > 0n
    && pool.freeAssets !== undefined
    ? (Number(pool.freeAssets) / Number(pool.totalAssets)) * 100
    : undefined
  return (
    <div className="page-stack">
      <section className="border border-brand-border/30 bg-surface-panel">
        <div className="flex flex-col gap-6 border-b border-brand-border/25 panel-padding lg:flex-row lg:items-end lg:justify-between">
          <div className="max-w-3xl">
            <p className="text-xs font-semibold uppercase tracking-[0.2em] text-brand-peach">
              Plether vaults
            </p>
            <h1 className="mt-3 text-3xl font-semibold tracking-tight text-content-primary sm:text-4xl">
              Provide liquidity that keeps the market running.
            </h1>
            <p className="mt-3 max-w-2xl text-base leading-7 text-content-secondary">
              Deposit {PERPS_SETTLEMENT_TOKEN_LABEL} into the Senior or Junior Vault. Both supply the same trading pool, but
              they take different positions when profits, losses, and withdrawal funds are shared.
            </p>
          </div>

          <a
            href="https://docs.plether.com/get-started/liquidity-provider-quickstart"
            target="_blank"
            rel="noopener"
            className="group inline-flex self-start items-center gap-2 border border-brand-border/40 px-4 py-2 text-sm font-semibold text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach"
          >
            <span className="button-underline-label">
              Learn how the vaults work
            </span>
            <span className="material-symbols-outlined text-lg">open_in_new</span>
          </a>
        </div>

        <dl className="grid grid-cols-1 gap-x-4 gap-y-6 panel-padding sm:grid-cols-2 lg:grid-cols-4">
          <PoolStat
            label="Total pool funds"
            value={formatCompactUsd(pool.totalAssets)}
            tooltip={`The total ${PERPS_SETTLEMENT_TOKEN_LABEL} currently held by the shared trading pool.`}
            stackedOnMobile
          />
          <PoolStat
            label="Reserved funds"
            value={formatCompactUsd(pool.withdrawalReservedAssets)}
            subvalue="Set aside for trader payouts"
            tooltip={`${PERPS_SETTLEMENT_TOKEN_LABEL} reserved for trader withdrawals and other protected payments.`}
            stackedOnMobile
          />
          <PoolStat
            label="Available liquidity"
            value={formatCompactUsd(pool.freeAssets)}
            subvalue={freeLiquidityRatio === undefined ? 'Live value unavailable' : `${freeLiquidityRatio.toFixed(1)}% of pool funds`}
            tooltip={`${PERPS_SETTLEMENT_TOKEN_LABEL} available after amounts reserved for trader withdrawals and other protected payments.`}
            stackedOnMobile
            startsTabletRow
          />
          <PoolStat
            label="Next processing time in"
            value={<VaultEpochCountdown fixedRemainingSeconds={epochCountdownSeconds} />}
            subvalue="Deposits and withdrawals submitted during the final five minutes are processed the following hour."
            tooltip="Deposits and withdrawals are processed on the hour. Submit at least five minutes beforehand to join that processing time."
            stackedOnMobile
          />
        </dl>
      </section>

      {snapshot.tranches.senior.lpEpochSettlementPaused === true
        || snapshot.tranches.junior.lpEpochSettlementPaused === true ? (
          <Alert variant="warning" title="Hourly processing paused">
            You can still submit deposits or withdrawals, move ready funds to your wallet, cancel
            pending activity, and return available funds or shares. New deposits will not start
            earning and withdrawals will not receive new funds until hourly processing resumes.
          </Alert>
        ) : null}

      <section>
        <div className="mb-4">
          <p className="text-xs font-semibold uppercase tracking-[0.18em] text-content-secondary">
            Choose a vault
          </p>
          <h2 className="mt-1 text-2xl font-semibold text-content-primary">{PERPS_SETTLEMENT_TOKEN_LABEL} vaults</h2>
        </div>

        <div className="grid gap-6 lg:grid-cols-2">
          <TrancheCard
            tranche={TRANCHES.senior}
            liveData={snapshot.tranches.senior}
            performance={seniorPerformance}
            historyLoading={historyLoading}
          />
          <TrancheCard
            tranche={TRANCHES.junior}
            liveData={snapshot.tranches.junior}
            performance={juniorPerformance}
            historyLoading={historyLoading}
          />
        </div>
      </section>

      <section
        aria-labelledby="pool-liquidity-heading"
      >
        <div className="mb-4">
          <p className="text-xs font-semibold uppercase tracking-[0.18em] text-content-secondary">
            Shared pool liquidity
          </p>
          <h2
            id="pool-liquidity-heading"
            className="mt-1 text-2xl font-semibold text-content-primary"
          >
            Pool liquidity and loss protection
          </h2>
        </div>
        <div className="border border-brand-border/30 bg-surface-panel panel-padding">
          <PerpsPoolLiquidityDetails
            poolAssets={pool.totalAssets}
            freeAssets={pool.freeAssets}
            juniorPrincipal={formatCompactUsd(pool.juniorPrincipalAssets)}
            seniorPrincipal={formatCompactUsd(pool.seniorPrincipalAssets)}
            juniorSharePercent={poolCapital?.juniorSharePercent}
            seniorSharePercent={poolCapital?.seniorSharePercent}
            seniorStatus={poolCapital?.seniorStatus}
            seniorImpairment={formatCompactUsd(poolCapital?.seniorImpairmentAssets)}
            isJuniorExhausted={poolCapital?.isJuniorExhausted}
            isEmpty={poolCapital?.isEmpty}
            isLoading={snapshot.status === 'syncing'}
            docsLink={DOCS_LINKS.poolLiquidity}
          />
        </div>
      </section>

    </div>
  )
}

function DetailMetric({
  label,
  value,
  detail,
  tooltip,
  tone = 'default',
}: {
  label: string
  value: ReactNode
  detail?: ReactNode
  tooltip?: ReactNode
  tone?: 'default' | 'positive' | 'warning' | 'negative'
}) {
  const toneClass = tone === 'positive'
    ? 'text-positive'
    : tone === 'warning'
      ? 'text-warning'
      : tone === 'negative'
        ? 'text-brand-orange'
        : 'text-content-primary'

  return (
    <div className="border border-brand-border/25 bg-app-bg p-4">
      <div className="flex items-center gap-1.5">
        <p className="text-xs font-medium uppercase tracking-[0.12em] text-content-secondary">{label}</p>
        {tooltip && <InfoTooltip title={label} ariaLabel={`${label} details`} content={tooltip} />}
      </div>
      <p className={`mt-2 text-xl font-semibold ${toneClass}`}>{value}</p>
      {detail ? <p className="mt-1 text-xs leading-5 text-content-secondary">{detail}</p> : null}
    </div>
  )
}

function SeniorDepositLimitsPanel({ pool }: { pool: PoolSnapshot }) {
  const usage = calculateSeniorDepositUsage(pool)
  const limits = [
    {
      label: 'Absolute limit',
      cap: pool.maxSeniorExposureAssets === undefined ? 'Limit unavailable'
        : pool.maxSeniorExposureAssets >= 2n ** 255n ? 'No fixed limit'
          : <>Cap: {formatCompactUsd(pool.maxSeniorExposureAssets)}</>,
      percentage: usage?.absoluteUsagePercent,
      exceeded: usage?.absoluteLimitExceeded === true,
      fallback: pool.maxSeniorExposureAssets === 0n ? 'No capacity'
        : pool.maxSeniorExposureAssets !== undefined && pool.maxSeniorExposureAssets >= 2n ** 255n
          ? 'No fixed limit' : 'Usage unavailable',
    },
    {
      label: 'Senior share limit',
      cap: pool.maxSeniorShareBps === undefined ? 'Limit unavailable'
        : `Cap: ${(Number(pool.maxSeniorShareBps) / 100).toLocaleString('en-US', { maximumFractionDigits: 2 })}% of pool capital`,
      percentage: usage?.shareUsagePercent,
      exceeded: usage?.shareLimitExceeded === true,
      fallback: pool.maxSeniorShareBps === 0n ? 'No capacity'
        : pool.maxSeniorShareBps !== undefined && pool.maxSeniorShareBps >= 10_000n
          ? 'No share limit' : 'Usage unavailable',
    },
  ]

  return (
    <section className="border border-brand-border/30 bg-surface-panel panel-padding" aria-labelledby="senior-deposit-limits">
      <h3 id="senior-deposit-limits" className="text-lg font-semibold text-content-primary">Senior deposit limits</h3>
      <div className="mt-5 grid grid-cols-[minmax(0,1fr)_auto_minmax(0,1fr)] gap-4">
        {limits.map(({ label, cap, percentage, exceeded, fallback }, index) => {
          const boundedPercentage = percentage === undefined ? undefined : Math.max(0, Math.min(100, percentage))
          const tone = exceeded || (percentage !== undefined && percentage >= 100) ? 'danger'
            : percentage !== undefined && percentage >= 85 ? 'warning' : 'default'
          const toneClassName = tone === 'danger' ? 'text-brand-orange'
            : tone === 'warning' ? 'text-warning' : 'text-content-primary'
          const valueText = exceeded ? 'Limit exceeded' : percentage === undefined ? fallback
            : `${String(percentage)}% used${tone === 'danger' ? '; at limit' : tone === 'warning' ? '; near limit' : ''}`
          const value = exceeded ? 'Limit exceeded'
            : boundedPercentage === undefined ? fallback
              : `${boundedPercentage.toLocaleString('en-US', { maximumFractionDigits: 1 })}%`

          return (
            <Fragment key={label}>
              <div className="flex flex-col items-center gap-3 text-center">
                {boundedPercentage !== undefined ? (
                  <div role="meter" className={toneClassName}
                    aria-label={`${label} usage`} aria-valuemin={0} aria-valuemax={100}
                    aria-valuenow={boundedPercentage} aria-valuetext={valueText}>
                    <DistributionRing percentage={boundedPercentage} large tone={tone}>
                      <span className={`px-1 font-semibold ${exceeded ? 'text-xs' : 'text-xl'}`}>{value}</span>
                    </DistributionRing>
                  </div>
                ) : (
                  <p className={`flex h-28 items-center text-sm ${exceeded ? 'text-brand-orange' : 'text-content-secondary'}`}>{value}</p>
                )}
                <div>
                  <p className="text-sm text-content-secondary">{label}</p>
                  <p className="mt-1 text-xs text-content-secondary">{cap}</p>
                </div>
              </div>
              {index === 0 ? <span className="mt-12 text-sm text-content-secondary">or</span> : null}
            </Fragment>
          )
        })}
      </div>
    </section>
  )
}

function RequestMetric({
  label,
  value,
  tone = 'default',
}: {
  label: string
  value: ReactNode
  tone?: 'default' | 'positive' | 'warning'
}) {
  const valueClassName = tone === 'positive'
    ? 'text-positive'
    : tone === 'warning'
      ? 'text-warning'
      : 'text-content-primary'

  return (
    <div className="min-w-0 flex-[1_1_12rem] bg-app-bg p-4">
      <dt className="text-[10px] font-semibold uppercase tracking-[0.14em] text-content-secondary">
        {label}
      </dt>
      <dd className={`mt-1 break-words text-base font-semibold ${valueClassName}`}>
        {value}
      </dd>
    </div>
  )
}

function DetailRow({
  label,
  value,
  valueClassName = 'text-content-primary',
}: {
  label: ReactNode
  value: ReactNode
  valueClassName?: string
}) {
  return (
    <div className="grid grid-cols-[minmax(0,1fr)_auto] items-start gap-4 border-b border-brand-border/20 py-3 last:border-b-0">
      <dt className="text-sm leading-5 text-content-secondary">{label}</dt>
      <dd className={`max-w-64 text-right text-sm font-semibold leading-5 ${valueClassName}`}>{value}</dd>
    </div>
  )
}

export function OverviewTab({
  tranche,
  liveData,
  snapshot,
  isConnected,
  epochCountdownSeconds,
}: {
  tranche: TrancheDefinition
  liveData: TrancheLiveData
  snapshot: VaultsSnapshot
  isConnected: boolean
  epochCountdownSeconds?: number
}) {
  const pool = snapshot.pool
  const positionValue = liveData.userShares !== undefined && liveData.sharePrice !== undefined
    ? Number(formatUnits(liveData.userShares, SHARE_DECIMALS)) * liveData.sharePrice
    : undefined
  const poolWithdrawCap = tranche.id === 'senior'
    ? pool.seniorPoolWithdrawCapAssets
    : pool.juniorPoolWithdrawCapAssets
  const depositMode = getDepositMode(liveData)
  const depositState = pool.currentTerminalDeficitAssets !== undefined
    && pool.currentTerminalDeficitAssets > 0n
    ? 'Pool shortfall'
    : depositMode
  const withdrawalCooldownRemaining = useWithdrawalCooldownRemaining(
    liveData.withdrawalCooldownEndsAt
  )
  const withdrawalCooldownActive = isConnected
    && (liveData.userShares ?? 0n) > 0n
    && withdrawalCooldownRemaining > 0

  return (
    <div className="space-y-6">
      <div className="grid gap-3 sm:grid-cols-2 xl:grid-cols-4">
        <DetailMetric
          label="Your position"
          value={isConnected && positionValue !== undefined
            ? formatPositionValue(positionValue)
            : '--'}
          detail={isConnected ? formatPositionShares(liveData.userShares, tranche.token) : 'Connect a wallet to view'}
        />
        <DetailMetric
          label="Shares available to withdraw"
          value={isConnected
            ? formatPositionShares(liveData.maxRequestRedeem, tranche.token)
            : '--'}
          detail={withdrawalCooldownActive
            ? (
              <span>
                Available in{' '}
                <WithdrawalCooldownCountdown remainingSeconds={withdrawalCooldownRemaining} />
              </span>
            )
            : 'Shares currently available to withdraw'}
          tone={(liveData.maxRequestRedeem ?? 0n) > 0n ? 'positive' : 'default'}
        />
        <DetailMetric
          label="Available withdrawal liquidity"
          value={formatCompactUsd(poolWithdrawCap)}
          detail={tranche.id === 'senior'
            ? 'The most Senior withdrawals that can be funded at the next processing time'
            : 'The most Junior withdrawals that can be funded after Senior priority'}
        />
        <DetailMetric
          label="Deposit availability"
          value={depositState}
          detail={depositMode === 'Open for deposits'
            ? (
              <span>
                Current hourly window ends in{' '}
                <VaultEpochCountdown fixedRemainingSeconds={epochCountdownSeconds} />
              </span>
            )
            : 'New deposits are not available right now'}
          tone={depositState === 'Pool shortfall' ? 'negative' : 'warning'}
        />
      </div>

      {tranche.id === 'senior' ? (
        <SeniorDepositLimitsPanel pool={pool} />
      ) : null}

      <div className="grid gap-x-3 gap-y-6 xl:grid-cols-2">
        <section className="border border-brand-border/30 bg-surface-panel panel-padding">
          <h3 className="text-lg font-semibold text-content-primary">How this vault works</h3>
          <dl className="mt-3">
            <DetailRow label="Asset" value={PERPS_SETTLEMENT_TOKEN_LABEL} />
            <DetailRow label="Vault share symbol" value={<TokenLabel token={tranche.token} />} />
            <DetailRow label="Processing" value="Every hour" />
            <DetailRow label="Network" value={PERPS_NETWORK_NAME} />
            <DetailRow label="Deposits" value={depositMode} />
            <DetailRow label="Submission deadline" value="5 minutes before each hour" />
            <DetailRow
              label="Next processing time"
              value={liveData.nextRequestEpoch === undefined
                ? 'Unavailable'
                : new Date(Number(liveData.nextRequestEpoch * 3_600n) * 1_000).toLocaleString()}
            />
            <DetailRow
              label={(
                <span>
                  <span className="block">Temporary pricing fee</span>
                  <span className="mt-1 block max-w-md text-xs leading-5 text-content-secondary">
                    {pool.oracleFrozen === true
                      ? 'Active while live market pricing is unavailable. Wait for pricing to resume before withdrawing when possible.'
                      : 'Charged only when live market pricing is temporarily unavailable.'}
                  </span>
                </span>
              )}
              value={liveData.frozenLpFeeBps === undefined
                ? 'Unavailable'
                : pool.oracleFrozen === true
                  ? `${(Number(liveData.frozenLpFeeBps) / 100).toFixed(2)}% active`
                  : `Inactive · ${(Number(liveData.frozenLpFeeBps) / 100).toFixed(2)}%`}
              valueClassName={pool.oracleFrozen === true ? 'text-brand-orange' : 'text-content-primary'}
            />
            {tranche.id === 'junior' ? (
              <>
                <DetailRow
                  label="Annual vault fee"
                  value={liveData.maintenanceFeeAprBps === undefined
                    ? 'Unavailable'
                    : `${(Number(liveData.maintenanceFeeAprBps) / 100).toFixed(2)}%`}
                />
                <DetailRow
                  label="Accrued fee shares"
                  value={liveData.pendingMaintenanceFeeShares === undefined
                    ? 'Unavailable'
                    : (
                      <TokenAmount
                        amount={formatShares(liveData.pendingMaintenanceFeeShares)}
                        token={tranche.token}
                      />
                    )}
                />
                <DetailRow
                  label="Fee recipient"
                  value={liveData.maintenanceFeeRecipient === undefined
                    ? 'Unavailable'
                    : (
                      <InsightsLinkButton
                        href={getInsightsWalletUrl(liveData.maintenanceFeeRecipient, 'lp')}
                        size="xs"
                        className="font-mono"
                      >
                        {formatAddress(liveData.maintenanceFeeRecipient)}
                      </InsightsLinkButton>
                    )}
                />
              </>
            ) : null}
            {tranche.id === 'senior' ? (
              <DetailRow
                label="Target nominal APR"
                value={pool.seniorRateBps === undefined
                  ? 'Unavailable'
                  : `${(Number(pool.seniorRateBps) / 100).toFixed(2)}%`}
              />
            ) : null}
            <DetailRow
              label="Deposits past their expected processing time"
              value={liveData.depositBacklog === undefined
                ? 'Unavailable'
                : liveData.depositBacklog ? 'Yes' : 'No'}
              valueClassName={liveData.depositBacklog === undefined
                ? 'text-content-secondary'
                : liveData.depositBacklog ? 'text-warning' : 'text-positive'}
            />
            <DetailRow
              label="Withdrawals past their expected processing time"
              value={liveData.redeemBacklog === undefined
                ? 'Unavailable'
                : liveData.redeemBacklog ? 'Yes' : 'No'}
              valueClassName={liveData.redeemBacklog === undefined
                ? 'text-content-secondary'
                : liveData.redeemBacklog ? 'text-warning' : 'text-positive'}
            />
            <DetailRow
              label="Vault address"
              value={(
                <InsightsLinkButton
                  href={getInsightsProtocolContractDetailUrl(tranche.insightsContractKey)}
                  size="xs"
                  className="font-mono"
                >
                  {formatAddress(tranche.address)}
                </InsightsLinkButton>
              )}
            />
          </dl>
        </section>

        <section className="border border-brand-border/30 bg-surface-panel panel-padding">
          <h3 className="text-lg font-semibold text-content-primary">Shared pool status</h3>
          <dl className="mt-3">
            <DetailRow label="Total pool funds" value={formatFullUsd(pool.totalAssets, 0)} />
            <DetailRow label="Available liquidity" value={formatFullUsd(pool.freeAssets, 0)} />
            <DetailRow label="Reserved for trader withdrawals" value={formatFullUsd(pool.withdrawalReservedAssets, 0)} />
            <DetailRow label="Trading revenue awaiting distribution" value={formatFullUsd(pool.pendingTradingRevenueAssets)} />
            <DetailRow label="Funds awaiting loss recovery" value={formatFullUsd(pool.pendingRecapitalizationAssets)} />
            <DetailRow
              label="Unresolved pool shortfall"
              value={formatFullUsd(pool.currentTerminalDeficitAssets)}
              valueClassName={(pool.currentTerminalDeficitAssets ?? 0n) > 0n
                ? 'text-brand-orange'
                : 'text-positive'}
            />
            <DetailRow
              label="Market price"
              value={pool.markFresh === undefined ? 'Unavailable' : pool.markFresh ? 'Up to date' : 'Out of date'}
              valueClassName={pool.markFresh === undefined ? 'text-content-secondary' : pool.markFresh ? 'text-positive' : 'text-brand-orange'}
            />
            <DetailRow
              label="Live pricing available"
              value={pool.oracleFrozen === undefined ? 'Unavailable' : pool.oracleFrozen ? 'No' : 'Yes'}
              valueClassName={pool.oracleFrozen === undefined ? 'text-content-secondary' : pool.oracleFrozen ? 'text-warning' : 'text-positive'}
            />
            <DetailRow
              label="Safety restrictions"
              value={pool.degradedMode === undefined ? 'Unavailable' : pool.degradedMode ? 'Active' : 'None'}
              valueClassName={pool.degradedMode === undefined ? 'text-content-secondary' : pool.degradedMode ? 'text-brand-orange' : 'text-positive'}
            />
            <DetailRow
              label="New deposits paused"
              value={liveData.poolPaused === undefined ? 'Unavailable' : liveData.poolPaused ? 'Yes' : 'No'}
              valueClassName={liveData.poolPaused === undefined
                ? 'text-content-secondary'
                : liveData.poolPaused ? 'text-warning' : 'text-positive'}
            />
            <DetailRow
              label="Hourly processing paused"
              value={liveData.lpEpochSettlementPaused === undefined
                ? 'Unavailable'
                : liveData.lpEpochSettlementPaused ? 'Yes' : 'No'}
              valueClassName={liveData.lpEpochSettlementPaused === undefined
                ? 'text-content-secondary'
                : liveData.lpEpochSettlementPaused ? 'text-warning' : 'text-positive'}
            />
            <DetailRow
              label="New withdrawal funding"
              value={liveData.settlementLive === undefined
                ? 'Unavailable'
                : liveData.settlementLive ? 'Available' : 'Waiting'}
              valueClassName={liveData.settlementLive === undefined
                ? 'text-content-secondary'
                : liveData.settlementLive ? 'text-positive' : 'text-warning'}
            />
          </dl>
        </section>
      </div>

      {tranche.id === 'senior' ? (
        <section className="border border-brand-border/30 bg-surface-panel panel-padding">
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
              Senior protection
            </p>
            <h3 className="mt-1 text-lg font-semibold text-content-primary">Protected balance</h3>
            <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
              Earned returns and recovered losses increase Senior's protected balance. If the
              vault falls below it, future pool revenue fills the gap before Junior receives new
              earnings.
            </p>
          </div>
          <div className="mt-5 grid gap-3 sm:grid-cols-3">
            <DetailMetric label="Current Senior capital" value={formatCompactUsd(pool.seniorPrincipalAssets)} />
            <DetailMetric label="Protected balance" value={formatCompactUsd(pool.seniorHighWaterMarkAssets)} />
            <DetailMetric
              label="Amount still to recover"
              value={formatCompactUsd(pool.seniorImpairmentGapAssets)}
              tone={pool.seniorImpaired === true ? 'negative' : pool.seniorImpaired === false ? 'positive' : 'default'}
            />
          </div>
        </section>
      ) : (
        <section className="border border-brand-border/30 bg-surface-panel panel-padding">
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.14em] text-positive">
              Senior loss protection
            </p>
            <h3 className="mt-1 text-lg font-semibold text-content-primary">Junior loss buffer</h3>
            <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
              Junior capital protects Senior. It funds the Senior targeted return and absorbs
              realized losses before the Senior Vault loses value.
            </p>
          </div>
          <div className="mt-5 grid gap-3 sm:grid-cols-3">
            <DetailMetric label="Junior capital" value={formatCompactUsd(pool.juniorPrincipalAssets)} />
            <DetailMetric label="Senior priority balance" value={formatCompactUsd(pool.seniorPrincipalAssets)} />
            <DetailMetric
              label="Available for Junior withdrawals"
              value={formatCompactUsd(pool.juniorPoolWithdrawCapAssets)}
              tone={(pool.juniorPoolWithdrawCapAssets ?? 0n) > 0n ? 'positive' : 'warning'}
            />
          </div>
        </section>
      )}

      <section className="border border-brand-border/30 bg-surface-panel">
        <div className="border-b border-brand-border/25 panel-padding">
          <p className="text-xs font-semibold uppercase tracking-[0.14em] text-content-secondary">
            Change safeguards
          </p>
          <h3
            id={`vault-timelocks-${tranche.id}`}
            className="mt-1 text-lg font-semibold text-content-primary"
          >
            Delayed settings changes
          </h3>
          <p className="mt-2 max-w-3xl text-sm leading-6 text-content-secondary">
            Important rules for this vault cannot change immediately. Every change below must be
            announced 72 hours before it can take effect.
          </p>
        </div>
        <div className="overflow-x-auto">
          <table
            aria-labelledby={`vault-timelocks-${tranche.id}`}
            className="w-full min-w-[480px] text-left"
          >
            <thead className="bg-app-bg text-[10px] font-semibold uppercase tracking-[0.14em] text-content-secondary">
              <tr>
                <th scope="col" className="panel-padding-x py-3">Setting</th>
                <th scope="col" className="panel-padding-x py-3">Notice period</th>
              </tr>
            </thead>
            <tbody className="divide-y divide-brand-border/20">
              {VAULT_GOVERNANCE_TIMELOCKS.map((timelock) => (
                <tr key={timelock.mechanism}>
                  <th scope="row" className="panel-padding-x py-4 text-left">
                    <span className="block text-sm font-semibold text-content-primary">
                      {timelock.mechanism}
                    </span>
                    <span className="mt-1 block max-w-3xl text-sm font-normal leading-6 text-content-secondary">
                      {timelock.effect}
                    </span>
                  </th>
                  <td className="w-36 whitespace-nowrap panel-padding-x py-4 align-top font-mono text-sm font-semibold text-brand-peach">
                    {timelock.delay}
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      </section>

    </div>
  )
}

function formatChartTimestamp(timestamp: number): string {
  return CHART_TIMESTAMP_FORMATTER.format(new Date(timestamp * 1_000))
}

type ChartTooltipPlacement = 'above' | 'below' | 'left' | 'right'

function chartViewportTransform(
  renderedWidth: number,
  renderedHeight: number,
  viewBoxWidth: number,
  viewBoxHeight: number,
): { scale: number; xInset: number; yInset: number } {
  const scale = Math.min(renderedWidth / viewBoxWidth, renderedHeight / viewBoxHeight)
  return {
    scale,
    xInset: (renderedWidth - viewBoxWidth * scale) / 2,
    yInset: (renderedHeight - viewBoxHeight * scale) / 2,
  }
}

function chartTooltipPosition(
  x: number,
  y: number,
  width: number,
  height: number,
): { placement: ChartTooltipPlacement; left: string; top: string; transform: string } {
  const horizontalPosition = x / width
  const verticalPosition = y / height
  const left = `${String(horizontalPosition * 100)}%`
  const top = `${String(verticalPosition * 100)}%`

  if (horizontalPosition <= 0.34) {
    return {
      placement: 'right',
      left,
      top,
      transform: `translate(12px, ${verticalPosition <= 0.5 ? '0' : '-100%'})`,
    }
  }

  if (horizontalPosition >= 0.66) {
    return {
      placement: 'left',
      left,
      top,
      transform: `translate(calc(-100% - 12px), ${verticalPosition <= 0.5 ? '0' : '-100%'})`,
    }
  }

  return verticalPosition <= 0.5
    ? {
        placement: 'below',
        left,
        top,
        transform: 'translate(-50%, 12px)',
      }
    : {
        placement: 'above',
        left,
        top,
        transform: 'translate(-50%, calc(-100% - 12px))',
      }
}

const PERFORMANCE_CHART_HEIGHT = 240
const PERFORMANCE_CHART_PLOT = { left: 62, right: 18, top: 18, bottom: 38 } as const
const PERFORMANCE_CHART_PLOT_HEIGHT = PERFORMANCE_CHART_HEIGHT - PERFORMANCE_CHART_PLOT.top - PERFORMANCE_CHART_PLOT.bottom

const PerformanceChart = memo(function PerformanceChart({
  tranche,
  performance,
}: {
  tranche: TrancheDefinition
  performance: CompleteVaultPerformance
}) {
  const [activeIndex, setActiveIndex] = useState<number | null>(null)
  const [tooltipAnchor, setTooltipAnchor] = useState<{
    activeIndex: number
    x: number
    y: number
    width: number
    height: number
  } | null>(null)
  const chartContainerRef = useRef<HTMLDivElement>(null)
  const chartSvgRef = useRef<SVGSVGElement>(null)
  const height = PERFORMANCE_CHART_HEIGHT
  const [width, setWidth] = useState(640)
  const plot = PERFORMANCE_CHART_PLOT
  const plotWidth = width - plot.left - plot.right
  const plotHeight = PERFORMANCE_CHART_PLOT_HEIGHT
  const { domainStart, domain, coordinates, path, startingPrice, yTicks, xTicks } = useMemo(() => {
    const start = performance.periodEnd - SEVEN_DAYS_SECONDS
    const nextDomain = chartYDomain(performance.points)
    const nextCoordinates = performance.points.map((point) => ({
      point,
      x: chartPointX(point.timestamp, start, performance.periodEnd, plot.left, plotWidth),
      y: chartPointY(point.sharePrice, nextDomain.min, nextDomain.max, plot.top, plotHeight),
    }))
    const nextPath = nextCoordinates.map(({ x, y }, index) => (
      `${index === 0 ? 'M' : 'L'} ${x.toFixed(2)} ${y.toFixed(2)}`
    )).join(' ')
    return {
      domainStart: start,
      domain: nextDomain,
      coordinates: nextCoordinates,
      path: nextPath,
      startingPrice: performance.points[0].sharePrice,
      yTicks: [nextDomain.max, (nextDomain.min + nextDomain.max) / 2, nextDomain.min],
      xTicks: [start, start + SEVEN_DAYS_SECONDS / 2, performance.periodEnd],
    }
  }, [performance, plot.left, plot.top, plotHeight, plotWidth])
  const active = activeIndex === null ? undefined : coordinates[activeIndex]
  const activeX = active?.x
  const activeY = active?.y
  const measuredTooltipAnchor = tooltipAnchor?.activeIndex === activeIndex
    ? tooltipAnchor
    : undefined
  const activeTooltipPosition = active
    ? chartTooltipPosition(
        measuredTooltipAnchor?.x ?? active.x,
        measuredTooltipAnchor?.y ?? active.y,
        measuredTooltipAnchor?.width ?? width,
        measuredTooltipAnchor?.height ?? height,
      )
    : undefined
  const activeReturn = active ? active.point.sharePrice / startingPrice - 1 : undefined

  useLayoutEffect(() => {
    const updateViewBoxWidth = () => {
      const svg = chartSvgRef.current
      if (!svg) return
      const bounds = svg.getBoundingClientRect()
      if (bounds.width <= 0 || bounds.height <= 0) return

      const nextWidth = Math.round((height * bounds.width / bounds.height) * 100) / 100
      setWidth((current) => Math.abs(current - nextWidth) < 0.01 ? current : nextWidth)
    }

    updateViewBoxWidth()
    window.addEventListener('resize', updateViewBoxWidth)
    const resizeObserver = typeof ResizeObserver === 'undefined'
      ? undefined
      : new ResizeObserver(updateViewBoxWidth)
    if (resizeObserver && chartSvgRef.current) resizeObserver.observe(chartSvgRef.current)

    return () => {
      window.removeEventListener('resize', updateViewBoxWidth)
      resizeObserver?.disconnect()
    }
  }, [height])

  useLayoutEffect(() => {
    if (activeX === undefined || activeY === undefined || activeIndex === null) return

    const updateTooltipAnchor = () => {
      const container = chartContainerRef.current
      const svg = chartSvgRef.current
      if (!container || !svg) return

      const containerBounds = container.getBoundingClientRect()
      const svgBounds = svg.getBoundingClientRect()
      if (
        containerBounds.width <= 0
        || containerBounds.height <= 0
        || svgBounds.width <= 0
        || svgBounds.height <= 0
      ) return

      const viewport = chartViewportTransform(svgBounds.width, svgBounds.height, width, height)

      setTooltipAnchor({
        activeIndex,
        x: svgBounds.left - containerBounds.left + viewport.xInset + activeX * viewport.scale,
        y: svgBounds.top - containerBounds.top + viewport.yInset + activeY * viewport.scale,
        width: containerBounds.width,
        height: containerBounds.height,
      })
    }

    updateTooltipAnchor()
    window.addEventListener('resize', updateTooltipAnchor)
    const resizeObserver = typeof ResizeObserver === 'undefined'
      ? undefined
      : new ResizeObserver(updateTooltipAnchor)
    if (resizeObserver) {
      if (chartContainerRef.current) resizeObserver.observe(chartContainerRef.current)
      if (chartSvgRef.current) resizeObserver.observe(chartSvgRef.current)
    }

    return () => {
      window.removeEventListener('resize', updateTooltipAnchor)
      resizeObserver?.disconnect()
    }
  }, [activeIndex, activeX, activeY, height, width])

  function selectNearestPoint(clientX: number, element: SVGSVGElement) {
    const bounds = element.getBoundingClientRect()
    const viewport = chartViewportTransform(bounds.width, bounds.height, width, height)
    const viewBoxX = viewport.scale > 0
      ? (clientX - bounds.left - viewport.xInset) / viewport.scale
      : clientX
    let nearestIndex = 0
    let nearestDistance = Number.POSITIVE_INFINITY
    coordinates.forEach(({ x }, index) => {
      const distance = Math.abs(x - viewBoxX)
      if (distance < nearestDistance) {
        nearestDistance = distance
        nearestIndex = index
      }
    })
    setActiveIndex(nearestIndex)
  }

  function handleChartKeyDown(event: KeyboardEvent<SVGSVGElement>) {
    if (event.key === 'ArrowLeft') {
      event.preventDefault()
      setActiveIndex((current) => Math.max(0, (current ?? coordinates.length - 1) - 1))
    } else if (event.key === 'ArrowRight') {
      event.preventDefault()
      setActiveIndex((current) => Math.min(coordinates.length - 1, (current ?? 0) + 1))
    } else if (event.key === 'Home') {
      event.preventDefault()
      setActiveIndex(0)
    } else if (event.key === 'End') {
      event.preventDefault()
      setActiveIndex(coordinates.length - 1)
    }
  }

  return (
    <figure className="border border-brand-border/30 bg-surface-panel">
      <div className="flex flex-col gap-4 border-b border-brand-border/25 panel-padding sm:flex-row sm:items-start sm:justify-between">
        <div>
          <h3 className="text-lg font-semibold text-content-primary">Seven-day share price</h3>
          <p className="mt-1 text-sm text-content-secondary">
            The value of one vault share, recorded every hour.
          </p>
        </div>
        <span className="self-start border border-brand-border/30 bg-app-bg px-3 py-1.5 text-xs font-semibold uppercase text-content-secondary">
          {tranche.id === 'junior' ? 'Junior' : 'Senior'}
        </span>
      </div>

      <div ref={chartContainerRef} className="relative panel-padding">
        <svg
          ref={chartSvgRef}
          viewBox={`0 0 ${String(width)} ${String(height)}`}
          className="h-56 w-full sm:h-64"
          aria-label={`${tranche.name} interactive seven-day share price chart`}
          aria-describedby={`${tranche.id}-performance-summary`}
          aria-keyshortcuts="ArrowLeft ArrowRight Home End"
          role="img"
          tabIndex={0}
          onFocus={() => {
            setActiveIndex((current) => current ?? coordinates.length - 1)
          }}
          onBlur={() => {
            setActiveIndex(null)
          }}
          onKeyDown={handleChartKeyDown}
          onPointerDown={(event) => {
            selectNearestPoint(event.clientX, event.currentTarget)
          }}
          onPointerMove={(event) => {
            if (event.pointerType === 'mouse' || event.buttons > 0) {
              selectNearestPoint(event.clientX, event.currentTarget)
            }
          }}
          onPointerLeave={(event) => {
            if (event.pointerType === 'mouse') setActiveIndex(null)
          }}
          style={{ touchAction: 'pan-y' }}
        >
          <title>{tranche.name} {PERPS_SETTLEMENT_TOKEN_LABEL} share price over the last seven days</title>
          {yTicks.map((tick) => {
            const y = chartPointY(tick, domain.min, domain.max, plot.top, plotHeight)
            return (
              <g key={tick}>
                <line
                  x1={plot.left}
                  y1={y}
                  x2={width - plot.right}
                  y2={y}
                  stroke="rgba(255,171,150,0.12)"
                  strokeWidth="1"
                />
                <text
                  x={plot.left - 8}
                  y={y + 4}
                  fill="rgba(244,235,239,0.62)"
                  fontSize="11"
                  textAnchor="end"
                >
                  {tick.toFixed(4)}
                </text>
              </g>
            )
          })}
          <line
            data-vault-chart-axis="y"
            x1={plot.left}
            y1={plot.top}
            x2={plot.left}
            y2={plot.top + plotHeight}
            stroke="rgba(255,171,150,0.32)"
            strokeWidth="1"
          />
          <line
            data-vault-chart-axis="x"
            x1={plot.left}
            y1={plot.top + plotHeight}
            x2={width - plot.right}
            y2={plot.top + plotHeight}
            stroke="rgba(255,171,150,0.32)"
            strokeWidth="1"
          />
          {xTicks.map((tick, index) => (
            <text
              key={tick}
              x={chartPointX(tick, domainStart, performance.periodEnd, plot.left, plotWidth)}
              y={height - 10}
              fill="rgba(244,235,239,0.62)"
              fontSize="11"
              textAnchor={index === 0 ? 'start' : index === xTicks.length - 1 ? 'end' : 'middle'}
            >
              {CHART_DATE_FORMATTER.format(new Date(tick * 1_000))}
            </text>
          ))}
          <path
            data-vault-performance-series
            d={path}
            fill="none"
            stroke={VAULT_PERFORMANCE_CHART_COLOR}
            strokeLinecap="round"
            strokeLinejoin="round"
            strokeWidth="2.5"
          />
          {active ? (
            <g aria-hidden="true">
              <line
                x1={active.x}
                y1={plot.top}
                x2={active.x}
                y2={plot.top + plotHeight}
                stroke={VAULT_PERFORMANCE_CHART_COLOR}
                strokeDasharray="4 5"
                strokeOpacity="0.6"
              />
              <circle
                cx={active.x}
                cy={active.y}
                r="5"
                fill={VAULT_PERFORMANCE_CHART_COLOR}
                stroke="#2A0613"
                strokeWidth="2"
              />
            </g>
          ) : null}
        </svg>
        {active && activeTooltipPosition ? (
          <div
            className="pointer-events-none absolute z-10 w-44 max-w-[calc(100%-1.5rem)] border border-brand-border/40 bg-app-bg px-3 py-2 shadow-xl"
            style={{
              left: activeTooltipPosition.left,
              top: activeTooltipPosition.top,
              transform: activeTooltipPosition.transform,
            }}
            data-vault-chart-tooltip
            data-placement={activeTooltipPosition.placement}
            role="status"
            aria-live="polite"
          >
            <p className="text-[10px] font-semibold uppercase tracking-[0.12em] text-content-secondary">
              {formatChartTimestamp(active.point.timestamp)}
            </p>
            <p className="mt-1 text-sm font-semibold text-content-primary">
              {formatHistorySharePrice(active.point.sharePrice)}
            </p>
            <p className={`mt-1 text-xs font-semibold ${
              performanceTone(activeReturn ?? 0) === 'positive'
                ? 'text-positive'
                : performanceTone(activeReturn ?? 0) === 'negative'
                  ? 'text-brand-orange'
                  : 'text-content-secondary'
            }`}>
              {formatSignedPercent(activeReturn ?? 0)} since start
            </p>
          </div>
        ) : null}
      </div>
      <figcaption id={`${tranche.id}-performance-summary`} className="sr-only">
        {tranche.name} share price moved from {startingPrice.toFixed(6)} {PERPS_SETTLEMENT_TOKEN_LABEL} to{' '}
        {performance.points[performance.points.length - 1].sharePrice.toFixed(6)} {PERPS_SETTLEMENT_TOKEN_LABEL} over seven
        days, a return of {formatSignedPercent(performance.return7d)} and a realized APY of{' '}
        {formatSignedPercent(performance.apy7d)}. Focus the chart and use the arrow, Home, or End keys
        to inspect hourly checkpoints.
      </figcaption>
    </figure>
  )
})

export function PerformanceTab({
  tranche,
  performance,
  history,
  isHistoryError,
}: {
  tranche: TrancheDefinition
  performance: CompleteVaultPerformance
  history?: VaultHistory
  isHistoryError?: boolean
}) {
  const firstPoint = performance.points[0]
  const lastPoint = performance.points[performance.points.length - 1]
  const shareValueFactors = tranche.id === 'senior'
    ? SENIOR_SHARE_VALUE_FACTORS
    : JUNIOR_SHARE_VALUE_FACTORS

  return (
    <div className="space-y-6">
      <PerformanceChart tranche={tranche} performance={performance} />
      {tranche.id === 'junior' && <JuniorVaultReturnBreakdownSection history={history} isError={isHistoryError} />}

      <div className="grid gap-3 sm:grid-cols-2 xl:grid-cols-4">
        <DetailMetric
          label="7d realized APY"
          value={formatSignedPercent(performance.apy7d)}
          detail="Annualized historical result"
          tooltip="Compounds the observed diluted share-price return over a 365-day year using the actual elapsed seconds. Assumes the same return repeats with reinvestment; this is not a forecast."
          tone={performanceTone(performance.apy7d)}
        />
        <DetailMetric
          label="7d return"
          value={formatSignedPercent(performance.return7d)}
          detail="Actual share-price change"
          tone={performanceTone(performance.return7d)}
        />
        <DetailMetric
          label="Start share price"
          value={formatHistorySharePrice(firstPoint.sharePrice)}
          detail={formatChartTimestamp(firstPoint.timestamp)}
        />
        <DetailMetric
          label="Current share price"
          value={formatHistorySharePrice(lastPoint.sharePrice)}
          detail={formatChartTimestamp(lastPoint.timestamp)}
        />
      </div>

      <div className="grid gap-3 xl:grid-cols-2">
        <section className="border border-brand-border/30 bg-surface-panel panel-padding">
          <h3 className="text-lg font-semibold text-content-primary">What can increase share value</h3>
          <ul className="mt-4 space-y-3">
            {shareValueFactors.increase.map((item) => (
              <li key={item.label} className="flex gap-2 text-sm leading-6 text-content-secondary">
                <span
                  aria-hidden="true"
                  className="material-symbols-outlined mt-0.5 text-lg text-positive"
                >
                  add_circle
                </span>
                <span className="min-w-0">
                  {item.label}{' '}
                  <InfoTooltip
                    title={item.label}
                    ariaLabel={`Learn more about ${item.label}`}
                    content={item.tooltip}
                    docsLink={item.docsLink}
                  />
                </span>
              </li>
            ))}
          </ul>
        </section>

        <section className="border border-brand-border/30 bg-surface-panel panel-padding">
          <h3 className="text-lg font-semibold text-content-primary">What can reduce share value</h3>
          <ul className="mt-4 space-y-3">
            {shareValueFactors.reduce.map((item) => (
              <li key={item.label} className="flex gap-2 text-sm leading-6 text-content-secondary">
                <span
                  aria-hidden="true"
                  className="material-symbols-outlined mt-0.5 text-lg text-brand-orange"
                >
                  remove_circle
                </span>
                <span className="min-w-0">
                  {item.label}{' '}
                  <InfoTooltip
                    title={item.label}
                    ariaLabel={`Learn more about ${item.label}`}
                    content={item.tooltip}
                    docsLink={item.docsLink}
                  />
                </span>
              </li>
            ))}
          </ul>
        </section>
      </div>

      <Alert variant="info" title="How performance is calculated">
        Seven-day realized APY turns the vault's actual seven-day share-price change into an annual
        rate for easier comparison. It is historical, can be negative, and is not a forecast or
        guaranteed return.
      </Alert>
    </div>
  )
}

export function ActivityTab({
  tranche,
  liveData,
  snapshot,
  isConnected,
  isWrongNetwork,
  depositRequests,
  redeemRequests,
  requestsLoading,
  requestDiscoveryError,
  requestDiscoveryStale,
  onRefreshRequests,
  onSwitchNetwork,
}: {
  tranche: TrancheDefinition
  liveData: TrancheLiveData
  snapshot: VaultsSnapshot
  isConnected: boolean
  isWrongNetwork: boolean
  depositRequests: VaultDepositRequest[]
  redeemRequests: VaultRedeemRequest[]
  requestsLoading: boolean
  requestDiscoveryError: boolean
  requestDiscoveryStale: boolean
  onRefreshRequests: () => void
  onSwitchNetwork: () => void
}) {
  const [requestAction, setRequestAction] = useState<VaultRequestAction>()
  const positionValue = liveData.userShares !== undefined && liveData.sharePrice !== undefined
    ? Number(formatUnits(liveData.userShares, SHARE_DECIMALS)) * liveData.sharePrice
    : undefined
  const hasUserBalance = isConnected && liveData.userShares !== undefined
  const withdrawalCooldownRemaining = useWithdrawalCooldownRemaining(
    liveData.withdrawalCooldownEndsAt
  )
  const withdrawalCooldownActive = isConnected
    && (liveData.userShares ?? 0n) > 0n
    && withdrawalCooldownRemaining > 0
  const claimableAssets = redeemRequests.reduce(
    (total, request) => total + request.claimableAssets,
    0n
  )
  const vaultTransactions = useVaultTransactions({
    vaultAddress: tranche.address,
    allowance: liveData.allowance,
    showTransactionModal: false,
    onSuccess: () => {
      snapshot.refresh()
      onRefreshRequests()
    },
  })

  function settlementLabel(timestamp: number): string {
    return CHART_TIMESTAMP_FORMATTER.format(new Date(timestamp * 1_000))
  }

  function openRequestAction(action: VaultRequestAction) {
    vaultTransactions.reset()
    setRequestAction(action)
  }

  function submitRequestAction() {
    if (!requestAction) return
    switch (requestAction.kind) {
      case 'cancel-deposit':
      case 'recover-deposit':
        vaultTransactions.cancelPendingDeposit(requestAction.requestId)
        break
      case 'claim-deposit':
        vaultTransactions.claimDepositShares(requestAction.requestId)
        break
      case 'redeem-claimable-deposit':
        vaultTransactions.requestRedeemFromClaimableDeposit(
          requestAction.requestId,
          requestAction.shares,
        )
        break
      case 'cancel-withdrawal':
        vaultTransactions.cancelRedeemRequest(requestAction.requestId)
        break
      case 'claim-withdrawal':
        vaultTransactions.claimRedeem(requestAction.requestId, requestAction.shares)
        break
      case 'reclaim-withdrawal':
        vaultTransactions.claimRedeemRefund(requestAction.requestId)
        break
    }
  }

  function closeRequestAction() {
    if (vaultTransactions.isRunning) return
    vaultTransactions.reset()
    setRequestAction(undefined)
  }

  return (
    <div className="space-y-6">
      <section className="border border-brand-border/30 bg-surface-panel panel-padding">
        <div>
          <p className="text-xs font-semibold uppercase tracking-[0.14em] text-content-secondary">
            Your active position
          </p>
          <h3 className="mt-1 text-xl font-semibold text-content-primary">
            {hasUserBalance
              ? formatPositionShares(liveData.userShares, tranche.token)
              : isConnected
                ? 'Balance unavailable'
                : 'Wallet not connected'}
          </h3>
        </div>

        <div className="mt-5 grid gap-3 sm:grid-cols-3">
          <DetailMetric
            label="Current value"
            value={isConnected && positionValue !== undefined
              ? formatPositionValue(positionValue)
              : '--'}
          />
          <DetailMetric
            label="Shares available to withdraw"
            value={isConnected
              ? formatPositionShares(liveData.maxRequestRedeem, tranche.token)
              : '--'}
            detail={withdrawalCooldownActive
              ? (
                <span>
                  Available in{' '}
                  <WithdrawalCooldownCountdown remainingSeconds={withdrawalCooldownRemaining} />
                </span>
              )
              : undefined}
            tone={(liveData.maxRequestRedeem ?? 0n) > 0n ? 'positive' : 'default'}
          />
          <DetailMetric
            label={`${PERPS_SETTLEMENT_TOKEN_LABEL} ready for wallet`}
            value={isConnected ? formatFullUsd(claimableAssets) : '--'}
            tone={claimableAssets > 0n ? 'positive' : 'default'}
          />
        </div>
      </section>

      <section className="border border-brand-border/30 bg-surface-panel">
        <div className="border-b border-brand-border/25 panel-padding">
          <div className="flex flex-wrap items-start justify-between gap-3">
            <div>
              <h3 className="text-lg font-semibold text-content-primary">Pending deposits</h3>
              <p className="mt-1 text-sm text-content-secondary">
                The vault holds your {PERPS_SETTLEMENT_TOKEN_LABEL} until the next eligible hourly processing time.
              </p>
            </div>
            {depositRequests.length > 0 ? (
              <Badge variant="info">
                {depositRequests.length} pending {depositRequests.length === 1 ? 'deposit' : 'deposits'}
              </Badge>
            ) : null}
          </div>
        </div>

        {depositRequests.length > 0 ? (
          <div className="divide-y divide-brand-border/25">
            {depositRequests.map((request) => {
              const directRedeemableShares = request.directRedeemableShares
              const isWithdrawalReady = request.refundableAssets === 0n
                && request.claimableShares > 0n
                && directRedeemableShares > 0n
              const statusLabel = request.refundableAssets > 0n
                ? 'Refund available'
                : request.claimableShares > 0n
                  ? isWithdrawalReady ? 'Withdrawal ready' : 'Shares ready'
                  : request.matured
                    ? 'Waiting for processing'
                    : 'Pending'
              const statusVariant = request.refundableAssets > 0n
                ? 'warning'
                : request.claimableShares > 0n
                  ? 'success'
                  : request.matured
                    ? 'info'
                    : 'warning'
              const displayedAssets = request.pendingAssets > 0n
                ? request.pendingAssets
                : request.refundableAssets > 0n
                  ? request.refundableAssets
                  : request.claimableAssets
              const hasProcessedDeposit = request.claimableShares > 0n || request.refundableAssets > 0n

              return (
                <article key={String(request.requestId)} className="space-y-4 panel-padding">
                  <div className="flex flex-wrap items-start justify-between gap-3">
                    <div>
                      <p className="text-xs font-semibold uppercase tracking-[0.14em] text-content-secondary">
                        Deposit reference #{String(request.requestId)}
                      </p>
                      <h4 className="mt-1 text-xl font-semibold text-content-primary">
                        {formatFullUsd(displayedAssets)} deposited
                      </h4>
                    </div>
                    <Badge variant={statusVariant}>{statusLabel}</Badge>
                  </div>

                  <dl className="flex flex-wrap gap-px border border-brand-border/20 bg-brand-border/20">
                    <RequestMetric
                      label={request.activationTimestamp !== undefined
                        ? 'Activated'
                        : hasProcessedDeposit
                          ? 'Eligible since'
                          : 'Expected processing'}
                      value={settlementLabel(request.activationTimestamp ?? request.targetTimestamp)}
                    />
                    {!hasProcessedDeposit ? (
                      <RequestMetric
                        label="Estimated shares"
                        value={formatPositionShares(request.pendingSharesEstimate, tranche.token)}
                      />
                    ) : null}
                    {request.claimableShares > 0n ? (
                      <RequestMetric
                        label="Shares ready for wallet"
                        value={formatPositionShares(request.claimableShares, tranche.token)}
                        tone="positive"
                      />
                    ) : null}
                    {request.refundableAssets > 0n ? (
                      <RequestMetric
                        label={`${PERPS_SETTLEMENT_TOKEN_LABEL} ready to return`}
                        value={formatFullUsd(request.refundableAssets)}
                        tone="warning"
                      />
                    ) : null}
                  </dl>

                  <div className="space-y-4 border-t border-brand-border/20 pt-4">
                    <p className="max-w-3xl text-sm leading-6 text-content-secondary">
                      {request.refundableAssets > 0n
                        ? `This deposit could not be completed. Return the held ${PERPS_SETTLEMENT_TOKEN_LABEL} to your wallet.`
                        : request.claimableShares > 0n
                          ? directRedeemableShares > 0n
                            ? 'Your deposit is active and the withdrawal cooldown is complete. Queue a withdrawal or move shares to your wallet without restarting the cooldown.'
                            : (
                              <>
                                Your deposit is active and participates in vault performance. Moving shares to your wallet won’t restart the one-hour withdrawal cooldown.
                                <span className="mt-1 block text-xs">
                                  {request.cooldownEndsAt !== undefined
                                    ? `Direct withdrawal available after ${settlementLabel(Number(request.cooldownEndsAt))}.`
                                    : 'Direct withdrawal is waiting for activation.'}
                                </span>
                              </>
                            )
                          : request.matured
                            ? 'The expected time has passed, but this deposit has not been processed yet.'
                            : 'You can cancel before processing. The final number of shares is set when the deposit is processed.'}
                    </p>

                    {isWrongNetwork ? (
                      <Button type="button" variant="secondary" className="w-full sm:w-auto" onClick={onSwitchNetwork}>
                        Switch to {PERPS_NETWORK_NAME}
                      </Button>
                    ) : (
                      <div className="flex flex-col gap-3 sm:flex-row sm:flex-wrap sm:justify-end">
                      {request.claimableShares > 0n ? (
                        <Button
                          type="button"
                          variant={directRedeemableShares > 0n ? 'secondary' : 'primary'}
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'claim-deposit',
                              requestId: request.requestId,
                              shares: request.claimableShares,
                            })
                          }}
                        >
                          Move shares to wallet
                        </Button>
                      ) : null}
                      {directRedeemableShares > 0n ? (
                        <Button
                          type="button"
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'redeem-claimable-deposit',
                              requestId: request.requestId,
                              shares: directRedeemableShares,
                            })
                          }}
                        >
                          Queue direct withdrawal
                        </Button>
                      ) : null}
                      {request.refundableAssets > 0n ? (
                        <Button
                          type="button"
                          variant="secondary"
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'recover-deposit',
                              requestId: request.requestId,
                              assets: request.refundableAssets,
                            })
                          }}
                        >
                          Return {PERPS_SETTLEMENT_TOKEN_LABEL} to wallet
                        </Button>
                      ) : null}
                      {request.pendingAssets > 0n && !request.matured ? (
                        <Button
                          type="button"
                          variant="secondary"
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'cancel-deposit',
                              requestId: request.requestId,
                              assets: request.pendingAssets,
                            })
                          }}
                        >
                          Cancel deposit
                        </Button>
                      ) : null}
                      </div>
                    )}
                  </div>
                </article>
              )
            })}
          </div>
        ) : (
          <div className="px-6 py-8 text-center">
            <p className="text-sm text-content-secondary">No pending deposits.</p>
          </div>
        )}
      </section>

      <section className="border border-brand-border/30 bg-surface-panel">
        <div className="border-b border-brand-border/25 panel-padding">
          <div className="flex flex-wrap items-start justify-between gap-3">
            <div>
              <h3 className="text-lg font-semibold text-content-primary">Pending withdrawals</h3>
              <p className="mt-1 text-sm text-content-secondary">
                Your shares can change in value until enough {PERPS_SETTLEMENT_TOKEN_LABEL} is available for the withdrawal.
              </p>
            </div>
            {redeemRequests.length > 0 ? (
              <Badge variant="info">
                {redeemRequests.length} pending {redeemRequests.length === 1 ? 'withdrawal' : 'withdrawals'}
              </Badge>
            ) : null}
          </div>
        </div>

        {redeemRequests.length > 0 ? (
          <div className="divide-y divide-brand-border/25">
            {redeemRequests.map((request) => {
              const actionReady = request.claimableAssets > 0n || request.refundPending
              const statusLabel = request.claimableAssets > 0n
                ? `${PERPS_SETTLEMENT_TOKEN_LABEL} ready`
                : request.refundPending
                  ? 'Shares ready to return'
                  : request.matured
                    ? `Waiting for ${PERPS_SETTLEMENT_TOKEN_LABEL}`
                    : 'Pending'
              const displayedShares = request.pendingShares > 0n
                ? request.pendingShares
                : request.claimableShares > 0n
                  ? request.claimableShares
                  : request.refundableShares
              const hasProcessedWithdrawal = request.claimableAssets > 0n || request.refundableShares > 0n

              return (
                <article key={String(request.requestId)} className="space-y-4 panel-padding">
                  <div className="flex flex-col gap-3 sm:flex-row sm:items-start sm:justify-between">
                    <div>
                      <p className="text-xs font-semibold uppercase tracking-[0.14em] text-content-secondary">
                        Withdrawal reference #{String(request.requestId)}
                      </p>
                      <h4 className="mt-1 text-xl font-semibold text-content-primary">
                        {formatPositionShares(displayedShares, tranche.token)} requested for withdrawal
                      </h4>
                    </div>
                    <Badge variant={actionReady ? 'success' : request.matured ? 'info' : 'warning'}>
                      {statusLabel}
                    </Badge>
                  </div>

                  <dl className="grid gap-px border border-brand-border/20 bg-brand-border/20 sm:grid-cols-2">
                    <RequestMetric
                      label={hasProcessedWithdrawal ? 'Eligible since' : 'Expected processing'}
                      value={settlementLabel(request.targetTimestamp)}
                    />
                    {!hasProcessedWithdrawal ? (
                      <RequestMetric
                        label={`Estimated ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
                        value={formatFullUsd(request.pendingAssetsEstimate)}
                      />
                    ) : null}
                    {request.claimableAssets > 0n ? (
                      <RequestMetric
                        label={`${PERPS_SETTLEMENT_TOKEN_LABEL} ready for wallet`}
                        value={formatFullUsd(request.claimableAssets)}
                        tone="positive"
                      />
                    ) : null}
                    {request.refundableShares > 0n ? (
                      <RequestMetric
                        label="Shares ready to return"
                        value={formatPositionShares(request.refundableShares, tranche.token)}
                        tone="warning"
                      />
                    ) : null}
                  </dl>

                  <div className="flex flex-col gap-4 border-t border-brand-border/20 pt-4 sm:flex-row sm:items-center sm:justify-between">
                    <p className="max-w-3xl text-sm leading-6 text-content-secondary">
                      {request.claimableAssets > 0n
                        ? `${PERPS_SETTLEMENT_TOKEN_LABEL} is ready and can now be moved to your wallet.`
                        : request.refundPending
                          ? 'This withdrawal could not be funded. Return the remaining shares to your wallet.'
                          : request.matured
                            ? tranche.id === 'senior'
                              ? `The withdrawal is ready to process and is waiting for enough available ${PERPS_SETTLEMENT_TOKEN_LABEL}.`
                              : 'The withdrawal is ready to process. Senior is funded first, so Junior may wait longer.'
                            : 'You can cancel before processing. The shares continue to gain or lose value while waiting.'}
                    </p>

                    {isWrongNetwork ? (
                      <Button type="button" variant="secondary" className="shrink-0" onClick={onSwitchNetwork}>
                        Switch to {PERPS_NETWORK_NAME}
                      </Button>
                    ) : (
                      <div className="flex shrink-0 flex-wrap gap-3">
                      {request.claimableAssets > 0n && request.claimableShares > 0n ? (
                        <Button
                          type="button"
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'claim-withdrawal',
                              requestId: request.requestId,
                              shares: request.claimableShares,
                              assets: request.claimableAssets,
                            })
                          }}
                        >
                          Move {PERPS_SETTLEMENT_TOKEN_LABEL} to wallet
                        </Button>
                      ) : null}
                      {request.refundPending ? (
                        <Button
                          type="button"
                          variant="secondary"
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'reclaim-withdrawal',
                              requestId: request.requestId,
                              shares: request.refundableShares,
                            })
                          }}
                        >
                          Return shares to wallet
                        </Button>
                      ) : null}
                      {request.pendingShares > 0n && !request.matured ? (
                        <Button
                          type="button"
                          variant="secondary"
                          disabled={vaultTransactions.isRunning}
                          onClick={() => {
                            openRequestAction({
                              kind: 'cancel-withdrawal',
                              requestId: request.requestId,
                              shares: request.pendingShares,
                            })
                          }}
                        >
                          Cancel withdrawal
                        </Button>
                      ) : null}
                      </div>
                    )}
                  </div>
                </article>
              )
            })}
          </div>
        ) : (
          <div className="px-6 py-8 text-center">
            <p className="text-sm text-content-secondary">No pending withdrawals.</p>
          </div>
        )}
      </section>

      {requestDiscoveryError || requestDiscoveryStale ? (
        <Alert
          variant="warning"
          title={requestDiscoveryError ? 'Older activity could not refresh' : 'Older activity is temporarily stale'}
        >
          {requestDiscoveryError
            ? 'The app keeps the last discovered request IDs and still checks nearby epochs. Retry to refresh older unfinished deposits and withdrawals.'
            : 'The app is showing the last confirmed request IDs while Plether’s vault index catches up.'}
          <Button
            type="button"
            variant="secondary"
            className="mt-3"
            onClick={onRefreshRequests}
          >
            Retry history
          </Button>
        </Alert>
      ) : null}

      {requestsLoading && depositRequests.length === 0 && redeemRequests.length === 0 ? (
        <p className="text-sm text-content-secondary">Checking your pending activity…</p>
      ) : null}

      <VaultRequestActionModal
        action={requestAction}
        tranche={tranche}
        transactionStatus={vaultTransactions.status}
        transactionPhase={vaultTransactions.phase}
        transactionSteps={vaultTransactions.steps}
        currentTransactionStep={vaultTransactions.currentStepIndex}
        transactionHash={vaultTransactions.hash}
        submissionError={vaultTransactions.error}
        onClose={closeRequestAction}
        onReset={vaultTransactions.reset}
        onSubmit={submitRequestAction}
      />
    </div>
  )
}

function PreviewRow({
  label,
  value,
  valueClassName = 'text-content-primary',
}: {
  label: string
  value: ReactNode
  valueClassName?: string
}) {
  return (
    <div className="flex items-start justify-between gap-4 text-sm">
      <span className="text-content-secondary">{label}</span>
      <span className={`max-w-56 text-right font-semibold ${valueClassName}`}>{value}</span>
    </div>
  )
}

export type VaultLifecycleStep = 'review' | 'wallet' | 'queued'
type VaultTransactionStatus = 'idle' | 'running' | 'success' | 'error'
type VaultTransactionPhase = 'idle' | 'awaiting_wallet' | 'confirming_onchain' | 'complete' | 'error'

const VAULT_LIFECYCLE_STEPS: { id: VaultLifecycleStep; label: string }[] = [
  { id: 'review', label: 'Review' },
  { id: 'wallet', label: 'Wallet' },
  { id: 'queued', label: 'Submitted' },
]

export function VaultLifecycleSteps({
  currentStep,
  finalLabel = 'Submitted',
}: {
  currentStep: VaultLifecycleStep
  finalLabel?: string
}) {
  const steps = VAULT_LIFECYCLE_STEPS.map((step) => (
    step.id === 'queued' ? { ...step, label: finalLabel } : step
  ))

  return <ModalStepper steps={steps} currentStepId={currentStep} />
}

export function VaultRequestQueuedState({
  mode,
  targetSettlement,
  transactionHash,
  onClose,
  onViewRequest,
  showActions = true,
}: {
  mode: ActionMode
  targetSettlement: string
  transactionHash?: string | null
  onClose: () => void
  onViewRequest: () => void
  showActions?: boolean
}) {
  return (
    <div className="space-y-5">
      <ModalStatusCard
        tone="success"
        title={mode === 'deposit' ? 'Deposit submitted' : 'Withdrawal submitted'}
        description={`Expected processing: ${targetSettlement}. Track it from Your position.`}
      >
        {transactionHash ? (
          <div className="flex flex-wrap items-center justify-center gap-2 text-xs text-content-secondary">
            <span>Transaction</span>
            <TransactionHashLink
              hash={transactionHash}
              href={getInsightsTxUrl(transactionHash)}
              size="md"
              tone="primary"
            />
          </div>
        ) : null}
      </ModalStatusCard>
      {showActions ? <VaultRequestQueuedActions onClose={onClose} onViewRequest={onViewRequest} /> : null}
    </div>
  )
}

export function VaultRequestQueuedActions({ onClose, onViewRequest }: {
  onClose: () => void
  onViewRequest: () => void
}) {
  return (
    <ModalActions
      secondary={
        <Button type="button" variant="secondary" onClick={onClose}>
          Done
        </Button>
      }
      primary={
        <Button type="button" variant="accent" onClick={onViewRequest}>
          View activity
        </Button>
      }
    />
  )
}

function VaultTransactionSteps({
  steps,
  currentStepIndex,
  phase,
}: {
  steps: string[]
  currentStepIndex: number
  phase: VaultTransactionPhase
}) {
  const items: ModalStepItem[] = steps.map((step, index) => {
    const isComplete = index < currentStepIndex || phase === 'complete'
    const isCurrent = index === currentStepIndex && !isComplete
    const isError = isCurrent && phase === 'error'
    const status: ModalStepItem['status'] = isComplete
      ? 'completed'
      : isError
        ? 'error'
        : isCurrent
          ? phase === 'confirming_onchain'
            ? 'confirming'
            : 'in_progress'
          : 'pending'
    const detail = isCurrent && !isError
      ? phase === 'confirming_onchain'
        ? 'Submitted — waiting for network confirmation'
        : 'Confirm this transaction in your wallet'
      : undefined
    return { label: step, detail, status }
  })

  return <ModalStepList steps={items} />
}

function VaultRequestActionModal({
  action,
  tranche,
  transactionStatus,
  transactionPhase,
  transactionSteps,
  currentTransactionStep,
  transactionHash,
  submissionError,
  onClose,
  onReset,
  onSubmit,
}: {
  action?: VaultRequestAction
  tranche: TrancheDefinition
  transactionStatus: VaultTransactionStatus
  transactionPhase: VaultTransactionPhase
  transactionSteps: string[]
  currentTransactionStep: number
  transactionHash?: string | null
  submissionError?: string | null
  onClose: () => void
  onReset: () => void
  onSubmit: () => void
}) {
  if (!action) return null

  const isRunning = transactionStatus === 'running'
  const lifecycleStep: VaultLifecycleStep = transactionStatus === 'idle'
    ? 'review'
    : transactionStatus === 'success'
      ? 'queued'
      : 'wallet'
  const shareAmount = (shares: bigint) => (
    <span className="inline-flex items-baseline gap-1.5 whitespace-nowrap">
      <span>{formatShares(shares)}</span>
      <TokenLabel token={tranche.token} />
    </span>
  )
  const copy = (() => {
    switch (action.kind) {
      case 'cancel-deposit':
        return {
          title: 'Cancel this deposit?',
          description: `The deposit is still pending. Cancelling returns the ${PERPS_SETTLEMENT_TOKEN_LABEL} held by the vault to your wallet.`,
          amountLabel: `${PERPS_SETTLEMENT_TOKEN_LABEL} returned`,
          amount: formatFullUsd(action.assets),
          confirmLabel: 'Cancel deposit',
          confirmVariant: 'danger' as const,
          successTitle: 'Deposit cancelled',
          successDescription: <>{formatFullUsd(action.assets)} held by the vault has been returned to your wallet.</>,
        }
      case 'recover-deposit':
        return {
          title: 'Return this deposit?',
          description: `The deposit could not be completed. Return the refundable ${PERPS_SETTLEMENT_TOKEN_LABEL} held by the vault to your wallet.`,
          amountLabel: `${PERPS_SETTLEMENT_TOKEN_LABEL} returned`,
          amount: formatFullUsd(action.assets),
          confirmLabel: `Return ${PERPS_SETTLEMENT_TOKEN_LABEL}`,
          confirmVariant: 'primary' as const,
          successTitle: `${PERPS_SETTLEMENT_TOKEN_LABEL} returned`,
          successDescription: <>{formatFullUsd(action.assets)} has been returned to your wallet.</>,
        }
      case 'claim-deposit':
        return {
          title: 'Move your vault shares to your wallet?',
          description: `These shares already participate in vault performance. Their one-hour cooldown began when the deposit became active. Moving them to your wallet preserves that activation timestamp and cannot weaken a newer cooldown on your ${tranche.token} balance.`,
          amountLabel: 'Shares moved',
          amount: shareAmount(action.shares),
          confirmLabel: 'Move shares',
          confirmVariant: 'primary' as const,
          successTitle: 'Vault shares moved',
          successDescription: <>{shareAmount(action.shares)} is now in your wallet with its settlement-aged withdrawal timestamp.</>,
        }
      case 'redeem-claimable-deposit':
        return {
          title: 'Queue these shares for withdrawal?',
          description: 'The deposit cooldown has elapsed. These shares will move directly from deposit-claim escrow into the current withdrawal queue without entering your wallet or requiring a token approval.',
          amountLabel: 'Shares queued',
          amount: shareAmount(action.shares),
          confirmLabel: 'Queue withdrawal',
          confirmVariant: 'primary' as const,
          successTitle: 'Withdrawal submitted',
          successDescription: <>{shareAmount(action.shares)} has been added to the withdrawal queue.</>,
        }
      case 'cancel-withdrawal':
        return {
          title: 'Cancel this withdrawal?',
          description: `This withdrawal is still waiting for ${PERPS_SETTLEMENT_TOKEN_LABEL}. Cancelling returns the shares held by the vault to your wallet and restarts the one-hour withdrawal cooldown for your entire position.`,
          amountLabel: 'Shares returned',
          amount: shareAmount(action.shares),
          confirmLabel: 'Cancel withdrawal',
          confirmVariant: 'danger' as const,
          successTitle: 'Withdrawal cancelled',
          successDescription: <>{shareAmount(action.shares)} has been returned to your wallet.</>,
        }
      case 'claim-withdrawal':
        return {
          title: `Move your ${PERPS_SETTLEMENT_TOKEN_LABEL} to your wallet?`,
          description: `${PERPS_SETTLEMENT_TOKEN_LABEL} has been allocated to this withdrawal and is ready to move to your wallet.`,
          amountLabel: `${PERPS_SETTLEMENT_TOKEN_LABEL} moved`,
          amount: formatFullUsd(action.assets),
          confirmLabel: `Move ${PERPS_SETTLEMENT_TOKEN_LABEL}`,
          confirmVariant: 'primary' as const,
          successTitle: `${PERPS_SETTLEMENT_TOKEN_LABEL} moved to wallet`,
          successDescription: <>{formatFullUsd(action.assets)} has been transferred to your wallet.</>,
        }
      case 'reclaim-withdrawal':
        return {
          title: 'Return your unfunded shares?',
          description: `${PERPS_SETTLEMENT_TOKEN_LABEL} could not be allocated to this part of the withdrawal. Returning the remaining shares to your wallet restarts the one-hour withdrawal cooldown for every ${tranche.token} share in your wallet.`,
          amountLabel: 'Shares returned',
          amount: shareAmount(action.shares),
          confirmLabel: 'Return shares',
          confirmVariant: 'primary' as const,
          successTitle: 'Vault shares returned',
          successDescription: <>{shareAmount(action.shares)} has been returned to your wallet.</>,
        }
    }
  })()

  return (
    <Modal
      isOpen
      onClose={onClose}
      ariaLabel={`${copy.confirmLabel} flow`}
      headerContent={<VaultLifecycleSteps currentStep={lifecycleStep} finalLabel="Complete" />}
      busy={isRunning}
      size="lg"
      analyticsId="vault_request_action_flow"
      analyticsSurface="vaults"
      analyticsProperties={{ tranche: tranche.id, action: action.kind }}
      footer={
        transactionStatus === 'idle' ? (
          <ModalActions
            secondary={
              <Button type="button" variant="secondary" onClick={onClose}>
                Back
              </Button>
            }
            primary={
              <Button
                type="button"
                variant={copy.confirmVariant}
                onClick={onSubmit}
              >
                {copy.confirmLabel}
              </Button>
            }
          />
        ) : transactionStatus === 'error' ? (
          <ModalActions
            secondary={
              <Button type="button" variant="secondary" onClick={onReset}>
                Back to review
              </Button>
            }
            primary={
              <Button type="button" variant="accent" onClick={onSubmit}>
                Try again
              </Button>
            }
          />
        ) : transactionStatus === 'success' ? (
          <ModalActions
            primary={
              <Button type="button" variant="accent" onClick={onClose}>
                Done
              </Button>
            }
          />
        ) : null
      }
    >
      {transactionStatus === 'idle' ? (
        <div className="space-y-4 sm:space-y-5">
          <div>
            <p className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-secondary">
              Reference {String(action.requestId)}
            </p>
            <h3 className="mt-1 text-xl font-semibold text-content-primary">{copy.title}</h3>
            <p className="mt-2 text-sm leading-6 text-content-secondary">{copy.description}</p>
          </div>
          <ModalSection>
            <PreviewRow label={copy.amountLabel} value={copy.amount} />
          </ModalSection>
        </div>
      ) : null}

      {transactionStatus === 'running' ? (
        <div className="space-y-4 sm:space-y-5">
          <p className="text-sm leading-6 text-content-secondary">
            Keep this window open until this step finishes.
          </p>
          <VaultTransactionSteps
            steps={transactionSteps}
            currentStepIndex={currentTransactionStep}
            phase={transactionPhase}
          />
        </div>
      ) : null}

      {transactionStatus === 'error' ? (
        <div className="space-y-4 sm:space-y-5">
          <div>
            <h3 className="text-base font-semibold text-brand-orange">The action did not complete</h3>
            <p className="mt-1 text-sm leading-6 text-content-secondary">
              Nothing else will run until you retry.
            </p>
          </div>
          <VaultTransactionSteps
            steps={transactionSteps}
            currentStepIndex={currentTransactionStep}
            phase="error"
          />
          {submissionError ? (
            <Alert variant="error" hideIcon>
              {submissionError}
            </Alert>
          ) : null}
        </div>
      ) : null}

      {transactionStatus === 'success' ? (
        <ModalStatusCard
          tone="success"
          title={copy.successTitle}
          description={copy.successDescription}
        >
          {transactionHash ? (
            <div className="flex flex-wrap items-center justify-center gap-2 text-xs text-content-secondary">
              <span>Transaction</span>
              <TransactionHashLink
                hash={transactionHash}
                href={getInsightsTxUrl(transactionHash)}
                size="md"
                tone="primary"
              />
            </div>
          ) : null}
        </ModalStatusCard>
      ) : null}
    </Modal>
  )
}

export function VaultPreviewModal({
  isOpen,
  onClose,
  onReset,
  onViewRequest,
  mode,
  tranche,
  amount,
  estimatedShares,
  depositMode,
  sharePrice,
  performance,
  oracleFrozen,
  pendingActivationTimestamp,
  canSubmit,
  needsApproval,
  transactionStatus,
  transactionPhase,
  transactionSteps,
  currentTransactionStep,
  transactionHash,
  onSubmit,
  submissionError,
}: {
  isOpen: boolean
  onClose: () => void
  onReset: () => void
  onViewRequest: () => void
  mode: ActionMode
  tranche: TrancheDefinition
  amount: string
  estimatedShares?: number
  depositMode: string
  sharePrice?: number
  performance?: CompleteVaultPerformance
  oracleFrozen?: boolean
  pendingActivationTimestamp?: number
  canSubmit: boolean
  needsApproval: boolean
  transactionStatus: VaultTransactionStatus
  transactionPhase: VaultTransactionPhase
  transactionSteps: string[]
  currentTransactionStep: number
  transactionHash?: string | null
  onSubmit: () => void
  submissionError?: string | null
}) {
  if (!isOpen) return null

  const isRunning = transactionStatus === 'running'
  const lifecycleStep: VaultLifecycleStep = transactionStatus === 'idle'
    ? 'review'
    : transactionStatus === 'success'
      ? 'queued'
      : 'wallet'
  const actionName = mode === 'deposit' ? 'deposit' : 'withdrawal'
  const targetSettlement = pendingActivationTimestamp === undefined
    ? 'Next processing time'
    : CHART_TIMESTAMP_FORMATTER.format(new Date(pendingActivationTimestamp * 1_000))

  return (
    <Modal
      isOpen={isOpen}
      onClose={onClose}
      ariaLabel={`${mode === 'deposit' ? 'Deposit' : 'Withdrawal'} flow`}
      headerContent={<VaultLifecycleSteps currentStep={lifecycleStep} />}
      busy={isRunning}
      size="lg"
      analyticsId={`vault_${mode}_flow`}
      analyticsSurface="vaults"
      analyticsProperties={{ tranche: tranche.id }}
      footer={
        transactionStatus === 'idle' ? (
          <ModalActions
            secondary={
              <Button
                type="button"
                variant="secondary"
                onClick={onClose}
                analyticsId="vault_preview_closed"
                analyticsSurface="vaults"
              >
                Cancel
              </Button>
            }
            primary={
              <Button
                type="button"
                variant={mode === 'withdraw' ? 'accent' : 'primary'}
                disabled={!canSubmit}
                onClick={onSubmit}
                analyticsId={`vault_${mode}_submitted`}
                analyticsSurface="vaults"
                analyticsProperties={{ tranche: tranche.id }}
              >
                {canSubmit ? `Confirm ${actionName}` : 'Unavailable'}
              </Button>
            }
            below={
              mode === 'deposit' && needsApproval ? (
                <p className="text-center text-xs leading-5 text-content-secondary">
                  Your wallet will first ask you to approve this {PERPS_SETTLEMENT_TOKEN_LABEL} amount, then confirm the deposit.
                </p>
              ) : undefined
            }
          />
        ) : transactionStatus === 'error' ? (
          <ModalActions
            secondary={
              <Button type="button" variant="secondary" onClick={onReset}>
                Back to review
              </Button>
            }
            primary={
              <Button type="button" variant="accent" disabled={!canSubmit} onClick={onSubmit}>
                Try again
              </Button>
            }
          />
        ) : transactionStatus === 'success' ? (
          <VaultRequestQueuedActions onClose={onClose} onViewRequest={onViewRequest} />
        ) : null
      }
    >
      {transactionStatus === 'idle' ? (
        <div className="space-y-4 sm:space-y-5">
          <p className="text-xl font-semibold leading-7 text-content-primary">
            You are {mode === 'deposit' ? 'depositing' : 'withdrawing'}{' '}
            <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={amount || '0.00'} /> {mode === 'deposit' ? 'into' : 'from'}{' '}
            {tranche.name}.
          </p>

          <ModalSection title={`${mode === 'deposit' ? 'Deposit' : 'Withdrawal'} preview`}>
            <div className="space-y-3">
              <PreviewRow
                label={mode === 'deposit' ? `${PERPS_SETTLEMENT_TOKEN_LABEL} to deposit` : `${PERPS_SETTLEMENT_TOKEN_LABEL} to withdraw`}
                value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={amount || '0.00'} />}
              />
              <PreviewRow
                label={mode === 'withdraw' ? 'Estimated shares used' : 'Estimated shares received'}
                value={estimatedShares === undefined
                  ? 'Latest estimate unavailable'
                  : (
                    <TokenAmount
                      amount={estimatedShares.toLocaleString('en-US', { maximumFractionDigits: 6 })}
                      token={tranche.token}
                    />
                  )}
              />
              <PreviewRow label="Current share price" value={formatSharePrice(sharePrice)} />
              {performance ? (
                <PreviewRow
                  label="7d realized APY"
                  value={formatSignedPercent(performance.apy7d)}
                  valueClassName={performanceValueClassName(performance.apy7d)}
                />
              ) : null}
              <PreviewRow
                label="Processing"
                value={mode === 'deposit' ? depositMode : `Processed hourly when ${PERPS_SETTLEMENT_TOKEN_LABEL} is available`}
              />
              <PreviewRow label="Expected processing" value={targetSettlement} />
              {oracleFrozen === true ? (
                <PreviewRow label="Temporary pricing fee" value="May apply when processed" />
              ) : null}
            </div>
          </ModalSection>

          <Alert variant="info" hideIcon title="Your final amount is set when processed">
            {mode === 'deposit'
              ? 'The displayed shares are an estimate and may change before processing.'
              : 'Your shares continue gaining or losing value until the withdrawal is funded.'}
          </Alert>

          {!canSubmit ? (
            <Alert variant="warning" title="Action unavailable">
              This action is temporarily unavailable based on the latest vault status.
            </Alert>
          ) : null}

        </div>
      ) : null}

      {transactionStatus === 'running' ? (
        <div className="space-y-4 sm:space-y-5">
          <p className="text-sm leading-6 text-content-secondary">
            Keep this window open. Each required transaction appears here in order.
          </p>
          <VaultTransactionSteps
            steps={transactionSteps}
            currentStepIndex={currentTransactionStep}
            phase={transactionPhase}
          />
        </div>
      ) : null}

      {transactionStatus === 'error' ? (
        <div className="space-y-4 sm:space-y-5">
          <div>
            <h3 className="text-base font-semibold text-brand-orange">
              The {mode === 'deposit' ? 'deposit' : 'withdrawal'} was not submitted
            </h3>
            <p className="mt-1 text-sm leading-6 text-content-secondary">
              No later step will run until you retry.
            </p>
          </div>
          <VaultTransactionSteps
            steps={transactionSteps}
            currentStepIndex={currentTransactionStep}
            phase="error"
          />
          {submissionError ? (
            <Alert variant="error" hideIcon>
              {submissionError}
            </Alert>
          ) : null}
        </div>
      ) : null}

      {transactionStatus === 'success' ? (
        <VaultRequestQueuedState
          showActions={false}
          mode={mode}
          targetSettlement={targetSettlement}
          transactionHash={transactionHash}
          onClose={onClose}
          onViewRequest={onViewRequest}
        />
      ) : null}
    </Modal>
  )
}

function VaultActionPanel({
  tranche,
  liveData,
  snapshot,
  performance,
  ownerAddress,
  isConnected,
  isWrongNetwork,
  onConnect,
  onSwitchNetwork,
  isSwitchingNetwork,
  switchError,
  depositRequests,
  redeemRequests,
  onRefreshRequests,
  onViewRequests,
}: {
  tranche: TrancheDefinition
  liveData: TrancheLiveData
  snapshot: VaultsSnapshot
  performance?: CompleteVaultPerformance
  ownerAddress?: Address
  isConnected: boolean
  isWrongNetwork: boolean
  onConnect: () => void
  onSwitchNetwork: () => void
  isSwitchingNetwork: boolean
  switchError?: string
  depositRequests: VaultDepositRequest[]
  redeemRequests: VaultRedeemRequest[]
  onRefreshRequests: () => void
  onViewRequests: () => void
}) {
  const { ready: walletReady, configured: walletConfigured, connectionError: walletConnectionError } = useWalletActions()
  const config = useConfig()
  const [mode, setMode] = useState<ActionMode>('deposit')
  const [amount, setAmount] = useState('')
  const [showPreview, setShowPreview] = useState(false)
  const [reviewQuote, setReviewQuote] = useState<{
    mode: ActionMode
    amount: string
    amountRaw: bigint
    ownerAddress: Address
    inputVersion: number
    estimatedShares: number
    estimatedSharesRaw: bigint
  }>()
  const [isRefreshingQuote, setIsRefreshingQuote] = useState(false)
  const [quoteRefreshError, setQuoteRefreshError] = useState<string>()
  const [trackedOwnerAddress, setTrackedOwnerAddress] = useState(ownerAddress)
  const reviewInputKey = `${mode}:${amount}:${ownerAddress?.toLowerCase() ?? ''}`
  const reviewInputStateRef = useRef({ key: reviewInputKey, version: 0 })
  const quoteRequestId = useRef(0)
  const activeQuoteInputVersionRef = useRef<number | null>(null)
  useLayoutEffect(() => {
    if (reviewInputStateRef.current.key !== reviewInputKey) {
      reviewInputStateRef.current = {
        key: reviewInputKey,
        version: reviewInputStateRef.current.version + 1,
      }
      quoteRequestId.current += 1
      activeQuoteInputVersionRef.current = null
    }
  }, [reviewInputKey])
  const withdrawalCooldownRemaining = useWithdrawalCooldownRemaining(
    liveData.withdrawalCooldownEndsAt
  )
  const withdrawalCooldownActive = isConnected
    && (liveData.userShares ?? 0n) > 0n
    && withdrawalCooldownRemaining > 0
  const claimableDepositShares = depositRequests.reduce(
    (total, request) => total + request.claimableShares,
    0n
  )
  const directRedeemableDepositShares = depositRequests.reduce(
    (total, request) => total + request.directRedeemableShares,
    0n
  )
  const earliestClaimableDepositCooldownEndsAt = depositRequests.reduce<bigint | undefined>(
    (earliest, request) => {
      if (
        request.claimableShares === 0n
        || request.directRedeemableShares > 0n
        || request.cooldownEndsAt === undefined
      ) {
        return earliest
      }
      if (earliest === undefined || request.cooldownEndsAt < earliest) {
        return request.cooldownEndsAt
      }
      return earliest
    },
    undefined
  )
  const claimableDepositCooldownRemaining = useWithdrawalCooldownRemaining(
    earliestClaimableDepositCooldownEndsAt
  )
  const withdrawalUnavailableStatus = mode === 'withdraw'
    && liveData.maxRequestRedeem === 0n
    && isConnected
    ? getWithdrawalUnavailableStatus({
      tranche,
      liveData,
      withdrawalCooldownActive,
      withdrawalCooldownRemaining,
      depositRequests,
      redeemRequests,
      claimableDepositShares,
      directRedeemableDepositShares,
      claimableDepositCooldownRemaining,
    })
    : undefined
  const amountRaw = parseAssets(amount)
  const depositMode = getDepositMode(liveData)
  const pendingActivationTimestamp = liveData.nextRequestEpoch !== undefined
    ? Number(liveData.nextRequestEpoch * 3_600n)
    : undefined
  const vaultTransactions = useVaultTransactions({
    vaultAddress: tranche.address,
    allowance: liveData.allowance,
    showTransactionModal: false,
    onSuccess: () => {
      snapshot.refresh()
      onRefreshRequests()
    },
  })
  if (trackedOwnerAddress?.toLowerCase() !== ownerAddress?.toLowerCase()) {
    setTrackedOwnerAddress(ownerAddress)
    setReviewQuote(undefined)
    setIsRefreshingQuote(false)
    setQuoteRefreshError(undefined)
    if (!vaultTransactions.isRunning) {
      setShowPreview(false)
    }
  }
  const { data: estimatedRedeemAssets, isError: redeemEstimateError } = useReadContract({
    chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
    address: tranche.address,
    abi: TRANCHE_VAULT_READ_ABI,
    functionName: 'estimateRedeemAssets',
    args: [liveData.maxRequestRedeem ?? 0n],
    query: {
      enabled: isConnected && mode === 'withdraw' && (liveData.maxRequestRedeem ?? 0n) > 0n,
      refetchInterval: 60_000,
      staleTime: 15_000,
    },
  })
  const {
    data: quoteData,
    isLoading: isQuoteLoading,
    isFetching: isQuoteFetching,
    refetch: refetchQuote,
  } = useReadContracts({
    contracts: [
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: tranche.address,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'estimateDepositShares',
        args: [amountRaw],
      },
      {
        chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
        address: tranche.address,
        abi: TRANCHE_VAULT_READ_ABI,
        functionName: 'estimateWithdrawShares',
        args: [amountRaw],
      },
    ],
    query: {
      enabled: amountRaw > 0n,
      staleTime: 5_000,
    },
  })
  const quoteResults = quoteData as readonly ContractResult[] | undefined
  const isQuotePending = isQuoteLoading || isQuoteFetching
  const quotedSharesRaw = asBigInt(readResult(quoteResults, mode === 'deposit' ? 0 : 1))
  const estimatedShares = quotedSharesRaw === undefined
    ? undefined
    : Number(formatUnits(quotedSharesRaw, SHARE_DECIMALS))
  const positionValue = liveData.userShares !== undefined && liveData.sharePrice !== undefined
    ? Number(formatUnits(liveData.userShares, SHARE_DECIMALS)) * liveData.sharePrice
    : undefined
  const maxWithdrawalAssets = liveData.maxRequestRedeem === undefined
    ? undefined
    : liveData.maxRequestRedeem === 0n
      ? 0n
      : redeemEstimateError ? undefined : asBigInt(estimatedRedeemAssets)
  const maxAmount = mode === 'deposit' ? snapshot.walletAssets : maxWithdrawalAssets
  const exceedsAvailable = isConnected && maxAmount !== undefined && amountRaw > maxAmount
  const liveDepositLimit = depositMode === 'Open for deposits'
    ? liveData.maxRequestDeposit
    : 0n
  const depositLimitExceeded = mode === 'deposit'
    && liveDepositLimit !== undefined
    && amountRaw > liveDepositLimit
  const invalidAmount = amountRaw <= 0n
  const belowMinimumDeposit = mode === 'deposit'
    && amountRaw > 0n
    && snapshot.pool.minTrancheDepositAssets !== undefined
    && amountRaw < snapshot.pool.minTrancheDepositAssets
  const redeemLimitExceeded = mode === 'withdraw'
    && quotedSharesRaw !== undefined
    && liveData.maxRequestRedeem !== undefined
    && quotedSharesRaw > liveData.maxRequestRedeem
  const actionDataUnavailable = !snapshot.hasLivePoolData
    || !liveData.hasCoreData
    || (
      mode === 'deposit'
        ? snapshot.walletAssets === undefined || !liveData.hasDepositData
        : !liveData.hasUserData
    )
  const safetyBlocked = mode === 'deposit' && (
    liveData.poolPaused === true
    || liveData.depositEnabled === false
    || (snapshot.pool.currentTerminalDeficitAssets ?? 0n) > 0n
  )
  const depositUnavailable = mode === 'deposit'
    && depositMode !== 'Open for deposits'
  const depositUnavailableStatus = depositUnavailable
    ? getDepositUnavailableStatus(tranche, liveData, snapshot.pool)
    : undefined
  const zeroShareQuote = amountRaw > 0n && !isQuotePending && quotedSharesRaw === 0n
  const quoteUnavailable = amountRaw > 0n && !isQuotePending && (estimatedShares === undefined || quotedSharesRaw === 0n)
  const actionBlocked = actionDataUnavailable || safetyBlocked || depositUnavailable
  const needsApproval = mode === 'deposit'
    && liveData.allowance !== undefined
    && liveData.allowance < amountRaw
  const formInvalid = invalidAmount
    || exceedsAvailable
    || depositLimitExceeded
    || belowMinimumDeposit
    || redeemLimitExceeded
    || actionBlocked
    || quoteUnavailable
  const reviewQuoteMatchesForm = reviewQuote?.mode === mode
    && reviewQuote.amount === amount
    && reviewQuote.amountRaw === amountRaw
    && reviewQuote.ownerAddress.toLowerCase() === ownerAddress?.toLowerCase()
  const canSubmitTransaction = isConnected
    && !isWrongNetwork
    && !formInvalid
    && reviewQuoteMatchesForm
    && (mode === 'withdraw' || depositMode === 'Open for deposits')
  const zeroShareQuoteMessage = mode === 'deposit'
    ? 'This amount quotes 0 vault shares right now. Increase the amount or wait until deposits reopen.'
    : 'This amount quotes 0 vault shares. Increase the amount or withdraw your full balance.'
  const inputError = exceedsAvailable
    ? `Exceeds available ${mode === 'deposit' ? 'balance' : 'withdrawal limit'}.`
    : depositLimitExceeded
      ? 'Amount is above the current deposit limit.'
      : belowMinimumDeposit
        ? `The minimum vault deposit is ${formatFullAssets(snapshot.pool.minTrancheDepositAssets)} ${PERPS_SETTLEMENT_TOKEN_LABEL}.`
        : redeemLimitExceeded
          ? 'Amount is above what you can currently withdraw.'
          : zeroShareQuote
            ? zeroShareQuoteMessage
            : undefined

  useEffect(() => {
    if (liveData.withdrawalCooldownEndsAt === undefined) return undefined

    const millisecondsUntilRefresh = (
      Number(liveData.withdrawalCooldownEndsAt) * 1_000
    ) - Date.now()
    if (millisecondsUntilRefresh <= 0) return undefined

    const timeout = window.setTimeout(() => {
      snapshot.refresh()
    }, millisecondsUntilRefresh + 250)

    return () => {
      window.clearTimeout(timeout)
    }
  }, [liveData.withdrawalCooldownEndsAt, snapshot])

  const buttonLabel = !isConnected
    ? 'Connect wallet'
    : isWrongNetwork
      ? isSwitchingNetwork
        ? 'Switching network...'
        : `Switch to ${PERPS_NETWORK_NAME}`
      : mode === 'deposit' ? 'Review deposit' : 'Review withdrawal'

  function invalidateReviewState() {
    quoteRequestId.current += 1
    activeQuoteInputVersionRef.current = null
    setShowPreview(false)
    setReviewQuote(undefined)
    setIsRefreshingQuote(false)
    setQuoteRefreshError(undefined)
  }

  async function handlePrimaryAction() {
    if (!isConnected) {
      onConnect()
      return
    }

    if (isWrongNetwork) {
      onSwitchNetwork()
      return
    }

    const inputVersion = reviewInputStateRef.current.version
    if (
      formInvalid
      || !ownerAddress
      || isRefreshingQuote
      || activeQuoteInputVersionRef.current === inputVersion
    ) {
      return
    }

    const requestId = ++quoteRequestId.current
    activeQuoteInputVersionRef.current = inputVersion
    const isCurrentRequest = () => requestId === quoteRequestId.current
      && inputVersion === reviewInputStateRef.current.version
      && getAccount(config).address?.toLowerCase() === ownerAddress.toLowerCase()

    setIsRefreshingQuote(true)
    setQuoteRefreshError(undefined)

    try {
      const refreshedQuote = await refetchQuote()
      if (!isCurrentRequest()) return
      const refreshedResults = refreshedQuote.data as readonly ContractResult[] | undefined
      const refreshedSharesRaw = asBigInt(
        readResult(refreshedResults, mode === 'deposit' ? 0 : 1)
      )

      if (refreshedSharesRaw === undefined) {
        setQuoteRefreshError('The latest estimate could not be refreshed. Please try again.')
        return
      }
      if (refreshedSharesRaw === 0n) {
        setQuoteRefreshError(zeroShareQuoteMessage)
        return
      }

      setReviewQuote({
        mode,
        amount,
        amountRaw,
        ownerAddress,
        inputVersion,
        estimatedShares: Number(formatUnits(refreshedSharesRaw, SHARE_DECIMALS)),
        estimatedSharesRaw: refreshedSharesRaw,
      })
      vaultTransactions.reset()
      setShowPreview(true)
    } catch {
      if (isCurrentRequest()) {
        setQuoteRefreshError('The latest estimate could not be refreshed. Please try again.')
      }
    } finally {
      if (requestId === quoteRequestId.current) {
        activeQuoteInputVersionRef.current = null
        setIsRefreshingQuote(false)
      }
    }
  }

  function handleTransactionSubmit() {
    if (
      !showPreview
      || !reviewQuote
      || !canSubmitTransaction
      || reviewQuote.inputVersion !== reviewInputStateRef.current.version
    ) {
      return
    }

    if (getAccount(config).address?.toLowerCase() !== reviewQuote.ownerAddress.toLowerCase()) {
      invalidateReviewState()
      return
    }

    vaultTransactions.reset()
    if (reviewQuote.mode === 'deposit') {
      vaultTransactions.requestDeposit(reviewQuote.amountRaw)
    } else {
      if (reviewQuote.estimatedSharesRaw === 0n) return
      vaultTransactions.requestRedeem(reviewQuote.estimatedSharesRaw)
    }
  }

  function handlePreviewClose() {
    if (vaultTransactions.isRunning) return
    const shouldClearForm = vaultTransactions.isSuccess
    setShowPreview(false)
    setReviewQuote(undefined)
    vaultTransactions.reset()
    if (shouldClearForm) {
      setAmount('')
    }
  }

  function handleViewRequest() {
    if (vaultTransactions.isRunning) return
    setShowPreview(false)
    setAmount('')
    setReviewQuote(undefined)
    vaultTransactions.reset()
    onViewRequests()
  }

  return (
    <>
      <aside className="border border-brand-border/30 bg-surface-panel">
        <div className="border-b border-brand-border/25 panel-padding">
          <div>
            <h2 className="text-xl font-semibold text-content-primary">
              {mode === 'deposit' ? `Deposit ${PERPS_SETTLEMENT_TOKEN_LABEL}` : `Withdraw ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
            </h2>
            <p className="mt-1 text-sm text-content-secondary">{tranche.name}</p>
          </div>
        </div>

        <div className="space-y-5 panel-padding">
          <div className="border border-brand-border/30 bg-app-bg p-1">
            <div className="relative isolate grid grid-cols-2 overflow-hidden">
              <span
                aria-hidden="true"
                data-vault-mode-indicator={mode}
                className="segmented-tab-indicator pointer-events-none absolute inset-y-0 left-0 z-10 w-1/2 bg-brand-peach motion-reduce:transition-none"
                style={{
                  transform: `translate3d(${mode === 'withdraw' ? '100%' : '0%'}, 0, 0)`,
                }}
              />
              {(['deposit', 'withdraw'] as const).map((item) => {
                const selected = mode === item
                return (
                  <button
                    key={item}
                    type="button"
                    aria-pressed={selected}
                    onClick={() => {
                      setMode(item)
                      setAmount('')
                      invalidateReviewState()
                    }}
                    className={`segmented-tab-button group relative px-4 py-2 text-sm font-semibold capitalize focus-visible:outline-none motion-reduce:transition-none after:pointer-events-none after:absolute after:inset-0 after:z-20 focus-visible:after:ring-2 focus-visible:after:ring-inset focus-visible:after:ring-current ${
                      selected
                        ? 'text-app-bg'
                        : 'text-content-secondary hover:bg-[#3B212D]/60 hover:text-brand-peach'
                    }`}
                  >
                    <span className="relative z-20">{item}</span>
                  </button>
                )
              })}
            </div>
          </div>

          <TokenInput
            value={amount}
            onChange={(nextAmount) => {
              setAmount(nextAmount)
              invalidateReviewState()
            }}
            token={{ symbol: PERPS_SETTLEMENT_TOKEN_LABEL, decimals: ASSETS_DECIMALS }}
            balance={isConnected ? maxAmount : undefined}
            balanceLabel={mode === 'deposit' ? 'Wallet balance:' : 'Available to request:'}
            label={mode === 'deposit' ? 'Amount to deposit' : 'Amount to withdraw'}
            showAmountShortcuts
            error={inputError}
          />

          <div className="space-y-3 border border-brand-border/25 bg-app-bg p-4">
            <PreviewRow label="Share price" value={formatSharePrice(liveData.sharePrice)} />
            <PreviewRow
              label={
                mode === 'withdraw'
                  ? 'Estimated shares used'
                  : 'Estimated shares you’ll receive'
              }
              value={
                isQuotePending
                  ? 'Updating estimate...'
                  : estimatedShares === undefined
                    ? '--'
                    : (
                      <TokenAmount
                        amount={ESTIMATED_SHARES_FORMATTER.format(estimatedShares)}
                        token={tranche.token}
                      />
                    )
              }
            />
            {mode === 'deposit' ? (
              <>
                <PreviewRow label="Deposit status" value={depositMode} />
                <PreviewRow
                  label="Expected processing"
                  value={
                    pendingActivationTimestamp === undefined
                      ? 'Next processing time'
                      : CHART_TIMESTAMP_FORMATTER.format(new Date(pendingActivationTimestamp * 1_000))
                  }
                />
              </>
            ) : (
              <>
                <PreviewRow
                  label="Estimated position value"
                  value={positionValue === undefined
                    ? '--'
                    : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={POSITION_EXACT_FORMATTER.format(positionValue)} />}
                />
                <PreviewRow
                  label={`Estimated ${PERPS_SETTLEMENT_TOKEN_LABEL} you’ll receive`}
                  value={<TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={amount || '0.00'} />}
                />
                <PreviewRow label="Processing" value="Processed hourly; Senior withdrawals are funded first" />
              </>
            )}
            {performance ? (
              <PreviewRow
                label="7d realized APY"
                value={formatSignedPercent(performance.apy7d)}
                valueClassName={performanceValueClassName(performance.apy7d)}
              />
            ) : null}
            <PreviewRow
              label="Temporary pricing fee"
              value={liveData.frozenLpFeeBps === undefined || snapshot.pool.oracleFrozen === undefined
                ? 'State unavailable'
                : snapshot.pool.oracleFrozen
                  ? `${(Number(liveData.frozenLpFeeBps) / 100).toFixed(2)}% active`
                  : 'Inactive'}
              valueClassName={snapshot.pool.oracleFrozen === true ? 'text-brand-orange' : 'text-content-primary'}
            />
          </div>

          {mode === 'deposit' && depositMode === 'Open for deposits' ? (
            <Alert variant="info" title="This deposit is processed hourly">
              The vault holds your {PERPS_SETTLEMENT_TOKEN_LABEL} immediately. You can cancel before it is processed.
              Once your shares are ready, move them to your wallet from Your position.
            </Alert>
          ) : null}

          {depositUnavailableStatus ? (
            <Alert variant="warning" title="Deposits unavailable">
              <p>{depositUnavailableStatus.reason}</p>
              <p className="mt-2">
                <span className="font-semibold">Available again:</span>{' '}
                {depositUnavailableStatus.availability}
              </p>
            </Alert>
          ) : null}

          {withdrawalUnavailableStatus ? (
            <Alert
              variant={withdrawalUnavailableStatus.variant}
              title={withdrawalUnavailableStatus.title}
            >
              {withdrawalUnavailableStatus.body}
            </Alert>
          ) : null}

          {mode === 'withdraw'
            && snapshot.pool.oracleFrozen === true
            && liveData.frozenLpFeeBps !== undefined ? (
              <Alert variant="warning" title="Temporary withdrawal surcharge active">
                A temporary {(Number(liveData.frozenLpFeeBps) / 100).toFixed(2)}% fee is active
                because live market pricing is unavailable. If it is still active when your
                withdrawal is processed, more shares will be needed. Unless the withdrawal is
                urgent, wait for live pricing to return.
              </Alert>
            ) : null}

          <Button
            type="button"
            className="w-full"
            variant={mode === 'withdraw' ? 'secondary' : 'primary'}
            onClick={() => {
              void handlePrimaryAction()
            }}
            isLoading={
              (isSwitchingNetwork && isWrongNetwork)
              || (isConnected && !isWrongNetwork && (isQuotePending || isRefreshingQuote))
            }
            disabled={
              (!isConnected && (!walletReady || !walletConfigured)) ||
              (isConnected &&
              !isWrongNetwork &&
              formInvalid)
            }
            analyticsId={`vault_${mode}_reviewed`}
            analyticsSurface="vaults"
            analyticsProperties={{ tranche: tranche.id }}
          >
            {buttonLabel}
          </Button>

          {actionDataUnavailable && mode !== 'deposit' ? (
            <p className="text-xs leading-5 text-brand-orange">
              Some live pool, vault, or wallet data is unavailable, so the preview is disabled.
            </p>
          ) : null}
          {!isConnected && (!walletConfigured || !walletReady) ? (
            <p role="status" className="text-xs leading-5 text-content-secondary">
              {!walletConfigured ? 'Wallet connection is not configured for this deployment.' : walletConnectionError ?? 'Preparing wallet connection…'}
            </p>
          ) : null}
          {switchError ? <p className="text-xs leading-5 text-brand-orange">{switchError}</p> : null}
          {quoteRefreshError ? (
            <p className="text-xs leading-5 text-brand-orange">{quoteRefreshError}</p>
          ) : null}
          {vaultTransactions.error ? (
            <p className="text-xs leading-5 text-brand-orange">{vaultTransactions.error}</p>
          ) : null}

          <p className="text-xs leading-5 text-content-secondary">
            Vault shares can rise or fall in value. A displayed position is not a promise of
            an immediate withdrawal, and recent APY is not a forecast.
          </p>
        </div>

        {depositRequests.length + redeemRequests.length > 0 ? (
          <div className="border-t border-brand-border/30 panel-padding">
            <div className="flex items-start justify-between gap-3">
              <div>
                <p className="text-xs font-semibold uppercase tracking-[0.14em] text-content-secondary">
                  Your pending activity
                </p>
                <p className="mt-1 text-lg font-semibold text-content-primary">
                  {depositRequests.length + redeemRequests.length} pending{' '}
                  {depositRequests.length + redeemRequests.length === 1 ? 'item' : 'items'}
                </p>
                <p className="mt-1 text-xs leading-5 text-content-secondary">
                  {depositRequests.length} deposit · {redeemRequests.length} withdrawal
                </p>
              </div>
              <Badge variant={depositRequests.some(({ claimableShares }) => claimableShares > 0n)
                || redeemRequests.some(({ claimableAssets, refundPending }) => (
                  claimableAssets > 0n || refundPending
                )) ? 'success' : 'warning'}>
                {depositRequests.some(({ claimableShares }) => claimableShares > 0n)
                  || redeemRequests.some(({ claimableAssets, refundPending }) => (
                    claimableAssets > 0n || refundPending
                  ))
                  ? 'Action needed'
                  : 'In progress'}
              </Badge>
            </div>
            <Button
              type="button"
              variant="secondary"
              className="mt-4 w-full"
              onClick={onViewRequests}
            >
              Review pending activity
            </Button>
          </div>
        ) : null}
      </aside>

      <VaultPreviewModal
        isOpen={showPreview && (reviewQuoteMatchesForm || vaultTransactions.status !== 'idle')}
        onClose={handlePreviewClose}
        onReset={vaultTransactions.reset}
        onViewRequest={handleViewRequest}
        mode={reviewQuote?.mode ?? mode}
        tranche={tranche}
        amount={reviewQuote?.amount ?? amount}
        estimatedShares={reviewQuote?.estimatedShares}
        depositMode={depositMode}
        sharePrice={liveData.sharePrice}
        performance={performance}
        oracleFrozen={snapshot.pool.oracleFrozen}
        pendingActivationTimestamp={pendingActivationTimestamp}
        canSubmit={canSubmitTransaction}
        needsApproval={needsApproval}
        transactionStatus={vaultTransactions.status}
        transactionPhase={vaultTransactions.phase}
        transactionSteps={vaultTransactions.steps}
        currentTransactionStep={vaultTransactions.currentStepIndex}
        transactionHash={vaultTransactions.hash}
        onSubmit={handleTransactionSubmit}
        submissionError={vaultTransactions.error}
      />
    </>
  )
}

interface VaultDetailProps {
  tranche: TrancheDefinition
  snapshot: VaultsSnapshot
  history?: VaultHistory
  assetHistory?: VaultHistory
  assetHistoryLoading?: boolean
  assetHistoryError?: boolean
  ownerAddress?: Address
  isConnected: boolean
  isWrongNetwork: boolean
  onConnect: () => void
  onSwitchNetwork: () => void
  isSwitchingNetwork: boolean
  switchError?: string
}

type VaultDetailViewProps = VaultDetailProps & {
  vaultActivity: VaultActivityViewState
  vaultRequests: VaultRequestsViewState
  epochCountdownSeconds?: number
}

function VaultDetail({
  ownerAddress,
  ...viewProps
}: VaultDetailProps) {
  const { snapshot, tranche } = viewProps
  const liveData = snapshot.tranches[tranche.id]
  const vaultActivity = useVaultActivity({
    seniorTotalAssets: snapshot.tranches.senior.totalAssets,
    seniorEffectiveSupply: snapshot.tranches.senior.effectiveTotalSupply
      ?? snapshot.tranches.senior.totalSupply,
    juniorTotalAssets: snapshot.tranches.junior.totalAssets,
    juniorEffectiveSupply: snapshot.tranches.junior.effectiveTotalSupply
      ?? snapshot.tranches.junior.totalSupply,
  })
  const vaultRequests = useVaultRequests({
    controller: ownerAddress,
    isSenior: tranche.id === 'senior',
    currentEpoch: liveData.currentEpoch,
  })

  return (
    <VaultDetailView
      {...viewProps}
      ownerAddress={ownerAddress}
      vaultActivity={vaultActivity}
      vaultRequests={vaultRequests}
    />
  )
}

export function VaultDetailView({
  assetHistory,
  assetHistoryLoading,
  assetHistoryError,
  tranche,
  snapshot,
  history,
  ownerAddress,
  isConnected,
  isWrongNetwork,
  onConnect,
  onSwitchNetwork,
  isSwitchingNetwork,
  switchError,
  vaultActivity,
  vaultRequests,
  epochCountdownSeconds,
}: VaultDetailViewProps) {
  const [activeSection, setActiveSection] = useState<DetailSectionId>('overview')
  const stickyHeaderHeight = useStickyHeaderHeight()
  const stickyElementTop = stickyHeaderHeight + STICKY_ELEMENT_GAP_PX
  const sectionScrollOffset = stickyElementTop + SECTION_NAV_HEIGHT_PX
  const liveData = snapshot.tranches[tranche.id]
  const performance = useMemo(
    () => getCompleteVaultPerformance(history, tranche.id),
    [history, tranche.id],
  )
  const showPerformance = performance !== undefined || assetHistoryLoading === true
  const poolWithdrawCap = tranche.id === 'senior'
    ? snapshot.pool.seniorPoolWithdrawCapAssets
    : snapshot.pool.juniorPoolWithdrawCapAssets
  const sections = useMemo<{ id: DetailSectionId; anchor: string; label: string }[]>(() => [
    { id: 'overview', anchor: 'overview', label: 'Overview' },
    ...(tranche.id === 'junior'
      ? [{ id: 'market-exposure' as const, anchor: 'market-exposure', label: 'Market exposure' }]
      : []),
    ...(showPerformance
      ? [{ id: 'performance' as const, anchor: 'performance', label: 'Performance' }]
      : []),
    { id: 'position', anchor: 'your-position', label: 'Your position' },
    { id: 'activity', anchor: 'activity', label: 'Activity' },
  ], [showPerformance, tranche.id])

  function scrollToSection(sectionId: DetailSectionId) {
    const section = sections.find((candidate) => candidate.id === sectionId)
    if (!section) return

    setActiveSection(section.id)
    document.getElementById(section.anchor)?.scrollIntoView({
      behavior: 'smooth',
      block: 'start',
    })
    window.history.replaceState(window.history.state, '', `#${section.anchor}`)
  }

  useEffect(() => {
    const updateActiveSection = () => {
      let nextSection = sections[0]
      const currentScrollTop = window.scrollY
      const maximumScrollTop = Math.max(
        document.documentElement.scrollHeight - window.innerHeight,
        0,
      )

      for (const section of sections) {
        const element = document.getElementById(section.anchor)
        if (!element) continue

        const sectionViewportTop = element.getBoundingClientRect().top
        const sectionTop = sectionViewportTop + currentScrollTop
        const activationScrollTop = Math.min(
          Math.max(sectionTop - sectionScrollOffset, 0),
          maximumScrollTop,
        )

        if (maximumScrollTop > 0) {
          if (currentScrollTop < activationScrollTop) break
        } else if (sectionViewportTop > sectionScrollOffset) {
          break
        }
        nextSection = section
      }
      setActiveSection((current) => (current === nextSection.id ? current : nextSection.id))
    }

    const initialUpdateFrame = window.requestAnimationFrame(updateActiveSection)
    window.addEventListener('scroll', updateActiveSection, { passive: true })
    window.addEventListener('resize', updateActiveSection)

    return () => {
      window.cancelAnimationFrame(initialUpdateFrame)
      window.removeEventListener('scroll', updateActiveSection)
      window.removeEventListener('resize', updateActiveSection)
    }
  }, [sectionScrollOffset, sections])

  return (
    <div className="page-stack">
      <Link
        to="/vaults"
        className="group inline-flex items-center gap-2 text-sm font-semibold text-content-secondary transition-colors hover:text-brand-peach"
      >
        <span className="material-symbols-outlined text-lg">arrow_back</span>
        <span className="button-underline-label">All vaults</span>
      </Link>

      <section className="border border-brand-border/30 bg-surface-panel">
        <div className="flex flex-col gap-6 border-b border-brand-border/25 panel-padding lg:flex-row lg:items-start lg:justify-between">
          <div className="flex min-w-0 items-start gap-4">
            <TrancheMark tranche={tranche} />
            <div className="min-w-0">
              <div className="flex flex-wrap items-center gap-2">
                <p className="text-xs font-semibold uppercase tracking-[0.16em] text-content-secondary">
                  {tranche.eyebrow}
                </p>
              </div>
              <h1 className="mt-2 text-3xl font-semibold text-content-primary">{tranche.name}</h1>
              <p className="mt-3 max-w-3xl text-sm leading-6 text-content-secondary">
                {tranche.description}
              </p>
              <div className="mt-4 flex flex-wrap items-center gap-3 text-xs text-content-secondary">
                <InsightsLinkButton
                  href={getInsightsProtocolContractDetailUrl(tranche.insightsContractKey)}
                  size="sm"
                  className="font-mono"
                >
                  {formatAddress(tranche.address)}
                </InsightsLinkButton>
              </div>
            </div>
          </div>
        </div>

        <dl className={`grid grid-cols-2 gap-x-4 gap-y-6 panel-padding ${
          showPerformance ? 'lg:grid-cols-5' : 'lg:grid-cols-4'
        }`}>
          <PoolStat
            label="Current vault value"
            value={formatCompactUsd(liveData.totalAssets)}
            subvalue={tranche.id === 'senior'
              ? (
                <span>
                  Current Senior capacity: {formatVaultLimit(
                    snapshot.pool.seniorDepositCapacityAssets
                  )}
                </span>
              )
              : liveData.maxRequestDeposit === undefined
                ? 'Current deposit limit unavailable'
                : (
                  <span>
                    Current deposit limit: {formatVaultLimit(liveData.maxRequestDeposit)}
                  </span>
                )}
            tooltip="The current estimated value of this vault. It can rise or fall and is not the same as cumulative deposits."
          />
          {showPerformance ? (
            <PoolStat
              label="7d realized APY"
              value={performance ? formatSignedPercent(performance.apy7d) : '--'}
              subvalue={`${performance ? formatSignedPercent(performance.return7d) : '--'} actual 7d return`}
              valueClassName={performance ? performanceValueClassName(performance.apy7d) : 'text-content-secondary'}
              tooltip="Annualized historical return calculated from share prices recorded over the last seven days."
            />
          ) : null}
          <PoolStat
            label="Share price"
            value={formatSharePrice(liveData.sharePrice)}
            subvalue={<TokenAmount amount="1" token={tranche.token} />}
          />
          <PoolStat
            label="Estimated withdrawal liquidity"
            value={formatCompactUsd(poolWithdrawCap)}
            subvalue={tranche.withdrawalPriority}
          />
          <PoolStat
            label="How returns work"
            value={tranche.targetReturn}
            subvalue={(
              <>
                {tranche.returnModel}.{' '}
                <DocsLink
                  href={DOCS_LINKS.poolLiquidity.href}
                  title={DOCS_LINKS.poolLiquidity.title}
                >
                  {DOCS_LINKS.poolLiquidity.title}
                </DocsLink>
              </>
            )}
          />
        </dl>
      </section>

      {liveData.lpEpochSettlementPaused === true ? (
        <Alert variant="warning" title="Hourly processing paused">
          You can still submit deposits or withdrawals, move ready funds to your wallet, cancel
          pending activity, and return available funds or shares. New deposits will not start
          earning and withdrawals will not receive new funds until hourly processing resumes.
        </Alert>
      ) : null}

      <div className="grid items-start gap-6 lg:grid-cols-[minmax(0,1fr)_360px]">
        <nav
          aria-label={`${tranche.name} page sections`}
          className="relative sticky z-10 min-w-0 border border-brand-border/30 bg-app-bg px-4 before:pointer-events-none before:absolute before:-left-px before:-right-px before:bottom-[calc(100%+1px)] before:h-4 before:bg-app-bg before:content-[''] lg:col-start-1"
          style={{ top: stickyElementTop }}
        >
          <div className="vault-section-nav flex items-stretch gap-6 overflow-x-auto">
            <span className="hidden shrink-0 items-center border-r border-brand-border/25 pr-6 text-[10px] font-semibold uppercase tracking-[0.16em] text-content-secondary sm:flex">
              On this page
            </span>
            {sections.map((section, index) => (
              <button
                key={section.id}
                type="button"
                disabled={section.id === 'performance' && !performance}
                aria-current={activeSection === section.id ? 'location' : undefined}
                aria-controls={section.id === 'performance' && !performance ? undefined : section.anchor}
                onClick={() => {
                  scrollToSection(section.id)
                }}
                className={`group relative flex shrink-0 items-center gap-2 py-3 text-sm font-semibold transition-colors disabled:invisible after:absolute after:inset-x-0 after:bottom-0 after:h-0.5 after:origin-left after:transition-transform ${
                  activeSection === section.id
                    ? 'text-content-primary after:scale-x-100 after:bg-brand-peach'
                    : 'text-content-secondary after:scale-x-0 after:bg-brand-peach hover:text-brand-peach hover:after:scale-x-100'
                }`}
              >
                <span aria-hidden="true" className={`font-mono text-[10px] ${
                  activeSection === section.id ? 'text-brand-peach' : 'text-content-secondary/70'
                }`}>
                  {String(index + 1).padStart(2, '0')}
                </span>
                <span>{section.label}</span>
              </button>
            ))}
          </div>
        </nav>

        <section
          id="overview"
          data-vault-detail-section="overview"
          aria-labelledby={`vault-section-heading-${tranche.id}-overview`}
          className="min-w-0 space-y-4 lg:col-start-1"
          style={{ scrollMarginTop: sectionScrollOffset }}
        >
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.16em] text-content-secondary">
              Vault details
            </p>
            <h2
              id={`vault-section-heading-${tranche.id}-overview`}
              className="mt-1 text-2xl font-semibold text-content-primary"
            >
              Overview
            </h2>
          </div>
          <OverviewTab
            tranche={tranche}
            liveData={liveData}
            snapshot={snapshot}
            isConnected={isConnected}
            epochCountdownSeconds={epochCountdownSeconds}
          />
        </section>

        {tranche.id === 'junior' && (
          <JuniorMarketExposure pool={snapshot.pool} scrollMarginTop={sectionScrollOffset} className="min-w-0 lg:col-start-1" />
        )}

        {performance ? (
          <section
            id="performance"
            data-vault-detail-section="performance"
            aria-labelledby={`vault-section-heading-${tranche.id}-performance`}
            className="min-w-0 space-y-4 lg:col-span-2"
            style={{ scrollMarginTop: sectionScrollOffset }}
          >
            <div>
              <p className="text-xs font-semibold uppercase tracking-[0.16em] text-content-secondary">
                Historical results
              </p>
              <h2
                id={`vault-section-heading-${tranche.id}-performance`}
                className="mt-1 text-2xl font-semibold text-content-primary"
              >
                Performance
              </h2>
            </div>
            <PerformanceTab tranche={tranche} performance={performance} history={history} isHistoryError={assetHistoryError} />
          </section>
        ) : null}

        <section
          id="your-position"
          data-vault-detail-section="activity"
          aria-labelledby={`vault-section-heading-${tranche.id}-activity`}
          className="min-w-0 space-y-4 lg:col-span-2"
          style={{ scrollMarginTop: sectionScrollOffset }}
        >
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.16em] text-content-secondary">
              Wallet and pending activity
            </p>
            <h2
              id={`vault-section-heading-${tranche.id}-activity`}
              className="mt-1 text-2xl font-semibold text-content-primary"
            >
              Your position
            </h2>
          </div>
          <ActivityTab
            tranche={tranche}
            liveData={liveData}
            snapshot={snapshot}
            isConnected={isConnected}
            isWrongNetwork={isWrongNetwork}
            depositRequests={vaultRequests.depositRequests}
            redeemRequests={vaultRequests.redeemRequests}
            requestsLoading={vaultRequests.isLoading}
            requestDiscoveryError={vaultRequests.discoveryError}
            requestDiscoveryStale={vaultRequests.discoveryStale}
            onRefreshRequests={vaultRequests.refresh}
            onSwitchNetwork={onSwitchNetwork}
          />
        </section>
        <div className={`min-w-0 lg:col-start-2 lg:row-start-1 lg:self-stretch ${
          tranche.id === 'junior' ? 'lg:row-span-3' : 'lg:row-span-2'
        }`}>
          <div className="lg:sticky" style={{ top: stickyElementTop }}>
            <VaultActionPanel
              key={tranche.id}
              tranche={tranche}
              liveData={liveData}
              snapshot={snapshot}
              performance={performance}
              ownerAddress={ownerAddress}
              isConnected={isConnected}
              isWrongNetwork={isWrongNetwork}
              onConnect={onConnect}
              onSwitchNetwork={onSwitchNetwork}
              isSwitchingNetwork={isSwitchingNetwork}
              switchError={switchError}
              depositRequests={vaultRequests.depositRequests}
              redeemRequests={vaultRequests.redeemRequests}
              onRefreshRequests={vaultRequests.refresh}
              onViewRequests={() => {
                scrollToSection('position')
              }}
            />
          </div>
        </div>
      </div>

      <VaultActivitySection
        assetHistory={assetHistory}
        assetHistoryLoading={assetHistoryLoading}
        assetHistoryError={assetHistoryError}
        holders={vaultActivity.holders}
        activity={vaultActivity.activity}
        tranche={tranche.id}
        scrollMarginTop={sectionScrollOffset}
        isLoading={vaultActivity.isLoading}
        isError={vaultActivity.isError}
        isStale={vaultActivity.isStale}
      />
    </div>
  )
}

function InvalidVault() {
  return (
    <div className="mx-auto max-w-2xl border border-brand-border/30 bg-surface-panel p-8 text-center">
      <span className="material-symbols-outlined text-5xl text-brand-orange">search_off</span>
      <h1 className="mt-4 text-2xl font-semibold text-content-primary">Vault not found</h1>
      <p className="mt-2 text-sm leading-6 text-content-secondary">
        Plether currently exposes the Senior and Junior {PERPS_SETTLEMENT_TOKEN_LABEL} vaults.
      </p>
      <Link
        to="/vaults"
        className="group mt-6 inline-flex items-center gap-2 border border-brand-peach bg-brand-peach px-4 py-2 text-sm font-semibold text-app-bg transition-[color,background-color,border-color] duration-[260ms] ease-[cubic-bezier(0.22,1,0.36,1)] hover:bg-app-bg hover:text-brand-peach motion-reduce:transition-none"
      >
        <span className="button-underline-label">View all vaults</span>
      </Link>
    </div>
  )
}

export function Vaults() {
  return PERPS_RELEASE_IS_DEPLOYED ? <LiveVaults /> : <PerpsDeploymentPending />
}

function LiveVaults() {
  const { connect, ready: walletReady, configured: walletConfigured } = useWalletActions()
  const analyticsConsent = useSettingsStore((state) => state.analyticsConsent)
  const trackedPageViewRef = useRef(false)
  const { trancheId } = useParams()

  useEffect(() => {
    if (analyticsConsent !== 'granted' || trackedPageViewRef.current) return
    trackedPageViewRef.current = true
    trackVaultsEvent('page viewed')
  }, [analyticsConsent])
  const { address, isConnected } = useAccount()
  const chainId = useChainId()
  const {
    switchToArbitrumSepolia,
    isSwitching,
    switchError,
    clearSwitchError,
  } = useSwitchToArbitrumSepolia()
  const snapshot = useVaultsSnapshot(address)
  const vaultHistoryQuery = usePerpsVaultHistory()
  const vaultHistory = vaultHistoryQuery.data?.data
  const selectedTranche = trancheId === 'senior' || trancheId === 'junior'
    ? TRANCHES[trancheId]
    : undefined
  const isWrongNetwork = isConnected && chainId !== PERPS_ARBITRUM_SEPOLIA_CHAIN_ID

  function openWallet() {
    clearSwitchError()
    if (walletReady && walletConfigured) connect()
  }

  if (trancheId && !selectedTranche) {
    return <InvalidVault />
  }

  if (!selectedTranche) {
    return <VaultsOverview snapshot={snapshot} history={vaultHistory} historyLoading={vaultHistoryQuery.isLoading} />
  }

  return (
    <VaultDetail
      tranche={selectedTranche}
      snapshot={snapshot}
      history={vaultHistory}
      assetHistory={vaultHistory}
      assetHistoryLoading={vaultHistoryQuery.isLoading}
      assetHistoryError={vaultHistoryQuery.isError}
      ownerAddress={address}
      isConnected={isConnected}
      isWrongNetwork={isWrongNetwork}
      onConnect={openWallet}
      onSwitchNetwork={() => {
        void switchToArbitrumSepolia()
      }}
      isSwitchingNetwork={isSwitching}
      switchError={switchError ?? undefined}
    />
  )
}

export default Vaults
