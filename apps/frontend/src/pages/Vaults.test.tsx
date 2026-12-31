import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { renderToString } from 'react-dom/server'
import { decodeFunctionResult, encodeFunctionResult, type Abi } from 'viem'
import canonicalAbis from '../contracts/__tests__/fixtures/perps-canonical-source-abis.json'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { Vaults } from './Vaults'
import { PERPS_ARBITRUM_SEPOLIA } from '../contracts/perpsAddresses'

vi.mock('../contracts/perpsAddresses', async (importOriginal) => {
  const actual = await importOriginal<typeof import('../contracts/perpsAddresses')>()
  const { default: fixture } = await import('../contracts/__tests__/fixtures/perps-canonical-release.json')
  return {
    ...actual,
    PERPS_RELEASE_IS_DEPLOYED: true,
    PERPS_ARBITRUM_SEPOLIA: {
      ...actual.PERPS_ARBITRUM_SEPOLIA,
      housePool: fixture.contracts.housePool.address,
      seniorVault: fixture.contracts.seniorVault.address,
      juniorVault: fixture.contracts.juniorVault.address,
    },
  }
})

const mocks = vi.hoisted(() => ({
  account: {
    address: undefined as `0x${string}` | undefined,
    isConnected: false,
  },
  connectWallet: vi.fn(),
  walletReady: true,
  walletConfigured: true,
  chainId: 421614,
  clearSwitchError: vi.fn(),
  quoteContractsData: undefined as readonly {
    status: 'failure' | 'success'
    result?: unknown
  }[] | undefined,
  quoteSharesForAmount: undefined as ((amount: bigint) => bigint) | undefined,
  quoteRefetch: vi.fn(),
  redeemAssetsData: undefined as bigint | undefined,
  redeemAssetsError: false,
  redeemAssetsArgs: vi.fn(),
  readContractsArgs: vi.fn(),
  readContractsData: undefined as readonly {
    status: 'failure' | 'success'
    result?: unknown
  }[] | undefined,
  refetch: vi.fn(),
  depositRequests: [] as {
    requestId: bigint
    targetTimestamp: number
    activationTimestamp?: number
    cooldownEndsAt?: bigint
    directRedeemableShares: bigint
    pendingAssets: bigint
    pendingSharesEstimate: bigint
    claimableAssets: bigint
    claimableShares: bigint
    refundableAssets: bigint
    matured: boolean
  }[],
  redeemRequests: [] as {
    requestId: bigint
    targetTimestamp: number
    pendingShares: bigint
    pendingAssetsEstimate: bigint
    claimableShares: bigint
    claimableAssets: bigint
    refundableShares: bigint
    refundPending: boolean
    matured: boolean
  }[],
  pendingRefresh: vi.fn(),
  pendingDiscoveryError: false,
  vaultHolders: [] as {
    address: `0x${string}`
    currentNavAssets: bigint
    shareOfVaultNav: number
    seniorNavAssets: bigint
    juniorNavAssets: bigint
  }[],
  vaultOverviewActivity: [] as {
    id: string
    kind: 'deposit' | 'withdraw'
    tranche: 'senior' | 'junior'
    account: `0x${string}`
    requestId: bigint
    amountAssets?: bigint
    shares?: bigint
    amountIsEstimate: boolean
    timestamp: string
    blockNumber: number
    transactionHash: `0x${string}`
  }[],
  vaultHistoryLoading: false,
  vaultHistory: undefined as {
    range: '7d'
    intervalSeconds: 3600
    deployment: {
      chainId: number
      housePool: string
      seniorVault: string
      juniorVault: string
    }
    coverage: { start: number | null; end: number | null; complete: boolean }
    senior: {
      apy7d: number | null
      return7d: number | null
      points: {
        timestamp: number
        blockNumber: string
        markFresh: boolean
        sharePrice: string
        totalAssets: string
        totalSupply: string
      }[]
    }
    junior: {
      apy7d: number | null
      return7d: number | null
      points: {
        timestamp: number
        blockNumber: string
        markFresh: boolean
        sharePrice: string
        totalAssets: string
        totalSupply: string
      }[]
    }
  } | undefined,
  switchToArbitrumSepolia: vi.fn(),
  vaultCancelPendingDeposit: vi.fn(),
  vaultCancelRedeemRequest: vi.fn(),
  vaultClaimDepositShares: vi.fn(),
  vaultClaimRedeem: vi.fn(),
  vaultClaimRedeemRefund: vi.fn(),
  vaultRequestDeposit: vi.fn(),
  vaultRequestRedeem: vi.fn(),
  vaultRequestRedeemFromClaimableDeposit: vi.fn(),
  vaultReset: vi.fn(),
  vaultIsRunning: false,
  vaultStatus: 'idle' as 'idle' | 'running' | 'success' | 'error',
  scrollIntoView: vi.fn(),
}))

vi.mock('@wagmi/core', async (importOriginal) => ({
  ...await importOriginal<typeof import('@wagmi/core')>(),
  getAccount: () => ({ address: mocks.account.address }),
}))

vi.mock('wagmi', () => ({
  useAccount: () => mocks.account,
  useConfig: () => ({}),
  useChainId: () => mocks.chainId,
  useReadContracts: (args: unknown) => {
    mocks.readContractsArgs(args)
    const config = args as {
      contracts?: readonly {
        functionName?: string
        args?: readonly unknown[]
      }[]
    }
    const isQuoteRead = config.contracts?.[0]?.functionName === 'estimateDepositShares'
    const quotedAmount = config.contracts?.[1]?.args?.[0]

    return {
      data: isQuoteRead
        ? mocks.quoteSharesForAmount && typeof quotedAmount === 'bigint'
          ? [success(0n), success(mocks.quoteSharesForAmount(quotedAmount))]
          : mocks.quoteContractsData
        : mocks.readContractsData,
      isLoading: false,
      refetch: isQuoteRead ? mocks.quoteRefetch : mocks.refetch,
    }
  },
  useReadContract: (args: unknown) => {
    mocks.redeemAssetsArgs(args)
    return { data: mocks.redeemAssetsData, isError: mocks.redeemAssetsError }
  },
}))

vi.mock('../wallet/useWalletActions', () => ({
  useWalletActions: () => ({
    connect: mocks.connectWallet,
    ready: mocks.walletReady,
    configured: mocks.walletConfigured,
  }),
}))

vi.mock('../api', () => ({
  usePerpsVaultHistory: () => ({
    data: mocks.vaultHistory === undefined ? undefined : { data: mocks.vaultHistory },
    isLoading: mocks.vaultHistoryLoading,
  }),
}))

vi.mock('../hooks/useVaultActivity', () => ({
  useVaultActivity: () => ({
    holders: mocks.vaultHolders,
    activity: mocks.vaultOverviewActivity,
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  }),
}))

vi.mock('../hooks/useVaultRequests', () => ({
  useVaultRequests: () => ({
    depositRequests: mocks.depositRequests,
    redeemRequests: mocks.redeemRequests,
    isLoading: false,
    discoveryError: mocks.pendingDiscoveryError,
    refresh: mocks.pendingRefresh,
  }),
}))

vi.mock('../hooks/useSwitchToArbitrumSepolia', () => ({
  useSwitchToArbitrumSepolia: () => ({
    switchToArbitrumSepolia: mocks.switchToArbitrumSepolia,
    isSwitching: false,
    switchError: null,
    clearSwitchError: mocks.clearSwitchError,
  }),
}))

vi.mock('../hooks/useVaultTransactions', () => ({
  useVaultTransactions: () => ({
    requestDeposit: mocks.vaultRequestDeposit,
    requestRedeem: mocks.vaultRequestRedeem,
    requestRedeemFromClaimableDeposit: mocks.vaultRequestRedeemFromClaimableDeposit,
    cancelPendingDeposit: mocks.vaultCancelPendingDeposit,
    cancelRedeemRequest: mocks.vaultCancelRedeemRequest,
    claimDepositShares: mocks.vaultClaimDepositShares,
    claimRedeem: mocks.vaultClaimRedeem,
    claimRedeemRefund: mocks.vaultClaimRedeemRefund,
    isRunning: mocks.vaultIsRunning,
    isSuccess: mocks.vaultStatus === 'success',
    isError: mocks.vaultStatus === 'error',
    status: mocks.vaultStatus,
    phase: 'idle',
    steps: [],
    currentStepIndex: -1,
    hash: null,
    error: null,
    reset: mocks.vaultReset,
  }),
}))

function renderVaults(path = '/vaults') {
  return render(
    <MemoryRouter initialEntries={[path]}>
      <Routes>
        <Route path="/vaults" element={<Vaults />} />
        <Route path="/vaults/:trancheId" element={<Vaults />} />
      </Routes>
    </MemoryRouter>
  )
}

function assets(value: number): bigint {
  return BigInt(value) * 1_000_000n
}

function shares(value: number): bigint {
  return BigInt(value) * 1_000_000_000n
}

function success(result: unknown) {
  return { status: 'success' as const, result }
}

function pendingQuote() {
  let resolve!: (shareCount: bigint) => void
  const promise = new Promise<{ data: ReturnType<typeof success>[] }>((done) => {
    resolve = (shareCount) => done({ data: [success(shareCount), success(shareCount)] })
  })
  return { promise, resolve }
}

// Encode against the independent compiled-source fixture before wagmi's decode
// boundary. A uint8 phase must arrive as a number, not a hand-written bigint.
function protocolStatusFixture(settlementPaused: boolean) {
  const abi = canonicalAbis.PERPS_PUBLIC_LENS_ABI as Abi
  return decodeFunctionResult({
    abi, functionName: 'getProtocolStatus',
    data: encodeFunctionResult({
      abi, functionName: 'getProtocolStatus',
      result: {
        phase: 1, lastMarkPrice: 100_000_000n, lastMarkTime: 1_800_000_000n,
        oracleFrozen: false, fadWindow: false, tradingActive: true,
        withdrawalLive: true, lpEpochSettlementPaused: settlementPaused,
      },
    }),
  })
}

function liveReadFixture({
  degradedMode = false,
  markFresh = true,
  oracleFrozen = false,
  terminalDeficit = 0,
  juniorMaxRequestDeposit = 10_000,
  seniorHighWaterMark = 72_000_000,
  seniorMaxRequestDeposit = 10_000,
  seniorPrincipal = 70_000_000,
  settlementPaused = false,
  poolPaused = false,
  juniorMaintenanceFeeAprBps = 200,
  juniorPendingMaintenanceFeeShares = 0,
  seniorUserShares = 250,
  seniorMaxRequestRedeem = seniorUserShares,
  seniorLastDepositTime = 0,
  seniorWithdrawalCooldown = 3_600,
  seniorRateBps = 800,
  juniorUserShares = 100,
  juniorMaxRequestRedeem = juniorUserShares,
  juniorWithdrawEnabled = true,
  juniorLastDepositTime = 0,
  juniorWithdrawalCooldown = 3_600,
  walletAssets = 1_000,
}: {
  degradedMode?: boolean
  markFresh?: boolean
  oracleFrozen?: boolean
  terminalDeficit?: number
  juniorMaxRequestDeposit?: number
  seniorHighWaterMark?: number
  seniorMaxRequestDeposit?: number
  seniorPrincipal?: number
  settlementPaused?: boolean
  poolPaused?: boolean
  juniorMaintenanceFeeAprBps?: number
  juniorPendingMaintenanceFeeShares?: number
  seniorUserShares?: number
  seniorMaxRequestRedeem?: number
  seniorLastDepositTime?: number
  seniorWithdrawalCooldown?: number
  seniorRateBps?: number
  juniorUserShares?: number
  juniorMaxRequestRedeem?: number
  juniorWithdrawEnabled?: boolean
  juniorLastDepositTime?: number
  juniorWithdrawalCooldown?: number
  walletAssets?: number
} = {}) {
  return [
    success([
      assets(120_000_000),
      assets(90_000_000),
      assets(30_000_000),
      0n,
      0n,
      assets(seniorPrincipal),
      assets(50_000_000),
      assets(seniorHighWaterMark),
      assets(terminalDeficit),
      markFresh,
      oracleFrozen,
      degradedMode,
    ]),
    success(assets(70_000_000)),
    success(shares(35_000_000)),
    success(shares(seniorUserShares)),
    success(assets(seniorMaxRequestDeposit)),
    success(shares(seniorMaxRequestRedeem)),
    success(assets(50_000_000)),
    success(shares(50_000_000)),
    success(shares(juniorUserShares)),
    success(assets(juniorMaxRequestDeposit)),
    success(shares(juniorMaxRequestRedeem)),
    success(assets(walletAssets)),
    success(0n),
    success(0n),
    success([500_001n, 1_800_003_300n]),
    success([500_001n, 1_800_003_300n]),
    success(2n * 10n ** 24n),
    success(10n ** 24n),
    success(protocolStatusFixture(settlementPaused)),
    success([0n, 40_000_000n * 10n ** 18n, 0n, 0n]),
    success([0n, 30_000_000n * 10n ** 18n, 0n, 0n]),
    success([0n, 5n * 10n ** 17n, 0n, 0n, 0n, 0n, 0n, 0n]),
    success([
      assets(70_000_000),
      shares(35_000_000),
      shares(35_000_000),
      0n,
      0n,
      '0x0000000000000000000000000000000000000003',
      2n * 10n ** 15n,
      assets(70_000_000),
      25n,
      !poolPaused && !oracleFrozen && !degradedMode && terminalDeficit === 0 && markFresh,
      true,
      oracleFrozen,
    ]),
    success([
      assets(50_000_000),
      shares(50_000_000),
      shares(50_000_000 + juniorPendingMaintenanceFeeShares),
      shares(juniorPendingMaintenanceFeeShares),
      BigInt(juniorMaintenanceFeeAprBps),
      '0x0000000000000000000000000000000000000004',
      10n ** 15n,
      assets(20_000_000),
      25n,
      !poolPaused && !oracleFrozen && !degradedMode && terminalDeficit === 0 && markFresh,
      juniorWithdrawEnabled,
      oracleFrozen,
    ]),
    success(['0x0000000000000000000000000000000000000001', 500_000n, 500_000n, 500_001n, 1_800_003_300n, 0n, 0n, 0n, 0n, false, false, true, poolPaused, settlementPaused]),
    success(['0x0000000000000000000000000000000000000002', 500_000n, 500_000n, 500_001n, 1_800_003_300n, 0n, 0n, 0n, 0n, false, false, true, poolPaused, settlementPaused]),
    success([assets(70_000_000), assets(50_000_000), assets(70_000_000), assets(20_000_000)]),
    success(assets(100_000_000)),
    success(7_500n),
    success(assets(30_000_000)),
    success(assets(5_000_000)),
    success(true),
    success(assets(1)),
    success(BigInt(seniorLastDepositTime)),
    success(BigInt(seniorWithdrawalCooldown)),
    success(BigInt(juniorLastDepositTime)),
    success(BigInt(juniorWithdrawalCooldown)),
    success(BigInt(seniorRateBps)),
  ]
}

function completeHistoryFixture() {
  const start = 1_800_000_000
  const end = start + 7 * 24 * 60 * 60
  const point = (timestamp: number, blockNumber: string, price: string) => ({
    timestamp,
    blockNumber,
    markFresh: true,
    sharePrice: price,
    totalAssets: '1000000000000',
    totalSupply: '1000000000000',
  })

  return {
    range: '7d' as const,
    intervalSeconds: 3600 as const,
    deployment: {
      chainId: 421614,
      housePool: PERPS_ARBITRUM_SEPOLIA.housePool,
      seniorVault: PERPS_ARBITRUM_SEPOLIA.seniorVault,
      juniorVault: PERPS_ARBITRUM_SEPOLIA.juniorVault,
    },
    coverage: { start, end, complete: true },
    senior: {
      apy7d: 0.0524,
      return7d: 0.001,
      points: [
        point(start, '100', '1000000000000000000'),
        point(start + 3 * 24 * 60 * 60, '200', '1000500000000000000'),
        point(end, '300', '1001000000000000000'),
      ],
    },
    junior: {
      apy7d: -0.125,
      return7d: -0.0025,
      points: [
        point(start, '100', '1000000000000000000'),
        point(start + 3 * 24 * 60 * 60, '200', '999000000000000000'),
        point(end, '300', '997500000000000000'),
      ],
    },
  }
}

describe('Vaults page', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    mocks.walletReady = true
    mocks.walletConfigured = true
    window.history.replaceState(null, '', '/')
    Object.defineProperty(HTMLElement.prototype, 'scrollIntoView', {
      configurable: true,
      value: mocks.scrollIntoView,
    })
    mocks.account.address = undefined
    mocks.account.isConnected = false
    mocks.chainId = 421614
    mocks.quoteContractsData = undefined
    mocks.quoteSharesForAmount = undefined
    mocks.redeemAssetsData = undefined
    mocks.redeemAssetsError = false
    mocks.quoteRefetch.mockImplementation(async () => ({
      data: mocks.quoteContractsData,
    }))
    mocks.readContractsData = undefined
    mocks.depositRequests = []
    mocks.redeemRequests = []
    mocks.pendingDiscoveryError = false
    mocks.vaultHolders = []
    mocks.vaultOverviewActivity = []
    mocks.vaultHistory = undefined
    mocks.vaultHistoryLoading = false
    mocks.vaultIsRunning = false
    mocks.vaultStatus = 'idle'
  })

  it.each([
    { tranche: 'senior', maxShares: shares(250), maxAssets: 498_750_000n, maxText: '498.75', grossText: '500' },
    { tranche: 'junior', maxShares: shares(100), maxAssets: 99_750_000n, maxText: '99.75', grossText: '100' },
  ] as const)('uses fee-aware Max so a frozen $tranche withdrawal remains reviewable', async ({
    tranche, maxShares, maxAssets, maxText, grossText,
  }) => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ oracleFrozen: true })
    mocks.redeemAssetsData = maxAssets
    mocks.quoteSharesForAmount = (amount) => amount > maxAssets ? maxShares + 1n : maxShares
    mocks.quoteRefetch.mockResolvedValueOnce({ data: [success(0n), success(maxShares)] })

    renderVaults(`/vaults/${tranche}`)
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeEnabled()
    expect(screen.getByLabelText('Amount to withdraw')).toHaveValue(maxText)
    expect(screen.getByText('Estimated position value').parentElement).toHaveTextContent(grossText)
    expect(screen.getByText('Available to request:').parentElement).toHaveTextContent(maxText)
    expect(mocks.redeemAssetsArgs).toHaveBeenCalledWith(expect.objectContaining({
      address: tranche === 'senior' ? PERPS_ARBITRUM_SEPOLIA.seniorVault : PERPS_ARBITRUM_SEPOLIA.juniorVault,
      functionName: 'estimateRedeemAssets',
      args: [maxShares],
    }))

    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    const preview = await screen.findByRole('dialog', { name: 'Withdrawal flow' })
    fireEvent.click(within(preview).getByRole('button', { name: 'Confirm withdrawal' }))
    expect(mocks.vaultRequestRedeem).toHaveBeenCalledWith(maxShares)
  })

  it.each([
    { name: 'an unfrozen eligibility cap', frozen: false, eligibleShares: 100, netAssets: 200_000_000n, maxText: '200' },
    { name: 'a frozen quote with sub-cent rounding', frozen: true, eligibleShares: 250, netAssets: 498_749_999n, maxText: '498.749999' },
  ] as const)('uses the exact redeem quote for $name', ({ frozen, eligibleShares, netAssets, maxText }) => {
    const maxShares = shares(eligibleShares)
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ oracleFrozen: frozen, seniorMaxRequestRedeem: eligibleShares })
    mocks.redeemAssetsData = netAssets
    mocks.quoteSharesForAmount = (amount) => amount > netAssets ? maxShares + 1n : maxShares

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.getByLabelText('Amount to withdraw')).toHaveValue(maxText)
    expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeEnabled()
    expect(screen.getByText('Estimated position value').parentElement).toHaveTextContent('500')
    expect(mocks.redeemAssetsArgs).toHaveBeenCalledWith(expect.objectContaining({ args: [maxShares] }))

    if (netAssets === 498_749_999n) {
      fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '498.75' } })
      expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeDisabled()
    }
  })

  it.each(['eligible shares', 'redeem estimate', 'failed redeem estimate with cached data'] as const)(
    'does not fall back to gross position value when the %s read is unavailable',
    (missingRead) => {
      mocks.account.address = '0x1111111111111111111111111111111111111111'
      mocks.account.isConnected = true
      const reads = liveReadFixture()
      mocks.readContractsData = missingRead === 'eligible shares'
        ? reads.map((result, index) => index === 5 ? { status: 'failure' as const } : result)
        : reads
      mocks.redeemAssetsData = missingRead === 'redeem estimate' ? undefined : assets(500)
      mocks.redeemAssetsError = missingRead === 'failed redeem estimate with cached data'

      renderVaults('/vaults/senior')
      fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))

      const maxButton = screen.getByRole('button', { name: 'Max' })
      expect(maxButton).toBeDisabled()
      fireEvent.click(maxButton)
      expect(screen.getByLabelText('Amount to withdraw')).toHaveValue('')
      expect(screen.queryByText('Available to request:')).not.toBeInTheDocument()
      expect(screen.getByText('Estimated position value').parentElement).toHaveTextContent('500')
      expect(mocks.redeemAssetsArgs).toHaveBeenCalledWith(expect.objectContaining({
        query: expect.objectContaining({ enabled: missingRead !== 'eligible shares' }),
      }))
    },
  )

  it.each(['senior', 'junior'] as const)(
    'keeps %s Max disabled for zero eligible shares even if an older redeem quote exists',
    (tranche) => {
      mocks.account.address = '0x1111111111111111111111111111111111111111'
      mocks.account.isConnected = true
      mocks.readContractsData = liveReadFixture(tranche === 'senior'
        ? { seniorMaxRequestRedeem: 0 }
        : { juniorMaxRequestRedeem: 0 })
      mocks.redeemAssetsData = assets(500)

      renderVaults(`/vaults/${tranche}`)
      fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))

      expect(screen.getByRole('button', { name: 'Max' })).toBeDisabled()
      expect(screen.getByText('Available to request:').parentElement).toHaveTextContent('0')
      expect(screen.getByText('Estimated position value').parentElement).toHaveTextContent(tranche === 'senior' ? '500' : '100')
      expect(mocks.redeemAssetsArgs).toHaveBeenCalledWith(expect.objectContaining({
        args: [0n],
        query: expect.objectContaining({ enabled: false }),
      }))
    },
  )

  it('discards a pending withdrawal review after the amount changes', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]
    const oldQuote = pendingQuote()
    mocks.quoteRefetch.mockReturnValueOnce(oldQuote.promise)

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))

    mocks.quoteContractsData = [success(shares(100)), success(shares(100))]
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '200' } })
    await act(async () => { oldQuote.resolve(shares(50)); await oldQuote.promise })

    expect(screen.getByLabelText('Amount to withdraw')).toHaveValue('200')
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
    expect(mocks.vaultRequestRedeem).not.toHaveBeenCalled()
  })

  it('discards a pending withdrawal quote after changing mode', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]
    const oldQuote = pendingQuote()
    mocks.quoteRefetch.mockReturnValueOnce(oldQuote.promise)

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))

    fireEvent.click(screen.getByRole('button', { name: 'deposit' }))
    mocks.quoteContractsData = [success(shares(100)), success(shares(100))]
    fireEvent.change(screen.getByLabelText('Amount to deposit'), { target: { value: '200' } })
    await act(async () => { oldQuote.resolve(shares(50)); await oldQuote.promise })

    expect(screen.getByLabelText('Amount to deposit')).toHaveValue('200')
    expect(screen.queryByRole('dialog', { name: 'Deposit flow' })).not.toBeInTheDocument()
    expect(mocks.vaultRequestDeposit).not.toHaveBeenCalled()
  })

  it('discards a pending withdrawal review after changing accounts', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]
    const oldQuote = pendingQuote()
    mocks.quoteRefetch.mockReturnValueOnce(oldQuote.promise)

    const view = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))

    mocks.account.address = '0x2222222222222222222222222222222222222222'
    view.rerender(
      <MemoryRouter initialEntries={['/vaults/senior']}>
        <Routes>
          <Route path="/vaults" element={<Vaults />} />
          <Route path="/vaults/:trancheId" element={<Vaults />} />
        </Routes>
      </MemoryRouter>
    )
    await act(async () => { oldQuote.resolve(shares(50)); await oldQuote.promise })

    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
    expect(mocks.vaultRequestRedeem).not.toHaveBeenCalled()
  })

  it('prevents a duplicate review quote while the same input is pending', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]
    const oldQuote = pendingQuote()
    mocks.quoteRefetch.mockReturnValueOnce(oldQuote.promise)

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))

    const reviewButton = screen.getByRole('button', { name: 'Review withdrawal' })
    expect(reviewButton).toBeDisabled()
    fireEvent.click(reviewButton)
    expect(mocks.quoteRefetch).toHaveBeenCalledTimes(1)

    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '200' } })
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    await act(async () => { oldQuote.resolve(shares(50)); await oldQuote.promise })
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
  })

  it('allows starting a fresh review after editing the amount and ignores out-of-order stale quotes', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]
    const oldQuote = pendingQuote()
    const newQuote = pendingQuote()
    mocks.quoteRefetch
      .mockReturnValueOnce(oldQuote.promise)
      .mockReturnValueOnce(newQuote.promise)

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))

    mocks.quoteContractsData = [success(shares(100)), success(shares(100))]
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '200' } })

    const reviewButton = screen.getByRole('button', { name: 'Review withdrawal' })
    expect(reviewButton).toBeEnabled()
    fireEvent.click(reviewButton)
    expect(mocks.quoteRefetch).toHaveBeenCalledTimes(2)

    await act(async () => { newQuote.resolve(shares(100)); await newQuote.promise })
    const preview = await screen.findByRole('dialog', { name: 'Withdrawal flow' })
    expect(within(preview).getByText('USDG to withdraw').parentElement).toHaveTextContent('200')
    expect(within(preview).getByText('Estimated shares used').parentElement).toHaveTextContent('100')

    await act(async () => { oldQuote.resolve(shares(50)); await oldQuote.promise })
    expect(within(preview).getByText('USDG to withdraw').parentElement).toHaveTextContent('200')
    expect(within(preview).getByText('Estimated shares used').parentElement).toHaveTextContent('100')

    fireEvent.click(within(preview).getByRole('button', { name: 'Confirm withdrawal' }))
    expect(mocks.vaultRequestRedeem).toHaveBeenCalledWith(shares(100))
  })

  it('submits the shares from an unchanged withdrawal review', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))

    const preview = await screen.findByRole('dialog', { name: 'Withdrawal flow' })
    expect(within(preview).getByText('USDG to withdraw').parentElement).toHaveTextContent('100')
    expect(within(preview).getByText('Estimated shares used').parentElement).toHaveTextContent('50')
    fireEvent.click(within(preview).getByRole('button', { name: 'Confirm withdrawal' }))
    expect(mocks.vaultRequestRedeem).toHaveBeenCalledWith(shares(50))
  })

  it('invalidates an open withdrawal review when the amount changes, even if it changes back', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    expect(await screen.findByRole('dialog', { name: 'Withdrawal flow' })).toBeInTheDocument()

    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '200' } })
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
    expect(mocks.vaultRequestRedeem).not.toHaveBeenCalled()

    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    const freshPreview = await screen.findByRole('dialog', { name: 'Withdrawal flow' })
    fireEvent.click(within(freshPreview).getByRole('button', { name: 'Confirm withdrawal' }))
    expect(mocks.quoteRefetch).toHaveBeenCalledTimes(2)
    expect(mocks.vaultRequestRedeem).toHaveBeenCalledWith(shares(50))
  })

  it('invalidates an open withdrawal review when the mode changes', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    expect(await screen.findByRole('dialog', { name: 'Withdrawal flow' })).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'deposit', hidden: true }))
    expect(screen.queryByRole('dialog', { name: 'Deposit flow' })).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
    expect(mocks.vaultRequestRedeem).not.toHaveBeenCalled()
  })

  it('invalidates an open withdrawal review when the connected account changes', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    const view = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    expect(await screen.findByRole('dialog', { name: 'Withdrawal flow' })).toBeInTheDocument()

    mocks.account.address = '0x2222222222222222222222222222222222222222'
    view.rerender(
      <MemoryRouter initialEntries={['/vaults/senior']}>
        <Routes>
          <Route path="/vaults" element={<Vaults />} />
          <Route path="/vaults/:trancheId" element={<Vaults />} />
        </Routes>
      </MemoryRouter>
    )
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()

    mocks.account.address = '0x1111111111111111111111111111111111111111'
    view.rerender(
      <MemoryRouter initialEntries={['/vaults/senior']}>
        <Routes>
          <Route path="/vaults" element={<Vaults />} />
          <Route path="/vaults/:trancheId" element={<Vaults />} />
        </Routes>
      </MemoryRouter>
    )
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
    expect(mocks.vaultRequestRedeem).not.toHaveBeenCalled()
  })

  it('preserves entered mode and amount when connecting a wallet', () => {
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    const view = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })

    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    view.rerender(
      <MemoryRouter initialEntries={['/vaults/senior']}>
        <Routes>
          <Route path="/vaults" element={<Vaults />} />
          <Route path="/vaults/:trancheId" element={<Vaults />} />
        </Routes>
      </MemoryRouter>
    )

    expect(screen.getByLabelText('Amount to withdraw')).toHaveValue('100')
    expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeEnabled()
  })

  it('keeps an active withdrawal modal open if the account changes mid-transaction and blocks retry', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    const view = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    expect(await screen.findByRole('dialog', { name: 'Withdrawal flow' })).toBeInTheDocument()

    mocks.vaultIsRunning = true
    mocks.vaultStatus = 'running'
    mocks.account.address = '0x2222222222222222222222222222222222222222'
    view.rerender(
      <MemoryRouter initialEntries={['/vaults/senior']}>
        <Routes>
          <Route path="/vaults" element={<Vaults />} />
          <Route path="/vaults/:trancheId" element={<Vaults />} />
        </Routes>
      </MemoryRouter>
    )
    expect(screen.getByRole('dialog', { name: 'Withdrawal flow' })).toBeInTheDocument()

    mocks.vaultIsRunning = false
    mocks.vaultStatus = 'error'
    view.rerender(
      <MemoryRouter initialEntries={['/vaults/senior']}>
        <Routes>
          <Route path="/vaults" element={<Vaults />} />
          <Route path="/vaults/:trancheId" element={<Vaults />} />
        </Routes>
      </MemoryRouter>
    )
    const preview = screen.getByRole('dialog', { name: 'Withdrawal flow' })
    expect(within(preview).getByRole('button', { name: 'Try again' })).toBeDisabled()
  })

  it('rejects withdrawal confirmation and closes the modal when the wallet account changes before a rerender', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture()
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '100' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review withdrawal' }))
    const preview = await screen.findByRole('dialog', { name: 'Withdrawal flow' })

    mocks.account.address = '0x2222222222222222222222222222222222222222'
    fireEvent.click(within(preview).getByRole('button', { name: 'Confirm withdrawal' }))
    expect(mocks.vaultRequestRedeem).not.toHaveBeenCalled()
    expect(screen.queryByRole('dialog', { name: 'Withdrawal flow' })).not.toBeInTheDocument()
  })

  it('shows current Senior limit usage including protected capital and pending deposits', () => {
    const data = liveReadFixture()
    data[29] = success(assets(23_000_000))
    mocks.readContractsData = data
    const seniorDetail = renderVaults('/vaults/senior')

    const limits = screen.getByRole('heading', { name: 'Senior deposit limits' })
      .closest('section') as HTMLElement
    const absoluteUsage = within(limits).getByRole('meter', { name: 'Absolute limit usage' })
    expect(absoluteUsage).toHaveAttribute('aria-valuenow', '77')
    expect(absoluteUsage).toHaveAttribute('aria-valuemin', '0')
    expect(absoluteUsage).toHaveAttribute('aria-valuemax', '100')
    expect(within(limits).getByRole('meter', { name: 'Senior share limit usage' }))
      .toHaveAttribute('aria-valuenow', '80.84')
    expect(within(limits).getByText('100M')).toBeInTheDocument()
    expect(within(limits).getByText('Cap: 75% of pool capital')).toBeInTheDocument()
    expect(within(limits).getByText('or')).toBeInTheDocument()

    seniorDetail.unmount()
    renderVaults('/vaults/junior')
    expect(screen.queryByRole('heading', { name: 'Senior deposit limits' })).not.toBeInTheDocument()
  })

  it('withholds usage charts when projected capital is unavailable', () => {
    const data = liveReadFixture()
    data[26] = { status: 'failure' }
    mocks.readContractsData = data
    renderVaults('/vaults/senior')

    const limits = screen.getByRole('region', { name: 'Senior deposit limits' })
    expect(within(limits).getAllByText('Usage unavailable')).toHaveLength(2)
    expect(within(limits).queryByRole('meter')).not.toBeInTheDocument()
  })

  it('keeps breached limit charts within the 0–100% scale', () => {
    const data = liveReadFixture()
    data[27] = success(assets(50_000_000))
    data[28] = success(5_000n)
    mocks.readContractsData = data
    renderVaults('/vaults/senior')

    const limits = screen.getByRole('region', { name: 'Senior deposit limits' })
    expect(within(limits).getAllByText('Limit exceeded')).toHaveLength(2)
    for (const meter of within(limits).getAllByRole('meter')) {
      expect(meter).toHaveAttribute('aria-valuenow', '100')
      expect(meter).toHaveAttribute('aria-valuetext', 'Limit exceeded')
    }
  })

  it.each([
    [84_990_000, 'text-content-primary', '84.99% used'],
    [85_000_000, 'text-warning', '85% used; near limit'],
    [99_990_000, 'text-warning', '99.99% used; near limit'],
    [100_000_000, 'text-brand-orange', '100% used; at limit'],
  ] as const)('colors absolute limit usage at %i committed assets', (committed, color, description) => {
    const data = liveReadFixture()
    data[26] = success([assets(committed - 5_000_000), assets(50_000_000), assets(70_000_000), assets(20_000_000)])
    mocks.readContractsData = data
    renderVaults('/vaults/senior')

    const meter = screen.getByRole('meter', { name: 'Absolute limit usage' })
    expect(meter).toHaveClass(color)
    expect(meter).toHaveAttribute('aria-valuetext', description)
  })

  it('applies the share warning independently of absolute usage', () => {
    const data = liveReadFixture()
    data[28] = success(7_000n)
    mocks.readContractsData = data
    renderVaults('/vaults/senior')

    expect(screen.getByRole('meter', { name: 'Absolute limit usage' })).toHaveClass('text-content-primary')
    const share = screen.getByRole('meter', { name: 'Senior share limit usage' })
    expect(share).toHaveClass('text-warning')
    expect(share).toHaveAttribute('aria-valuetext', '86.61% used; near limit')
  })

  it('marks an exactly full share limit as red before it is exceeded', () => {
    const data = liveReadFixture()
    data[26] = success([assets(145_000_000), assets(50_000_000), assets(70_000_000), assets(20_000_000)])
    data[27] = success(assets(200_000_000))
    mocks.readContractsData = data
    renderVaults('/vaults/senior')

    expect(screen.getByRole('meter', { name: 'Absolute limit usage' })).toHaveClass('text-content-primary')
    const share = screen.getByRole('meter', { name: 'Senior share limit usage' })
    expect(share).toHaveClass('text-brand-orange')
    expect(share).toHaveAttribute('aria-valuetext', '100% used; at limit')
  })

  it('shows both tranche choices and opens the Senior detail route', () => {
    renderVaults()

    expect(screen.getByRole('heading', { name: /Provide liquidity that keeps the market running/i })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'View Senior Vault' })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'View Junior Vault' })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Learn how the vaults work/i })).toHaveAttribute(
      'href',
      'https://docs.plether.com/get-started/liquidity-provider-quickstart'
    )
    expect(screen.queryByRole('button', { name: 'Refresh' })).not.toBeInTheDocument()
    expect(screen.getByText('Set aside for trader payouts').tagName).toBe('DD')

    const seniorCard = screen.getByRole('link', { name: 'View Senior Vault' })
    const juniorCard = screen.getByRole('link', { name: 'View Junior Vault' })
    expect(seniorCard).toHaveClass('h-full')
    expect(juniorCard).toHaveClass('h-full')
    expect(seniorCard.querySelector('article')).toHaveClass('flex', 'h-full', 'flex-col')
    expect(juniorCard.querySelector('article')).toHaveClass('flex', 'h-full', 'flex-col')
    expect(within(seniorCard).queryByText('check')).not.toBeInTheDocument()
    expect(within(juniorCard).queryByText('check')).not.toBeInTheDocument()
    expect(within(seniorCard).getByText('Loss order')).toBeInTheDocument()
    expect(within(seniorCard).getByText('Return')).toBeInTheDocument()
    expect(within(seniorCard).getByText('Withdrawals')).toBeInTheDocument()
    expect(within(juniorCard).getByText('Loss order')).toBeInTheDocument()
    expect(within(juniorCard).getByText('Return')).toBeInTheDocument()
    expect(within(juniorCard).getByText('Withdrawals')).toBeInTheDocument()
    expect(within(seniorCard).getByText('Fee')).toBeInTheDocument()
    expect(within(seniorCard).getByText('Zero fees')).toBeInTheDocument()
    expect(within(juniorCard).getByText('Fee')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('link', { name: 'View Senior Vault' }))

    expect(screen.getByRole('heading', { name: 'Senior Vault', level: 1 })).toBeInTheDocument()
    const docsTitle = 'How the shared pool protects Senior and Junior vaults'
    const docs = screen.getByRole('link', { name: `Read: ${docsTitle}` })
    expect(docs).toHaveTextContent(docsTitle)
    expect(docs.closest('dd')).toBeInTheDocument()
    expect(screen.getByRole('heading', { name: 'Deposit USDG' })).toBeInTheDocument()
    expect(screen.getAllByText('Deposit status unavailable').length).toBeGreaterThan(0)
  })

  it('reserves the epoch timer without baking a stale countdown into the public HTML', () => {
    const markup = renderToString(<MemoryRouter initialEntries={['/vaults']}><Vaults /></MemoryRouter>)
    expect(markup).toContain('Next processing time in')
    expect(markup).toContain('--:--')
    expect(markup).not.toContain('seconds until the next hourly processing time')
  })

  it('counts down to the next shared hourly vault epoch', () => {
    vi.useFakeTimers()
    vi.setSystemTime(new Date('2026-08-20T12:34:56Z'))

    const { unmount } = renderVaults()

    expect(screen.getByText('Next processing time in')).toBeInTheDocument()
    expect(screen.getByText('25:04')).toBeInTheDocument()
    expect(
      screen.getByText('Deposits and withdrawals submitted during the final five minutes are processed the following hour.'),
    ).toBeInTheDocument()

    act(() => {
      vi.advanceTimersByTime(1_000)
    })
    expect(screen.getByText('25:03')).toBeInTheDocument()

    unmount()
    vi.useRealTimers()
  })

  it('shows the current Junior maintenance fee on the overview card', () => {
    mocks.readContractsData = liveReadFixture({ juniorMaintenanceFeeAprBps: 275 })

    renderVaults()

    const juniorCard = screen.getByRole('link', { name: 'View Junior Vault' })
    expect(within(juniorCard).getByText('Fee')).toBeInTheDocument()
    expect(within(juniorCard).getByText('2.75% annual maintenance fee, paid by issuing new shares')).toBeInTheDocument()
  })

  it('shows tranche-scoped holder distribution and requests on an individual vault page', () => {
    mocks.readContractsData = liveReadFixture()
    mocks.vaultHolders = [{
      address: '0x1111111111111111111111111111111111111111',
      currentNavAssets: assets(12_500_000),
      shareOfVaultNav: 10.42,
      seniorNavAssets: assets(10_000_000),
      juniorNavAssets: assets(2_500_000),
    }]
    mocks.vaultOverviewActivity = [{
      id: 'request-1',
      kind: 'deposit',
      tranche: 'junior',
      account: '0x2222222222222222222222222222222222222222',
      requestId: 496_647n,
      amountAssets: assets(5_000),
      amountIsEstimate: false,
      timestamp: '2026-08-28T14:40:46.000Z',
      blockNumber: 302_932_837,
      transactionHash: '0x1111111111111111111111111111111111111111111111111111111111111111',
    }]

    renderVaults('/vaults/junior')

    const section = screen.getByRole('region', { name: 'Holders and recent activity' })
    expect(within(section).getByRole('heading', { name: 'Holder distribution' })).toBeInTheDocument()
    expect(within(section).getAllByText('2,500,000.00').length).toBeGreaterThan(0)
    expect(within(section).getAllByText('100.00%').length).toBeGreaterThan(0)
    expect(within(section).getByRole('columnheader', { name: '% of attributed value' })).toBeInTheDocument()
    expect(within(section).getByText(/attributed to its deposit and withdrawal requests/i)).toBeInTheDocument()
    expect(within(section).getByText(/Pending and refundable redeem shares remain attributed/i)).toBeInTheDocument()
    expect(within(section).getByRole('heading', { name: 'Recent deposits and withdrawals' })).toBeInTheDocument()
    expect(within(section).getAllByText('Deposit submitted').length).toBeGreaterThan(0)
    expect(within(section).getAllByText('5,000.00').length).toBeGreaterThan(0)
    expect(within(section).getAllByRole('link', { name: /0x1111/i }).length).toBeGreaterThan(0)
    const txLinks = within(section).getAllByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(txLinks.length).toBeGreaterThan(0)
    expect(txLinks[0]).toHaveTextContent('0x1111…1111')
    expect(within(section).getAllByRole('button', { name: 'Copy tx hash' }).length).toBeGreaterThan(0)
  })

  it('compacts large position metrics while retaining their exact accessible values', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ seniorUserShares: 10_000_000 })

    renderVaults('/vaults/senior')

    expect(screen.getAllByText('20M').length).toBeGreaterThan(0)
    expect(screen.getAllByText('10M').length).toBeGreaterThan(0)
    expect(screen.getAllByText('psLP').some((label) => label.classList.contains('border'))).toBe(true)
    expect(screen.getAllByLabelText('20,000,000 USDG').length).toBeGreaterThan(0)
    expect(screen.getAllByLabelText('10,000,000 psLP').length).toBeGreaterThan(0)
  })

  it.each(['walletReady', 'walletConfigured'] as const)('waits for %s before connecting a wallet', (field) => {
    mocks[field] = false
    renderVaults('/vaults/junior')

    const connectButton = screen.getByRole('button', { name: 'Connect wallet' })
    expect(connectButton).toBeDisabled()
    fireEvent.click(connectButton)
    expect(mocks.connectWallet).not.toHaveBeenCalled()
    expect(screen.getByText(field === 'walletReady'
      ? 'Preparing wallet connection…'
      : 'Wallet connection is not configured for this deployment.')).toBeInTheDocument()
  })

  it('exposes detail sections, deposit and withdrawal modes, and wallet connection', () => {
    const juniorDetail = renderVaults('/vaults/junior')

    expect(screen.getByRole('button', { name: 'Overview' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Your position' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Activity' })).toBeInTheDocument()
    const modeIndicator = juniorDetail.container.querySelector('[data-vault-mode-indicator]') as HTMLElement | null
    expect(modeIndicator).not.toBeNull()
    expect(modeIndicator).toHaveAttribute('aria-hidden', 'true')
    expect(modeIndicator).toHaveAttribute('data-vault-mode-indicator', 'deposit')
    expect(modeIndicator).toHaveClass('segmented-tab-indicator', 'bg-brand-peach')
    expect(modeIndicator?.style.transform).toBe('translate3d(0%, 0, 0)')
    expect(screen.getByRole('button', { name: 'deposit' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByRole('button', { name: 'deposit' })).toHaveClass('text-app-bg')
    expect(screen.queryByRole('tab', { name: 'Risk' })).not.toBeInTheDocument()
    expect(screen.queryByText('Return position')).not.toBeInTheDocument()
    expect(screen.queryByText('Risk position')).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Read: How the shared pool protects Senior and Junior vaults' })).toHaveAttribute(
      'href',
      'https://docs.plether.com/how-plether-works/the-liquidity-pool-and-tranche-waterfall',
    )
    const juniorAddressLabel = `${PERPS_ARBITRUM_SEPOLIA.juniorVault.slice(0, 6)}...${PERPS_ARBITRUM_SEPOLIA.juniorVault.slice(-4)}`
    const juniorContractLinks = screen.getAllByRole('link', { name: juniorAddressLabel })
    expect(juniorContractLinks).toHaveLength(2)
    for (const link of juniorContractLinks) {
      expect(link).toHaveAttribute('href', 'https://insights.plether.com/protocol/contracts/juniorVault')
    }
    const timelocks = screen.getByRole('table', { name: 'Delayed settings changes' })
    expect(within(timelocks).getByText('Pool risk settings')).toBeInTheDocument()
    expect(within(timelocks).getByText('Junior fee settings')).toBeInTheDocument()
    expect(within(timelocks).getByText('Trading and pricing settings')).toBeInTheDocument()
    expect(within(timelocks).getAllByText('72 hours')).toHaveLength(3)
    expect(within(timelocks).getAllByRole('columnheader')).toHaveLength(2)
    expect(within(timelocks).queryByText('What it governs')).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /withdraw/i }))
    expect(modeIndicator).toHaveAttribute('data-vault-mode-indicator', 'withdraw')
    expect(modeIndicator?.style.transform).toBe('translate3d(100%, 0, 0)')
    expect(screen.getByRole('button', { name: 'withdraw' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByRole('button', { name: 'withdraw' })).toHaveClass('text-app-bg')
    expect(screen.getByRole('heading', { name: 'Withdraw USDG' })).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'deposit' }))
    expect(modeIndicator).toHaveAttribute('data-vault-mode-indicator', 'deposit')
    expect(modeIndicator?.style.transform).toBe('translate3d(0%, 0, 0)')
    fireEvent.click(screen.getByRole('button', { name: /withdraw/i }))

    fireEvent.click(screen.getByRole('button', { name: 'Connect wallet' }))
    expect(mocks.connectWallet).toHaveBeenCalledTimes(1)
    expect(mocks.clearSwitchError).toHaveBeenCalledTimes(1)

    juniorDetail.unmount()
    renderVaults('/vaults/senior')
    const seniorAddressLabel = `${PERPS_ARBITRUM_SEPOLIA.seniorVault.slice(0, 6)}...${PERPS_ARBITRUM_SEPOLIA.seniorVault.slice(-4)}`
    const seniorContractLinks = screen.getAllByRole('link', { name: seniorAddressLabel })
    expect(seniorContractLinks).toHaveLength(2)
    for (const link of seniorContractLinks) {
      expect(link).toHaveAttribute('href', 'https://insights.plether.com/protocol/contracts/seniorVault')
    }
    expect(screen.queryByRole('tab', { name: 'Risk' })).not.toBeInTheDocument()
    expect(screen.queryByText('Return position')).not.toBeInTheDocument()
    expect(screen.queryByText('Risk position')).not.toBeInTheDocument()
  })

  it('uses the same activation threshold when scrolling down and up', async () => {
    let activityTop = 217
    const bounds = (top: number) => ({
      x: 0,
      y: top,
      top,
      right: 100,
      bottom: top + 100,
      left: 0,
      width: 100,
      height: 100,
      toJSON: () => ({}),
    }) as DOMRect
    const rectSpy = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect')
      .mockImplementation(function sectionBounds() {
        if (this.id === 'overview') return bounds(-200)
        if (this.id === 'your-position') return bounds(-50)
        if (this.id === 'activity') return bounds(activityTop)
        return bounds(1_000)
      })

    renderVaults('/vaults/senior')

    const positionButton = screen.getByRole('button', { name: 'Your position' })
    const activityButton = screen.getByRole('button', { name: 'Activity' })
    await waitFor(() => {
      expect(positionButton).toHaveAttribute('aria-current', 'location')
    })
    expect(activityButton).not.toHaveAttribute('aria-current')

    activityTop = 216
    fireEvent.scroll(window)
    expect(activityButton).toHaveAttribute('aria-current', 'location')

    activityTop = 217
    fireEvent.scroll(window)
    expect(positionButton).toHaveAttribute('aria-current', 'location')
    expect(activityButton).not.toHaveAttribute('aria-current')

    rectSpy.mockRestore()
  })

  it('handles an unknown tranche route', () => {
    renderVaults('/vaults/mezzanine')

    expect(screen.getByRole('heading', { name: 'Vault not found' })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'View all vaults' })).toHaveAttribute('href', '/vaults')
  })

  it('maps the live HousePool and vault reads into tranche metrics', () => {
    mocks.readContractsData = liveReadFixture()

    renderVaults()

    expect(screen.queryByText('Live onchain')).not.toBeInTheDocument()
    const seniorCard = screen.getByRole('link', { name: 'View Senior Vault' })
    const juniorCard = screen.getByRole('link', { name: 'View Junior Vault' })
    expect(within(seniorCard).getByText('70M')).toBeInTheDocument()
    expect(within(seniorCard).getByText('2.0000')).toBeInTheDocument()
    expect(within(juniorCard).getByText('50M')).toBeInTheDocument()
    expect(within(juniorCard).getByText('1.0000')).toBeInTheDocument()
    expect(within(seniorCard).getAllByText('USDG').length).toBeGreaterThanOrEqual(2)
    expect(within(juniorCard).getAllByText('USDG').length).toBeGreaterThanOrEqual(2)

    expect(screen.queryByRole('button', { name: 'Free pool liquidity details' })).not.toBeInTheDocument()
    expect(screen.getByRole('region', { name: 'Pool liquidity and loss protection' })).toBeInTheDocument()
    expect(screen.getByText('Shared pool liquidity')).toBeInTheDocument()
    expect(screen.getByRole('heading', { name: 'Pool liquidity and loss protection' })).toBeInTheDocument()
    expect(screen.getByText('Total pool USDG')).toBeInTheDocument()
    expect(screen.getByText('Reserved pool USDG')).toBeInTheDocument()
    expect(screen.queryByText(/Estimated (LONG|SHORT) trading capacity/)).not.toBeInTheDocument()
    const capitalDetails = screen.getByRole('heading', { name: 'Vault capital' }).parentElement!
    expect(within(capitalDetails).getByText('Junior')).toBeInTheDocument()
    expect(within(capitalDetails).getByText('Senior')).toBeInTheDocument()
    expect(screen.getByText(/Junior absorbs losses first/)).toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'One pool, two economic claims' })).not.toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'When the pool loses' })).not.toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'When the pool earns' })).not.toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'When LPs withdraw' })).not.toBeInTheDocument()

    const readConfig = mocks.readContractsArgs.mock.calls[0][0] as {
      contracts: {
        chainId: number
        functionName: string
      }[]
      query: {
        refetchInterval: number
      }
    }
    expect(readConfig.query.refetchInterval).toBe(60_000)
    expect(readConfig.contracts).toHaveLength(38)
    expect(readConfig.contracts.every(({ chainId }) => chainId === 421614)).toBe(true)
    expect(readConfig.contracts.map(({ functionName }) => functionName)).toEqual([
      'getPoolLiquidityView',
      'totalAssets',
      'totalSupply',
      'balanceOf',
      'maxRequestDeposit',
      'maxRequestRedeem',
      'totalAssets',
      'totalSupply',
      'balanceOf',
      'maxRequestDeposit',
      'maxRequestRedeem',
      'balanceOf',
      'allowance',
      'allowance',
      'getRequestEpochWindow',
      'getRequestEpochWindow',
      'convertToAssets',
      'convertToAssets',
      'getProtocolStatus',
      'sides',
      'sides',
      'riskParams',
      'getSeniorTranche',
      'getJuniorTranche',
      'getTrancheQueues',
      'getTrancheQueues',
      'getPendingTrancheState',
      'maxSeniorExposureAssets',
      'maxSeniorShareBps',
      'getSeniorDepositCapacity',
      'reservedSeniorDepositAssets',
      'areSeniorDepositReservationsWithinLimits',
      'minTrancheDepositAssets',
      'lastDepositTime',
      'DEPOSIT_COOLDOWN',
      'lastDepositTime',
      'DEPOSIT_COOLDOWN',
      'seniorRateBps',
    ])
    expect((readConfig.contracts[16] as { args?: bigint[] }).args).toEqual([10n ** 27n])
    expect((readConfig.contracts[17] as { args?: bigint[] }).args).toEqual([10n ** 27n])
  })

  it('reserves the APY and chart space while the initial history request is pending', () => {
    mocks.vaultHistoryLoading = true
    const overview = renderVaults()
    for (const card of screen.getAllByRole('link', { name: /^View (Senior|Junior) Vault$/ })) {
      const apy = within(card).getByText('7d APY')
      expect(apy.closest('dl')).toHaveClass('grid-cols-3')
      expect(apy.nextElementSibling).toHaveTextContent('--')
      expect(within(card).queryByRole('img')).not.toBeInTheDocument()
      expect(apy.closest('dl')?.nextElementSibling?.firstElementChild).toHaveClass('h-[8.25rem]')
    }

    overview.unmount()
    renderVaults('/vaults/senior')
    const apy = screen.getByText('7d realized APY')
    expect(apy.closest('dl')).toHaveClass('lg:grid-cols-5')
    expect(apy.closest('dt')?.nextElementSibling).toHaveTextContent('--')
    expect(screen.queryByRole('region', { name: 'Performance' })).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Performance' })).toBeDisabled()
  })

  it('omits every performance surface when deployment-matched history is incomplete', () => {
    mocks.vaultHistory = {
      ...completeHistoryFixture(),
      coverage: { start: null, end: null, complete: false },
      senior: { apy7d: null, return7d: null, points: [] },
      junior: { apy7d: null, return7d: null, points: [] },
    }

    const overview = renderVaults()
    expect(screen.queryByText(/7d APY/i)).not.toBeInTheDocument()
    expect(screen.queryByText(/history unavailable|not indexed|indexer unavailable/i)).not.toBeInTheDocument()

    overview.unmount()
    renderVaults('/vaults/senior')
    expect(screen.queryByRole('button', { name: 'Performance' })).not.toBeInTheDocument()
    expect(screen.queryByText(/7d APY/i)).not.toBeInTheDocument()
    expect(screen.queryByText(/history unavailable|not indexed|indexer unavailable/i)).not.toBeInTheDocument()
  })

  it('shows signed APY and seven-day charts only for complete matching history', () => {
    mocks.vaultHistory = completeHistoryFixture()

    const overview = renderVaults()
    const seniorCard = screen.getByRole('link', { name: 'View Senior Vault' })
    const juniorCard = screen.getByRole('link', { name: 'View Junior Vault' })
    expect(within(seniorCard).getByText('+5.24%')).toHaveClass('text-positive')
    expect(within(juniorCard).getByText('-12.50%')).toHaveClass('text-brand-orange')
    expect(seniorCard.querySelector('path[data-vault-performance-series]')).toHaveAttribute(
      'stroke',
      '#FFAB96',
    )
    expect(juniorCard.querySelector('path[data-vault-performance-series]')).toHaveAttribute(
      'stroke',
      '#FFAB96',
    )
    const seniorMiniChart = within(seniorCard).getByRole('img', {
      name: 'Senior Vault seven-day share price chart',
    })
    expect(seniorMiniChart.querySelector('[data-vault-chart-axis="x"]')).toBeInTheDocument()
    expect(seniorMiniChart.querySelector('[data-vault-chart-axis="y"]')).toHaveAttribute('x1', '540')
    const overviewYTicks = [...seniorMiniChart.querySelectorAll('[data-vault-chart-y-tick]')]
    expect(overviewYTicks).toHaveLength(3)
    expect(overviewYTicks.map((tick) => tick.textContent)).toContain('0.00%')
    overviewYTicks.forEach((tick) => {
      expect(tick).toHaveAttribute('text-anchor', 'start')
      expect(tick.textContent).toContain('%')
    })
    fireEvent.pointerMove(seniorMiniChart, { pointerType: 'mouse', clientX: 291 })
    expect(seniorCard.querySelector('[data-vault-chart-tooltip]')).toHaveTextContent('1.0005')
    expect(seniorCard.querySelector('[data-vault-chart-tooltip]')).toHaveAttribute('data-placement', 'below')
    fireEvent.pointerMove(seniorMiniChart, { pointerType: 'mouse', clientX: 8 })
    expect(seniorCard.querySelector('[data-vault-chart-tooltip]')).toHaveAttribute('data-placement', 'right')
    fireEvent.pointerMove(seniorMiniChart, { pointerType: 'mouse', clientX: 540 })
    expect(seniorCard.querySelector('[data-vault-chart-tooltip]')).toHaveAttribute('data-placement', 'left')
    fireEvent.pointerLeave(seniorMiniChart, { pointerType: 'mouse' })
    expect(seniorCard.querySelector('[data-vault-chart-tooltip]')).not.toBeInTheDocument()
    expect(within(seniorCard).getByText(/seven-day share price changed \+0.10%/i)).toBeInTheDocument()
    expect(within(juniorCard).getByText(/seven-day share price changed -0.25%/i)).toBeInTheDocument()

    overview.unmount()
    renderVaults('/vaults/senior')
    expect(screen.getByRole('button', { name: 'Performance' })).toBeInTheDocument()
    const seniorApyValues = screen.getAllByText('+5.24%')
    expect(seniorApyValues.length).toBeGreaterThanOrEqual(2)
    seniorApyValues.forEach((value) => {
      expect(value).toHaveClass('text-positive')
    })
    expect(screen.getByText('+0.10% actual 7d return')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Performance' }))
    expect(mocks.scrollIntoView).toHaveBeenCalledWith({ behavior: 'smooth', block: 'start' })
    expect(window.location.hash).toBe('#performance')
    const chart = screen.getByRole('img', {
      name: 'Senior Vault interactive seven-day share price chart',
    })
    const chartContainer = chart.parentElement
    const bounds = (left: number, top: number, width: number, height: number) => ({
      x: left,
      y: top,
      top,
      right: left + width,
      bottom: top + height,
      left,
      width,
      height,
      toJSON: () => ({}),
    }) as DOMRect
    const rectSpy = vi.spyOn(Element.prototype, 'getBoundingClientRect')
      .mockImplementation(function chartBounds() {
        if (this === chart) return bounds(120, 220, 760, 256)
        if (this === chartContainer) return bounds(100, 200, 800, 280)
        return bounds(0, 0, 0, 0)
      })
    expect(chart.querySelector('[data-vault-chart-axis="x"]')).toBeInTheDocument()
    expect(chart.querySelector('[data-vault-chart-axis="y"]')).toBeInTheDocument()
    expect(screen.getAllByText('7d realized APY').length).toBeGreaterThanOrEqual(1)
    expect(screen.getByText('7d return')).toBeInTheDocument()
    expect(screen.getByText('Start share price')).toBeInTheDocument()
    expect(screen.getByText('Current share price')).toBeInTheDocument()
    expect(screen.queryByText(/30d/i)).not.toBeInTheDocument()

    fireEvent.focus(chart)
    expect(screen.getByText('+0.10% since start')).toBeInTheDocument()
    expect(within(screen.getByRole('region', { name: 'Performance' })).getByRole('status')).toHaveAttribute('data-placement', 'left')
    expect(parseFloat(within(screen.getByRole('region', { name: 'Performance' })).getByRole('status').style.left)).toBeCloseTo(90.27, 1)
    fireEvent.keyDown(chart, { key: 'Home' })
    expect(screen.getByText('0.00% since start')).toBeInTheDocument()
    expect(within(screen.getByRole('region', { name: 'Performance' })).getByRole('status')).toHaveAttribute('data-placement', 'right')
    fireEvent.keyDown(chart, { key: 'ArrowRight' })
    expect(screen.getByText('+0.05% since start')).toBeInTheDocument()
    fireEvent.pointerDown(chart, { pointerType: 'touch', clientX: 860 })
    expect(screen.getByText('+0.10% since start')).toBeInTheDocument()
    // This cursor remains closest to the first point after excluding the SVG's
    // aspect-ratio gutter; mapping the full element width selects the middle point.
    fireEvent.pointerMove(chart, { pointerType: 'mouse', clientX: 345 })
    expect(screen.getByText('0.00% since start')).toBeInTheDocument()
    fireEvent.resize(window)
    expect(chart).toHaveAttribute('viewBox', '0 0 712.5 240')
    expect(chart.querySelector('[data-vault-chart-axis="x"]')).toHaveAttribute('x2', '694.5')
    rectSpy.mockRestore()
  })

  it('explains accurate share-value factors with documentation links for both vaults', () => {
    mocks.vaultHistory = completeHistoryFixture()

    const seniorDetail = renderVaults('/vaults/senior')
    const seniorIncreaseFactors = screen.getByRole('heading', {
      name: 'What can increase share value',
    }).closest('section') as HTMLElement
    const seniorReduceFactors = screen.getByRole('heading', {
      name: 'What can reduce share value',
    }).closest('section') as HTMLElement
    expect(seniorIncreaseFactors.parentElement).toHaveClass('gap-3')
    expect(within(seniorIncreaseFactors).getByText('Targeted return funded by Junior')).toBeInTheDocument()
    expect(within(seniorIncreaseFactors).getByText('Recovery of earlier Senior losses')).toBeInTheDocument()
    expect(within(seniorIncreaseFactors).getByText('Frozen-price withdrawal surcharges')).toBeInTheDocument()
    expect(within(seniorReduceFactors).getByText('Liquidation shortfalls and bad debt after Junior is exhausted')).toBeInTheDocument()
    expect(within(seniorReduceFactors).queryByText(/Unpaid trader losses/i)).not.toBeInTheDocument()

    fireEvent.focus(screen.getByLabelText(
      'Learn more about Targeted return funded by Junior',
    ))
    const seniorTooltip = screen.getByRole('tooltip')
    expect(seniorTooltip).toHaveTextContent(/capped by what Junior can fund/i)
    expect(within(seniorTooltip).getByRole('link', {
      name: 'Read: How the shared pool protects Senior and Junior vaults',
    })).toHaveAttribute(
      'href',
      'https://docs.plether.com/how-plether-works/the-liquidity-pool-and-tranche-waterfall',
    )

    seniorDetail.unmount()
    renderVaults('/vaults/junior')
    const juniorIncreaseFactors = screen.getByRole('heading', {
      name: 'What can increase share value',
    }).closest('section') as HTMLElement
    const juniorReduceFactors = screen.getByRole('heading', {
      name: 'What can reduce share value',
    }).closest('section') as HTMLElement
    expect(within(juniorIncreaseFactors).getByText('Collectible marked and collected trader losses')).toBeInTheDocument()
    expect(within(juniorIncreaseFactors).getByText('Carry paid by traders to LPs')).toBeInTheDocument()
    expect(within(juniorIncreaseFactors).getByText('LP share of collected liquidation fees')).toBeInTheDocument()
    expect(within(juniorIncreaseFactors).getByText('Frozen-price withdrawal surcharges')).toBeInTheDocument()
    expect(within(juniorReduceFactors).getByText('Trader profits paid or owed')).toBeInTheDocument()
    expect(within(juniorReduceFactors).getByText('Annual maintenance fee dilution')).toBeInTheDocument()
    expect(within(juniorIncreaseFactors).queryByText(/Trading fees paid for positions/i)).not.toBeInTheDocument()

    fireEvent.focus(screen.getByLabelText(
      'Learn more about LP share of collected liquidation fees',
    ))
    const juniorTooltip = screen.getByRole('tooltip')
    expect(juniorTooltip).toHaveTextContent(/keeper receives the bounty/i)
    expect(juniorTooltip).not.toHaveTextContent(/protocol/i)
    expect(within(juniorTooltip).getByRole('link', {
      name: 'Read: Understand LP returns and share value',
    })).toHaveAttribute(
      'href',
      'https://docs.plether.com/providing-liquidity/understand-lp-returns-and-share-value',
    )
  })

  it('formats a near-zero negative APY without showing negative zero', () => {
    const history = completeHistoryFixture()
    history.senior.apy7d = -0.000001
    mocks.vaultHistory = history

    renderVaults()
    const seniorCard = screen.getByRole('link', { name: 'View Senior Vault' })
    const apyLabel = within(seniorCard).getByText('7d APY')
    const apyValue = apyLabel.parentElement?.querySelector('dd')
    expect(apyValue).toHaveTextContent('0.00%')
    expect(apyValue).not.toHaveTextContent('-0.00%')
  })

  it('does not add redundant freshness labels to carried-forward performance observations', () => {
    const history = completeHistoryFixture()
    history.senior.points[history.senior.points.length - 1].markFresh = false
    mocks.vaultHistory = history

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Performance' }))

    expect(screen.queryByText(/last fresh valuation/i)).not.toBeInTheDocument()
    const chart = screen.getByRole('img', {
      name: 'Senior Vault interactive seven-day share price chart',
    })
    fireEvent.focus(chart)
    expect(within(screen.getByRole('region', { name: 'Performance' })).getByRole('status')).toHaveTextContent('1.001')
    expect(within(screen.getByRole('region', { name: 'Performance' })).getByRole('status')).toHaveTextContent('+0.10% since start')
    expect(screen.queryByText(/last fresh valuation/i)).not.toBeInTheDocument()
  })

  it('rejects otherwise complete history from a different deployment', () => {
    mocks.vaultHistory = {
      ...completeHistoryFixture(),
      deployment: {
        ...completeHistoryFixture().deployment,
        housePool: '0x0000000000000000000000000000000000000001',
      },
    }

    renderVaults('/vaults/junior')
    expect(screen.queryByRole('button', { name: 'Performance' })).not.toBeInTheDocument()
    expect(screen.queryByText(/7d APY/i)).not.toBeInTheDocument()
  })

  it('routes deposits through the epoch queue and omits obsolete detail labels', () => {
    mocks.readContractsData = liveReadFixture({ seniorHighWaterMark: 70_000_000 })
    renderVaults('/vaults/senior')
    expect(screen.getAllByText('Open for deposits').length).toBeGreaterThan(0)
    expect(screen.getByText(/Current Senior capacity:/)).toBeInTheDocument()
    expect(screen.getByText(/Current hourly window ends in/)).toBeInTheDocument()
    expect(screen.getByText('5 minutes before each hour')).toBeInTheDocument()
    expect(screen.queryByText('Immediate deposit max')).not.toBeInTheDocument()
    expect(screen.queryByText('Lower relative risk')).not.toBeInTheDocument()
    expect(screen.queryByText('Live onchain')).not.toBeInTheDocument()
    expect(screen.queryByText('Onchain action')).not.toBeInTheDocument()
    expect(screen.queryByText(/2 epoch IDs/i)).not.toBeInTheDocument()
    expect(screen.queryByText(/Withdrawal cooldown/i)).not.toBeInTheDocument()
  })

  it('shows the live withdrawal cooldown wherever withdrawal availability matters', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({
      seniorHighWaterMark: 70_000_000,
      seniorMaxRequestRedeem: 0,
      seniorLastDepositTime: Math.floor(Date.now() / 1_000) - 600,
      seniorWithdrawalCooldown: 3_600,
    })

    renderVaults('/vaults/senior')

    expect(screen.getAllByText('Available in').length).toBeGreaterThan(0)
    expect(screen.getAllByLabelText(/seconds until withdrawals are available/i).length)
      .toBeGreaterThan(0)

    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('Withdrawal cooldown active')).toBeInTheDocument()
    expect(screen.getByText(/Claimed deposit shares preserve the timestamp from activation/i))
      .toBeInTheDocument()
  })

  it('shows Junior maintenance fee metrics without the explanatory notice', () => {
    mocks.readContractsData = liveReadFixture({
      juniorMaintenanceFeeAprBps: 275,
      juniorPendingMaintenanceFeeShares: 500,
    })

    renderVaults('/vaults/junior')

    expect(screen.getByText('Annual vault fee')).toBeInTheDocument()
    expect(screen.getByText('2.75%')).toBeInTheDocument()
    const accruedFeeShares = screen.getByText('Accrued fee shares').closest('div')
    expect(accruedFeeShares).not.toBeNull()
    expect(within(accruedFeeShares!).getByText('500')).toBeInTheDocument()
    expect(within(accruedFeeShares!).getByText('pjLP')).toHaveClass('border', 'font-mono')
    expect(screen.getByRole('link', { name: /0x0000.*0004/i })).toHaveAttribute(
      'href',
      'https://insights.plether.com/wallets/0x0000000000000000000000000000000000000004?tab=lp',
    )
    expect(screen.queryByText('How the Junior maintenance fee works')).not.toBeInTheDocument()
    expect(screen.queryByText(/paid by minting shares/i)).not.toBeInTheDocument()
  })

  it('shows the live Senior nominal APR from HousePool', () => {
    mocks.readContractsData = liveReadFixture({ seniorRateBps: 825 })

    renderVaults('/vaults/senior')

    expect(screen.getByText('Target nominal APR')).toBeInTheDocument()
    expect(screen.getByText('8.25%')).toBeInTheDocument()
    expect(screen.queryByRole('heading', { name: 'The market exposure' })).not.toBeInTheDocument()
  })

  it('places the junior waterfall directly after share price and keeps one set of performance metrics', async () => {
    mocks.vaultHistory = completeHistoryFixture()
    const { unmount } = renderVaults('/vaults/junior')
    const sharePrice = screen.getByRole('heading', { name: 'Seven-day share price' }).closest('figure')
    const breakdown = screen.getByRole('heading', { name: 'Return breakdown' }).closest('figure')
    expect(sharePrice?.nextElementSibling).toBe(breakdown)
    expect(breakdown?.closest('section')).toHaveAttribute('id', 'performance')
    expect(document.querySelector('#activity')).not.toContainElement(breakdown)
    expect(screen.getAllByText('7d return')).toHaveLength(1)
    expect(screen.queryByText('Period return')).not.toBeInTheDocument()
    expect(screen.queryByText('Selected reporting period')).not.toBeInTheDocument()
    expect(screen.queryByText('APY equivalent')).not.toBeInTheDocument()
    expect(screen.queryByText(/Return follows a share held/)).not.toBeInTheDocument()
    fireEvent.focus(within(screen.getByRole('region', { name: 'Performance' })).getByLabelText('7d realized APY details'))
    expect(await screen.findByRole('tooltip')).toHaveTextContent('not a forecast')
    unmount()
    renderVaults('/vaults/senior')
    expect(screen.queryByRole('heading', { name: 'Return breakdown' })).not.toBeInTheDocument()
  })

  it('shows Junior market exposure between Overview and Performance', () => {
    mocks.vaultHistory = completeHistoryFixture()
    mocks.readContractsData = liveReadFixture()
    renderVaults('/vaults/junior')

    const section = screen.getByRole('region', { name: 'The market exposure' })
    expect(section.previousElementSibling).toHaveAttribute('id', 'overview')
    expect(section.nextElementSibling).toHaveAttribute('id', 'performance')
    expect(screen.getByRole('button', { name: 'Market exposure' })).toBeInTheDocument()
    // 10M net displayed notional / 50M Junior capital gives ±0.20%
    // Junior PnL for a 1% index move, distinct from the 2.40% capital-loss example.
    expect(within(section).getByText('+0.20%', { exact: true })).toBeInTheDocument()
    expect(within(section).getByText('-0.20%', { exact: true })).toBeInTheDocument()
    expect(within(section).queryByText(/Market sensitivity is unavailable/)).not.toBeInTheDocument()
    expect(within(section).getByText('41.67%')).toBeInTheDocument()
    expect(within(section).getByText('11.20%')).toBeInTheDocument()
    expect(within(section).getByText('2.40%')).toBeInTheDocument()
    expect(within(section).getByRole('img', { name: 'Cash unavailable for LP withdrawals: 25.00%' })).toBeInTheDocument()
  })

  it.each([
    ['stale', { markFresh: false }],
    ['frozen', { oracleFrozen: true }],
  ] as const)('withholds previously available sensitivity when the pool mark is %s', (_label, changes) => {
    mocks.readContractsData = liveReadFixture()
    const fresh = renderVaults('/vaults/junior')
    const freshSection = screen.getByRole('region', { name: 'The market exposure' })
    expect(within(freshSection).getByText('+0.20%', { exact: true })).toBeInTheDocument()
    expect(within(freshSection).getByText('-0.20%', { exact: true })).toBeInTheDocument()
    expect(within(freshSection).queryByText(/Market sensitivity is unavailable/)).not.toBeInTheDocument()
    fresh.unmount()

    mocks.readContractsData = liveReadFixture(changes)
    renderVaults('/vaults/junior')
    const section = screen.getByRole('region', { name: 'The market exposure' })
    expect(within(section).getByText(/Market sensitivity is unavailable/)).toBeInTheDocument()
    expect(within(section).getByText(/live pricing is unavailable/)).toBeInTheDocument()
    expect(within(section).queryByText('+0.20%', { exact: true })).not.toBeInTheDocument()
    expect(within(section).queryByText('-0.20%', { exact: true })).not.toBeInTheDocument()
    expect(within(section).getByText('11.20%')).toBeInTheDocument()
  })

  it('sizes deposits from the wallet balance and unfrozen withdrawals from the redeem quote', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ walletAssets: 1_000, seniorUserShares: 250 })
    mocks.redeemAssetsData = assets(500)

    renderVaults('/vaults/senior')
    const deposits = within(screen.getByRole('group', { name: 'Amount to deposit shortcuts' }))
    fireEvent.click(deposits.getByRole('button', { name: '25%', exact: true }))
    expect(screen.getByLabelText('Amount to deposit')).toHaveValue('250')
    fireEvent.click(deposits.getByRole('button', { name: 'Max', exact: true }))
    expect(screen.getByLabelText('Amount to deposit')).toHaveValue('1 000')

    fireEvent.click(screen.getByRole('button', { name: 'withdraw', exact: true }))
    const withdrawals = within(screen.getByRole('group', { name: 'Amount to withdraw shortcuts' }))
    fireEvent.click(withdrawals.getByRole('button', { name: '50%', exact: true }))
    expect(screen.getByLabelText('Amount to withdraw')).toHaveValue('250')
    fireEvent.click(withdrawals.getByRole('button', { name: 'Max', exact: true }))
    expect(screen.getByLabelText('Amount to withdraw')).toHaveValue('500')
  })

  it('surfaces a settlement hold without disabling new requests or existing request actions', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ settlementPaused: true })
    mocks.quoteContractsData = [success(shares(2)), success(shares(2))]

    const overview = renderVaults()
    expect(screen.getByText('Hourly processing paused')).toBeInTheDocument()
    expect(screen.getByText(/still submit deposits or withdrawals, move ready funds to your wallet/i)).toBeInTheDocument()
    overview.unmount()

    renderVaults('/vaults/junior')
    expect(screen.getAllByText('Hourly processing paused').length).toBeGreaterThan(0)
    fireEvent.change(screen.getByLabelText('Amount to deposit'), { target: { value: '2' } })
    expect(screen.getByRole('button', { name: 'Review deposit' })).toBeEnabled()
    fireEvent.click(screen.getByRole('button', { name: /withdraw/i }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '1' } })
    expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeEnabled()
  })

  it('keeps emergency pool pause asymmetric by disabling deposits but allowing redemptions', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ poolPaused: true })
    mocks.quoteContractsData = [success(shares(2)), success(shares(2))]

    renderVaults('/vaults/senior')
    fireEvent.change(screen.getByLabelText('Amount to deposit'), { target: { value: '2' } })
    expect(screen.getByRole('button', { name: 'Review deposit' })).toBeDisabled()
    expect(screen.getAllByText('Safety pause active').length).toBeGreaterThan(0)

    fireEvent.click(screen.getByRole('button', { name: /withdraw/i }))
    fireEvent.change(screen.getByLabelText('Amount to withdraw'), { target: { value: '1' } })
    expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeEnabled()
  })

  it('shows one specific deposit-closure reason and its reopening condition', () => {
    // Keep the assertion inside the recurring weekend closure. An earlier
    // countdown test enables fake timers for this file at a weekday instant.
    vi.setSystemTime(new Date('2026-08-30T20:00:00Z'))
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({
      oracleFrozen: true,
      seniorHighWaterMark: 70_000_000,
    })

    renderVaults('/vaults/senior')

    expect(screen.getAllByText('Deposits unavailable')).toHaveLength(1)
    expect(screen.getByText(/live FX market is closed/i)).toBeInTheDocument()
    expect(screen.getByText('Available again:')).toBeInTheDocument()
    expect(screen.getByText(/fresh live price is published/i)).toBeInTheDocument()
    expect(screen.queryByText(/not accepting new funded deposit requests/i)).not.toBeInTheDocument()
    expect(screen.queryByText(/current pool or vault safety state/i)).not.toBeInTheDocument()
    expect(screen.getAllByText('0.25% active')).toHaveLength(2)
    screen.getAllByText('0.25% active').forEach((value) => {
      expect(value).toHaveClass('text-brand-orange')
    })
    expect(screen.getByText(/Wait for pricing to resume before withdrawing when possible/i)).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /withdraw/i }))
    expect(screen.getByText('Temporary withdrawal surcharge active')).toBeInTheDocument()
    expect(screen.getByText(/when your withdrawal is processed, more shares will be needed/i)).toBeInTheDocument()
    expect(screen.getByText(/wait for live pricing to return/i)).toBeInTheDocument()
  })

  it('submits a funded pending request when the vault selects the epoch route', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ seniorHighWaterMark: 70_000_000 })
    mocks.quoteContractsData = [success(shares(2)), success(shares(2))]

    renderVaults('/vaults/senior')
    fireEvent.change(screen.getByLabelText('Amount to deposit'), { target: { value: '2' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review deposit' }))

    const queueButton = await screen.findByRole('button', { name: 'Confirm deposit' })
    expect(queueButton).toBeEnabled()
    fireEvent.click(queueButton)
    expect(mocks.vaultRequestDeposit).toHaveBeenCalledWith(assets(2))
    expect(screen.getByRole('dialog', { name: 'Deposit flow' })).toBeInTheDocument()
  })

  it('manages asynchronous deposit and withdrawal requests without user finalization', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ seniorHighWaterMark: 70_000_000 })
    mocks.depositRequests = [{
      requestId: 500_002n,
      targetTimestamp: 1_800_007_200,
      directRedeemableShares: 0n,
      pendingAssets: assets(25),
      pendingSharesEstimate: shares(12),
      claimableAssets: 0n,
      claimableShares: 0n,
      refundableAssets: 0n,
      matured: false,
    }]
    const { unmount } = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))
    const pendingDepositSection = screen.getByRole('heading', { name: 'Pending deposits' }).closest('section')
    expect(within(pendingDepositSection!).getByText('Expected processing')).toBeInTheDocument()
    expect(within(pendingDepositSection!).getByText('Estimated shares')).toBeInTheDocument()
    expect(within(pendingDepositSection!).queryByText('Eligible since')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Cancel deposit' }))
    expect(mocks.vaultCancelPendingDeposit).not.toHaveBeenCalled()
    const cancelDepositFlow = screen.getByRole('dialog', { name: 'Cancel deposit flow' })
    expect(within(cancelDepositFlow).getByText('Review').closest('li')).toHaveAttribute('aria-current', 'step')
    expect(within(cancelDepositFlow).getByText('Complete')).toBeInTheDocument()
    fireEvent.click(within(cancelDepositFlow).getByRole('button', { name: 'Cancel deposit' }))
    expect(mocks.vaultCancelPendingDeposit).toHaveBeenCalledWith(500_002n)

    unmount()
    mocks.depositRequests = [{
      requestId: 500_002n,
      targetTimestamp: 1_800_007_200,
      directRedeemableShares: 0n,
      pendingAssets: assets(25),
      pendingSharesEstimate: shares(12),
      claimableAssets: assets(25),
      claimableShares: shares(12),
      refundableAssets: 0n,
      matured: true,
    }]
    const claimView = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))
    const claimDepositSection = screen.getByRole('heading', { name: 'Pending deposits' }).closest('section')
    expect(within(claimDepositSection!).getByText('Eligible since')).toBeInTheDocument()
    expect(within(claimDepositSection!).queryByText('Estimated shares')).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: /Finalize/i })).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Move shares to wallet' }))
    expect(mocks.vaultClaimDepositShares).not.toHaveBeenCalled()
    const claimDepositFlow = screen.getByRole('dialog', { name: 'Move shares flow' })
    expect(within(claimDepositFlow).getByText(
      /cooldown began when the deposit became active/i
    )).toBeInTheDocument()
    fireEvent.click(within(claimDepositFlow).getByRole('button', { name: 'Move shares' }))
    expect(mocks.vaultClaimDepositShares).toHaveBeenCalledWith(500_002n)

    claimView.unmount()
    mocks.depositRequests = []
    mocks.redeemRequests = [{
      requestId: 500_003n,
      targetTimestamp: 1_800_010_800,
      pendingShares: 0n,
      pendingAssetsEstimate: assets(10),
      claimableShares: shares(5),
      claimableAssets: assets(10),
      refundableShares: 0n,
      refundPending: false,
      matured: true,
    }]
    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))
    const claimWithdrawalSection = screen.getByRole('heading', { name: 'Pending withdrawals' }).closest('section')
    expect(within(claimWithdrawalSection!).getByText('Eligible since')).toBeInTheDocument()
    expect(within(claimWithdrawalSection!).queryByText('Estimated USDG')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Move USDG to wallet' }))
    expect(mocks.vaultClaimRedeem).not.toHaveBeenCalled()
    const claimWithdrawalFlow = screen.getByRole('dialog', { name: 'Move USDG flow' })
    fireEvent.click(within(claimWithdrawalFlow).getByRole('button', { name: 'Move USDG' }))
    expect(mocks.vaultClaimRedeem).toHaveBeenCalledWith(500_003n, shares(5))
  })

  it('queues an activated deposit directly for withdrawal after its cooldown', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ seniorHighWaterMark: 70_000_000 })
    mocks.depositRequests = [{
      requestId: 500_006n,
      targetTimestamp: 1_800_021_600,
      activationTimestamp: 1_800_021_720,
      cooldownEndsAt: 1_800_025_320n,
      directRedeemableShares: shares(12),
      pendingAssets: 0n,
      pendingSharesEstimate: 0n,
      claimableAssets: assets(25),
      claimableShares: shares(12),
      refundableAssets: 0n,
      matured: true,
    }]

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))

    expect(screen.getByText('Activated')).toBeInTheDocument()
    expect(screen.getByText('Withdrawal ready')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Queue direct withdrawal' }))
    expect(mocks.vaultRequestRedeemFromClaimableDeposit).not.toHaveBeenCalled()

    const directWithdrawalFlow = screen.getByRole('dialog', { name: 'Queue withdrawal flow' })
    expect(within(directWithdrawalFlow).getByText(/without entering your wallet/i)).toBeInTheDocument()
    fireEvent.click(within(directWithdrawalFlow).getByRole('button', { name: 'Queue withdrawal' }))
    expect(mocks.vaultRequestRedeemFromClaimableDeposit).toHaveBeenCalledWith(
      500_006n,
      shares(12),
    )
  })

  it('reviews recovery, withdrawal cancellation, and share reclaim actions in the step flow', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ seniorHighWaterMark: 70_000_000 })
    mocks.depositRequests = [{
      requestId: 500_004n,
      targetTimestamp: 1_800_007_200,
      directRedeemableShares: 0n,
      pendingAssets: 0n,
      pendingSharesEstimate: 0n,
      claimableAssets: 0n,
      claimableShares: 0n,
      refundableAssets: assets(7),
      matured: true,
    }]

    const recoveryView = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))
    const recoverDepositSection = screen.getByRole('heading', { name: 'Pending deposits' }).closest('section')
    expect(within(recoverDepositSection!).getByText('Eligible since')).toBeInTheDocument()
    expect(within(recoverDepositSection!).queryByText('Estimated shares')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Return USDG to wallet' }))
    expect(mocks.vaultCancelPendingDeposit).not.toHaveBeenCalled()
    const recoverFlow = screen.getByRole('dialog', { name: 'Return USDG flow' })
    expect(within(recoverFlow).getByText('Complete')).toBeInTheDocument()
    fireEvent.click(within(recoverFlow).getByRole('button', { name: 'Return USDG' }))
    expect(mocks.vaultCancelPendingDeposit).toHaveBeenCalledWith(500_004n)

    recoveryView.unmount()
    mocks.depositRequests = []
    mocks.redeemRequests = [{
      requestId: 500_005n,
      targetTimestamp: 1_800_010_800,
      pendingShares: shares(3),
      pendingAssetsEstimate: assets(6),
      claimableShares: 0n,
      claimableAssets: 0n,
      refundableShares: 0n,
      refundPending: false,
      matured: false,
    }]

    const cancelView = renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))
    fireEvent.click(screen.getByRole('button', { name: 'Cancel withdrawal' }))
    expect(mocks.vaultCancelRedeemRequest).not.toHaveBeenCalled()
    const cancelFlow = screen.getByRole('dialog', { name: 'Cancel withdrawal flow' })
    fireEvent.click(within(cancelFlow).getByRole('button', { name: 'Cancel withdrawal' }))
    expect(mocks.vaultCancelRedeemRequest).toHaveBeenCalledWith(500_005n)

    cancelView.unmount()
    mocks.redeemRequests = [{
      requestId: 500_006n,
      targetTimestamp: 1_800_010_800,
      pendingShares: 0n,
      pendingAssetsEstimate: 0n,
      claimableShares: 0n,
      claimableAssets: 0n,
      refundableShares: shares(2),
      refundPending: true,
      matured: true,
    }]

    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Your position' }))
    const reclaimWithdrawalSection = screen.getByRole('heading', { name: 'Pending withdrawals' }).closest('section')
    expect(within(reclaimWithdrawalSection!).getByText('Eligible since')).toBeInTheDocument()
    expect(within(reclaimWithdrawalSection!).queryByText('Estimated USDG')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Return shares to wallet' }))
    expect(mocks.vaultClaimRedeemRefund).not.toHaveBeenCalled()
    const reclaimFlow = screen.getByRole('dialog', { name: 'Return shares flow' })
    fireEvent.click(within(reclaimFlow).getByRole('button', { name: 'Return shares' }))
    expect(mocks.vaultClaimRedeemRefund).toHaveBeenCalledWith(500_006n)
  })

  it('reviews valid amounts on the correct network and switches a wrong-network wallet', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({ seniorHighWaterMark: 70_000_000 })
    mocks.quoteContractsData = [success(shares(50)), success(shares(50))]
    mocks.vaultHistory = completeHistoryFixture()

    const { unmount } = renderVaults('/vaults/senior')
    const amountInput = screen.getByPlaceholderText('0.00')
    const reviewButton = screen.getByRole('button', { name: 'Review deposit' })
    expect(reviewButton).toBeDisabled()

    fireEvent.change(amountInput, { target: { value: '100' } })
    expect(reviewButton).toBeEnabled()
    fireEvent.click(reviewButton)
    await waitFor(() => {
      expect(screen.getByRole('dialog', { name: 'Deposit flow' })).toBeInTheDocument()
    })
    const preview = screen.getByRole('dialog', { name: 'Deposit flow' })
    expect(within(preview).getByText('Review').closest('li')).toHaveAttribute('aria-current', 'step')
    expect(within(preview).getByText('Wallet')).toBeInTheDocument()
    expect(within(preview).getByText('Submitted')).toBeInTheDocument()
    expect(within(preview).getByText('7d realized APY')).toBeInTheDocument()
    expect(within(preview).getByText('+5.24%')).toBeInTheDocument()
    expect(within(preview).getByText('psLP')).toHaveClass('border', 'font-mono')
    expect(mocks.quoteRefetch).toHaveBeenCalledTimes(1)
    fireEvent.click(screen.getByRole('button', { name: 'Confirm deposit' }))
    expect(mocks.vaultReset).toHaveBeenCalledTimes(2)
    expect(mocks.vaultRequestDeposit).toHaveBeenCalledWith(assets(100))
    expect(screen.getByRole('dialog', { name: 'Deposit flow' })).toBeInTheDocument()

    unmount()
    mocks.chainId = 1
    renderVaults('/vaults/senior')
    fireEvent.click(screen.getByRole('button', { name: 'Switch to Arbitrum Sepolia' }))
    expect(mocks.switchToArbitrumSepolia).toHaveBeenCalledTimes(1)
    expect(mocks.connectWallet).not.toHaveBeenCalled()
  })

  it('blocks excess deposits but still permits withdrawal requests in degraded mode', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({
      degradedMode: true,
      seniorHighWaterMark: 70_000_000,
      walletAssets: 50,
    })
    mocks.quoteContractsData = [success(shares(1)), success(shares(1))]

    renderVaults('/vaults/junior')
    const amountInput = screen.getByPlaceholderText('0.00')
    fireEvent.change(amountInput, { target: { value: '100' } })
    expect(screen.getByText('Exceeds available balance.')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review deposit' })).toBeDisabled()

    fireEvent.click(screen.getByRole('button', { name: /withdraw/i }))
    fireEvent.change(screen.getByPlaceholderText('0.00'), { target: { value: '0.5' } })
    expect(screen.getByRole('button', { name: 'Review withdrawal' })).toBeEnabled()
    expect(screen.queryByText(/Withdrawals below 1 USDG/i)).not.toBeInTheDocument()
    expect(screen.queryByText(/Withdrawals are unavailable while the protocol is in degraded mode/i)).not.toBeInTheDocument()
  })

  it('blocks zero-share quotes and explains when Junior deposits are closed at the entry floor or share cap', async () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({
      seniorHighWaterMark: 70_000_000,
      juniorMaxRequestDeposit: 0,
    })
    mocks.quoteContractsData = [success(0n), success(0n)]

    const closedView = renderVaults('/vaults/junior')
    expect(screen.getByText(/share-price entry floor or share supply limit/i)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review deposit' })).toBeDisabled()
    closedView.unmount()

    mocks.readContractsData = liveReadFixture({
      seniorHighWaterMark: 70_000_000,
      juniorMaxRequestDeposit: 10_000,
    })
    mocks.quoteContractsData = [success(0n), success(0n)]

    renderVaults('/vaults/junior')
    fireEvent.change(screen.getByPlaceholderText('0.00'), { target: { value: '100' } })
    expect(screen.getByText(/quotes 0 vault shares/i)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review deposit' })).toBeDisabled()

    // Even if an initial quote was nonzero, a zero-share refresh rejects opening the review dialog.
    mocks.quoteContractsData = [success(shares(10)), success(shares(10))]
    mocks.quoteRefetch.mockResolvedValueOnce({ data: [success(0n), success(0n)] })
    fireEvent.change(screen.getByPlaceholderText('0.00'), { target: { value: '101' } })
    const reviewButton = screen.getByRole('button', { name: 'Review deposit' })
    expect(reviewButton).toBeEnabled()
    fireEvent.click(reviewButton)
    await waitFor(() => {
      expect(screen.getByText(/quotes 0 vault shares/i)).toBeInTheDocument()
    })
    expect(screen.queryByRole('dialog', { name: 'Deposit flow' })).not.toBeInTheDocument()
  })

  it('explains why wallet withdrawals are unavailable when shares are in Pending activity or wallet balance is zero', () => {
    mocks.account.address = '0x1111111111111111111111111111111111111111'
    mocks.account.isConnected = true
    mocks.readContractsData = liveReadFixture({
      juniorUserShares: 0,
      juniorMaxRequestRedeem: 0,
    })

    // 1. Settled deposit in Pending activity still inside its 1-hour cooldown
    const cooldownEndsAt = BigInt(Math.floor(Date.now() / 1_000) + 1_800)
    mocks.depositRequests = [{
      requestId: 500_006n,
      targetTimestamp: 1_800_021_600,
      activationTimestamp: 1_800_021_720,
      cooldownEndsAt,
      directRedeemableShares: 0n,
      pendingAssets: 0n,
      pendingSharesEstimate: 0n,
      claimableAssets: assets(50),
      claimableShares: shares(50),
      refundableAssets: 0n,
      matured: true,
    }]
    const cooldownView = renderVaults('/vaults/junior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('Deposit shares in cooldown')).toBeInTheDocument()
    expect(screen.getByText(/Your wallet holds 0 pjLP/i)).toBeInTheDocument()
    expect(screen.getByLabelText(/seconds until withdrawals are available/i)).toBeInTheDocument()
    expect(screen.queryByText('Withdrawals are temporarily unavailable')).not.toBeInTheDocument()
    cooldownView.unmount()

    // 2. Settled deposit in Pending activity whose cooldown has elapsed
    mocks.depositRequests = [{
      requestId: 500_006n,
      targetTimestamp: 1_800_021_600,
      activationTimestamp: 1_800_021_720,
      cooldownEndsAt: 1_800_025_320n,
      directRedeemableShares: shares(50),
      pendingAssets: 0n,
      pendingSharesEstimate: 0n,
      claimableAssets: assets(50),
      claimableShares: shares(50),
      refundableAssets: 0n,
      matured: true,
    }]
    const readyView = renderVaults('/vaults/junior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('Your shares are ready in Pending activity')).toBeInTheDocument()
    expect(screen.getByText(/queue a direct withdrawal or move shares to your wallet/i)).toBeInTheDocument()
    expect(screen.queryByText('Withdrawals are temporarily unavailable')).not.toBeInTheDocument()
    readyView.unmount()

    // 3. Pending unprocessed deposit
    mocks.depositRequests = [{
      requestId: 500_007n,
      targetTimestamp: 1_800_025_200,
      directRedeemableShares: 0n,
      pendingAssets: assets(50),
      pendingSharesEstimate: shares(50),
      claimableAssets: 0n,
      claimableShares: 0n,
      refundableAssets: 0n,
      matured: false,
    }]
    const pendingDepositView = renderVaults('/vaults/junior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('Deposit awaiting hourly processing')).toBeInTheDocument()
    expect(screen.queryByText('Withdrawals are temporarily unavailable')).not.toBeInTheDocument()
    pendingDepositView.unmount()

    // 4. Zero wallet shares with a pending withdrawal
    mocks.depositRequests = []
    mocks.redeemRequests = [{
      requestId: 500_008n,
      targetTimestamp: 1_800_028_800,
      pendingShares: shares(50),
      pendingAssetsEstimate: assets(50),
      claimableShares: 0n,
      claimableAssets: 0n,
      refundableShares: 0n,
      refundPending: false,
      matured: false,
    }]
    const pendingRedeemView = renderVaults('/vaults/junior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('No shares left in your wallet')).toBeInTheDocument()
    expect(screen.queryByText('Withdrawals are temporarily unavailable')).not.toBeInTheDocument()
    pendingRedeemView.unmount()

    // 5. Zero wallet shares and no pending activity
    mocks.redeemRequests = []
    const emptyWalletView = renderVaults('/vaults/junior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('No wallet shares to withdraw')).toBeInTheDocument()
    expect(screen.queryByText('Withdrawals are temporarily unavailable')).not.toBeInTheDocument()
    emptyWalletView.unmount()

    // 6. Wallet shares exist, no cooldown, but vault withdrawals are paused
    mocks.readContractsData = liveReadFixture({
      juniorUserShares: 50,
      juniorMaxRequestRedeem: 0,
      juniorWithdrawEnabled: false,
    })
    renderVaults('/vaults/junior')
    fireEvent.click(screen.getByRole('button', { name: 'withdraw' }))
    expect(screen.getByText('Withdrawals are temporarily unavailable')).toBeInTheDocument()
    expect(screen.getByText(/New withdrawal requests are currently paused/i)).toBeInTheDocument()
  })
})
