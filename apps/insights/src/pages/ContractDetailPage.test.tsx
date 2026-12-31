import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import type { Abi } from 'viem'
import type { ProtocolManifestResponse } from '../api'
import { InsightsApiError } from '../api/client'
import { resolvePerpsChain } from '../utils/chain'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { ContractDetailPage } from './ContractDetailPage'

const protocolContext = vi.hoisted(() => vi.fn())
const manifestQuery = vi.hoisted(() => vi.fn())
const protocolEventsQuery = vi.hoisted(() => vi.fn())
const contractAbiHook = vi.hoisted(() => vi.fn())
const readZeroArgMock = vi.hoisted(() => vi.fn())
const readEthBalanceMock = vi.hoisted(() => vi.fn())
const callContractReadMock = vi.hoisted(() => vi.fn())
const simulateContractWriteMock = vi.hoisted(() => vi.fn())
const scanContractLogsMock = vi.hoisted(() => vi.fn())

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: protocolContext }))
vi.mock('../api', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../api')>()),
  useProtocolManifest: manifestQuery,
  useProtocolEvents: protocolEventsQuery,
}))
vi.mock('../contracts/registry', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../contracts/registry')>()),
  useContractAbi: contractAbiHook,
}))
vi.mock('../contracts/rpc', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../contracts/rpc')>()),
  getContractPublicClient: () => ({}),
  readZeroArgFunctions: readZeroArgMock,
  readContractEthBalance: readEthBalanceMock,
  callContractRead: callContractReadMock,
  simulateContractWrite: simulateContractWriteMock,
  scanContractLogs: scanContractLogsMock,
}))

const ORDER_ROUTER_ADDR = '0xB4c7548ba764e22107964637e31558af724c1c3E'
const CFD_ENGINE_ADDR = '0xa3C43242F4E0a7C9a21Bd7dE48376D2f0779CaA6'
const PAUSE_ADDR = '0x59bb4dd58F9dd146F61A4aF8F7311ab2f4793056'

const SAMPLE_ABI: Abi = [
  {
    type: 'function',
    name: 'engine',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'address' }],
  },
  {
    type: 'function',
    name: 'maxPendingOrders',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'renounceOwnership',
    stateMutability: 'pure',
    inputs: [],
    outputs: [],
  },
  {
    type: 'function',
    name: 'getPendingOrderView',
    stateMutability: 'view',
    inputs: [{ name: 'orderId', type: 'uint256' }],
    outputs: [{ name: 'exists', type: 'bool' }],
  },
  {
    type: 'function',
    name: 'expireOrder',
    stateMutability: 'nonpayable',
    inputs: [{ name: 'orderId', type: 'uint256' }],
    outputs: [],
  },
  {
    type: 'event',
    name: 'OrderCommitted',
    anonymous: false,
    inputs: [
      { name: 'orderId', type: 'uint256', indexed: true },
      { name: 'account', type: 'address', indexed: true },
    ],
  },
  {
    type: 'error',
    name: 'OrderRouter__OrderNotFound',
    inputs: [{ name: 'orderId', type: 'uint256' }],
  },
]

const sampleManifest: ProtocolManifestResponse = {
  network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
  observedAt: '2026-12-01T15:00:00Z',
  rpcAvailable: true,
  verifiedAtBlock: '333200000',
  release: {
    version: 'v2.1.0',
    date: '2026-11-27',
    phase: 'active',
    deploymentBlock: '333192048',
    sourceCommit: 'd5ef9725f72f5e131272da27004266d8a3d51e50',
    forgeVersion: '1.5.1-stable',
    manifestSha256: 'c3bbe008ddf765525863abc52ccac3edd26e3f1c255b773692a47ae30d1820e3',
    bundleSha256: 'c6ac1fbdc24078e4e6c39c172d0ce5aaa0a24fce3cb09d2fc8c47b2b74659843',
    pythAddress: '0x0B73614636C855Bf23F342F307FB981A3e47f42B',
    schemaVersion: 4,
    orderInterfaceVersion: 3,
    aaManifestVersion: 'v2',
  },
  settlementToken: {
    name: 'Mock USDG',
    symbol: 'USDG',
    decimals: 6,
    isMock: true,
    address: '0x66705F56f2c88C9474d021D9C6AFE134205a63CE',
  },
  safety: {
    available: true,
    phase: 'active',
    lastMarkPrice: '94743619',
    lastMarkTime: '2026-12-01T14:59:30Z',
    tradingActive: true,
    withdrawalLive: true,
    lpEpochSettlementPaused: false,
    oracleFrozen: false,
    fadWindow: false,
    housePoolPaused: false,
    degradedMode: false,
  },
  verification: {
    totalContracts: 3,
    verifiedCount: 3,
    mismatchCount: 0,
    uncheckedCount: 0,
    matchedParameters: 1,
    driftedParameters: 0,
    unavailableParameters: 0,
  },
  parameters: [
    {
      key: 'maxPendingOrders',
      category: 'trader',
      label: 'Max pending orders',
      unit: 'count',
      contract: 'OrderRouter',
      description: 'Maximum concurrent pending orders per account.',
      manifestDefault: '5',
      liveValue: '5',
      status: 'match',
    },
  ],
  contracts: [
    {
      key: 'orderRouter',
      name: 'OrderRouter',
      category: 'orders',
      role: 'Entrypoint for order commit, execution, expiry, and liquidations.',
      address: ORDER_ROUTER_ADDR,
      expectedCodeHash: '0xa46e0b1b93d3d2bf95330517b9504e447edc7d27d6d7cf15000b45dd67df33db',
      actualCodeHash: '0xa46e0b1b93d3d2bf95330517b9504e447edc7d27d6d7cf15000b45dd67df33db',
      verified: true,
      usdgBalanceAssets: '125000000',
    },
    {
      key: 'cfdEngine',
      name: 'CfdEngine',
      category: 'core',
      role: 'Core perpetuals position accounting and margin engine.',
      address: CFD_ENGINE_ADDR,
      expectedCodeHash: '0xeee3b771bddcd658ac75165e58711f22cae5cb01b1497dd0168c63f7ff8152ce',
      actualCodeHash: '0xeee3b771bddcd658ac75165e58711f22cae5cb01b1497dd0168c63f7ff8152ce',
      verified: true,
      usdgBalanceAssets: '0',
    },
    {
      key: 'emergencyPauseCoordinator',
      name: 'EmergencyPauseCoordinator',
      category: 'safety',
      role: 'Guardian emergency pause coordinator.',
      address: PAUSE_ADDR,
      expectedCodeHash: '0x1d758276bf72e4648f498fbf4d472d0781e51cd62514a361ee6eed03c332c67e',
      actualCodeHash: '0x1d758276bf72e4648f498fbf4d472d0781e51cd62514a361ee6eed03c332c67e',
      verified: true,
      usdgBalanceAssets: '0',
    },
  ],
  releaseHistory: [],
}

function renderContractPage(initialEntry: string, initial: 'de-DE' | 'en' = 'en') {
  const qc = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  return render(
    <QueryClientProvider client={qc}>
      <MemoryRouter initialEntries={[initialEntry]}>
        <LocaleProvider initial={initial}>
          <Routes>
            <Route path="/protocol/contracts/:contractId" element={<ContractDetailPage />} />
          </Routes>
        </LocaleProvider>
      </MemoryRouter>
    </QueryClientProvider>,
  )
}

describe('ContractDetailPage', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    protocolContext.mockReturnValue({
      chainId: 421614,
      chain: resolvePerpsChain(421614),
      releaseVersion: 'v2.1.0',
      blockNumber: 333200000,
      observedAt: '2026-12-01T15:00:00Z',
    })
    manifestQuery.mockReturnValue({
      data: sampleManifest,
      isLoading: false,
      isError: false,
      error: null,
      refetch: vi.fn(),
    })
    protocolEventsQuery.mockReturnValue({
      data: {
        network: sampleManifest.network,
        observedAt: sampleManifest.observedAt,
        events: [],
        hasMore: false,
        nextCursor: null,
      },
      isLoading: false,
      isError: false,
      isFetching: false,
      error: null,
      refetch: vi.fn(),
    })
    contractAbiHook.mockImplementation((key: string | undefined) => ({
      data: null,
      isLoading: false,
      entry:
        key === 'orderRouter'
          ? {
              artifactName: 'OrderRouter',
              coverage: 'full',
              readCount: 3,
              writeCount: 1,
              eventCount: 1,
              errorCount: 1,
              abiSha256: 'abc123',
              compiler: {
                compilerVersion: '0.8.39+commit.ce47f2c8',
                evmVersion: 'prague',
                optimizerRuns: 200,
                viaIR: true,
                runtimeBytecodeBytes: 21285,
              },
              docs: {
                title: 'OrderRouter',
                notice: 'Canonical FIFO order commitment and execution router.',
                methods: {
                  'maxPendingOrders()': {
                    notice: 'Maximum concurrent pending orders per account.',
                  },
                  'getPendingOrderView(uint256)': {
                    notice: 'Returns pending order view for an order id.',
                    params: {
                      orderId: 'Unique sequential order identifier.',
                    },
                  },
                },
                events: {
                  'OrderCommitted(uint256,address)': {
                    notice: 'Emitted when a trader commits a new pending order.',
                    details: 'Indexed by order and account.',
                    params: { orderId: 'The committed order identifier.' },
                  },
                },
              },
              abi: SAMPLE_ABI,
            }
          : null,
      bundle: null,
      protocolErrorAbi: [],
    }))
    readEthBalanceMock.mockResolvedValue(500_000_000_000_000_000n)
    readZeroArgMock.mockResolvedValue({
      'engine()': { status: 'success', value: CFD_ENGINE_ADDR },
      'maxPendingOrders()': { status: 'success', value: 5n },
    })
  })

  it('localizes ABI categories but preserves signatures and the language of source documentation', async () => {
    renderContractPage('/protocol/contracts/orderRouter?tab=abi', 'de-DE')
    for (const [signature, category] of [
      ['engine()', 'Lesen'], ['expireOrder(uint256)', 'Schreiben'],
      ['OrderCommitted(uint256,address)', 'Ereignis'], ['OrderRouter__OrderNotFound(uint256)', 'Fehler'],
    ]) {
      const row = screen.getByText(signature).closest('tr')
      await waitFor(() => expect(row).toHaveTextContent(category))
    }
    const notice = screen.getByText('Maximum concurrent pending orders per account.')
    expect(notice).toHaveAttribute('lang', 'en')
    expect(notice).toHaveAttribute('dir', 'ltr')
  })

  it('explains in German that the write simulator never requests signatures or broadcasts transactions', async () => {
    renderContractPage('/protocol/contracts/orderRouter?tab=write', 'de-DE')
    const panel = await screen.findByRole('tabpanel', { name: /Schreibsimulation/ })
    expect(panel).toHaveTextContent(/Nur Simulation.*nie zu einer Signatur.*keine Transaktionen an die Blockchain/)
    expect(simulateContractWriteMock).not.toHaveBeenCalled()
  })

  it('distinguishes a rate limit from a confirmed missing configuration', () => {
    manifestQuery.mockReturnValue({
      isLoading: false,
      isError: true,
      error: new InsightsApiError('private', 429, 'RATE_LIMITED', 27),
      refetch: vi.fn(),
    })

    renderContractPage('/protocol/contracts/orderRouter')

    expect(screen.getByText('Protocol manifest unavailable')).toBeInTheDocument()
    expect(screen.getByText(/Try again in 27 seconds/)).toBeInTheDocument()
    expect(screen.queryByText('Contract not found in active manifest')).not.toBeInTheDocument()
    expect(screen.queryByText(/private/)).not.toBeInTheDocument()
  })

  it('renders contract identity, live zero-arg state with cross-contract links, and owned parameters', async () => {
    renderContractPage('/protocol/contracts/orderRouter')

    expect(screen.getByRole('heading', { level: 1, name: 'OrderRouter' })).toBeInTheDocument()
    expect(screen.getByText('Bytecode Verified')).toBeInTheDocument()
    expect(screen.getByText('125.00 USDG')).toBeInTheDocument()
    expect(screen.getByText('Max pending orders')).toBeInTheDocument()
    expect(
      screen.getByText('Canonical FIFO order commitment and execution router.'),
    ).toBeInTheDocument()
    expect(screen.getByText(/21,285 \/ 24,576 bytes/)).toBeInTheDocument()

    await waitFor(() => {
      expect(screen.getByText('0.5 ETH')).toBeInTheDocument()
      expect(screen.getByRole('link', { name: /CfdEngine/i })).toHaveAttribute(
        'href',
        '/protocol/contracts/cfdEngine',
      )
    })

    const state = within(screen.getByRole('region', { name: /Live On-Chain State/ }))
    expect(state.getByText('Maximum concurrent pending orders per account.')).toHaveAttribute('lang', 'en')
    // Void zero-arg pure revert-stubs (e.g. renounceOwnership) are omitted from Live On-Chain State
    expect(screen.queryByText('renounceOwnership()')).not.toBeInTheDocument()
  })

  it('resolves contracts by 0x address as well as contract key', () => {
    renderContractPage(`/protocol/contracts/${ORDER_ROUTER_ADDR.toLowerCase()}`)
    expect(screen.getByRole('heading', { level: 1, name: 'OrderRouter' })).toBeInTheDocument()
  })

  it('executes interactive read queries and dry-run write simulations with calldata', async () => {
    callContractReadMock.mockResolvedValueOnce({
      ok: true,
      calldata: '0x12345678',
      rawReturnData: '0x0000000000000000000000000000000000000000000000000000000000000001',
      decoded: true,
      elapsedMs: 18,
    })
    simulateContractWriteMock.mockResolvedValueOnce({
      ok: false,
      calldata: '0xdeadbeef',
      revert: {
        name: 'OrderRouter__OrderNotFound',
        signature: 'OrderRouter__OrderNotFound(42)',
        summary: 'OrderRouter__OrderNotFound(42)',
        rawData: '0xabcdef12',
      },
      elapsedMs: 24,
    })

    renderContractPage('/protocol/contracts/orderRouter?tab=read')

    fireEvent.click(screen.getByRole('button', { name: /getPendingOrderView/i }))
    fireEvent.change(screen.getByLabelText(/orderId/i), { target: { value: '42' } })
    fireEvent.click(screen.getByRole('button', { name: /Query \(eth_call\)/i }))

    await waitFor(() => {
      expect(callContractReadMock).toHaveBeenCalledTimes(1)
      expect(screen.getByText('Returned')).toBeInTheDocument()
      expect(screen.getByText('true')).toBeInTheDocument()
    })

    // Switch to Write Simulator
    fireEvent.click(screen.getByRole('tab', { name: /Write Simulator/i }))
    expect(screen.getByText(/Simulation only \(non-custodial\)/i)).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /expireOrder/i }))
    fireEvent.change(screen.getByLabelText(/orderId/i), { target: { value: '42' } })
    fireEvent.click(screen.getByRole('button', { name: /Simulate \(eth_call\)/i }))

    await waitFor(() => {
      expect(simulateContractWriteMock).toHaveBeenCalledTimes(1)
      expect(screen.getByText('Reverted')).toBeInTheDocument()
      expect(screen.getByText('OrderRouter__OrderNotFound(42)')).toBeInTheDocument()
    })
  })

  it('separates Event Logs (indexed + RPC scan) from Declared Events and supports cross-tab filtering', async () => {
    scanContractLogsMock.mockResolvedValueOnce({
      fromBlock: 333190000n,
      toBlock: 333200000n,
      latestBlock: 333200000n,
      logs: [
        {
          id: '0xaa:1',
          txHash: `0x${'a'.repeat(64)}`,
          blockNumber: 333199500n,
          logIndex: 1,
          eventName: 'OrderCommitted',
          decodedArgs: { orderId: 7n },
          topics: ['0x01'],
          data: '0x',
        },
      ],
    })

    // Declared Events tab renders only the static ABI event schema (no indexed log feed)
    renderContractPage('/protocol/contracts/orderRouter?tab=events')
    expect(screen.getByText('Declared ABI Events')).toBeInTheDocument()
    expect(screen.getByText('Indexed by order and account.')).toHaveAttribute('lang', 'en')
    expect(screen.getByTitle('The committed order identifier.')).toHaveAttribute('lang', 'en')
    expect(screen.getByText('OrderCommitted')).toBeInTheDocument()
    expect(screen.queryByText(/Live RPC Scan/i)).not.toBeInTheDocument()

    // Clicking "View logs →" switches to the separate Event Logs tab filtered to OrderCommitted
    fireEvent.click(screen.getByRole('button', { name: /View logs →/i }))
    expect(screen.queryByText('Declared ABI Events')).not.toBeInTheDocument()
    expect(screen.getByText(/Indexed events for OrderRouter/i)).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /Live RPC Scan/i }))
    fireEvent.click(screen.getByRole('button', { name: /Scan recent logs/i }))

    await waitFor(() => {
      expect(scanContractLogsMock).toHaveBeenCalledTimes(1)
      expect(screen.getByText(/orderId=7/)).toBeInTheDocument()
    })

    fireEvent.click(screen.getByRole('tab', { name: /ABI & Selectors/i }))
    expect(screen.getByText('Selectors, Topics & Custom Errors')).toBeInTheDocument()
    expect(screen.getByText('OrderRouter__OrderNotFound(uint256)')).toBeInTheDocument()
  })

  it('gracefully handles contracts whose full ABI is pending and unknown contract IDs', () => {
    renderContractPage('/protocol/contracts/emergencyPauseCoordinator')
    expect(
      screen.getByRole('heading', { level: 1, name: 'EmergencyPauseCoordinator' }),
    ).toBeInTheDocument()
    expect(screen.getByText('ABI Pending')).toBeInTheDocument()
    expect(screen.getByText(/Full compiled ABI not yet bundled/i)).toBeInTheDocument()

    renderContractPage('/protocol/contracts/doesNotExist')
    expect(
      screen.getByRole('heading', { level: 1, name: /Contract not found in active manifest/i }),
    ).toBeInTheDocument()
  })
})
