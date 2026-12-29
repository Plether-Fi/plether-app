import { useMemo, useState } from 'react'
import { Link, useNavigate, useParams, useSearchParams } from 'react-router-dom'
import { useQuery } from '@tanstack/react-query'
import { formatEther, isAddress, type Abi, type Address } from 'viem'
import {
  InsightsApiError,
  PROTOCOL_CORE_GITHUB_REPO,
  formatProtocolParamValue,
  protocolCommitGitHubUrl,
  protocolContractGitHubUrl,
  shortHash,
  useProtocolManifest,
  type ProtocolContractCategory,
  type ProtocolContractRecord,
  type ProtocolParameterRecord,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { BreadcrumbActionLink, PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { ContractAbiPanel } from '../components/contracts/ContractAbiPanel'
import {
  ContractDeclaredEventsPanel,
  ContractEventLogsPanel,
} from '../components/contracts/ContractEventsPanel'
import { ContractMethodCard } from '../components/contracts/ContractMethodCard'
import { ContractValueView } from '../components/contracts/ContractValueView'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { inspectContractAbi } from '../contracts/abiUtils'
import { useContractAbi } from '../contracts/registry'
import {
  getContractPublicClient,
  readContractEthBalance,
  readZeroArgFunctions,
  resolvePublicRpcUrl,
  type ZeroArgReadResult,
} from '../contracts/rpc'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { formatAssets, shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type ContractTabId = 'overview' | 'read' | 'write' | 'logs' | 'events' | 'abi'
type WriteMethodFilter = 'all' | 'user' | 'admin' | 'payable'

const VALID_TABS: readonly ContractTabId[] = ['overview', 'read', 'write', 'logs', 'events', 'abi']

const CATEGORY_LABEL: Record<ProtocolContractCategory, string> = {
  core: 'Core',
  orders: 'Orders',
  liquidity: 'Liquidity',
  oracle: 'Oracle & Lenses',
  safety: 'Safety & Admin',
}

function GitHubIcon({ className = 'h-3 w-3 shrink-0' }: { className?: string }) {
  return (
    <svg viewBox="0 0 16 16" fill="currentColor" aria-hidden="true" className={className}>
      <path d="M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27s1.36.09 2 .27c1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.01 8.01 0 0 0 16 8c0-4.42-3.58-8-8-8Z" />
    </svg>
  )
}

function formatEthBalance(wei: bigint): string {
  const eth = Number(formatEther(wei))
  if (!Number.isFinite(eth)) return `${formatEther(wei)} ETH`
  if (wei === 0n) return '0 ETH'
  if (eth < 0.0001) return '<0.0001 ETH'
  return `${eth.toLocaleString('en-US', { maximumFractionDigits: 4 })} ETH`
}

function resolveContractFromManifest(
  contracts: readonly ProtocolContractRecord[],
  contractId: string,
): ProtocolContractRecord | null {
  const needle = contractId.trim().toLowerCase()
  if (!needle) return null
  return (
    contracts.find(
      (c) =>
        c.key.toLowerCase() === needle ||
        c.address.toLowerCase() === needle ||
        c.name.toLowerCase() === needle,
    ) ?? null
  )
}

function matchContractParameters(
  params: readonly ProtocolParameterRecord[],
  contract: ProtocolContractRecord,
): ProtocolParameterRecord[] {
  const nameLower = contract.name.toLowerCase()
  const keyLower = contract.key.toLowerCase()
  return params.filter((p) => {
    const target = p.contract.trim().toLowerCase()
    return target === nameLower || target === keyLower
  })
}

function verifyPill(verified: boolean | null): { tone: StatusTone; label: string } {
  if (verified === true) return { tone: 'live', label: 'Bytecode Verified' }
  if (verified === false) return { tone: 'blocked', label: 'Bytecode Mismatch' }
  return { tone: 'unknown', label: 'Bytecode Unchecked' }
}

function AbiCoverageNotice({
  coverage,
  contractName,
  releaseVersion,
}: {
  coverage: 'full' | 'subset' | 'missing'
  contractName: string
  releaseVersion: string | null
}) {
  if (coverage === 'full') return null

  return (
    <div
      className="border border-brand-border/30 bg-app-bg/70 px-4 py-3 text-xs text-content-secondary"
      role="status"
    >
      <p className="font-semibold text-content-primary">
        {coverage === 'subset'
          ? `Showing compiled consumer-subset ABI for ${contractName}`
          : `Full compiled ABI not yet bundled for ${contractName}`}
      </p>
      <p className="mt-1 leading-5 text-content-tertiary">
        Generate complete public read/write methods, events, and custom errors from the pinned{' '}
        {releaseVersion ? `Core ${releaseVersion}` : 'Core'} release bundle or Foundry build output:
      </p>
      <code className="mt-2 block overflow-x-auto border border-brand-border/20 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-brand-peach">
        npm run contracts:generate-abis -- --bundle /path/to/perps-release.tar.gz
      </code>
    </div>
  )
}

export function ContractDetailPage() {
  const { contractId = '' } = useParams()
  const navigate = useNavigate()
  const [searchParams, setSearchParams] = useSearchParams()

  const ctx = useProtocolContext()
  const manifestQuery = useProtocolManifest()
  const manifest = manifestQuery.data ?? null

  const contract = useMemo(
    () => (manifest ? resolveContractFromManifest(manifest.contracts, contractId) : null),
    [manifest, contractId],
  )

  const contractsByAddress = useMemo(() => {
    const map = new Map<string, ProtocolContractRecord>()
    for (const c of manifest?.contracts ?? []) {
      map.set(c.address.toLowerCase(), c)
    }
    return map
  }, [manifest])

  const abiQuery = useContractAbi(contract?.key)
  const abi: Abi = useMemo(() => abiQuery.entry?.abi ?? [], [abiQuery.entry])
  const contractDocs = abiQuery.entry?.docs
  const compilerInfo = abiQuery.entry?.compiler
  const inspected = useMemo(() => inspectContractAbi(abi), [abi])

  const chain = resolvePerpsChain(manifest?.network.chainId ?? ctx.chainId)
  const rpcUrl = resolvePublicRpcUrl(chain.chainId)
  const publicClient = useMemo(() => getContractPublicClient(chain.chainId), [chain.chainId])

  const rawTab = (searchParams.get('tab') ?? 'overview').toLowerCase() as ContractTabId
  const activeTab: ContractTabId = VALID_TABS.includes(rawTab) ? rawTab : 'overview'
  const tabPanel = usePanelSlide(contract ? VALID_TABS.indexOf(activeTab) : -1, { resize: true })
  const rawEventParam = searchParams.get('event')?.trim()
  const selectedLogEvent = rawEventParam && rawEventParam.length > 0 ? rawEventParam : 'all'

  const setActiveTab = (next: ContractTabId) => {
    setSearchParams(
      (prev) => {
        const copy = new URLSearchParams(prev)
        if (next === 'overview') copy.delete('tab')
        else copy.set('tab', next)
        if (next !== 'logs') copy.delete('event')
        return copy
      },
      { replace: true },
    )
  }

  const setSelectedLogEvent = (eventName: string) => {
    setSearchParams(
      (prev) => {
        const copy = new URLSearchParams(prev)
        copy.set('tab', 'logs')
        if (!eventName || eventName === 'all') copy.delete('event')
        else copy.set('event', eventName)
        return copy
      },
      { replace: true },
    )
  }

  // Interactive Read / Write Simulator controls (scoped per contract so navigating
  // between contracts resets search filters and expanded accordions cleanly)
  const activeContractScope = contract?.key ?? contractId
  const [scopedUi, setScopedUi] = useState<{
    scope: string
    stateSearch: string
    readSearch: string
    writeSearch: string
    writeFilter: WriteMethodFilter
    expandedReadIds: Partial<Record<string, boolean>>
    expandedWriteIds: Partial<Record<string, boolean>>
  }>({
    scope: activeContractScope,
    stateSearch: '',
    readSearch: '',
    writeSearch: '',
    writeFilter: 'all',
    expandedReadIds: {},
    expandedWriteIds: {},
  })

  const ui =
    scopedUi.scope === activeContractScope
      ? scopedUi
      : {
          scope: activeContractScope,
          stateSearch: '',
          readSearch: '',
          writeSearch: '',
          writeFilter: 'all' as WriteMethodFilter,
          expandedReadIds: {} as Partial<Record<string, boolean>>,
          expandedWriteIds: {} as Partial<Record<string, boolean>>,
        }

  const updateScopedUi = (
    updater: (prev: typeof ui) => Partial<Omit<typeof ui, 'scope'>>,
  ) => {
    setScopedUi((prev) => {
      const base =
        prev.scope === activeContractScope
          ? prev
          : {
              scope: activeContractScope,
              stateSearch: '',
              readSearch: '',
              writeSearch: '',
              writeFilter: 'all' as WriteMethodFilter,
              expandedReadIds: {} as Partial<Record<string, boolean>>,
              expandedWriteIds: {} as Partial<Record<string, boolean>>,
            }
      return { ...base, ...updater(base) }
    })
  }

  const { stateSearch, readSearch, writeSearch, writeFilter, expandedReadIds, expandedWriteIds } = ui
  const setStateSearch = (value: string) => {
    updateScopedUi(() => ({ stateSearch: value }))
  }
  const setReadSearch = (value: string) => {
    updateScopedUi(() => ({ readSearch: value }))
  }
  const setWriteSearch = (value: string) => {
    updateScopedUi(() => ({ writeSearch: value }))
  }
  const setWriteFilter = (value: WriteMethodFilter) => {
    updateScopedUi(() => ({ writeFilter: value }))
  }
  const setExpandedReadIds = (
    next:
      | Partial<Record<string, boolean>>
      | ((prev: Partial<Record<string, boolean>>) => Partial<Record<string, boolean>>),
  ) => {
    updateScopedUi((prev) => ({
      expandedReadIds: typeof next === 'function' ? next(prev.expandedReadIds) : next,
    }))
  }
  const setExpandedWriteIds = (
    next:
      | Partial<Record<string, boolean>>
      | ((prev: Partial<Record<string, boolean>>) => Partial<Record<string, boolean>>),
  ) => {
    updateScopedUi((prev) => ({
      expandedWriteIds: typeof next === 'function' ? next(prev.expandedWriteIds) : next,
    }))
  }

  const [simFromInput, setSimFromInput] = useState('')
  const [simBlockInput, setSimBlockInput] = useState('')

  const parsedFrom = useMemo<{ address?: Address; error: string | null }>(() => {
    const trimmed = simFromInput.trim()
    if (!trimmed) return { address: undefined, error: null }
    if (!isAddress(trimmed, { strict: false })) {
      return { address: undefined, error: 'Caller (from) must be a valid 0x address' }
    }
    return { address: trimmed, error: null }
  }, [simFromInput])

  const parsedBlock = useMemo<{ blockNumber?: bigint; error: string | null }>(() => {
    const trimmed = simBlockInput.trim()
    if (!trimmed) return { blockNumber: undefined, error: null }
    if (!/^\d+$/.test(trimmed)) {
      return { blockNumber: undefined, error: 'Block number must be a positive integer' }
    }
    return { blockNumber: BigInt(trimmed), error: null }
  }, [simBlockInput])

  const validContractAddress: Address | null =
    contract?.address && isAddress(contract.address, { strict: false }) ? contract.address : null

  const ethBalanceQuery = useQuery({
    queryKey: ['insights', 'contracts', chain.chainId, validContractAddress?.toLowerCase(), 'ethBalance'],
    enabled: validContractAddress !== null,
    queryFn: () => {
      if (!validContractAddress) throw new Error('Missing contract address')
      return readContractEthBalance(publicClient, validContractAddress)
    },
    staleTime: 60_000,
    retry: 1,
  })

  const zeroArgFunctions = useMemo(
    () => inspected.readFunctions.filter((fn) => fn.isZeroArg && fn.outputs.length > 0),
    [inspected.readFunctions],
  )

  const zeroArgQuery = useQuery<Record<string, ZeroArgReadResult>>({
    queryKey: [
      'insights',
      'contracts',
      chain.chainId,
      validContractAddress?.toLowerCase(),
      'zeroArgReads',
      abiQuery.entry?.abiSha256 ?? 'none',
    ],
    enabled: validContractAddress !== null && zeroArgFunctions.length > 0,
    queryFn: (): Promise<Record<string, ZeroArgReadResult>> => {
      if (!validContractAddress) return Promise.resolve({})
      return readZeroArgFunctions(
        publicClient,
        validContractAddress,
        abi,
        zeroArgFunctions,
        { errorAbis: [abiQuery.protocolErrorAbi] },
      )
    },
    staleTime: 30_000,
    retry: 1,
  })

  const ownedParameters = useMemo(
    () => (manifest && contract ? matchContractParameters(manifest.parameters, contract) : []),
    [manifest, contract],
  )

  const filteredZeroArgFunctions = useMemo(() => {
    const needle = stateSearch.trim().toLowerCase()
    if (!needle) return zeroArgFunctions
    return zeroArgFunctions.filter(
      (fn) => fn.name.toLowerCase().includes(needle) || fn.selector.toLowerCase().includes(needle),
    )
  }, [zeroArgFunctions, stateSearch])

  const filteredReadFunctions = useMemo(() => {
    const needle = readSearch.trim().toLowerCase()
    if (!needle) return inspected.readFunctions
    return inspected.readFunctions.filter(
      (fn) =>
        fn.name.toLowerCase().includes(needle) ||
        fn.signature.toLowerCase().includes(needle) ||
        fn.selector.toLowerCase().includes(needle),
    )
  }, [inspected.readFunctions, readSearch])

  const filteredWriteFunctions = useMemo(() => {
    const needle = writeSearch.trim().toLowerCase()
    return inspected.writeFunctions.filter((fn) => {
      if (writeFilter === 'admin' && !fn.isLikelyAdmin) return false
      if (writeFilter === 'user' && fn.isLikelyAdmin) return false
      if (writeFilter === 'payable' && !fn.isPayable) return false
      if (!needle) return true
      return (
        fn.name.toLowerCase().includes(needle) ||
        fn.signature.toLowerCase().includes(needle) ||
        fn.selector.toLowerCase().includes(needle)
      )
    })
  }, [inspected.writeFunctions, writeFilter, writeSearch])

  const github = contract
    ? protocolContractGitHubUrl(contract, manifest?.release.sourceCommit, {
        settlementTokenIsMock: manifest?.settlementToken.isMock,
      })
    : null
  const commitUrl = protocolCommitGitHubUrl(manifest?.release.sourceCommit)

  const badge = contract ? verifyPill(contract.verified) : null
  const coverage: 'full' | 'subset' | 'missing' = abiQuery.entry
    ? abiQuery.entry.coverage
    : 'missing'

  const bannerTone: StatusTone = manifestQuery.isLoading
    ? 'unknown'
    : !contract
      ? 'stale'
      : contract.verified === false
        ? 'blocked'
        : contract.verified === true
          ? 'live'
          : 'unknown'

  const bannerLabel = manifestQuery.isLoading
    ? 'Loading contract details…'
    : !contract
      ? 'Contract not found in active manifest'
      : contract.verified === true
        ? `${contract.name} · Bytecode verified`
        : contract.verified === false
          ? `${contract.name} · Bytecode mismatch detected`
          : `${contract.name} · Pinned in Core ${manifest?.release.version ?? ''}`

  const isEndpointMissing =
    manifestQuery.isError &&
    manifestQuery.error instanceof InsightsApiError &&
    manifestQuery.error.status === 404

  return (
    <div className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: 'System', to: '/protocol' },
          { label: 'Protocol & Contracts', to: '/protocol#contracts' },
          { label: contract ? contract.name : contractId || 'Contract' },
        ]}
        rightSlot={
          manifest && manifest.contracts.length > 0 ? (
            <div className="flex flex-wrap items-center gap-2">
              <label htmlFor="contract-switcher" className="sr-only">
                Switch contract
              </label>
              <select
                id="contract-switcher"
                value={contract?.key ?? ''}
                onChange={(e) => {
                  const nextKey = e.target.value
                  if (nextKey) {
                    void navigate(`/protocol/contracts/${nextKey}`)
                  }
                }}
                className="min-h-touch max-w-60 lg:min-h-control border border-brand-border/35 bg-app-bg px-2.5 font-mono text-xs text-content-primary focus:border-brand-peach focus:outline-none"
              >
                {!contract ? <option value="">Jump to contract…</option> : null}
                {manifest.contracts.map((item) => (
                  <option key={item.key} value={item.key}>
                    {item.name} ({CATEGORY_LABEL[item.category]})
                  </option>
                ))}
              </select>
              <BreadcrumbActionLink to="/protocol#contracts">All Contracts</BreadcrumbActionLink>
            </div>
          ) : (
            <BreadcrumbActionLink to="/protocol#contracts">All Contracts</BreadcrumbActionLink>
          )
        }
      />

      <DataFreshnessBanner
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={manifest?.network.releaseVersion ?? ctx.releaseVersion}
        blockNumber={manifest?.verifiedAtBlock ?? ctx.blockNumber}
        observedAt={manifest?.observedAt ?? ctx.observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note="Live on-chain reads & dry-run simulations via public RPC — no transaction signing"
      />

      {manifestQuery.isLoading ? (
        <Panel>
          <LoadingState rows={6} />
        </Panel>
      ) : isEndpointMissing ? (
        <Panel className="p-6">
          <h1 className="text-xl font-semibold">Protocol manifest unavailable</h1>
          <p className="mt-2 text-sm text-content-secondary">
            Connected backend does not serve{' '}
            <code className="font-mono text-xs">/api/insights/v1/protocol/manifest</code> yet.
          </p>
        </Panel>
      ) : manifestQuery.isError || !manifest ? (
        <ErrorState
          title="Unable to load contract registry"
          message="Could not fetch the active protocol manifest. Please try again in a moment."
          onRetry={() => void manifestQuery.refetch()}
        />
      ) : !contract ? (
        <Panel className="space-y-4 p-6">
          <div>
            <h1 className="text-xl font-semibold">Contract not found in active manifest</h1>
            <p className="mt-2 max-w-2xl text-sm text-content-secondary">
              No contract matching{' '}
              <code className="font-mono text-xs text-brand-peach">{contractId}</code> was found in
              Core {manifest.network.releaseVersion} on {chain.name}.
            </p>
          </div>
          <div className="flex flex-wrap gap-3 text-sm font-semibold">
            <Link
              to="/protocol#contracts"
              className="border primary-action px-4 py-1.5"
            >
              Browse all {String(manifest.contracts.length)} verified contracts
            </Link>
            {isAddress(contractId) ? (
              <Link
                to={`/wallets/${contractId.toLowerCase()}`}
                className="border border-brand-border/35 px-4 py-1.5 text-content-secondary hover:border-brand-peach hover:text-brand-peach"
              >
                Inspect as Trading Account →
              </Link>
            ) : null}
          </div>
        </Panel>
      ) : (
        <>
          {/* Contract Header */}
          <header className="flex flex-col gap-4 lg:flex-row lg:items-start lg:justify-between">
            <div className="flex min-w-0 items-start gap-3">
              <AddressAvatar address={contract.address} size="detail" className="mt-1 shrink-0" />
              <div className="min-w-0 space-y-2">
                <div className="flex flex-wrap items-center gap-2">
                  <span className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {CATEGORY_LABEL[contract.category]} Contract
                  </span>
                  {badge ? <StatusPill tone={badge.tone} label={badge.label} /> : null}
                  <StatusPill
                    tone={
                      coverage === 'full'
                        ? 'live'
                        : coverage === 'subset'
                          ? 'degraded'
                          : 'unknown'
                    }
                    label={
                      coverage === 'full'
                        ? 'Full ABI'
                        : coverage === 'subset'
                          ? 'Subset ABI'
                          : 'ABI Pending'
                    }
                  />
                </div>
                <h1 className="break-words text-3xl font-semibold tracking-tight sm:text-4xl">
                  {contract.name}
                </h1>
                <p className="max-w-3xl text-sm leading-6 text-content-secondary">
                  {contract.role}
                </p>
                <div className="flex flex-wrap items-center gap-2 pt-0.5 font-mono text-xs">
                  <span className="break-all border border-brand-border/25 bg-surface-panel px-2.5 py-1 text-content-primary">
                    {contract.address}
                  </span>
                  <CopyButton
                    value={contract.address}
                    ariaLabel={`Copy ${contract.name} address`}
                  />
                  <ArbiscanButton
                    kind="address"
                    value={contract.address}
                    chainId={chain.chainId}
                    label={`Inspect ${contract.name} on ${chain.explorerName}`}
                  />
                  {github ? (
                    <a
                      href={github.url}
                      target="_blank"
                      rel="noreferrer"
                      className="action-target gap-1.5 border border-brand-border/35 bg-app-bg px-2 font-mono text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/70 hover:bg-surface-panel hover:text-brand-peach"
                      title={`View ${github.path} in ${PROTOCOL_CORE_GITHUB_REPO}@${github.ref.slice(0, 8)}`}
                    >
                      <GitHubIcon />
                      <span>Source on GitHub ↗</span>
                    </a>
                  ) : null}
                </div>
              </div>
            </div>
          </header>

          {/* Summary Stat Strip */}
          <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                {manifest.network.settlementAssetSymbol} Balance
              </p>
              <p className="mt-1.5 font-mono text-xl font-semibold tabular-nums text-content-primary">
                {contract.usdgBalanceAssets != null
                  ? formatAssets(contract.usdgBalanceAssets)
                  : '—'}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                Manifest block #{Number(manifest.verifiedAtBlock).toLocaleString('en-US')}
              </p>
            </Panel>

            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                Native ETH Balance
              </p>
              <p className="mt-1.5 font-mono text-xl font-semibold tabular-nums text-content-primary">
                {ethBalanceQuery.isLoading
                  ? 'Loading…'
                  : ethBalanceQuery.data != null
                    ? formatEthBalance(ethBalanceQuery.data)
                    : 'Unavailable'}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                Live via eth_getBalance
              </p>
            </Panel>

            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                Public Interface
              </p>
              <p className="mt-1.5 font-mono text-sm font-semibold text-content-primary">
                {abi.length > 0
                  ? `${String(inspected.readFunctions.length)} Read · ${String(inspected.writeFunctions.length)} Write`
                  : 'ABI pending'}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {abi.length > 0
                  ? `${String(inspected.events.length)} Events · ${String(inspected.errors.length)} Custom Errors`
                  : 'Run contracts:generate-abis'}
              </p>
            </Panel>

            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                Pinned Runtime Hash
              </p>
              <div className="mt-1.5 flex items-center gap-1.5 font-mono text-sm font-semibold text-content-primary">
                <span title={contract.expectedCodeHash}>
                  {shortHash(contract.expectedCodeHash)}
                </span>
                <CopyButton
                  value={contract.expectedCodeHash}
                  ariaLabel="Copy expected runtime code hash"
                />
              </div>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {manifest.release.deploymentBlock
                  ? `Deployed blk #${Number(manifest.release.deploymentBlock).toLocaleString('en-US')}`
                  : `Core ${manifest.network.releaseVersion}`}
              </p>
            </Panel>
          </div>

          <AbiCoverageNotice
            coverage={coverage}
            contractName={contract.name}
            releaseVersion={manifest.release.version}
          />

          {/* Section Tabs */}
          <div className="border-b border-brand-border/25">
            <SlidingGroup
              as="nav"
              aria-label="Contract detail sections"
              role="tablist"
              className="grid grid-cols-2 gap-1.5 pb-3 xs:flex xs:flex-wrap"
            >
              {(
                [
                  { id: 'overview', label: 'Overview & State', count: null },
                  { id: 'read', label: 'Read Contract', count: inspected.readFunctions.length },
                  {
                    id: 'write',
                    label: 'Write Simulator',
                    count: inspected.writeFunctions.length,
                  },
                  { id: 'logs', label: 'Event Logs', count: null },
                  { id: 'events', label: 'Declared Events', count: inspected.events.length },
                  {
                    id: 'abi',
                    label: 'ABI & Selectors',
                    count:
                      inspected.readFunctions.length +
                      inspected.writeFunctions.length +
                      inspected.events.length +
                      inspected.errors.length,
                  },
                ] as const
              ).map((tab) => {
                const active = activeTab === tab.id
                return (
                  <button
                    key={tab.id}
                    type="button"
                    role="tab"
                    data-insights-tab={`contract_${tab.id}`}
                    aria-selected={active}
                    onClick={() => {
                      setActiveTab(tab.id)
                    }}
                    className={`min-h-touch lg:min-h-control border px-2 py-2 text-xs font-semibold transition-colors sm:px-4 ${
                      active
                        ? 'border-transparent text-brand-peach'
                        : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
                    }`}
                  >
                    {tab.label}
                    {tab.count !== null ? (
                      <span className="ml-1.5 font-mono">{String(tab.count)}</span>
                    ) : null}
                  </button>
                )
              })}
            </SlidingGroup>
          </div>

          {/* TAB 1: OVERVIEW & LIVE STATE */}
          {activeTab === 'overview' ? (
            <div ref={tabPanel} role="tabpanel" className="space-y-6">
              {/* Contract NatSpec Specification */}
              {contractDocs && (contractDocs.title || contractDocs.notice || contractDocs.details) ? (
                <section aria-labelledby="contract-natspec-title" className="space-y-3">
                  <div className="flex flex-wrap items-baseline justify-between gap-2">
                    <h2 id="contract-natspec-title" className="text-xl font-semibold">
                      Contract Specification
                    </h2>
                    <span className="font-mono text-xs text-content-tertiary">
                      NatSpec · Non-upgradeable
                    </span>
                  </div>
                  <Panel className="space-y-2.5 p-5">
                    {contractDocs.title ? (
                      <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                        {contractDocs.title}
                      </p>
                    ) : null}
                    {contractDocs.notice ? (
                      <p className="text-sm leading-6 text-content-primary">
                        {contractDocs.notice}
                      </p>
                    ) : null}
                    {contractDocs.details ? (
                      <p className="border-t border-brand-border/15 pt-2.5 text-xs leading-6 text-content-secondary">
                        {contractDocs.details}
                      </p>
                    ) : null}
                  </Panel>
                </section>
              ) : null}

              {/* Auto-loaded zero-arg live state */}
              <section aria-labelledby="contract-live-state-title" className="space-y-3">
                <div className="flex flex-wrap items-end justify-between gap-3">
                  <div>
                    <h2 id="contract-live-state-title" className="text-xl font-semibold">
                      Live On-Chain State{' '}
                      <span className="ml-1 font-mono text-xs font-normal text-content-tertiary">
                        ({String(zeroArgFunctions.length)} zero-arg getters)
                      </span>
                    </h2>
                    <p className="mt-0.5 text-xs text-content-tertiary">
                      Batched directly via Multicall3 against {chain.name} public RPC. Click any
                      linked protocol address to jump to that contract.
                    </p>
                  </div>
                  <div className="flex w-full items-center gap-2 xs:w-auto">
                    {zeroArgFunctions.length > 4 ? (
                      <input
                        type="search"
                        value={stateSearch}
                        onChange={(e) => {
                          setStateSearch(e.target.value)
                        }}
                        placeholder="Filter getters…"
                        aria-label="Filter zero-arg getters"
                        className="min-h-touch lg:min-h-control min-w-0 flex-1 border border-brand-border/35 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                      />
                    ) : null}
                    {zeroArgFunctions.length > 0 ? (
                      <button
                        type="button"
                        disabled={zeroArgQuery.isFetching}
                        onClick={() => void zeroArgQuery.refetch()}
                        className="min-h-touch lg:min-h-control border border-brand-border/35 bg-surface-panel px-3 py-1.5 font-mono text-xs font-semibold text-content-secondary hover:border-brand-peach hover:text-brand-peach disabled:opacity-50"
                      >
                        {zeroArgQuery.isFetching ? 'Refreshing…' : 'Refresh state'}
                      </button>
                    ) : null}
                  </div>
                </div>

                <Panel>
                  {zeroArgFunctions.length === 0 ? (
                    <EmptyState
                      title={
                        abi.length === 0
                          ? 'No bundled ABI getters yet'
                          : 'No zero-argument view functions'
                      }
                      message={
                        abi.length === 0
                          ? 'Sync the full ABI bundle to auto-read all public getters on this contract.'
                          : 'All read methods on this contract require input arguments — open the Read Contract tab to query them.'
                      }
                    />
                  ) : zeroArgQuery.isLoading ? (
                    <LoadingState rows={4} />
                  ) : filteredZeroArgFunctions.length === 0 ? (
                    <EmptyState
                      title="No matching getters"
                      message="Try clearing your filter query."
                    />
                  ) : (
                    <dl className="divide-y divide-brand-border/15">
                      {filteredZeroArgFunctions.map((fn) => {
                        const result = zeroArgQuery.data?.[fn.id]
                        const getterNotice = contractDocs?.methods?.[fn.signature]?.notice
                        return (
                          <div
                            key={fn.id}
                            className="grid gap-2 px-4 py-3 sm:grid-cols-fields-wide sm:items-start lg:grid-cols-2 lg:gap-6"
                          >
                            <dt className="min-w-0">
                              <div className="flex flex-wrap items-center gap-1.5">
                                <span className="break-all font-mono text-xs font-semibold text-content-primary">
                                  {fn.name}()
                                </span>
                                <span className="font-mono text-2xs text-content-tertiary">
                                  {fn.selector}
                                </span>
                              </div>
                              <p className="mt-0.5 font-mono text-2xs text-content-tertiary">
                                → {fn.outputs.map((o) => o.type).join(', ') || 'void'}
                              </p>
                              {getterNotice ? (
                                <p className="mt-1 text-xs leading-4 text-content-tertiary">
                                  {getterNotice}
                                </p>
                              ) : null}
                            </dt>
                            <dd className="min-w-0">
                              {!result ? (
                                <span className="font-mono text-xs text-content-tertiary">
                                  Unavailable
                                </span>
                              ) : result.status === 'success' ? (
                                <ContractValueView
                                  value={result.value}
                                  outputs={fn.outputs}
                                  contractsByAddress={contractsByAddress}
                                />
                              ) : (
                                <span className="font-mono text-xs text-brand-orange">
                                  Reverted: {result.error.summary}
                                </span>
                              )}
                            </dd>
                          </div>
                        )
                      })}
                    </dl>
                  )}
                </Panel>
              </section>

              {/* Owned Protocol Risk Parameters */}
              {ownedParameters.length > 0 ? (
                <section aria-labelledby="contract-params-title" className="space-y-3">
                  <div className="flex flex-wrap items-baseline justify-between gap-2">
                    <div>
                      <h2 id="contract-params-title" className="text-xl font-semibold">
                        Protocol Risk Parameters ({String(ownedParameters.length)})
                      </h2>
                      <p className="mt-0.5 text-xs text-content-tertiary">
                        Live parameters owned by {contract.name} compared to Core{' '}
                        {manifest.network.releaseVersion} defaults
                      </p>
                    </div>
                    <Link
                      to="/protocol"
                      className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                    >
                      All protocol parameters →
                    </Link>
                  </div>
                  <Panel>
                    <div className="overflow-x-auto">
                      <table className="w-full min-w-2xl text-left text-xs">
                        <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
                          <tr>
                            <th scope="col" className="px-4 py-2.5">Parameter</th>
                            <th scope="col" className="px-4 py-2.5">Live Value</th>
                            <th scope="col" className="px-4 py-2.5">Manifest Default</th>
                            <th scope="col" className="px-4 py-2.5 text-right">Status</th>
                          </tr>
                        </thead>
                        <tbody className="divide-y divide-brand-border/15">
                          {ownedParameters.map((param) => (
                            <tr key={param.key} className="hover:bg-app-bg/35">
                              <td className="px-4 py-3">
                                <p className="font-semibold text-content-primary">{param.label}</p>
                                <p className="mt-0.5 text-xs text-content-tertiary">
                                  {param.description}
                                </p>
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 font-mono font-semibold text-content-primary">
                                {formatProtocolParamValue(param.liveValue, param.unit)}
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 font-mono text-content-secondary">
                                {param.manifestDefault != null
                                  ? formatProtocolParamValue(param.manifestDefault, param.unit)
                                  : 'On-chain only'}
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 text-right">
                                <StatusPill
                                  tone={
                                    param.status === 'match'
                                      ? 'live'
                                      : param.status === 'drifted'
                                        ? 'degraded'
                                        : 'unknown'
                                  }
                                  label={
                                    param.status === 'match'
                                      ? 'Match'
                                      : param.status === 'drifted'
                                        ? 'Drifted'
                                        : param.status === 'live_only'
                                          ? 'On-chain'
                                          : 'Unavailable'
                                  }
                                />
                              </td>
                            </tr>
                          ))}
                        </tbody>
                      </table>
                    </div>
                  </Panel>
                </section>
              ) : null}

              {/* Bytecode & Release Provenance */}
              <section aria-labelledby="contract-provenance-title" className="space-y-3">
                <h2 id="contract-provenance-title" className="text-xl font-semibold">
                  Bytecode Verification &amp; Release Provenance
                </h2>
                <Panel className="p-5">
                  <dl className="divide-y divide-brand-border/15 text-xs">
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">Manifest contract key</dt>
                      <dd className="flex flex-wrap gap-x-2 gap-y-1 wrap-anywhere font-mono font-semibold text-content-primary">
                        {contract.key}
                        {abiQuery.entry?.artifactName ? (
                          <span className="font-normal text-content-tertiary">
                            ({abiQuery.entry.artifactName})
                          </span>
                        ) : null}
                      </dd>
                    </div>
                    {compilerInfo?.runtimeBytecodeBytes ? (
                      <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                        <dt className="text-content-secondary">Runtime bytecode size (EIP-170)</dt>
                        <dd className="font-mono text-content-primary">
                          {compilerInfo.runtimeBytecodeBytes.toLocaleString('en-US')} / 24,576 bytes{' '}
                          <span className="text-content-tertiary">
                            ({((compilerInfo.runtimeBytecodeBytes / 24_576) * 100).toFixed(1)}%)
                          </span>
                        </dd>
                      </div>
                    ) : null}
                    {compilerInfo?.compilerVersion ? (
                      <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                        <dt className="text-content-secondary">Solidity compiler &amp; settings</dt>
                        <dd className="font-mono text-content-primary">
                          solc {compilerInfo.compilerVersion}
                          {compilerInfo.evmVersion ? ` · ${compilerInfo.evmVersion}` : ''}
                          {compilerInfo.viaIR ? ' · viaIR' : ''}
                          {compilerInfo.optimizerRuns != null
                            ? ` · ${String(compilerInfo.optimizerRuns)} runs`
                            : ''}
                        </dd>
                      </div>
                    ) : null}
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">Expected runtime code hash</dt>
                      <dd className="inline-flex items-center gap-1.5 font-mono text-content-primary">
                        <span className="break-all">{contract.expectedCodeHash}</span>
                        <CopyButton value={contract.expectedCodeHash} />
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">Live on-chain code hash</dt>
                      <dd className="inline-flex items-center gap-1.5 font-mono">
                        {contract.actualCodeHash ? (
                          <>
                            <span
                              className={`break-all ${
                                contract.verified === false
                                  ? 'text-brand-orange'
                                  : 'text-positive'
                              }`}
                            >
                              {contract.actualCodeHash}
                            </span>
                            <CopyButton value={contract.actualCodeHash} />
                          </>
                        ) : (
                          <span className="text-content-tertiary">Unchecked</span>
                        )}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">Release &amp; deployment block</dt>
                      <dd className="font-mono text-content-primary">
                        Core {manifest.release.version ?? manifest.network.releaseVersion}
                        {manifest.release.deploymentBlock
                          ? ` · Block #${Number(manifest.release.deploymentBlock).toLocaleString('en-US')}`
                          : ''}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">Solidity source</dt>
                      <dd className="font-mono">
                        {github ? (
                          <a
                            href={github.url}
                            target="_blank"
                            rel="noreferrer"
                            className="inline-flex items-center gap-1.5 text-brand-peach hover:underline"
                          >
                            <GitHubIcon />
                            <span className="wrap-anywhere">{github.path}&nbsp;↗</span>
                          </a>
                        ) : (
                          <span className="text-content-tertiary">External / unmapped</span>
                        )}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">Source commit &amp; Forge compiler</dt>
                      <dd className="inline-flex flex-wrap items-center gap-2 font-mono text-content-primary">
                        {manifest.release.sourceCommit ? (
                          commitUrl ? (
                            <a
                              href={commitUrl}
                              target="_blank"
                              rel="noreferrer"
                              className="text-brand-peach hover:underline"
                            >
                              {manifest.release.sourceCommit.slice(0, 10)} ↗
                            </a>
                          ) : (
                            <span>{manifest.release.sourceCommit.slice(0, 10)}</span>
                          )
                        ) : (
                          <span className="text-content-tertiary">—</span>
                        )}
                        {manifest.release.forgeVersion ? (
                          <span className="text-content-tertiary">
                            · Forge {manifest.release.forgeVersion}
                          </span>
                        ) : null}
                      </dd>
                    </div>
                  </dl>
                </Panel>
              </section>
            </div>
          ) : null}

          {/* TAB 2: READ CONTRACT */}
          {activeTab === 'read' ? (
            <section ref={tabPanel} role="tabpanel" aria-labelledby="read-contract-title" className="space-y-4">
              <div className="flex flex-wrap items-end justify-between gap-3">
                <div>
                  <h2 id="read-contract-title" className="text-xl font-semibold">
                    Read Contract ({String(inspected.readFunctions.length)})
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    Execute read-only <code className="font-mono">view</code> /{' '}
                    <code className="font-mono">pure</code> methods directly against {chain.name}{' '}
                    via <code className="font-mono">eth_call</code>
                  </p>
                </div>

                <div className="flex flex-wrap items-center gap-2">
                  <input
                    type="search"
                    value={readSearch}
                    onChange={(e) => {
                      setReadSearch(e.target.value)
                    }}
                    placeholder="Filter method or 0x…"
                    aria-label="Filter read methods"
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-surface-panel px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none sm:w-64"
                  />
                  <button
                    type="button"
                    onClick={() => {
                      const next: Record<string, boolean> = {}
                      for (const fn of filteredReadFunctions) next[fn.id] = true
                      setExpandedReadIds(next)
                    }}
                    className="min-h-touch lg:min-h-control border border-brand-border/30 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-content-primary"
                  >
                    Expand all
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      setExpandedReadIds({})
                    }}
                    className="min-h-touch lg:min-h-control border border-brand-border/30 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-content-primary"
                  >
                    Collapse all
                  </button>
                </div>
              </div>

              {/* Optional call overrides */}
              <Panel className="grid gap-3 p-4 sm:grid-cols-2">
                <div className="space-y-1">
                  <label
                    htmlFor="read-from-input"
                    className="font-mono text-xs text-content-tertiary"
                  >
                    Optional caller (<code className="font-mono">from</code>)
                  </label>
                  <input
                    id="read-from-input"
                    type="text"
                    value={simFromInput}
                    onChange={(e) => {
                      setSimFromInput(e.target.value)
                    }}
                    placeholder="0x… (defaults to zero address)"
                    spellCheck={false}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/30 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedFrom.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedFrom.error}</p>
                  ) : null}
                </div>
                <div className="space-y-1">
                  <label
                    htmlFor="read-block-input"
                    className="font-mono text-xs text-content-tertiary"
                  >
                    Optional block number (latest if empty)
                  </label>
                  <input
                    id="read-block-input"
                    type="text"
                    value={simBlockInput}
                    onChange={(e) => {
                      setSimBlockInput(e.target.value)
                    }}
                    placeholder={`latest (e.g. ${manifest.verifiedAtBlock})`}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/30 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedBlock.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedBlock.error}</p>
                  ) : null}
                </div>
              </Panel>

              {filteredReadFunctions.length === 0 ? (
                <Panel>
                  <EmptyState
                    title={
                      inspected.readFunctions.length === 0
                        ? 'No read methods in bundled ABI'
                        : 'No matching read methods'
                    }
                    message={
                      inspected.readFunctions.length === 0
                        ? 'Generate the full ABI bundle from plether-core to inspect all read methods.'
                        : 'Try clearing your search query.'
                    }
                  />
                </Panel>
              ) : (
                <div className="space-y-2.5">
                  {filteredReadFunctions.map((fn) => (
                    <ContractMethodCard
                      key={`${contract.key}:${fn.id}`}
                      mode="read"
                      fn={fn}
                      contractAddress={contract.address as Address}
                      abi={abi}
                      protocolErrorAbi={abiQuery.protocolErrorAbi}
                      chainId={chain.chainId}
                      rpcUrl={rpcUrl}
                      publicClient={publicClient}
                      contractsByAddress={contractsByAddress}
                      fromAddress={parsedFrom.address}
                      blockNumber={parsedBlock.blockNumber}
                      initialZeroArgResult={zeroArgQuery.data?.[fn.id]}
                      doc={contractDocs?.methods?.[fn.signature]}
                      expanded={expandedReadIds[fn.id] ?? false}
                      onToggleExpanded={() => {
                        setExpandedReadIds((prev) => ({ ...prev, [fn.id]: !prev[fn.id] }))
                      }}
                    />
                  ))}
                </div>
              )}
            </section>
          ) : null}

          {/* TAB 3: WRITE SIMULATOR & CALLDATA BUILDER */}
          {activeTab === 'write' ? (
            <section ref={tabPanel} role="tabpanel" aria-labelledby="write-sim-title" className="space-y-4">
              <div className="flex flex-wrap items-end justify-between gap-3">
                <div>
                  <h2 id="write-sim-title" className="text-xl font-semibold">
                    Write Simulator &amp; Calldata Builder (
                    {String(inspected.writeFunctions.length)})
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    Dry-run state-changing methods via <code className="font-mono">eth_call</code>{' '}
                    and <code className="font-mono">eth_estimateGas</code> as any caller address,
                    decode cross-contract custom errors, and export raw calldata,{' '}
                    <code className="font-mono">cast send</code>, or Safe Tx JSON.
                  </p>
                </div>
              </div>

              <div
                className="flex flex-wrap items-center justify-between gap-3 border border-brand-yellow/35 bg-brand-yellow/[0.07] px-4 py-2.5 text-xs text-brand-yellow"
                role="note"
              >
                <span>
                  <strong>Simulation only (non-custodial):</strong> Plether Insights never requests
                  signatures or broadcasts live write transactions from this page.
                </span>
              </div>

              {/* Simulation context */}
              <Panel className="grid gap-3 p-4 sm:grid-cols-2">
                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-center justify-between gap-2">
                    <label
                      htmlFor="sim-from-input"
                      className="font-mono text-xs font-semibold text-content-primary"
                    >
                      Simulate as (<code className="font-mono">from</code>)
                    </label>
                    <div className="flex items-center gap-1">
                      <button
                        type="button"
                        onClick={() => {
                          setSimFromInput('0x0000000000000000000000000000000000000000')
                        }}
                        className="min-h-touch lg:min-h-control border border-brand-border/25 bg-app-bg px-2 py-1 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-brand-peach"
                      >
                        Zero addr
                      </button>
                      <button
                        type="button"
                        onClick={() => {
                          setSimFromInput(contract.address)
                        }}
                        className="min-h-touch lg:min-h-control border border-brand-border/25 bg-app-bg px-2 py-1 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-brand-peach"
                      >
                        Self ({shortAddress(contract.address)})
                      </button>
                    </div>
                  </div>
                  <input
                    id="sim-from-input"
                    type="text"
                    value={simFromInput}
                    onChange={(e) => {
                      setSimFromInput(e.target.value)
                    }}
                    placeholder="0x… caller address"
                    spellCheck={false}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedFrom.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedFrom.error}</p>
                  ) : null}
                </div>

                <div className="space-y-1.5">
                  <label
                    htmlFor="sim-block-input"
                    className="font-mono text-xs font-semibold text-content-primary"
                  >
                    Block tag / number
                  </label>
                  <input
                    id="sim-block-input"
                    type="text"
                    value={simBlockInput}
                    onChange={(e) => {
                      setSimBlockInput(e.target.value)
                    }}
                    placeholder={`latest (e.g. ${manifest.verifiedAtBlock})`}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedBlock.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedBlock.error}</p>
                  ) : null}
                </div>
              </Panel>

              {/* Filter & search bar */}
              <div className="flex flex-col gap-3 sm:flex-row sm:items-center sm:justify-between">
                <SlidingGroup className="flex flex-wrap gap-1.5" role="group" aria-label="Write method filters">
                  {(
                    [
                      { id: 'all', label: 'All' },
                      { id: 'user', label: 'User / Keeper' },
                      { id: 'admin', label: 'Admin / Config' },
                      { id: 'payable', label: 'Payable' },
                    ] as const
                  ).map((item) => {
                    const active = writeFilter === item.id
                    return (
                      <button
                        key={item.id}
                        type="button"
                        aria-pressed={active}
                        onClick={() => {
                          setWriteFilter(item.id)
                        }}
                        className={`min-h-touch lg:min-h-control border px-3 py-1.5 text-xs font-semibold transition-colors ${
                          active
                            ? 'border-transparent text-brand-peach'
                            : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                        }`}
                      >
                        {item.label}
                      </button>
                    )
                  })}
                </SlidingGroup>

                <div className="flex flex-wrap items-center gap-2">
                  <input
                    type="search"
                    value={writeSearch}
                    onChange={(e) => {
                      setWriteSearch(e.target.value)
                    }}
                    placeholder="Filter method or 0x…"
                    aria-label="Filter write methods"
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-surface-panel px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none sm:w-64"
                  />
                  <button
                    type="button"
                    onClick={() => {
                      const next: Record<string, boolean> = {}
                      for (const fn of filteredWriteFunctions) next[fn.id] = true
                      setExpandedWriteIds(next)
                    }}
                    className="min-h-touch lg:min-h-control border border-brand-border/30 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-content-primary"
                  >
                    Expand all
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      setExpandedWriteIds({})
                    }}
                    className="min-h-touch lg:min-h-control border border-brand-border/30 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-content-primary"
                  >
                    Collapse all
                  </button>
                </div>
              </div>

              {filteredWriteFunctions.length === 0 ? (
                <Panel>
                  <EmptyState
                    title={
                      inspected.writeFunctions.length === 0
                        ? 'No state-changing methods in bundled ABI'
                        : 'No matching write methods'
                    }
                    message={
                      inspected.writeFunctions.length === 0
                        ? 'This contract is either read-only (such as a lens/quoter) or its full ABI has not been synced yet.'
                        : 'Try clearing your filter or switching method category.'
                    }
                  />
                </Panel>
              ) : (
                <div className="space-y-2.5">
                  {filteredWriteFunctions.map((fn) => (
                    <ContractMethodCard
                      key={`${contract.key}:${fn.id}`}
                      mode="write"
                      fn={fn}
                      contractAddress={contract.address as Address}
                      abi={abi}
                      protocolErrorAbi={abiQuery.protocolErrorAbi}
                      chainId={chain.chainId}
                      rpcUrl={rpcUrl}
                      publicClient={publicClient}
                      contractsByAddress={contractsByAddress}
                      fromAddress={parsedFrom.address}
                      blockNumber={parsedBlock.blockNumber}
                      doc={contractDocs?.methods?.[fn.signature]}
                      expanded={expandedWriteIds[fn.id] ?? false}
                      onToggleExpanded={() => {
                        setExpandedWriteIds((prev) => ({ ...prev, [fn.id]: !prev[fn.id] }))
                      }}
                    />
                  ))}
                </div>
              )}
            </section>
          ) : null}

          {/* TAB 4: EVENT LOGS (INDEXED + RPC) */}
          {activeTab === 'logs' ? (
            <div ref={tabPanel} role="tabpanel">
              <ContractEventLogsPanel
                key={contract.key}
                contract={contract}
                abi={abi}
                events={inspected.events}
                publicClient={publicClient}
                selectedEventName={selectedLogEvent}
                onSelectedEventNameChange={setSelectedLogEvent}
              />
            </div>
          ) : null}

          {/* TAB 5: DECLARED ABI EVENTS */}
          {activeTab === 'events' ? (
            <div ref={tabPanel} role="tabpanel">
              <ContractDeclaredEventsPanel
                key={contract.key}
                events={inspected.events}
                eventDocs={contractDocs?.events}
                onInspectEventLogs={setSelectedLogEvent}
              />
            </div>
          ) : null}

          {/* TAB 6: ABI & SELECTORS */}
          {activeTab === 'abi' ? (
            <div ref={tabPanel} role="tabpanel">
              {abi.length > 0 ? (
                <ContractAbiPanel
                  key={contract.key}
                  contractName={contract.name}
                  abi={abi}
                  abiSha256={abiQuery.entry?.abiSha256 ?? null}
                  inspected={inspected}
                  docs={contractDocs}
                />
              ) : (
                <Panel>
                  <EmptyState
                    title={`ABI not yet bundled for ${contract.name}`}
                    message="Run npm run contracts:generate-abis with the pinned plether-core release bundle or Foundry artifacts to include this contract's full JSON ABI and selector table."
                  />
                </Panel>
              )}
            </div>
          ) : null}
        </>
      )}
    </div>
  )
}
