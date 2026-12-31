import { shortHash } from '../i18n/analytics'
import { useRegistry } from '../i18n/registry'
import { type Messages, useMessages } from '../i18n/contracts'
import { useMemo, useState } from 'react'
import { Link, useNavigate, useParams, useSearchParams } from 'react-router-dom'
import { useQuery } from '@tanstack/react-query'
import { isAddress, type Abi, type Address } from 'viem'
import {
  InsightsApiError,
  PROTOCOL_CORE_GITHUB_REPO,
  formatProtocolParamValue,
  protocolCommitGitHubUrl,
  protocolContractGitHubUrl,
  useProtocolManifest,
  type ProtocolContractCategory,
  type ProtocolContractRecord,
  type ProtocolParameterRecord,
} from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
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
import { inspectContractAbi, revertSummary } from '../contracts/abiUtils'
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
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type ContractTabId = 'overview' | 'read' | 'write' | 'logs' | 'events' | 'abi'
type WriteMethodFilter = 'all' | 'user' | 'admin' | 'payable'

const VALID_TABS: readonly ContractTabId[] = ['overview', 'read', 'write', 'logs', 'events', 'abi']

function getCategoryLabel(i18n: Messages): Record<ProtocolContractCategory, string> {
  return {
    core: i18n.t('analytics.core'),
    orders: i18n.t('analytics.orders'),
    liquidity: i18n.t('analytics.liquidity'),
    oracle: i18n.t('analytics.oracleLenses'),
    safety: i18n.t('analytics.safetyAdmin'),
  }
}

function GitHubIcon({ className = 'h-3 w-3 shrink-0' }: { className?: string }) {
  return (
    <svg viewBox="0 0 16 16" fill="currentColor" aria-hidden="true" className={className}>
      <path d="M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27s1.36.09 2 .27c1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.01 8.01 0 0 0 16 8c0-4.42-3.58-8-8-8Z" />
    </svg>
  )
}

function formatEthBalance(i18n: Messages, wei: bigint): string {
  if (wei === 0n) return i18n.t('contracts.period0Eth')
  if (wei < 10n ** 14n) return i18n.t('contracts.00001Eth')
  const rounded = (wei + 5n * 10n ** 13n) / 10n ** 14n
  const whole = rounded / 10_000n
  const fraction = String(rounded % 10_000n)
    .padStart(4, '0')
    .replace(/0+$/, '')
  return i18n.fmt.fixed({ whole, fraction, sign: '' }, 'decimal', true) + ' ETH'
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

function verifyPill(i18n: Messages, verified: boolean | null): { tone: StatusTone; label: string } {
  if (verified === true) return { tone: 'live', label: i18n.t('contracts.bytecodeVerified') }
  if (verified === false) return { tone: 'blocked', label: i18n.t('contracts.bytecodeMismatch') }
  return { tone: 'unknown', label: i18n.t('contracts.bytecodeUnchecked') }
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
  const i18n = useMessages()
  const generateAbiCommand = 'npm run contracts:generate-abis -- --bundle /path/to/perps-release.tar.gz'
  if (coverage === 'full') return null

  return (
    <div
      className="border border-brand-border/30 bg-app-bg/70 px-4 py-3 text-xs text-content-secondary"
      role="status"
    >
      <p className="font-semibold text-content-primary">
        {coverage === 'subset'
          ? i18n.t('contracts.showingCompiledConsumerSubsetAbiFor', { contractName })
          : i18n.t('contracts.fullCompiledAbiNotYetBundled', { contractName })}
      </p>
      <p className="mt-1 leading-5 text-content-tertiary">
        {i18n.t('contracts.generateCompletePublicReadWriteMethods', {
          state: releaseVersion
            ? i18n.t('analytics.coreReleaseversion', { releaseVersion })
            : i18n.t('analytics.core'),
        })}
      </p>
      <code className="mt-2 block overflow-x-auto border border-brand-border/20 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-brand-peach">
        {generateAbiCommand}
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
  const i18n = useMessages(manifest?.network.settlementAssetSymbol)
  const registry = useRegistry(i18n.assetSymbol)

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
      return { address: undefined, error: i18n.t('contracts.callerFromMustBeAValid') }
    }
    return { address: trimmed, error: null }
  }, [i18n, simFromInput])

  const parsedBlock = useMemo<{ blockNumber?: bigint; error: string | null }>(() => {
    const trimmed = simBlockInput.trim()
    if (!trimmed) return { blockNumber: undefined, error: null }
    if (!/^\d+$/.test(trimmed)) {
      return { blockNumber: undefined, error: i18n.t('contracts.blockNumberMustBeAPositive') }
    }
    return { blockNumber: BigInt(trimmed), error: null }
  }, [i18n, simBlockInput])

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

  const badge = contract ? verifyPill(i18n, contract.verified) : null
  const coverage: 'full' | 'subset' | 'missing' = abiQuery.entry ? abiQuery.entry.coverage : 'missing'

  function contractBanner(): { tone: StatusTone; label: string } {
    if (manifestQuery.isLoading) return { tone: 'unknown', label: i18n.t('contracts.loadingContractDetails') }
    if (manifestQuery.isError || !manifest) {
      return { tone: 'blocked', label: i18n.t('analytics.protocolManifestUnavailable') }
    }
    if (!contract) return { tone: 'stale', label: i18n.t('contracts.contractNotFoundInActiveManifest') }
    const name = contract.name
    if (contract.verified === true) return { tone: 'live', label: i18n.t('contracts.nameBytecodeVerified', { name }) }
    if (contract.verified === false) {
      return { tone: 'blocked', label: i18n.t('contracts.bytecodeMismatchDetected', { name }) }
    }
    return { tone: 'unknown', label: i18n.t('contracts.pinnedInCore', { name, version: manifest.release.version }) }
  }

  const banner = contractBanner()
  const isEndpointMissing =
    manifestQuery.isError && manifestQuery.error instanceof InsightsApiError && manifestQuery.error.status === 404

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.system'), to: '/protocol' },
          { label: i18n.t('contracts.protocolContracts'), to: '/protocol#contracts' },
          { label: contract ? contract.name : contractId || i18n.t('analytics.contract') },
        ]}
        rightSlot={
          manifest && manifest.contracts.length > 0 ? (
            <div className="flex flex-wrap items-center gap-2">
              <label htmlFor="contract-switcher" className="sr-only">
                {i18n.t('contracts.switchContract')}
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
                {!contract ? <option value="">{i18n.t('contracts.jumpToContract')}</option> : null}
                {manifest.contracts.map((item) => (
                  <option key={item.key} value={item.key}>
                    {item.name} ({getCategoryLabel(i18n)[item.category]})
                  </option>
                ))}
              </select>
              <BreadcrumbActionLink to="/protocol#contracts">
                {i18n.t('contracts.allContracts')}
              </BreadcrumbActionLink>
            </div>
          ) : (
            <BreadcrumbActionLink to="/protocol#contracts">{i18n.t('contracts.allContracts')}</BreadcrumbActionLink>
          )
        }
      />

      <DataFreshnessBanner
        loading={manifestQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={manifest?.network.releaseVersion ?? ctx.releaseVersion}
        blockNumber={manifest?.verifiedAtBlock ?? ctx.blockNumber}
        observedAt={manifest?.observedAt ?? ctx.observedAt}
        tone={banner.tone}
        statusLabel={banner.label}
        note={i18n.t('contracts.liveOnChainReadsDryRun')}
      />

      {manifestQuery.isLoading ? (
        <Panel>
          <LoadingState rows={6} />
        </Panel>
      ) : isEndpointMissing ? (
        <Panel className="p-6">
          <h1 className="text-xl font-semibold">{i18n.t('analytics.protocolManifestUnavailable')}</h1>
          <p className="mt-2 text-sm text-content-secondary">
            {i18n.rich('contracts.connectedBackendDoesNotServeYet', {
              code: <code className="font-mono text-xs">{'/api/insights/v1/protocol/manifest'}</code>,
            })}
          </p>
        </Panel>
      ) : manifestQuery.isError || !manifest ? (
        <ErrorState
          title={i18n.t('contracts.unableToLoadContractRegistry')}
          message={i18n.error(manifestQuery.error, i18n.t('contracts.couldNotFetchTheActiveProtocol'))}
          onRetry={() => void manifestQuery.refetch()}
        />
      ) : !contract ? (
        <Panel className="space-y-4 p-6">
          <div>
            <h1 className="text-xl font-semibold">{i18n.t('contracts.contractNotFoundInActiveManifest')}</h1>
            <p className="mt-2 max-w-2xl text-sm text-content-secondary">
              {i18n.rich('contracts.noContractMatchingWasFoundIn', {
                code: <code className="font-mono text-xs text-brand-peach">{contractId}</code>,
                releaseVersion: manifest.network.releaseVersion,
                name: chain.name,
              })}
            </p>
          </div>
          <div className="flex flex-wrap gap-3 text-sm font-semibold">
            <Link to="/protocol#contracts" className="border primary-action px-4 py-1.5">
              {i18n.t('contracts.browseAllVerifiedContracts', { count: manifest.contracts.length })}
            </Link>
            {isAddress(contractId) ? (
              <Link
                to={`/wallets/${contractId.toLowerCase()}`}
                className="border border-brand-border/35 px-4 py-1.5 text-content-secondary hover:border-brand-peach hover:text-brand-peach"
              >
                {i18n.t('contracts.inspectAsTradingAccount')}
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
                    {i18n.t('contracts.contract', { categoryLabel: getCategoryLabel(i18n)[contract.category] })}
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
                        ? i18n.t('contracts.fullAbi')
                        : coverage === 'subset'
                          ? i18n.t('contracts.subsetAbi')
                          : i18n.t('contracts.abiPending')
                    }
                  />
                </div>
                <h1 className="break-words text-3xl font-semibold tracking-tight sm:text-4xl">{contract.name}</h1>
                <p className="max-w-3xl text-sm leading-6 text-content-secondary">{registry.role(contract)}</p>
                <div className="flex flex-wrap items-center gap-2 pt-0.5 font-mono text-xs">
                  <span className="break-all border border-brand-border/25 bg-surface-panel px-2.5 py-1 text-content-primary">
                    {contract.address}
                  </span>
                  <CopyButton
                    value={contract.address}
                    ariaLabel={i18n.t('contracts.copyAddress', { name: contract.name })}
                  />
                  <ArbiscanButton
                    kind="address"
                    value={contract.address}
                    chainId={chain.chainId}
                    label={i18n.t('contracts.inspectOn', { name: contract.name, explorerName: chain.explorerName })}
                  />
                  {github ? (
                    <a
                      href={github.url}
                      target="_blank"
                      rel="noreferrer"
                      className="action-target gap-1.5 border border-brand-border/35 bg-app-bg px-2 font-mono text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/70 hover:bg-surface-panel hover:text-brand-peach"
                      title={i18n.t('analytics.viewIn', {
                        path: github.path,
                        protocolCoreGithubRepo: PROTOCOL_CORE_GITHUB_REPO,
                        ref: github.ref.slice(0, 8),
                      })}
                    >
                      <GitHubIcon />
                      <span>{i18n.t('contracts.sourceOnGithub')}</span>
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
                {i18n.t('contracts.balance', {
                  settlementAssetSymbol: manifest.network.settlementAssetSymbol,
                })}
              </p>
              <p className="mt-1.5 font-mono text-xl font-semibold tabular-nums text-content-primary">
                {contract.usdgBalanceAssets != null ? i18n.fmt.formatAssets(contract.usdgBalanceAssets) : '—'}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {i18n.t('contracts.manifestBlock', {
                  verifiedAtBlock: i18n.fmt.number(BigInt(manifest.verifiedAtBlock)),
                })}
              </p>
            </Panel>

            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('contracts.nativeEthBalance')}
              </p>
              <p className="mt-1.5 font-mono text-xl font-semibold tabular-nums text-content-primary">
                {ethBalanceQuery.isLoading
                  ? i18n.t('contracts.loading')
                  : ethBalanceQuery.data != null
                    ? formatEthBalance(i18n, ethBalanceQuery.data)
                    : i18n.t('analytics.unit.unavailable')}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {i18n.t('contracts.liveViaEthGetbalance')}
              </p>
            </Panel>

            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('contracts.publicInterface')}
              </p>
              <p className="mt-1.5 font-mono text-sm font-semibold text-content-primary">
                {abi.length > 0
                  ? i18n.t('contracts.readWrite', {
                      count: i18n.fmt.number(inspected.readFunctions.length),
                      count2: i18n.fmt.number(inspected.writeFunctions.length),
                    })
                  : i18n.t('contracts.abiPending2')}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {abi.length > 0
                  ? i18n.t('contracts.eventsCustomErrors', {
                      count: i18n.fmt.number(inspected.events.length),
                      count2: i18n.fmt.number(inspected.errors.length),
                    })
                  : i18n.t('contracts.runContractsGenerateAbis')}
              </p>
            </Panel>

            <Panel className="p-4">
              <p className="font-mono text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('contracts.pinnedRuntimeHash')}
              </p>
              <div className="mt-1.5 flex items-center gap-1.5 font-mono text-sm font-semibold text-content-primary">
                <span title={contract.expectedCodeHash}>{shortHash(contract.expectedCodeHash, i18n)}</span>
                <CopyButton
                  value={contract.expectedCodeHash}
                  ariaLabel={i18n.t('contracts.copyExpectedRuntimeCodeHash')}
                />
              </div>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {manifest.release.deploymentBlock
                  ? i18n.t('contracts.deployedBlk', {
                      deploymentBlock: i18n.fmt.number(BigInt(manifest.release.deploymentBlock)),
                    })
                  : i18n.t('analytics.coreReleaseversion', { releaseVersion: manifest.network.releaseVersion })}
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
              aria-label={i18n.t('contracts.contractDetailSections')}
              role="tablist"
              className="grid grid-cols-2 gap-1.5 pb-3 xs:flex xs:flex-wrap"
            >
              {(
                [
                  { id: 'overview', label: i18n.t('contracts.overviewState'), count: null },
                  { id: 'read', label: i18n.t('contracts.readContract'), count: inspected.readFunctions.length },
                  {
                    id: 'write',
                    label: i18n.t('contracts.writeSimulator'),
                    count: inspected.writeFunctions.length,
                  },
                  { id: 'logs', label: i18n.t('contracts.eventLogs'), count: null },
                  { id: 'events', label: i18n.t('contracts.declaredEvents'), count: inspected.events.length },
                  {
                    id: 'abi',
                    label: i18n.t('contracts.abiSelectors'),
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
                      <span className="ml-1.5 font-mono">{i18n.fmt.number(tab.count)}</span>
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
                      {i18n.t('contracts.contractSpecification')}
                    </h2>
                    <span className="font-mono text-xs text-content-tertiary">
                      {i18n.t('contracts.natspecNonUpgradeable')}
                    </span>
                  </div>
                  <Panel className="space-y-2.5 p-5">
                    {contractDocs.title ? (
                      <p
                        lang="en"
                        dir="ltr"
                        className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail"
                      >
                        {contractDocs.title}
                      </p>
                    ) : null}
                    {contractDocs.notice ? (
                      <p lang="en" dir="ltr" className="text-sm leading-6 text-content-primary">
                        {contractDocs.notice}
                      </p>
                    ) : null}
                    {contractDocs.details ? (
                      <p
                        lang="en"
                        dir="ltr"
                        className="border-t border-brand-border/15 pt-2.5 text-xs leading-6 text-content-secondary"
                      >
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
                      {i18n.t('contracts.liveOnChainState')}
                      <span className="ml-1 font-mono text-xs font-normal text-content-tertiary">
                        {i18n.t('contracts.zeroArgGetters', { count: zeroArgFunctions.length })}
                      </span>
                    </h2>
                    <p className="mt-0.5 text-xs text-content-tertiary">
                      {i18n.t('contracts.batchedDirectlyViaMulticall3AgainstPublic', { name: chain.name })}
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
                        placeholder={i18n.t('contracts.filterGetters')}
                        aria-label={i18n.t('contracts.filterZeroArgGetters')}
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
                        {zeroArgQuery.isFetching
                          ? i18n.t('contracts.refreshing')
                          : i18n.t('contracts.refreshState')}
                      </button>
                    ) : null}
                  </div>
                </div>

                <Panel>
                  {zeroArgFunctions.length === 0 ? (
                    <EmptyState
                      title={
                        abi.length === 0
                          ? i18n.t('contracts.noBundledAbiGettersYet')
                          : i18n.t('contracts.noZeroArgumentViewFunctions')
                      }
                      message={
                        abi.length === 0
                          ? i18n.t('contracts.syncTheFullAbiBundleTo')
                          : i18n.t('contracts.allReadMethodsOnThisContract')
                      }
                    />
                  ) : zeroArgQuery.isLoading ? (
                    <LoadingState rows={4} />
                  ) : filteredZeroArgFunctions.length === 0 ? (
                    <EmptyState
                      title={i18n.t('contracts.noMatchingGetters')}
                      message={i18n.t('contracts.tryClearingYourFilterQuery')}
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
                                → {fn.outputs.map((o) => o.type).join(', ') || i18n.t('contracts.void')}
                              </p>
                              {getterNotice ? (
                                <p lang="en" dir="ltr" className="mt-1 text-xs leading-4 text-content-tertiary">
                                  {getterNotice}
                                </p>
                              ) : null}
                            </dt>
                            <dd className="min-w-0">
                              {!result ? (
                                <span className="font-mono text-xs text-content-tertiary">
                                  {i18n.t('analytics.unit.unavailable')}
                                </span>
                              ) : result.status === 'success' ? (
                                <ContractValueView
                                  value={result.value}
                                  outputs={fn.outputs}
                                  contractsByAddress={contractsByAddress}
                                />
                              ) : (
                                <span className="font-mono text-xs text-brand-orange">
                                  {i18n.t('contracts.reverted', { summary: revertSummary(i18n, result.error) })}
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
                        {i18n.t('contracts.protocolRiskParameters', { count: i18n.fmt.number(ownedParameters.length) })}
                      </h2>
                      <p className="mt-0.5 text-xs text-content-tertiary">
                        {i18n.t('contracts.liveParametersOwnedByComparedTo', {
                          name: contract.name,
                          releaseVersion: manifest.network.releaseVersion,
                        })}
                      </p>
                    </div>
                    <Link
                      to="/protocol"
                      className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                    >
                      {i18n.t('contracts.allProtocolParameters')}
                    </Link>
                  </div>
                  <Panel>
                    <div className="overflow-x-auto">
                      <table className="w-full min-w-2xl text-left text-xs">
                        <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
                          <tr>
                            <th scope="col" className="px-4 py-2.5">
                              {i18n.t('analytics.parameter')}
                            </th>
                            <th scope="col" className="px-4 py-2.5">
                              {i18n.t('contracts.liveValue')}
                            </th>
                            <th scope="col" className="px-4 py-2.5">
                              {i18n.t('contracts.manifestDefault')}
                            </th>
                            <th scope="col" className="px-4 py-2.5 text-right">
                              {i18n.t('analytics.status')}
                            </th>
                          </tr>
                        </thead>
                        <tbody className="divide-y divide-brand-border/15">
                          {ownedParameters.map((param) => (
                            <tr key={param.key} className="hover:bg-app-bg/35">
                              <td className="px-4 py-3">
                                <p className="font-semibold text-content-primary">{registry.name(param)}</p>
                                <p className="mt-0.5 text-xs text-content-tertiary">
                                  {registry.description(param)}
                                </p>
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 font-mono font-semibold text-content-primary">
                                {formatProtocolParamValue(param.liveValue, param.unit, i18n)}
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 font-mono text-content-secondary">
                                {param.manifestDefault != null
                                  ? formatProtocolParamValue(param.manifestDefault, param.unit, i18n)
                                  : i18n.t('contracts.onChainOnly')}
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
                                      ? i18n.t('analytics.match')
                                      : param.status === 'drifted'
                                        ? i18n.t('analytics.drifted')
                                        : param.status === 'live_only'
                                          ? i18n.t('analytics.onChain')
                                          : i18n.t('analytics.unit.unavailable')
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
                  {i18n.t('contracts.bytecodeVerificationReleaseProvenance')}
                </h2>
                <Panel className="p-5">
                  <dl className="divide-y divide-brand-border/15 text-xs">
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">{i18n.t('contracts.manifestContractKey')}</dt>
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
                        <dt className="text-content-secondary">{i18n.t('contracts.runtimeBytecodeSizeEip170')}</dt>
                        <dd className="font-mono text-content-primary">
                          {i18n.t('contracts.24576Bytes', {
                            runtimeBytecodeBytes: i18n.fmt.number(compilerInfo.runtimeBytecodeBytes),
                          })}
                          <span className="text-content-tertiary">
                            ({i18n.fmt.percent((compilerInfo.runtimeBytecodeBytes / 24_576) * 100, 1)})
                          </span>
                        </dd>
                      </div>
                    ) : null}
                    {compilerInfo?.compilerVersion ? (
                      <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                        <dt className="text-content-secondary">{i18n.t('contracts.solidityCompilerSettings')}</dt>
                        <dd className="font-mono text-content-primary">
                          {i18n.t('contracts.solc', {
                            compilerVersion: compilerInfo.compilerVersion,
                            state: compilerInfo.evmVersion ? ` · ${compilerInfo.evmVersion}` : '',
                            state2: compilerInfo.viaIR ? i18n.t('contracts.viair') : '',
                            state3:
                              compilerInfo.optimizerRuns != null
                                ? i18n.t('contracts.runs', { optimizerRuns: i18n.fmt.number(compilerInfo.optimizerRuns) })
                                : '',
                          })}
                        </dd>
                      </div>
                    ) : null}
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">{i18n.t('contracts.expectedRuntimeCodeHash')}</dt>
                      <dd className="inline-flex items-center gap-1.5 font-mono text-content-primary">
                        <span className="break-all">{contract.expectedCodeHash}</span>
                        <CopyButton value={contract.expectedCodeHash} />
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">{i18n.t('contracts.liveOnChainCodeHash')}</dt>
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
                          <span className="text-content-tertiary">{i18n.t('analytics.unchecked')}</span>
                        )}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">{i18n.t('contracts.releaseDeploymentBlock')}</dt>
                      <dd className="font-mono text-content-primary">
                        {i18n.t('contracts.core', {
                          version: manifest.release.version ?? manifest.network.releaseVersion,
                          state: manifest.release.deploymentBlock
                            ? i18n.t('contracts.block', {
                                deploymentBlock: i18n.fmt.number(BigInt(manifest.release.deploymentBlock)),
                              })
                            : '',
                        })}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">{i18n.t('contracts.soliditySource')}</dt>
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
                          <span className="text-content-tertiary">{i18n.t('contracts.externalUnmapped')}</span>
                        )}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-center justify-between gap-3 py-2.5">
                      <dt className="text-content-secondary">{i18n.t('contracts.sourceCommitForgeCompiler')}</dt>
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
                            {i18n.t('contracts.forge', { forgeVersion: manifest.release.forgeVersion })}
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
                    {i18n.t('contracts.readContractCount', { count: i18n.fmt.number(inspected.readFunctions.length) })}
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.rich('contracts.executeReadOnlyMethodsDirectlyAgainst', {
                      code: <code className="font-mono">{'view'}</code>,
                      code2: <code className="font-mono">{'pure'}</code>,
                      name: chain.name,
                      code3: <code className="font-mono">{'eth_call'}</code>,
                    })}
                  </p>
                </div>

                <div className="flex flex-wrap items-center gap-2">
                  <input
                    type="search"
                    value={readSearch}
                    onChange={(e) => {
                      setReadSearch(e.target.value)
                    }}
                    placeholder={i18n.t('contracts.filterMethodOr0x')}
                    aria-label={i18n.t('contracts.filterReadMethods')}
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
                    {i18n.t('analytics.expandAll')}
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      setExpandedReadIds({})
                    }}
                    className="min-h-touch lg:min-h-control border border-brand-border/30 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-content-primary"
                  >
                    {i18n.t('contracts.collapseAll')}
                  </button>
                </div>
              </div>

              {/* Optional call overrides */}
              <Panel className="grid gap-3 p-4 sm:grid-cols-2">
                <div className="space-y-1">
                  <label htmlFor="read-from-input" className="font-mono text-xs text-content-tertiary">
                    {i18n.rich('contracts.optionalCaller', {
                      code: <code className="font-mono">{'from'}</code>,
                    })}
                  </label>
                  <input
                    id="read-from-input"
                    type="text"
                    value={simFromInput}
                    onChange={(e) => {
                      setSimFromInput(e.target.value)
                    }}
                    placeholder={i18n.t('contracts.period0xDefaultsToZeroAddress')}
                    spellCheck={false}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/30 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedFrom.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedFrom.error}</p>
                  ) : null}
                </div>
                <div className="space-y-1">
                  <label htmlFor="read-block-input" className="font-mono text-xs text-content-tertiary">
                    {i18n.t('contracts.optionalBlockNumberLatestIfEmpty')}
                  </label>
                  <input
                    id="read-block-input"
                    type="text"
                    value={simBlockInput}
                    onChange={(e) => {
                      setSimBlockInput(e.target.value)
                    }}
                    placeholder={i18n.t('contracts.latestEG', { verifiedAtBlock: manifest.verifiedAtBlock })}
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
                        ? i18n.t('contracts.noReadMethodsInBundledAbi')
                        : i18n.t('contracts.noMatchingReadMethods')
                    }
                    message={
                      inspected.readFunctions.length === 0
                        ? i18n.t('contracts.generateTheFullAbiBundleFrom')
                        : i18n.t('contracts.tryClearingYourSearchQuery')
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
                    {i18n.t('contracts.writeSimulatorCalldataBuilder', {
                      count: i18n.fmt.number(inspected.writeFunctions.length),
                    })}
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.rich('contracts.dryRunStateChangingMethodsVia', {
                      code: <code className="font-mono">{'eth_call'}</code>,
                      code2: <code className="font-mono">{'eth_estimateGas'}</code>,
                      code3: <code className="font-mono">{'cast send'}</code>,
                    })}
                  </p>
                </div>
              </div>

              <div
                className="flex flex-wrap items-center justify-between gap-3 border border-brand-yellow/35 bg-brand-yellow/[0.07] px-4 py-2.5 text-xs text-brand-yellow"
                role="note"
              >
                <span>
                  {i18n.rich('contracts.pletherInsightsNeverRequestsSignaturesOr', {
                    strong: <strong>{i18n.t('contracts.simulationOnlyNonCustodial')}</strong>,
                  })}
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
                      {i18n.rich('contracts.simulateAs', {
                        code: <code className="font-mono">{'from'}</code>,
                      })}
                    </label>
                    <div className="flex items-center gap-1">
                      <button
                        type="button"
                        onClick={() => {
                          setSimFromInput('0x0000000000000000000000000000000000000000')
                        }}
                        className="min-h-touch lg:min-h-control border border-brand-border/25 bg-app-bg px-2 py-1 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-brand-peach"
                      >
                        {i18n.t('contracts.zeroAddr')}
                      </button>
                      <button
                        type="button"
                        onClick={() => {
                          setSimFromInput(contract.address)
                        }}
                        className="min-h-touch lg:min-h-control border border-brand-border/25 bg-app-bg px-2 py-1 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-brand-peach"
                      >
                        {i18n.t('contracts.self', { address: shortAddress(contract.address) })}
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
                    placeholder={i18n.t('contracts.period0xCallerAddress')}
                    spellCheck={false}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedFrom.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedFrom.error}</p>
                  ) : null}
                </div>

                <div className="space-y-1.5">
                  <label htmlFor="sim-block-input" className="font-mono text-xs font-semibold text-content-primary">
                    {i18n.t('contracts.blockTagNumber')}
                  </label>
                  <input
                    id="sim-block-input"
                    type="text"
                    value={simBlockInput}
                    onChange={(e) => {
                      setSimBlockInput(e.target.value)
                    }}
                    placeholder={i18n.t('contracts.latestEG', { verifiedAtBlock: manifest.verifiedAtBlock })}
                    className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                  />
                  {parsedBlock.error ? (
                    <p className="font-mono text-xs text-brand-orange">{parsedBlock.error}</p>
                  ) : null}
                </div>
              </Panel>

              {/* Filter & search bar */}
              <div className="flex flex-col gap-3 sm:flex-row sm:items-center sm:justify-between">
                <SlidingGroup
                  className="flex flex-wrap gap-1.5"
                  role="group"
                  aria-label={i18n.t('contracts.writeMethodFilters')}
                >
                  {(
                    [
                      { id: 'all', label: i18n.t('analytics.all') },
                      { id: 'user', label: i18n.t('contracts.userKeeper') },
                      { id: 'admin', label: i18n.t('contracts.adminConfig') },
                      { id: 'payable', label: i18n.t('contracts.payable') },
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
                    placeholder={i18n.t('contracts.filterMethodOr0x')}
                    aria-label={i18n.t('contracts.filterWriteMethods')}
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
                    {i18n.t('analytics.expandAll')}
                  </button>
                  <button
                    type="button"
                    onClick={() => {
                      setExpandedWriteIds({})
                    }}
                    className="min-h-touch lg:min-h-control border border-brand-border/30 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-secondary hover:border-brand-peach hover:text-content-primary"
                  >
                    {i18n.t('contracts.collapseAll')}
                  </button>
                </div>
              </div>

              {filteredWriteFunctions.length === 0 ? (
                <Panel>
                  <EmptyState
                    title={
                      inspected.writeFunctions.length === 0
                        ? i18n.t('contracts.noStateChangingMethodsInBundled')
                        : i18n.t('contracts.noMatchingWriteMethods')
                    }
                    message={
                      inspected.writeFunctions.length === 0
                        ? i18n.t('contracts.thisContractIsEitherReadOnly')
                        : i18n.t('contracts.tryClearingYourFilterOrSwitching')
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
                    title={i18n.t('contracts.abiNotYetBundledFor', { name: contract.name })}
                    message={i18n.t('contracts.runNpmRunContractsGenerateAbis')}
                  />
                </Panel>
              )}
            </div>
          ) : null}
        </>
      )}
    </AnalyticsPage>
  )
}
