import { shortHash } from '../i18n/analytics'
import {
  parameterImpactHint,
  resolveParameterRange,
  deriveProtocolHealthBanner,
  deriveProtocolStateSummary,
} from '../i18n/protocol/presentation'
import { useRegistry } from '../i18n/registry'
import { type Messages, useMessages } from '../i18n/protocol'
import { useMemo, useState, type ReactNode } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import {
  InsightsApiError,
  PROTOCOL_CORE_GITHUB_REPO,
  protocolCommitGitHubUrl,
  protocolContractGitHubUrl,
  protocolTreeGitHubUrl,
  useLiquiditySolvency,
  useEventCursorPagination,
  useProtocolEvents,
  useProtocolManifest,
  type ProtocolContractCategory,
  type ProtocolContractRecord,
  type ProtocolEventCategory,
  type ProtocolParameterCategory,
  type ProtocolParameterRecord,
  type ProtocolParameterStatus,
} from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { OnchainEventTrace } from '../components/OnchainEventTrace'
import { OraclePriceLink } from '../components/OraclePriceLink'
import { protocolComparison } from '../utils/protocolParam'
import { protocolCards } from '../share/markets'
import { SharedSelection } from '../components/SharedSelection'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { arbiscanLinkKey, resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type ParamFilter = 'all' | ProtocolParameterCategory
type ContractFilter = 'all' | ProtocolContractCategory

function getParamTabs(i18n: Messages): { id: ParamFilter; label: string }[] {
  return [
    { id: 'all', label: i18n.t('protocol.allParameters') },
    { id: 'trader', label: i18n.t('protocol.traderMargin') },
    { id: 'liquidation', label: i18n.t('protocol.liquidations') },
    { id: 'lp', label: i18n.t('analytics.lpVaults') },
    { id: 'oracle', label: i18n.t('protocol.oracleTiming') },
  ]
}

function getContractTabs(i18n: Messages): { id: ContractFilter; label: string }[] {
  return [
    { id: 'all', label: i18n.t('analytics.all') },
    { id: 'core', label: i18n.t('analytics.core') },
    { id: 'orders', label: i18n.t('analytics.orders') },
    { id: 'liquidity', label: i18n.t('analytics.liquidity') },
    { id: 'oracle', label: i18n.t('analytics.oracleLenses') },
    { id: 'safety', label: i18n.t('analytics.safetyAdmin') },
  ]
}

function getContractCategoryLabel(i18n: Messages): Record<ProtocolContractCategory, string> {
  return {
    core: i18n.t('analytics.core'),
    orders: i18n.t('analytics.orders'),
    liquidity: i18n.t('analytics.liquidity'),
    oracle: i18n.t('analytics.oracleLenses'),
    safety: i18n.t('analytics.safetyAdmin'),
  }
}

const TVL_BUCKET_COLORS: Record<string, string> = {
  lp_vaults: 'var(--color-chart-mint)',
  margin_clearinghouse: 'var(--color-chart-amber)',
  kernel_v4_accounts: 'var(--color-chart-blue)',
  other_contracts: 'var(--color-chart-violet)',
}

function formatTvlShareBps(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '0.00%'
  return i18n.fmt.percent(bps / 100, 2)
}

function formatTvlAssetDisplay(i18n: Messages, raw: string | null | undefined): string {
  if (!raw || !/^\d+$/.test(raw)) return '—'
  const val = BigInt(raw)
  return val >= 10_000_000_000_000n ? i18n.fmt.formatCompactAssets(raw) : i18n.fmt.formatAssets(raw)
}

function paramStatusPill(i18n: Messages, status: ProtocolParameterStatus): { tone: StatusTone; label: string } {
  switch (status) {
    case 'match':
      return { tone: 'live', label: i18n.t('analytics.match') }
    case 'drifted':
      return { tone: 'degraded', label: i18n.t('analytics.drifted') }
    case 'live_only':
      return { tone: 'unknown', label: i18n.t('analytics.onChain') }
    case 'unavailable':
      return { tone: 'stale', label: i18n.t('analytics.unit.unavailable') }
  }
}

function contractVerifyPill(i18n: Messages, verified: boolean | null): { tone: StatusTone; label: string } {
  if (verified === true) return { tone: 'live', label: i18n.t('analytics.verified') }
  if (verified === false) return { tone: 'blocked', label: i18n.t('analytics.mismatch') }
  return { tone: 'unknown', label: i18n.t('analytics.unchecked') }
}

function SafetyControlTile({
  label,
  source,
  sourceTo,
  tone,
  statusLabel,
  detail,
}: {
  label: string
  source: string
  sourceTo?: string
  tone: StatusTone
  statusLabel: string
  detail: ReactNode
}) {
  return (
    <div className="flex min-w-0 flex-col justify-between gap-2.5 border border-brand-border/25 bg-app-bg p-4">
      <div>
        <div className="flex flex-wrap items-center justify-between gap-2">
          <p className="text-sm font-semibold text-content-primary">{label}</p>
          <StatusPill tone={tone} label={statusLabel} />
        </div>
        {sourceTo ? (
          <Link
            to={sourceTo}
            className="mt-1 block wrap-anywhere font-mono text-xs text-content-tertiary transition-colors hover:text-brand-peach hover:underline"
          >
            {source}
          </Link>
        ) : (
          <p className="mt-1 wrap-anywhere font-mono text-xs text-content-tertiary">{source}</p>
        )}
      </div>
      <p className="text-xs leading-5 text-content-secondary">{detail}</p>
    </div>
  )
}

function CopyableValue({
  value,
  display,
}: {
  value: string
  display: string
}) {
  return (
    <span className="inline-flex items-center gap-1.5 whitespace-nowrap font-mono text-xs text-content-primary">
      <span title={value}>{display}</span>
      <CopyButton value={value} />
    </span>
  )
}

function ParameterRow({ param }: { param: ProtocolParameterRecord }) {
  const i18n = useMessages()
  const registry = useRegistry(i18n.assetSymbol)
  const badge = paramStatusPill(i18n, param.status)
  const hint = parameterImpactHint(param, i18n)
  const { oldValue, newValue: liveFormatted } = protocolComparison(
    param.manifestDefault,
    param.liveValue,
    param.unit,
    i18n,
  )
  const manifestFormatted = param.manifestDefault == null ? null : oldValue
  const range = resolveParameterRange(param, i18n)
  const isDrifted = param.status === 'drifted'
  const showDefaultTick = isDrifted && range.defaultPercent != null && range.livePercent != null
  const dotClass = isDrifted
    ? 'border-brand-yellow bg-brand-yellow'
    : param.status === 'match'
      ? 'border-positive bg-positive'
      : 'border-brand-peach bg-brand-peach'
  const fillClass = isDrifted
    ? 'bg-brand-yellow/45'
    : param.status === 'match'
      ? 'bg-positive/35'
      : 'bg-brand-peach/35'

  return (
    <tr
      className={`border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35 ${
        isDrifted ? 'bg-brand-yellow/[0.04]' : ''
      }`}
    >
      <td className="px-4 py-3 align-top">
        <div className="flex flex-wrap items-center gap-2">
          <span className="font-semibold text-content-primary">{registry.name(param)}</span>
          <Link
            to={`/protocol/contracts/${encodeURIComponent(param.contract)}`}
            className="action-target border border-brand-border/25 bg-app-bg px-1.5 py-0.5 font-mono text-xs text-content-tertiary transition-colors hover:border-brand-peach/50 hover:text-brand-peach"
            title={i18n.t('protocol.inspectContractPage', { contract: param.contract })}
          >
            {param.contract}
          </Link>
          {hint ? <span className="font-mono text-xs text-brand-peach">{hint}</span> : null}
        </div>
        <p className="mt-1 max-w-xl text-xs leading-5 text-content-secondary">{registry.description(param)}</p>
      </td>
      <td className="w-72 min-w-60 px-4 py-3 align-top">
        <div className="space-y-2">
          <div className="flex flex-wrap items-baseline justify-between gap-2">
            <span
              className={`font-mono text-sm font-semibold tabular-nums ${
                isDrifted
                  ? 'text-brand-yellow'
                  : param.status === 'unavailable'
                    ? 'text-content-tertiary'
                    : 'text-content-primary'
              }`}
            >
              {liveFormatted}
            </span>
            {isDrifted && manifestFormatted ? (
              <span className="font-mono text-xs tabular-nums text-content-tertiary">
                {i18n.t('protocol.default', { manifestFormatted })}
              </span>
            ) : param.manifestDefault == null ? (
              <span className="font-mono text-xs text-content-tertiary">{i18n.t('protocol.onChain')}</span>
            ) : null}
          </div>

          <div
            className="relative flex h-3 items-center"
            role="meter"
            aria-label={i18n.t('protocol.range', { label: registry.name(param) })}
            aria-valuemin={0}
            aria-valuemax={100}
            aria-valuenow={range.livePercent != null ? Math.round(range.livePercent) : undefined}
            aria-valuetext={liveFormatted}
          >
            <div className="h-1 w-full bg-app-bg ring-1 ring-inset ring-brand-border/20" />
            {range.livePercent != null ? (
              <div
                className={`absolute left-0 h-1 ${fillClass}`}
                style={{ width: `${String(range.livePercent)}%` }}
              />
            ) : null}
            {showDefaultTick && range.defaultPercent != null ? (
              <span
                className="absolute top-0.5 h-2 w-0.5 -translate-x-1/2 bg-content-secondary"
                style={{ left: `${String(range.defaultPercent)}%` }}
                title={i18n.t('protocol.manifestDefault', { manifestFormatted: manifestFormatted ?? '' })}
              />
            ) : null}
            {range.livePercent != null ? (
              <span
                className={`absolute h-2.5 w-2.5 -translate-x-1/2 rounded-full border shadow-sm ${dotClass}`}
                style={{ left: `${String(range.livePercent)}%` }}
                title={i18n.t('protocol.liveOnChain', { liveFormatted })}
              />
            ) : null}
          </div>

          <div className="flex items-center justify-between font-mono text-2xs tabular-nums text-content-tertiary">
            <span>{range.minLabel}</span>
            <span>{range.maxLabel}</span>
          </div>
        </div>
      </td>
      <td className="whitespace-nowrap px-4 py-3 align-top text-right">
        <StatusPill tone={badge.tone} label={badge.label} />
      </td>
    </tr>
  )
}

function GitHubIcon({ className = 'h-3 w-3 shrink-0' }: { className?: string }) {
  return (
    <svg
      viewBox="0 0 16 16"
      fill="currentColor"
      aria-hidden="true"
      className={className}
    >
      <path d="M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27s1.36.09 2 .27c1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.01 8.01 0 0 0 16 8c0-4.42-3.58-8-8-8Z" />
    </svg>
  )
}

function ContractRow({
  contract,
  chainId,
  sourceCommit,
  settlementTokenIsMock,
  showArbiscan,
}: {
  contract: ProtocolContractRecord
  chainId: number
  sourceCommit: string | null
  settlementTokenIsMock: boolean | null
  showArbiscan: boolean
}) {
  const i18n = useMessages()
  const registry = useRegistry(i18n.assetSymbol)
  const badge = contractVerifyPill(i18n, contract.verified)
  const github = protocolContractGitHubUrl(contract, sourceCommit, { settlementTokenIsMock })
  const hashTitle = contract.actualCodeHash
    ? i18n.t('protocol.expectedOnChain', {
        expectedCodeHash: contract.expectedCodeHash,
        actualCodeHash: contract.actualCodeHash,
      })
    : i18n.t('protocol.expected', { expectedCodeHash: contract.expectedCodeHash })

  return (
    <tr
      className={`border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35 ${
        contract.verified === false ? 'bg-brand-orange/[0.06]' : ''
      }`}
    >
      <td className="px-4 py-3 align-top">
        <div className="flex items-start gap-2.5">
          <AddressAvatar address={contract.address} className="mt-0.5" />
          <div className="min-w-0">
            <div className="flex flex-wrap items-center gap-2">
              <Link
                to={`/protocol/contracts/${contract.key}`}
                className="font-semibold text-content-primary transition-colors hover:text-brand-peach hover:underline hover:underline-offset-4"
              >
                {contract.name}
              </Link>
              <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-xs text-content-tertiary">
                {getContractCategoryLabel(i18n)[contract.category]}
              </span>
              <Link
                to={`/protocol/contracts/${contract.key}`}
                className="action-target gap-1 border border-brand-peach/35 bg-brand-peach/10 px-1.5 py-0.5 font-mono text-xs font-semibold text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/20"
                aria-label={i18n.t('protocol.inspectMethodsStateAndEvents', { name: contract.name })}
              >
                <span>{i18n.t('analytics.inspect')}</span>
              </Link>
              {github ? (
                <a
                  href={github.url}
                  target="_blank"
                  rel="noreferrer"
                  className="action-target gap-1 border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-xs font-medium text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-brand-peach"
                  title={i18n.t('analytics.viewIn', {
                    path: github.path,
                    protocolCoreGithubRepo: PROTOCOL_CORE_GITHUB_REPO,
                    ref: github.ref.slice(0, 8),
                  })}
                  aria-label={i18n.t('protocol.viewSourceOnGithub', { name: contract.name })}
                >
                  <GitHubIcon />
                  <span>{i18n.t('protocol.github')}</span>
                </a>
              ) : null}
            </div>
            <p className="mt-0.5 max-w-md text-xs leading-5 text-content-secondary">{registry.role(contract)}</p>
          </div>
        </div>
      </td>
      <td className="whitespace-nowrap px-4 py-3 align-top">
        <div className="flex items-center gap-1.5">
          <CopyableValue value={contract.address} display={shortAddress(contract.address)} />
          {showArbiscan ? (
            <ArbiscanButton
              kind="address"
              value={contract.address}
              chainId={chainId}
              label={i18n.t('protocol.inspectOnArbiscan', { name: contract.name })}
            />
          ) : null}
        </div>
      </td>
      <td className="whitespace-nowrap px-4 py-3 align-top text-right font-mono text-xs tabular-nums">
        {contract.usdgBalanceAssets != null ? (
          <span
            className={
              contract.usdgBalanceAssets !== '0'
                ? 'font-semibold text-content-primary'
                : 'text-content-tertiary'
            }
          >
            {i18n.fmt.formatAssets(contract.usdgBalanceAssets)}
          </span>
        ) : (
          <span className="text-content-tertiary">—</span>
        )}
      </td>
      <td className="whitespace-nowrap px-4 py-3 align-top font-mono text-xs text-content-secondary">
        <div title={hashTitle}>
          <CopyableValue value={contract.expectedCodeHash} display={shortHash(contract.expectedCodeHash, i18n)} />
          {contract.verified === false && contract.actualCodeHash ? (
            <p className="mt-1 text-xs text-brand-orange">
              {i18n.t('protocol.live', { actualCodeHash: shortHash(contract.actualCodeHash, i18n) })}
            </p>
          ) : null}
        </div>
      </td>
      <td className="whitespace-nowrap px-4 py-3 align-top text-right">
        <StatusPill tone={badge.tone} label={badge.label} />
      </td>
    </tr>
  )
}

function getProtocolEventTabs(i18n: Messages): readonly { id: ProtocolEventCategory; label: string }[] {
  return [
    { id: 'all', label: i18n.t('analytics.all') },
    { id: 'orders', label: i18n.t('analytics.orders') },
    { id: 'positions', label: i18n.t('protocol.positions') },
    { id: 'settlement', label: i18n.t('protocol.settlement') },
    { id: 'failures', label: i18n.t('protocol.failures') },
  ]
}

export function ProtocolPage() {
  const ctx = useProtocolContext()
  const manifestQuery = useProtocolManifest()
  const solvencyQuery = useLiquiditySolvency()
  const solvency = solvencyQuery.data

  const [searchParams] = useSearchParams()
  const contractQueryParam = searchParams.get('contract')?.trim() ?? ''
  const [paramFilter, setParamFilter] = useState<ParamFilter>('all')
  const [driftOnly, setDriftOnly] = useState(false)
  const [contractFilter, setContractFilter] = useState<ContractFilter>('all')
  const [contractSearchDraft, setContractSearchDraft] = useState<{
    queryParam: string
    value: string
  } | null>(null)
  const contractSearch =
    contractSearchDraft?.queryParam === contractQueryParam
      ? contractSearchDraft.value
      : contractQueryParam
  const setContractSearch = (value: string) => {
    setContractSearchDraft({ queryParam: contractQueryParam, value })
  }
  const [eventFilter, setEventFilter] = useState<ProtocolEventCategory>('all')
  const eventPagination = useEventCursorPagination(eventFilter)
  const protocolEventsQuery = useProtocolEvents({
    category: eventFilter,
    beforeBlock: eventPagination.beforeBlock,
    beforeLog: eventPagination.beforeLog,
    limit: eventPagination.pageSize,
  })

  const data = manifestQuery.data
  const i18n = useMessages(data?.network.settlementAssetSymbol)
  const registry = useRegistry(i18n.assetSymbol)
  const chain = resolvePerpsChain(data?.network.chainId ?? ctx.chain.chainId)
  const sourceCommitUrl = protocolCommitGitHubUrl(data?.release.sourceCommit)
  const sourceCommitShort = sourceCommitUrl && data?.release.sourceCommit
    ? data.release.sourceCommit.trim().slice(0, 8)
    : null
  const isEndpointMissing =
    manifestQuery.isError
    && manifestQuery.error instanceof InsightsApiError
    && manifestQuery.error.status === 404

  const filteredParams = useMemo(() => {
    if (!data) return []
    return data.parameters.filter((param) => {
      if (paramFilter !== 'all' && param.category !== paramFilter) return false
      if (driftOnly && param.status !== 'drifted') return false
      return true
    })
  }, [data, paramFilter, driftOnly])

  const filteredContracts = useMemo(() => {
    if (!data) return []
    // Turkish İ/i and I/ı apply to translated prose. Manifest identifiers keep ASCII casing.
    const query = contractSearch.trim().normalize()
    const needle = query.toLowerCase()
    const roleNeedle = query.toLocaleLowerCase(i18n.locale)
    return data.contracts.filter((contract) => {
      if (contractFilter !== 'all' && contract.category !== contractFilter) return false
      if (!needle) return true
      return (
        contract.name.toLowerCase().includes(needle) ||
        contract.key.toLowerCase().includes(needle) ||
        contract.role.toLowerCase().includes(needle) ||
        registry.role(contract).toLocaleLowerCase(i18n.locale).includes(roleNeedle) ||
        contract.address.toLowerCase().includes(needle)
      )
    })
  }, [data, contractFilter, contractSearch, registry, i18n.locale])

  const pauseCoordinator = data?.contracts.find((c) => c.key === 'emergencyPauseCoordinator')

  // Deduplicate Arbiscan links across the entire Protocol page: the Verified
  // Contract Registry owns canonical links for any visible contract rows, and
  // callout badges only render an Arbiscan link if not already shown elsewhere.
  const registryExternalKeys = new Set(
    filteredContracts.map((c) => arbiscanLinkKey('address', c.address, chain.chainId)),
  )
  const seenOutsideRegistry = new Set<string>()
  function claimOutsideRegistry(address: string): boolean {
    const key = arbiscanLinkKey('address', address, chain.chainId)
    if (registryExternalKeys.has(key) || seenOutsideRegistry.has(key)) return false
    seenOutsideRegistry.add(key)
    return true
  }
  const showSettlementTokenArbiscan = data?.settlementToken
    ? claimOutsideRegistry(data.settlementToken.address)
    : false
  const showPauseCoordinatorArbiscan = pauseCoordinator
    ? claimOutsideRegistry(pauseCoordinator.address)
    : false
  const showPythArbiscan = data?.release.pythAddress
    ? claimOutsideRegistry(data.release.pythAddress)
    : false
  const seenRegistryRows = new Set<string>()

  const banner = data
    ? deriveProtocolHealthBanner(data, i18n)
    : manifestQuery.isLoading
      ? {
          tone: 'unknown' as StatusTone,
          label: i18n.t('protocol.verifyingProtocolManifest'),
          note: i18n.t('protocol.readingLiveOnChainBytecodeHashes'),
        }
      : isEndpointMissing
        ? {
            tone: 'unknown' as StatusTone,
            label: i18n.t('protocol.awaitingStage4BackendDeploy'),
            note: i18n.t('protocol.connectedBackendDoesNotServeApi'),
          }
        : {
            tone: 'blocked' as StatusTone,
            label: i18n.t('analytics.protocolManifestUnavailable'),
            note: i18n.t('protocol.couldNotVerifyOnChainProtocol'),
          }

  const stateSummary = data ? deriveProtocolStateSummary(data.safety, i18n) : null

  const verifiedPillTone: StatusTone = !data?.rpcAvailable
    ? 'unknown'
    : data.verification.mismatchCount > 0
      ? 'blocked'
      : data.verification.uncheckedCount > 0
        ? 'degraded'
        : 'live'

  const driftPillTone: StatusTone = !data?.rpcAvailable
    ? 'unknown'
    : data.verification.driftedParameters > 0
      ? 'degraded'
      : data.verification.unavailableParameters > 0
        ? 'unknown'
        : 'live'

  const liveOnlyCount = data ? data.parameters.filter((p) => p.status === 'live_only').length : 0

  const protocolShareCards = protocolCards(data).map((param) => ({
    id: 'protocol-param-' + (param.parameterKey ?? param.parameterName),
    label: registry.name({ key: param.parameterKey ?? '', label: param.parameterName }),
    data: param,
  }))
  const requestedParam = searchParams.get('param')
  const requestedBlock = searchParams.get('block')
  const selectedShare = protocolShareCards.find(
    (card) => card.data.parameterKey === requestedParam && card.data.blockNumber === requestedBlock,
  )

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <DataFreshnessBanner
        loading={manifestQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={data?.network.releaseVersion ?? ctx.releaseVersion}
        blockNumber={data?.verifiedAtBlock ?? ctx.blockNumber}
        observedAt={data?.observedAt ?? ctx.observedAt}
        tone={banner.tone}
        statusLabel={banner.label}
        note={banner.note}
      />

      <header className="flex flex-wrap items-end justify-between gap-4">
        <DashboardHeading
          label={i18n.t('protocol.protocolMechanicsVerification')}
          title={i18n.t('protocol.contractsParametersSafetyControls')}
        >
          {i18n.t('protocol.liveOnChainBytecodeHashVerification')}
        </DashboardHeading>

        <div className="flex flex-wrap items-end gap-3">
          {protocolShareCards.length > 0 ? (
            <ShareCardModal
              cards={protocolShareCards}
              initialCardId={selectedShare?.id}
              triggerLabel={i18n.t('protocol.shareParamCard')}
            />
          ) : null}
          {data?.settlementToken ? (
            <div className="min-w-0 max-w-full border border-brand-border/30 bg-surface-panel px-4 py-2.5 text-xs">
              <p className="text-content-tertiary">{i18n.t('protocol.canonicalSettlementAsset')}</p>
              <div className="mt-1 flex flex-wrap items-center gap-2 font-mono">
                <Link
                  to="/protocol/contracts/settlementToken"
                  className="font-semibold text-content-primary transition-colors hover:text-brand-peach hover:underline"
                >
                  {data.settlementToken.symbol ?? i18n.assetSymbol}
                </Link>
                <span className="text-content-tertiary">
                  {i18n.t('protocol.decimals', {
                    decimals: data.settlementToken.decimals ?? 6,
                    state: data.settlementToken.isMock ? i18n.t('protocol.testnetMock') : '',
                  })}
                </span>
                <CopyableValue
                  value={data.settlementToken.address}
                  display={shortAddress(data.settlementToken.address)}
                />
                {showSettlementTokenArbiscan ? (
                  <ArbiscanButton kind="address" value={data.settlementToken.address} chainId={chain.chainId} />
                ) : null}
              </div>
            </div>
          ) : null}
        </div>
      </header>
      {requestedParam && (
        <SharedSelection
          card={selectedShare}
          loading={manifestQuery.isLoading}
          unavailable={i18n.t('protocol.theRequestedParameterWasVerifiedAt')}
        />
      )}

      {/* Compact Verification Verdict Ribbon — promotes Total Protocol TVL above the fold */}
      <Panel className="px-4 py-3 sm:px-5">
        {manifestQuery.isLoading ? (
          <div className="flex flex-wrap gap-3">
            <div className="skeleton h-6 w-36" />
            <div className="skeleton h-6 w-28" />
            <div className="skeleton h-6 w-28" />
          </div>
        ) : (
          <div className="flex flex-wrap items-center justify-between gap-3">
            <div className="flex flex-wrap items-center gap-2 font-mono text-xs">
              <StatusPill
                tone={verifiedPillTone}
                label={
                  data?.rpcAvailable
                    ? i18n.t('protocol.bytecodeVerified', {
                        verifiedCount: i18n.fmt.number(data.verification.verifiedCount),
                        totalContracts: i18n.fmt.number(data.verification.totalContracts),
                      })
                    : data
                      ? i18n.t('protocol.pinnedRpcUnreachable', {
                          totalContracts: i18n.fmt.number(data.verification.totalContracts),
                        })
                      : i18n.t('protocol.bytecodeUnchecked')
                }
              />
              {stateSummary && data?.safety.available ? (
                <StatusPill
                  tone={
                    stateSummary.tone === 'positive'
                      ? 'live'
                      : stateSummary.tone === 'negative'
                        ? 'blocked'
                        : stateSummary.tone === 'warning'
                          ? 'degraded'
                          : 'unknown'
                  }
                  label={stateSummary.label}
                />
              ) : null}
              <StatusPill
                tone={driftPillTone}
                label={
                  data?.rpcAvailable
                    ? i18n.t('protocol.drifted', {
                        driftedParameters: i18n.fmt.number(data.verification.driftedParameters),
                      })
                    : i18n.t('protocol.paramsUnavailable')
                }
              />
              {data?.release.version ? (
                <span className="border border-brand-border/30 bg-app-bg px-2.5 py-0.5 font-mono text-xs font-semibold text-brand-peach">
                  {data.release.version}
                </span>
              ) : null}
            </div>
            {data ? (
              <div className="flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-xs text-content-tertiary">
                {data.rpcAvailable ? (
                  <span>
                    {i18n.t('protocol.matchedOnChainOnly', {
                      matchedParameters: i18n.fmt.number(data.verification.matchedParameters),
                      liveOnlyCount: i18n.fmt.number(liveOnlyCount),
                    })}
                  </span>
                ) : null}
                <span>
                  {i18n.t('protocol.deployBlock', {
                    state: data.release.deploymentBlock
                      ? i18n.fmt.number(BigInt(data.release.deploymentBlock))
                      : '—',
                    state2: data.release.sourceCommit ? ` · ${data.release.sourceCommit.slice(0, 8)}` : '',
                  })}
                </span>
              </div>
            ) : null}
          </div>
        )}
      </Panel>

      {manifestQuery.isLoading ? (
        <Panel>
          <LoadingState rows={6} />
        </Panel>
      ) : isEndpointMissing ? (
        <Panel className="p-6">
          <h2 className="text-xl font-semibold">{i18n.t('protocol.stage4BackendDeploymentPending')}</h2>
          <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
            {i18n.rich('protocol.connectedBackendDoesNotServeYet', {
              code: <code className="font-mono text-xs">{'/api/insights/v1/protocol/manifest'}</code>,
              name: chain.name,
            })}
          </p>
          <div className="mt-4 flex flex-wrap items-center gap-4 text-sm font-semibold">
            <button
              type="button"
              onClick={() => void manifestQuery.refetch()}
              className="min-h-touch lg:min-h-control border border-brand-border/40 px-4 py-1.5 text-content-primary hover:border-brand-peach hover:text-brand-peach"
            >
              {i18n.t('analytics.recheckEndpoint')}
            </button>
            <Link to="/" className="action-target text-brand-peach hover:underline">
              {i18n.t('analytics.backToOverview')}
            </Link>
          </div>
        </Panel>
      ) : manifestQuery.isError || !data ? (
        <ErrorState
          title={i18n.t('analytics.protocolManifestUnavailable')}
          message={i18n.error(manifestQuery.error, i18n.t('protocol.couldNotFetchTheVerifiedContract'))}
          onRetry={() => void manifestQuery.refetch()}
        />
      ) : (
        <>
          {data.tvl ? (
            <section aria-labelledby="protocol-tvl-title" className="space-y-3">
              <div className="flex flex-wrap items-baseline justify-between gap-3">
                <div>
                  <h2 id="protocol-tvl-title" className="text-xl font-semibold">
                    {i18n.t('protocol.totalProtocolTvlContractsKernelV4')}
                  </h2>
                  <p className="mt-1 text-xs text-content-tertiary">
                    {i18n.rich('protocol.atomicOnChainSumAtBlock', {
                      code: <code className="font-mono">{i18n.assetSymbol}.balanceOf</code>,
                      verifiedAtBlock: i18n.fmt.number(BigInt(data.tvl.verifiedAtBlock)),
                    })}
                  </p>
                </div>
                <div className="flex flex-wrap items-center gap-2">
                  <StatusPill
                    tone={
                      !data.tvl.available
                        ? 'unknown'
                        : data.tvl.isComplete
                          ? 'live'
                          : 'degraded'
                    }
                    label={
                      !data.tvl.available
                        ? i18n.t('protocol.tvlUnavailable')
                        : data.tvl.isComplete
                          ? i18n.t('protocol.completeOnChainSum')
                          : i18n.t('protocol.partialSnapshot')
                    }
                  />
                  <Link
                    to="/trading-accounts"
                    className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                  >
                    {i18n.t('protocol.kernelV4Accounts')}
                  </Link>
                </div>
              </div>

              {data.tvl.available && data.tvl.totalTvlAssets != null ? (
                <Panel className="space-y-5 p-4 sm:p-6">
                  <div className="flex flex-wrap items-end justify-between gap-4 border-b border-brand-border/20 pb-5">
                    <div className="min-w-0">
                      <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                        {i18n.t('protocol.totalValueLockedAllContractsKernel')}
                      </p>
                      <p className="mt-1 break-words font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                        {i18n.fmt.formatAssets(data.tvl.totalTvlAssets)}
                      </p>
                    </div>

                    <div className="grid w-full grid-cols-1 gap-3 font-mono text-xs sm:w-auto sm:grid-cols-3">
                      <div className="border border-brand-border/20 bg-app-bg px-4 py-2.5">
                        <div className="text-xs text-content-tertiary">{i18n.t('protocol.protocolContracts')}</div>
                        <div className="mt-0.5 font-semibold tabular-nums text-content-primary">
                          {formatTvlAssetDisplay(i18n, data.tvl.protocolContractsTvlAssets)}
                        </div>
                        <div className="mt-0.5 text-2xs text-content-tertiary">
                          {i18n.t('protocol.fundedPinned', {
                            contractsWithBalance: i18n.fmt.number(data.tvl.contractsWithBalance ?? 0),
                            contractsTracked: i18n.fmt.number(data.tvl.contractsTracked ?? data.contracts.length),
                          })}
                        </div>
                      </div>
                      <div className="border border-brand-border/20 bg-app-bg px-4 py-2.5">
                        <div className="text-xs text-content-tertiary">
                          {i18n.t('protocol.kernelV4SmartWallets')}
                        </div>
                        <div className="mt-0.5 font-semibold tabular-nums text-chart-blue">
                          {formatTvlAssetDisplay(i18n, data.tvl.kernelTradingAccountsAssets)}
                        </div>
                        <div className="mt-0.5 text-2xs text-content-tertiary">
                          {data.tvl.kernelAccountsAvailable
                            ? i18n.t('protocol.fundedTracked', {
                                kernelAccountsFunded: i18n.fmt.number(data.tvl.kernelAccountsFunded ?? 0),
                                kernelAccountsTracked: i18n.fmt.number(data.tvl.kernelAccountsTracked ?? 0),
                              })
                            : i18n.t('protocol.accountLedgerUnavailable')}
                        </div>
                      </div>
                      <div className="border border-brand-border/20 bg-app-bg px-4 py-2.5">
                        <div className="text-xs text-content-tertiary">{i18n.t('protocol.combinedUserMargin')}</div>
                        <div className="mt-0.5 font-semibold tabular-nums text-brand-peach">
                          {formatTvlAssetDisplay(i18n, data.tvl.totalTraderMarginAssets)}
                        </div>
                        <div className="mt-0.5 text-2xs text-content-tertiary">
                          {i18n.t('protocol.clearinghouseKernelV4')}
                        </div>
                      </div>
                    </div>
                  </div>

                  {data.tvl.buckets && data.tvl.buckets.length > 0 ? (
                    <div className="space-y-4">
                      <div
                        className="flex h-3 w-full overflow-hidden bg-app-bg ring-1 ring-inset ring-brand-border/25"
                        role="img"
                        aria-label={i18n.t('protocol.protocolTvlDistributionAcrossLpPools')}
                      >
                        {data.tvl.buckets.map((bucket) => {
                          const sharePct =
                            bucket.shareBps != null ? Math.max(0, bucket.shareBps / 100) : 0
                          if (sharePct <= 0) return null
                          const color = TVL_BUCKET_COLORS[bucket.key] ?? 'var(--color-chart-amber)'
                          return (
                            <div
                              key={bucket.key}
                              style={{
                                width: `${sharePct.toFixed(2)}%`,
                                backgroundColor: color,
                              }}
                              title={`${registry.bucket(bucket)}: ${i18n.fmt.formatAssets(bucket.assets)} (${formatTvlShareBps(i18n, bucket.shareBps)})`}
                              className="h-full border-r border-surface-panel/70 last:border-r-0"
                            />
                          )
                        })}
                      </div>

                      <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
                        {data.tvl.buckets.map((bucket) => {
                          const color = TVL_BUCKET_COLORS[bucket.key] ?? 'var(--color-chart-amber)'
                          const isLp = bucket.key === 'lp_vaults'
                          return (
                            <div
                              key={bucket.key}
                              className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg p-4"
                            >
                              <div>
                                <div className="flex items-center justify-between gap-2">
                                  <div className="flex min-w-0 items-center gap-2">
                                    <span
                                      className="h-2.5 w-2.5 shrink-0"
                                      style={{ backgroundColor: color }}
                                      aria-hidden="true"
                                    />
                                    <span className="min-w-0 wrap-anywhere text-xs font-semibold text-content-primary">
                                      {registry.bucket(bucket)}
                                    </span>
                                  </div>
                                  <span className="shrink-0 font-mono text-xs font-semibold tabular-nums text-content-secondary">
                                    {formatTvlShareBps(i18n, bucket.shareBps)}
                                  </span>
                                </div>
                                <div className="mt-2 break-words font-mono text-base font-bold tabular-nums text-content-primary">
                                  {formatTvlAssetDisplay(i18n, bucket.assets)}
                                </div>
                                <p className="mt-1 text-xs leading-4 text-content-tertiary">
                                  {registry.detail(bucket)}
                                </p>
                              </div>

                              {isLp ? (
                                <div className="mt-2.5 space-y-0.5 border-t border-brand-border/15 pt-2 font-mono text-2xs tabular-nums text-content-tertiary">
                                  <div
                                    className="flex items-center justify-between gap-2"
                                    title={i18n.t('protocol.settledSeniorJuniorLpLiquidityHeld', {
                                      assetSymbol: i18n.assetSymbol,
                                    })}
                                  >
                                    <Link
                                      to="/protocol/contracts/housePool"
                                      className="action-target transition-colors hover:text-interactive hover:underline"
                                    >
                                      {i18n.t('protocol.housepoolSettled')}
                                    </Link>
                                    <span className="text-right text-content-secondary">
                                      {formatTvlAssetDisplay(i18n, data.tvl?.housePoolAssets)}
                                    </span>
                                  </div>
                                  <div
                                    className="flex items-center justify-between gap-2"
                                    title={i18n.t('protocol.pendingDepositsClaimableRedemptionsHeldDirectly', {
                                      assetSymbol: i18n.assetSymbol,
                                    })}
                                  >
                                    <Link
                                      to="/protocol/contracts/seniorVault"
                                      className="action-target transition-colors hover:text-interactive hover:underline"
                                    >
                                      {i18n.t('protocol.seniorVaultEscrow')}
                                    </Link>
                                    <span className="text-right text-content-secondary">
                                      {formatTvlAssetDisplay(i18n, data.tvl?.seniorVaultAssets)}
                                    </span>
                                  </div>
                                  <div
                                    className="flex items-center justify-between gap-2"
                                    title={i18n.t(
                                      'protocol.pendingDepositsClaimableRedemptionsHeldDirectlyInJunior',
                                      { assetSymbol: i18n.assetSymbol },
                                    )}
                                  >
                                    <Link
                                      to="/protocol/contracts/juniorVault"
                                      className="action-target transition-colors hover:text-interactive hover:underline"
                                    >
                                      {i18n.t('protocol.juniorVaultEscrow')}
                                    </Link>
                                    <span className="text-right text-content-secondary">
                                      {formatTvlAssetDisplay(i18n, data.tvl?.juniorVaultAssets)}
                                    </span>
                                  </div>
                                </div>
                              ) : (
                                <div className="mt-2.5 border-t border-brand-border/15 pt-2 font-mono text-2xs text-content-tertiary">
                                  {bucket.key === 'kernel_v4_accounts'
                                    ? i18n.t('protocol.fundedWallets', {
                                        addressCount: bucket.addressCount,
                                        kernelAccountsTracked: i18n.fmt.number(data.tvl?.kernelAccountsTracked ?? 0),
                                      })
                                    : i18n.t('protocol.fundedContracts', {
                                        addressCount: bucket.addressCount,
                                      })}
                                </div>
                              )}
                            </div>
                          )
                        })}
                      </div>
                    </div>
                  ) : null}

                  <div className="grid gap-4 border-t border-brand-border/20 pt-5 lg:grid-cols-2">
                    <div className="min-w-0 space-y-2.5">
                      <div className="flex items-baseline justify-between gap-2">
                        <h3 className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                          {i18n.t('protocol.fundedProtocolContracts')}
                        </h3>
                        <span className="font-mono text-xs text-content-tertiary">
                          {i18n.t('protocol.holdingUsdg', {
                            assetSymbol: i18n.assetSymbol,
                            count: i18n.fmt.number(data.tvl.contractHoldings?.length ?? 0),
                          })}
                        </span>
                      </div>
                      {data.tvl.contractHoldings && data.tvl.contractHoldings.length > 0 ? (
                        <ul className="divide-y divide-brand-border/15 border border-brand-border/20 bg-app-bg">
                          {data.tvl.contractHoldings.map((holding) => (
                            <li
                              key={holding.key}
                              className="flex flex-wrap items-center justify-between gap-2 px-4 py-2.5 text-xs"
                            >
                              <div className="min-w-0">
                                <div className="flex flex-wrap items-center gap-2">
                                  <Link
                                    to={`/protocol/contracts/${holding.key}`}
                                    className="font-semibold text-content-primary transition-colors hover:text-brand-peach hover:underline"
                                  >
                                    {holding.name}
                                  </Link>
                                  <span className="font-mono text-xs text-content-tertiary">
                                    {shortAddress(holding.address)}
                                  </span>
                                </div>
                              </div>
                              <div className="flex shrink-0 items-baseline gap-2.5 font-mono tabular-nums">
                                <span className="font-semibold text-content-primary">
                                  {i18n.fmt.formatAssets(holding.assets)}
                                </span>
                                <span className="w-14 text-right text-xs text-content-tertiary">
                                  {formatTvlShareBps(i18n, holding.shareBps)}
                                </span>
                              </div>
                            </li>
                          ))}
                        </ul>
                      ) : (
                        <div className="border border-brand-border/20 bg-app-bg px-4 py-4 text-xs text-content-tertiary">
                          {i18n.t('protocol.noPinnedProtocolContractsCurrentlyHold', {
                            assetSymbol: i18n.assetSymbol,
                          })}
                        </div>
                      )}
                    </div>

                    <div className="min-w-0 space-y-2.5">
                      <div className="flex items-baseline justify-between gap-2">
                        <h3 className="text-xs font-semibold uppercase tracking-kicker text-chart-blue">
                          {i18n.t('protocol.topFundedKernelV4TradingAccounts')}
                        </h3>
                        <span className="font-mono text-xs text-content-tertiary">
                          {i18n.t('protocol.fundedTracked', {
                            kernelAccountsFunded: i18n.fmt.number(data.tvl.kernelAccountsFunded ?? 0),
                            kernelAccountsTracked: i18n.fmt.number(data.tvl.kernelAccountsTracked ?? 0),
                          })}
                        </span>
                      </div>
                      {data.tvl.topKernelAccounts && data.tvl.topKernelAccounts.length > 0 ? (
                        <ul className="divide-y divide-brand-border/15 border border-brand-border/20 bg-app-bg">
                          {data.tvl.topKernelAccounts.map((acct) => (
                            <li
                              key={acct.address}
                              className="flex flex-wrap items-center justify-between gap-2 px-4 py-2.5 text-xs"
                            >
                              <div className="flex min-w-0 items-center gap-2">
                                <AddressAvatar address={acct.address} size="compact" />
                                <Link
                                  to={`/trading-accounts/${acct.address}`}
                                  className="font-mono font-semibold text-brand-peach hover:underline"
                                >
                                  {shortAddress(acct.address)}
                                </Link>
                                <Link
                                  to={`/wallets/${acct.address}`}
                                  className="font-mono text-xs text-content-tertiary hover:text-content-primary hover:underline"
                                >
                                  {i18n.t('protocol.wallet')}
                                </Link>
                              </div>
                              <div className="flex shrink-0 items-baseline gap-2.5 font-mono tabular-nums">
                                <span className="font-semibold text-content-primary">
                                  {i18n.fmt.formatAssets(acct.assets)}
                                </span>
                                <span className="w-14 text-right text-xs text-content-tertiary">
                                  {formatTvlShareBps(i18n, acct.shareBps)}
                                </span>
                              </div>
                            </li>
                          ))}
                        </ul>
                      ) : (
                        <div className="border border-brand-border/20 bg-app-bg px-4 py-4 text-xs text-content-tertiary">
                          {data.tvl.kernelAccountsAvailable
                            ? i18n.t('protocol.allTrackedKernelV4TradingAccounts', {
                                assetSymbol: i18n.assetSymbol,
                              })
                            : i18n.t('protocol.kernelV4TradingAccountLedgerIs')}
                        </div>
                      )}
                    </div>
                  </div>
                </Panel>
              ) : (
                <Panel className="p-5">
                  <EmptyState
                    title={i18n.t('protocol.protocolTvlReadsUnavailable')}
                    message={i18n.t('protocol.liveOnChainUsdgBalanceReads', { assetSymbol: i18n.assetSymbol })}
                  />
                </Panel>
              )}
            </section>
          ) : null}

          <section aria-labelledby="safety-controls-title" className="space-y-3">
            <div className="flex flex-wrap items-baseline justify-between gap-3">
              <div>
                <h2 id="safety-controls-title" className="text-xl font-semibold">
                  {i18n.t('protocol.safetyEmergencyPauseControls')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('protocol.directOnChainReadsFromPerpspubliclens', {
                    verifiedAtBlock: i18n.fmt.number(BigInt(data.verifiedAtBlock)),
                  })}
                </p>
              </div>
              {pauseCoordinator ? (
                <div className="inline-flex flex-wrap items-center gap-1.5 font-mono text-xs text-content-secondary">
                  <Link
                    to="/protocol/contracts/emergencyPauseCoordinator"
                    className="transition-colors hover:text-brand-peach hover:underline"
                  >
                    {'EmergencyPauseCoordinator'}
                  </Link>
                  <CopyableValue
                    value={pauseCoordinator.address}
                    display={shortAddress(pauseCoordinator.address)}
                  />
                  {showPauseCoordinatorArbiscan ? (
                    <ArbiscanButton
                      kind="address"
                      value={pauseCoordinator.address}
                      chainId={chain.chainId}
                    />
                  ) : null}
                </div>
              ) : null}
            </div>

            <Panel className="p-4 sm:p-5">
              <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
                <SafetyControlTile
                  label={i18n.t('protocol.perpetualsTrading')}
                  source={'PerpsPublicLens.getProtocolStatus()'}
                  sourceTo="/protocol/contracts/perpsPublicLens?tab=read"
                  tone={
                    data.safety.tradingActive === true
                      ? 'live'
                      : data.safety.tradingActive === false
                        ? 'blocked'
                        : 'unknown'
                  }
                  statusLabel={
                    data.safety.tradingActive === true
                      ? i18n.t('analytics.active')
                      : data.safety.tradingActive === false
                        ? i18n.t('analytics.paused')
                        : i18n.t('analytics.unit.unavailable')
                  }
                  detail={
                    data.safety.tradingActive === true
                      ? i18n.t('protocol.orderCommitsFillsAndPositionModifications')
                      : data.safety.tradingActive === false
                        ? i18n.t('protocol.newOrderExecutionIsCurrentlyHalted')
                        : i18n.t('protocol.liveTradingFlagCouldNotBe')
                  }
                />

                <SafetyControlTile
                  label={i18n.t('protocol.lpWithdrawals')}
                  source={'PerpsPublicLens.getProtocolStatus()'}
                  sourceTo="/protocol/contracts/perpsPublicLens?tab=read"
                  tone={
                    data.safety.withdrawalLive === true
                      ? 'live'
                      : data.safety.withdrawalLive === false
                        ? 'blocked'
                        : 'unknown'
                  }
                  statusLabel={
                    data.safety.withdrawalLive === true
                      ? i18n.t('analytics.live')
                      : data.safety.withdrawalLive === false
                        ? i18n.t('protocol.halted')
                        : i18n.t('analytics.unit.unavailable')
                  }
                  detail={
                    data.safety.withdrawalLive === true
                      ? i18n.t('protocol.seniorAndJuniorVaultRedemptionsAnd')
                      : data.safety.withdrawalLive === false
                        ? i18n.t('protocol.lpWithdrawalClaimsAreCurrentlyRestricted')
                        : i18n.t('protocol.liveWithdrawalFlagCouldNotBe')
                  }
                />

                <SafetyControlTile
                  label={i18n.t('protocol.lpEpochSettlement')}
                  source={'PerpsPublicLens.getProtocolStatus()'}
                  sourceTo="/protocol/contracts/perpsPublicLens?tab=read"
                  tone={
                    data.safety.lpEpochSettlementPaused === false
                      ? 'live'
                      : data.safety.lpEpochSettlementPaused === true
                        ? 'blocked'
                        : 'unknown'
                  }
                  statusLabel={
                    data.safety.lpEpochSettlementPaused === false
                      ? i18n.t('analytics.active')
                      : data.safety.lpEpochSettlementPaused === true
                        ? i18n.t('analytics.paused')
                        : i18n.t('analytics.unit.unavailable')
                  }
                  detail={
                    data.safety.lpEpochSettlementPaused === false
                      ? i18n.t('protocol.hourlyPermissionlessEpochSettlementIsRunning')
                      : data.safety.lpEpochSettlementPaused === true
                        ? i18n.t('protocol.lpEpochSettlementIsExplicitlyPaused')
                        : i18n.t('protocol.lpSettlementPauseStatusUnavailable')
                  }
                />

                <SafetyControlTile
                  label={i18n.t('protocol.pythPlxyOracleFeed')}
                  source={'PerpsPublicLens.getProtocolStatus()'}
                  sourceTo="/protocol/contracts/perpsPublicLens?tab=read"
                  tone={
                    data.safety.oracleFrozen === false
                      ? 'live'
                      : data.safety.oracleFrozen === true
                        ? 'blocked'
                        : 'unknown'
                  }
                  statusLabel={
                    data.safety.oracleFrozen === false
                      ? i18n.t('analytics.live')
                      : data.safety.oracleFrozen === true
                        ? i18n.t('analytics.frozen')
                        : i18n.t('analytics.unit.unavailable')
                  }
                  detail={
                    data.safety.lastMarkPrice ? (
                      <>
                        {i18n.t('protocol.lastOnChainMark')}
                        <OraclePriceLink
                          updateId={data.safety.lastMarkOracleUpdateId}
                          allowLatestFallback
                          className="font-mono font-semibold"
                        >
                          {i18n.fmt.formatPrice(data.safety.lastMarkPrice)}
                        </OraclePriceLink>
                        {data.safety.lastMarkTime ? ` · ${i18n.fmt.formatUtc(data.safety.lastMarkTime)}` : ''}
                      </>
                    ) : (
                      i18n.t('protocol.oracleMarkTelemetryUnavailableFromRpc')
                    )
                  }
                />

                <SafetyControlTile
                  label={i18n.t('protocol.housepoolCircuitBreaker')}
                  source={'HousePool.paused()'}
                  sourceTo="/protocol/contracts/housePool?tab=read"
                  tone={
                    data.safety.housePoolPaused === false
                      ? 'live'
                      : data.safety.housePoolPaused === true
                        ? 'blocked'
                        : 'unknown'
                  }
                  statusLabel={
                    data.safety.housePoolPaused === false
                      ? i18n.t('protocol.operational')
                      : data.safety.housePoolPaused === true
                        ? i18n.t('analytics.paused')
                        : i18n.t('analytics.unit.unavailable')
                  }
                  detail={
                    data.safety.housePoolPaused === false
                      ? i18n.t('protocol.counterpartyVaultAccountingIsUnpaused')
                      : data.safety.housePoolPaused === true
                        ? i18n.t('protocol.housepoolIsPausedVaultStateTransitions')
                        : i18n.t('protocol.housepoolPauseFlagUnavailableFromRpc')
                  }
                />

                <SafetyControlTile
                  label={i18n.t('protocol.engineModeFxWindow')}
                  source={i18n.t('protocol.cfdengineDegradedmodeFadwindow')}
                  sourceTo="/protocol/contracts/cfdEngine?tab=read"
                  tone={
                    data.safety.degradedMode === true
                      ? 'blocked'
                      : data.safety.fadWindow === true
                        ? 'degraded'
                        : data.safety.degradedMode === false
                          ? 'live'
                          : 'unknown'
                  }
                  statusLabel={
                    data.safety.degradedMode === true
                      ? i18n.t('analytics.degraded')
                      : data.safety.fadWindow === true
                        ? i18n.t('protocol.fadWindow')
                        : data.safety.degradedMode === false
                          ? i18n.t('protocol.normal')
                          : i18n.t('analytics.unit.unavailable')
                  }
                  detail={
                    data.safety.degradedMode === true
                      ? i18n.t('protocol.engineDegradedModeIsActiveRisk')
                      : data.safety.fadWindow === true
                        ? i18n.t('protocol.weekendFxClosureActiveElevatedFad')
                        : data.safety.degradedMode === false
                          ? i18n.t('protocol.standardFxTradingWindowEngineOperating')
                          : i18n.t('protocol.engineModeCouldNotBeRead')
                  }
                />
              </div>
            </Panel>

            {solvency ? (
              <Panel className="p-4 sm:p-5">
                <div className="flex flex-wrap items-center justify-between gap-3">
                  <div className="space-y-1">
                    <div className="flex flex-wrap items-center gap-2">
                      <h3 className="text-sm font-semibold text-content-primary">
                        {i18n.t('protocol.solvencyCustodyHealth')}
                      </h3>
                      <StatusPill
                        tone={
                          solvency.solvency.degradedMode === true ||
                          Number(solvency.solvency.terminalDeficitAssets ?? '0') > 0 ||
                          solvency.custodyAudit?.custodyBalanced === false
                            ? 'blocked'
                            : solvency.solvency.seniorImpaired === true ||
                                solvency.policy.pendingPoolConfigTimelockActive
                              ? 'degraded'
                              : 'live'
                        }
                        label={
                          solvency.custodyAudit?.custodyBalanced === false
                            ? i18n.t('protocol.custodyDeficit')
                            : solvency.solvency.degradedMode === true
                              ? i18n.t('analytics.degradedMode')
                              : i18n.t('protocol.custodySolvencyVerified')
                        }
                      />
                      {solvency.policy.pendingPoolConfigTimelockActive ? (
                        <StatusPill
                          tone="degraded"
                          label={i18n.t('protocol.period72hConfigTimelock', {
                            secondsUntilPoolConfigActivation: i18n.fmt.formatDurationCompact(
                              solvency.policy.secondsUntilPoolConfigActivation,
                            ),
                          })}
                        />
                      ) : null}
                    </div>
                    <p className="text-xs text-content-tertiary">
                      {i18n.t('protocol.liveHousepoolSolvencyCoverageFreeWithdrawal')}
                    </p>
                  </div>
                  <Link
                    to="/liquidity#solvency"
                    className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                  >
                    {i18n.t('protocol.fullSolvencyWaterfallAudit')}
                  </Link>
                </div>

                <dl className="mt-4 grid gap-4 border-t border-brand-border/15 pt-4 sm:grid-cols-2 lg:grid-cols-4 lg:gap-0 lg:divide-x lg:divide-brand-border/15">
                  <div className="lg:pr-4">
                    <dt className="font-mono text-xs text-content-tertiary">
                      {i18n.t('analytics.solvencyCoverage')}
                    </dt>
                    <dd className="mt-1 font-mono text-sm font-semibold tabular-nums text-positive">
                      {solvency.solvency.maxDirectionalLiabilityAssets === '0'
                        ? i18n.t('protocol.noOpenLiab')
                        : solvency.solvency.solvencyCoverageBps != null
                          ? `${i18n.fmt.decimal(solvency.solvency.solvencyCoverageBps / 10_000, 2)}× (${i18n.fmt.formatPoolBpsPercent(solvency.solvency.solvencyCoverageBps, 0)})`
                          : '—'}
                    </dd>
                  </div>
                  <div className="lg:px-4">
                    <dt className="font-mono text-xs text-content-tertiary">
                      {i18n.t('protocol.freeSettlementCash')}
                    </dt>
                    <dd className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                      {i18n.fmt.formatCompactAssets(solvency.solvency.freeSettlementAssets)}{' '}
                      <span className="text-xs font-normal text-content-tertiary">
                        ({i18n.fmt.formatPoolBpsPercent(solvency.solvency.freeLiquidityShareBps, 1)})
                      </span>
                    </dd>
                  </div>
                  <div className="lg:px-4">
                    <dt className="font-mono text-xs text-content-tertiary">
                      {i18n.t('protocol.terminalDeficitSenior')}
                    </dt>
                    <dd className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                      {i18n.fmt.formatCompactAssets(solvency.solvency.terminalDeficitAssets)} ·{' '}
                      <span className={solvency.solvency.seniorImpaired ? 'text-brand-orange' : 'text-positive'}>
                        {solvency.solvency.seniorImpaired
                          ? i18n.t('protocol.impaired')
                          : i18n.t('protocol.unimpaired')}
                      </span>
                    </dd>
                  </div>
                  <div className="lg:pl-4">
                    <dt className="font-mono text-xs text-content-tertiary">
                      {i18n.t('analytics.poolConfigTimelock')}
                    </dt>
                    <dd className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                      {solvency.policy.pendingPoolConfigTimelockActive
                        ? i18n.t('protocol.activatesIn', {
                            secondsUntilPoolConfigActivation: i18n.fmt.formatDurationCompact(
                              solvency.policy.secondsUntilPoolConfigActivation,
                            ),
                          })
                        : i18n.t('analytics.noPendingChange')}
                    </dd>
                  </div>
                </dl>
              </Panel>
            ) : null}
          </section>

          <section aria-labelledby="parameters-title" className="space-y-3">
            <div className="flex flex-wrap items-end justify-between gap-3">
              <div>
                <h2 id="parameters-title" className="text-xl font-semibold">
                  {i18n.t('protocol.liveEconomicRiskParameters')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('protocol.everyParameterReadDirectlyFromOn', {
                    releaseVersion: data.network.releaseVersion,
                  })}
                </p>
              </div>
              {data.verification.driftedParameters > 0 ? (
                <button
                  type="button"
                  onClick={() => { setDriftOnly((prev) => !prev) }}
                  className={`min-h-touch lg:min-h-control border px-3 py-1.5 text-xs font-semibold transition-colors ${
                    driftOnly
                      ? 'border-brand-yellow bg-brand-yellow/15 text-brand-yellow'
                      : 'border-brand-border/35 text-content-secondary hover:border-brand-yellow/60 hover:text-brand-yellow'
                  }`}
                >
                  {driftOnly
                    ? i18n.t('protocol.showingDriftedOnly', {
                        driftedParameters: i18n.fmt.number(data.verification.driftedParameters),
                      })
                    : i18n.t('protocol.filterDrifted', {
                        driftedParameters: i18n.fmt.number(data.verification.driftedParameters),
                      })}
                </button>
              ) : null}
            </div>

            <SlidingGroup
              className="flex flex-wrap gap-1.5"
              role="tablist"
              aria-label={i18n.t('protocol.parameterCategories')}
            >
              {getParamTabs(i18n).map((tab) => {
                const count =
                  tab.id === 'all'
                    ? data.parameters.length
                    : data.parameters.filter((p) => p.category === tab.id).length
                const active = paramFilter === tab.id
                return (
                  <button
                    key={tab.id}
                    type="button"
                    role="tab"
                    aria-selected={active}
                    onClick={() => { setParamFilter(tab.id) }}
                    className={`min-h-touch lg:min-h-control border px-3 py-1.5 text-xs font-semibold transition-colors ${
                      active
                        ? 'border-transparent text-brand-peach'
                        : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                    }`}
                  >
                    {tab.label}{' '}
                    <span className="ml-1 font-mono">{i18n.fmt.number(count)}</span>
                  </button>
                )
              })}
            </SlidingGroup>

            <Panel>
              {filteredParams.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-2xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('protocol.liveOnChainEconomicParametersCompared')}
                    </caption>
                    <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('protocol.parameterTraderLpImpact')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('protocol.liveValueRange')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('analytics.status')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {filteredParams.map((param) => (
                        <ParameterRow key={param.key} param={param} />
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('protocol.noMatchingParameters')}
                  message={i18n.t('protocol.noParametersMatchTheCurrentCategory')}
                />
              )}
            </Panel>
          </section>

          <section id="contracts" aria-labelledby="contracts-title" className="space-y-3 scroll-mt-24">
            <div className="flex flex-wrap items-end justify-between gap-3">
              <div>
                <h2 id="contracts-title" className="text-xl font-semibold">
                  {i18n.t('protocol.verifiedContractRegistry')}
                </h2>
                <p className="mt-1 flex flex-wrap items-center gap-x-2 gap-y-1 text-xs text-content-tertiary">
                  <span>
                    {i18n.rich('protocol.allPinnedContractsHashedOnChain', {
                      count: data.contracts.length,
                      code: <code className="font-mono">{'eth_getCode'}</code>,
                    })}
                    <code className="font-mono">{'keccak256'}</code>
                  </span>
                  <span aria-hidden="true">·</span>
                  <a
                    href={protocolTreeGitHubUrl(data.release.sourceCommit)}
                    target="_blank"
                    rel="noreferrer"
                    className="inline-flex items-center gap-1 font-mono text-brand-peach hover:underline"
                    title={i18n.t('protocol.browseVerifiedSoliditySourceIn', {
                      protocolCoreGithubRepo: PROTOCOL_CORE_GITHUB_REPO,
                    })}
                  >
                    <GitHubIcon />
                    <span>
                      {PROTOCOL_CORE_GITHUB_REPO}
                      {sourceCommitShort ? `@${sourceCommitShort}` : ''} ↗
                    </span>
                  </a>
                </p>
              </div>
              <p className="font-mono text-xs text-content-tertiary">
                {i18n.t('analytics.showingOf', {
                  count: filteredContracts.length,
                  count2: data.contracts.length,
                })}
              </p>
            </div>

            <div className="flex flex-col gap-3 sm:flex-row sm:items-center sm:justify-between">
              <SlidingGroup
                className="flex flex-wrap gap-1.5"
                role="tablist"
                aria-label={i18n.t('protocol.contractCategories')}
              >
                {getContractTabs(i18n).map((tab) => {
                  const count =
                    tab.id === 'all'
                      ? data.contracts.length
                      : data.contracts.filter((c) => c.category === tab.id).length
                  const active = contractFilter === tab.id
                  return (
                    <button
                      key={tab.id}
                      type="button"
                      role="tab"
                      aria-selected={active}
                      onClick={() => { setContractFilter(tab.id) }}
                      className={`min-h-touch lg:min-h-control border px-3 py-1.5 text-xs font-semibold transition-colors ${
                        active
                          ? 'border-transparent text-brand-peach'
                          : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                      }`}
                    >
                      {tab.label}{' '}
                      <span className="ml-1 font-mono">{i18n.fmt.number(count)}</span>
                    </button>
                  )
                })}
              </SlidingGroup>

              <div className="w-full sm:w-72">
                <label htmlFor="protocol-contract-search" className="sr-only">
                  {i18n.t('protocol.filterContractsByNameRoleOr')}
                </label>
                <input
                  id="protocol-contract-search"
                  type="search"
                  value={contractSearch}
                  onChange={(e) => {
                    setContractSearch(e.target.value)
                  }}
                  placeholder={i18n.t('protocol.filterNameRoleOr0x')}
                  className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-surface-panel px-3 py-1.5 text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                />
              </div>
            </div>

            <Panel>
              {filteredContracts.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-3xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('protocol.verifiedOnChainProtocolContractsAnd')}</caption>
                    <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('protocol.contractRole')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('protocol.address')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('protocol.usdgBalance', { assetSymbol: i18n.assetSymbol })}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('protocol.pinnedCodeHash')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('protocol.bytecode')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {filteredContracts.map((contract) => {
                        const key = arbiscanLinkKey('address', contract.address, chain.chainId)
                        const showArbiscan = !seenRegistryRows.has(key)
                        if (showArbiscan) seenRegistryRows.add(key)
                        return (
                          <ContractRow
                            key={contract.key}
                            contract={contract}
                            chainId={chain.chainId}
                            sourceCommit={data.release.sourceCommit}
                            settlementTokenIsMock={data.settlementToken.isMock}
                            showArbiscan={showArbiscan}
                          />
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('protocol.noContractsMatchFilter')}
                  message={i18n.t('protocol.tryClearingTheSearchQueryOr')}
                />
              )}
            </Panel>
          </section>

          <section aria-labelledby="provenance-title" className="space-y-3">
            <h2 id="provenance-title" className="text-xl font-semibold">
              {i18n.t('protocol.releaseHistoryCryptographicProvenance')}
            </h2>
            <div className="grid items-start gap-4 lg:grid-cols-2">
              <Panel className="p-5 sm:p-6">
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('protocol.coreUpgradeTimeline')}
                </p>
                <ol className="mt-4 space-y-4">
                  {[...data.releaseHistory].reverse().map((rel) => {
                    const isActive = rel.status === 'active'
                    return (
                      <li
                        key={rel.version}
                        className={`border-l-2 pl-4 ${
                          isActive ? 'border-positive' : 'border-brand-border/35'
                        }`}
                      >
                        <div className="flex flex-wrap items-center gap-2">
                          <span className="font-mono text-sm font-semibold text-content-primary">
                            {i18n.t('protocol.core', { version: rel.version })}
                          </span>
                          <StatusPill
                            tone={isActive ? 'live' : 'unknown'}
                            label={isActive ? i18n.t('analytics.active') : i18n.t('protocol.superseded')}
                          />
                          <span className="font-mono text-xs text-content-tertiary">
                            {i18n.fmt.calendarDay(rel.date)}
                            {rel.deploymentBlock
                              ? i18n.t('protocol.block', {
                                  deploymentBlock: i18n.fmt.number(BigInt(rel.deploymentBlock)),
                                })
                              : ''}
                          </span>
                        </div>
                        <p lang="en" dir="ltr" className="mt-1.5 text-xs leading-5 text-content-secondary">
                          {rel.summary}
                        </p>
                      </li>
                    )
                  })}
                </ol>
              </Panel>

              <Panel className="p-5 sm:p-6">
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('protocol.activeReleaseProvenance')}
                </p>
                <dl className="mt-4 divide-y divide-brand-border/15 text-xs">
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.releasePhase')}</dt>
                    <dd className="font-mono font-semibold text-content-primary">
                      {data.release.version ?? '—'} · {data.release.phase ? i18n.code(data.release.phase) : '—'}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.schemaOrderInterface')}</dt>
                    <dd className="font-mono text-content-primary">
                      {i18n.t('protocol.schemaVOrderV', {
                        schemaVersion: data.release.schemaVersion ?? '—',
                        orderInterfaceVersion: data.release.orderInterfaceVersion ?? '—',
                      })}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.deploymentBlock')}</dt>
                    <dd className="font-mono text-content-primary">
                      {data.release.deploymentBlock ? i18n.fmt.number(BigInt(data.release.deploymentBlock)) : '—'}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.sourceCommit')}</dt>
                    <dd>
                      {data.release.sourceCommit ? (
                        <div className="flex flex-wrap items-center gap-2">
                          <CopyableValue
                            value={data.release.sourceCommit}
                            display={shortHash(data.release.sourceCommit, i18n)}
                          />
                          {sourceCommitUrl ? (
                            <a
                              href={sourceCommitUrl}
                              target="_blank"
                              rel="noreferrer"
                              className="inline-flex items-center gap-1 whitespace-nowrap font-semibold text-brand-peach hover:underline"
                              title={i18n.t('protocol.inspectCommitOnGithub', {
                                sourceCommit: data.release.sourceCommit,
                              })}
                            >
                              <GitHubIcon />
                              <span>{i18n.t('protocol.github')}</span>
                            </a>
                          ) : null}
                        </div>
                      ) : (
                        <span className="font-mono text-content-tertiary">
                          {i18n.t('analytics.unit.unavailable')}
                        </span>
                      )}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.compilerForge')}</dt>
                    <dd className="font-mono text-content-primary">{data.release.forgeVersion ?? '—'}</dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.manifestSha256')}</dt>
                    <dd>
                      {data.release.manifestSha256 ? (
                        <CopyableValue
                          value={data.release.manifestSha256}
                          display={shortHash(data.release.manifestSha256, i18n)}
                        />
                      ) : (
                        <span className="font-mono text-content-tertiary">
                          {i18n.t('analytics.unit.unavailable')}
                        </span>
                      )}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.bundleSha256')}</dt>
                    <dd>
                      {data.release.bundleSha256 ? (
                        <CopyableValue
                          value={data.release.bundleSha256}
                          display={shortHash(data.release.bundleSha256, i18n)}
                        />
                      ) : (
                        <span className="font-mono text-content-tertiary">
                          {i18n.t('analytics.unit.unavailable')}
                        </span>
                      )}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('protocol.pythContract')}</dt>
                    <dd>
                      {data.release.pythAddress ? (
                        <div className="inline-flex items-center gap-1.5">
                          <CopyableValue
                            value={data.release.pythAddress}
                            display={shortAddress(data.release.pythAddress)}
                          />
                          {showPythArbiscan ? (
                            <ArbiscanButton
                              kind="address"
                              value={data.release.pythAddress}
                              chainId={chain.chainId}
                            />
                          ) : null}
                        </div>
                      ) : (
                        <span className="font-mono text-content-tertiary">
                          {i18n.t('analytics.unit.unavailable')}
                        </span>
                      )}
                    </dd>
                  </div>
                </dl>
              </Panel>
            </div>
          </section>

          <OnchainEventTrace
            title={i18n.t('protocol.liveOnChainProtocolEvents')}
            subtitle={i18n.t('protocol.canonicalContractLogsAcrossOrderrouterCfdengine')}
            events={protocolEventsQuery.data?.events ?? []}
            isLoading={protocolEventsQuery.isLoading}
            isError={protocolEventsQuery.isError}
            awaitingDeploy={
              protocolEventsQuery.error instanceof InsightsApiError && protocolEventsQuery.error.status === 404
            }
            errorMessage={i18n.error(protocolEventsQuery.error)}
            onRetry={() => void protocolEventsQuery.refetch()}
            filters={getProtocolEventTabs(i18n)}
            activeFilter={eventFilter}
            onFilterChange={setEventFilter}
            pageSize={eventPagination.pageSize}
            page={eventPagination.page}
            hasMore={Boolean(protocolEventsQuery.data?.hasMore && protocolEventsQuery.data.nextCursor)}
            isFetchingPage={protocolEventsQuery.isFetching && !protocolEventsQuery.isLoading}
            onPrevPage={eventPagination.goPrev}
            onNextPage={() => {
              eventPagination.goNext(protocolEventsQuery.data?.nextCursor)
            }}
            onFirstPage={eventPagination.goFirst}
            fromPath="/protocol"
            caption={i18n.t('protocol.liveOnChainProtocolContractEvents')}
          />
        </>
      )}
    </AnalyticsPage>
  )
}
