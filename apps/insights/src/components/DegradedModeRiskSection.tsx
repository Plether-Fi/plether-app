import { type Messages, useMessages } from '../i18n/liquidity'
import { useMemo, useState } from 'react'
import { InsightsApiError } from '../api/client'
import {
  type DegradedPoolStatus,
  type DegradedPositionRiskRecord,
  type LiquidityDegradedRiskResponse,
} from '../api/liquidity'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { ContractLink } from './ContractLink'
import { StatusPill, type StatusTone } from './StatusPill'
import { TraderIdentity } from './TraderIdentity'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

type MonitorTab = 'triggers' | 'anchors'
type TriggerSubFilter = 'risky' | 'triggers_now' | 'near'
type DegradedSubFilter = 'all' | 'restores' | 'worsens'
type SideFilter = 'all' | 'long' | 'short'

const POSITIONS_PAGE_SIZE = 10

export interface DegradedModeRiskSectionProps {
  data: LiquidityDegradedRiskResponse | undefined
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

function parseNum(raw: string | null | undefined): number {
  if (!raw || !/^-?\d+$/.test(raw)) return 0
  const n = Number(raw)
  return Number.isFinite(n) ? n : 0
}

function formatCellAssets(i18n: Messages, raw: string | null | undefined): string {
  return i18n.fmt.formatCompactAssets(raw, '')
}

function formatCellSignedAssets(i18n: Messages, raw: string | null | undefined): string {
  return i18n.fmt.formatSignedCompactAssets(raw, '')
}

function formatBps(i18n: Messages, bps: number | null | undefined, digits = 2): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return i18n.fmt.percent(bps / 100, digits)
}

function formatSignedBps(i18n: Messages, bps: number | null | undefined, digits = 2): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const pct = bps / 100
  const sign = pct > 0 ? '+' : ''
  return `${sign}${i18n.fmt.percent(pct, digits)}`
}

function formatSizeCompact(i18n: Messages, raw18: string | null | undefined): string {
  if (!raw18 || !/^\d+$/.test(raw18)) return '—'
  const val = Number(raw18) / 1e18
  if (!Number.isFinite(val)) return '—'
  if (val === 0) return '0'
  if (val >= 1_000_000) return i18n.t('liquidity.valM', { val: i18n.fmt.decimal(val / 1_000_000, 2) })
  if (val >= 1_000) return i18n.t('liquidity.valK', { val: i18n.fmt.decimal(val / 1_000, 1) })
  return i18n.fmt.decimal(val, 2)
}

function poolStatusMeta(i18n: Messages, status: DegradedPoolStatus): { tone: StatusTone; label: string } {
  switch (status) {
    case 'degraded':
      return { tone: 'blocked', label: i18n.t('liquidity.degraded') }
    case 'buffer_constrained':
      return { tone: 'degraded', label: i18n.t('liquidity.bufferConstrained') }
    case 'healthy':
      return { tone: 'live', label: i18n.t('liquidity.healthy') }
  }
}

function actionLabel(i18n: Messages, actionType: DegradedPositionRiskRecord['actionType']): string {
  switch (actionType) {
    case 'close_or_liquidation':
      return i18n.t('liquidity.closeLiq')
    case 'liquidation':
      return i18n.t('analytics.liquidation')
    case 'close':
      return i18n.t('analytics.activity.close')
  }
}

function stressDirectionLabel(i18n: Messages, side: 'long' | 'short', magPct: 1 | 2): string {
  // LONG profits on -Δ% raw basket (+Δ% PLXY); SHORT profits on +Δ% raw basket (-Δ% PLXY)
  return side === 'long'
    ? i18n.t('liquidity.basket', { magPct: i18n.fmt.number(magPct) })
    : i18n.t('liquidity.magpctBasket', { magPct: i18n.fmt.number(magPct) })
}

function triggerRiskBadge(
  i18n: Messages,
  pos: DegradedPositionRiskRecord,
  isPoolDegraded: boolean,
): { tone: StatusTone; label: string; detail?: string } {
  if (!pos.closePreviewValid && !pos.liquidationTriggersDegradedMode) {
    return {
      tone: 'unknown',
      label:
        pos.closePreviewInvalidReason != null
          ? i18n.t('liquidity.preview', {
              closePreviewInvalidReason: String(pos.closePreviewInvalidReason),
            })
          : i18n.t('liquidity.previewNA'),
    }
  }

  if (isPoolDegraded) {
    if (pos.resolvesDegradedMode) {
      return { tone: 'live', label: i18n.t('liquidity.restoresEL') }
    }
    const delta = parseNum(pos.headroomDeltaAssets)
    if (delta < 0) {
      return { tone: 'blocked', label: i18n.t('liquidity.worsensDeficit') }
    }
    if (delta > 0) {
      return { tone: 'ready', label: i18n.t('liquidity.reducesDeficit') }
    }
    return { tone: 'unknown', label: i18n.t('liquidity.neutral') }
  }

  if (pos.closeTriggersDegradedMode || pos.liquidationTriggersDegradedMode) {
    return { tone: 'blocked', label: i18n.t('liquidity.triggersNow') }
  }

  if (pos.triggersAtStress1Pct) {
    const check = pos.stressChecks.find(
      (s) => Math.abs(s.basketDeltaBps) === 100 && s.triggersDegradedMode,
    )
    return {
      tone: 'degraded',
      label: i18n.t('liquidity.triggersAt', { stressDirectionLabel: stressDirectionLabel(i18n, pos.side, 1) }),
      detail: check ? `PLXY ${i18n.fmt.formatPrice(check.stressPrice)}` : undefined,
    }
  }

  if (pos.triggersAtStress2Pct) {
    const check = pos.stressChecks.find(
      (s) => Math.abs(s.basketDeltaBps) === 200 && s.triggersDegradedMode,
    )
    return {
      tone: 'degraded',
      label: i18n.t('liquidity.triggersAt', { stressDirectionLabel: stressDirectionLabel(i18n, pos.side, 2) }),
      detail: check ? `PLXY ${i18n.fmt.formatPrice(check.stressPrice)}` : undefined,
    }
  }

  if (pos.severity === 'high') {
    return { tone: 'degraded', label: i18n.t('liquidity.nearTrigger50') }
  }

  if (pos.severity === 'medium') {
    return { tone: 'degraded', label: i18n.t('liquidity.cluster') }
  }

  return { tone: 'live', label: i18n.t('analytics.risk.safe') }
}

function isDangerousTriggerPosition(pos: DegradedPositionRiskRecord): boolean {
  return (
    pos.closeTriggersDegradedMode ||
    pos.liquidationTriggersDegradedMode ||
    pos.severity === 'critical' ||
    pos.severity === 'high'
  )
}

function matchesTriggerFilter(pos: DegradedPositionRiskRecord, filter: TriggerSubFilter): boolean {
  const isTrig = pos.closeTriggersDegradedMode || pos.liquidationTriggersDegradedMode
  switch (filter) {
    case 'risky':
      return isDangerousTriggerPosition(pos)
    case 'triggers_now':
      return isTrig
    case 'near':
      return !isTrig && pos.severity === 'high'
  }
}

function matchesDegradedFilter(pos: DegradedPositionRiskRecord, filter: DegradedSubFilter): boolean {
  switch (filter) {
    case 'restores':
      return pos.resolvesDegradedMode
    case 'worsens':
      return parseNum(pos.headroomDeltaAssets) < 0
    case 'all':
      return true
  }
}

function SideBadge({ side }: { side: 'long' | 'short' }) {
  const i18n = useMessages()
  return (
    <span
      className={`inline-block border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
        side === 'long'
          ? 'border-chart-blue/45 bg-app-bg text-chart-blue'
          : 'border-chart-violet/50 bg-app-bg text-chart-violet'
      }`}
    >
      {i18n.code(side)}
    </span>
  )
}

function TablePaginationFooter({
  label,
  page,
  totalItems,
  pageSize,
  onPageChange,
}: {
  label: string
  page: number
  totalItems: number
  pageSize: number
  onPageChange: (nextPage: number) => void
}) {
  const i18n = useMessages()
  const totalPages = Math.max(1, Math.ceil(totalItems / pageSize))
  if (totalPages <= 1) return null

  const currentPage = Math.min(Math.max(1, page), totalPages)
  const rangeStart = (currentPage - 1) * pageSize + 1
  const rangeEnd = Math.min(totalItems, currentPage * pageSize)

  return (
    <nav
      aria-label={i18n.t('liquidity.pagination', { label })}
      className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 bg-app-bg/30 px-4 py-2.5 font-mono text-xs sm:px-5"
    >
      <span className="tabular-nums text-content-tertiary">
        {i18n.rich('liquidity.showingOfPageOf', {
          rangeStart: i18n.fmt.number(rangeStart),
          rangeEnd: i18n.fmt.number(rangeEnd),
          totalItems: i18n.fmt.number(totalItems),
          strong: <strong className="text-content-primary">{i18n.fmt.number(currentPage)}</strong>,
          totalPages: i18n.fmt.number(totalPages),
        })}
      </span>
      <div className="flex items-center gap-1.5">
        {currentPage > 2 ? (
          <button
            type="button"
            onClick={() => {
              onPageChange(1)
            }}
            className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary"
          >
            {i18n.t('liquidity.first')}
          </button>
        ) : null}
        <button
          type="button"
          disabled={currentPage <= 1}
          onClick={() => {
            onPageChange(currentPage - 1)
          }}
          className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
        >
          {i18n.t('analytics.prev')}
        </button>
        <button
          type="button"
          disabled={currentPage >= totalPages}
          onClick={() => {
            onPageChange(currentPage + 1)
          }}
          className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
        >
          {i18n.t('analytics.next')}
        </button>
      </div>
    </nav>
  )
}

export function DegradedModeRiskSection({
  data,
  isLoading,
  isError,
  error,
  onRetry,
}: DegradedModeRiskSectionProps) {
  const i18n = useMessages()
  const [activeTab, setActiveTab] = useState<MonitorTab>('triggers')
  const tabPanel = usePanelSlide(data ? ['triggers', 'anchors'].indexOf(activeTab) : -1, { resize: true })
  const [triggerFilter, setTriggerFilter] = useState<TriggerSubFilter>('risky')
  const [degradedFilter, setDegradedFilter] = useState<DegradedSubFilter>('all')
  const [anchorSideFilter, setAnchorSideFilter] = useState<SideFilter>('all')
  const [showAllInAnchors, setShowAllInAnchors] = useState(false)
  const [search, setSearch] = useState('')
  const [page, setPage] = useState(1)

  const awaitingDeploy = error instanceof InsightsApiError && error.status === 404

  const isPoolDegraded = data?.pool.degradedMode === true

  const triggerPositions = useMemo(() => {
    const list = data?.positions ?? []
    const needle = search.trim().toLowerCase()
    const filtered = list.filter((pos) => {
      if (isPoolDegraded) {
        if (!matchesDegradedFilter(pos, degradedFilter)) return false
      } else {
        if (!matchesTriggerFilter(pos, triggerFilter)) return false
      }
      if (!needle) return true
      return (
        pos.account.toLowerCase().includes(needle) ||
        (pos.discordUsername?.toLowerCase().includes(needle) ?? false)
      )
    })

    return [...filtered].sort((a, b) => {
      if (isPoolDegraded) {
        if (a.resolvesDegradedMode !== b.resolvesDegradedMode) {
          return a.resolvesDegradedMode ? -1 : 1
        }
        return parseNum(b.headroomAfterCloseAssets) - parseNum(a.headroomAfterCloseAssets)
      }
      const aTrig = a.closeTriggersDegradedMode || a.liquidationTriggersDegradedMode
      const bTrig = b.closeTriggersDegradedMode || b.liquidationTriggersDegradedMode
      if (aTrig !== bTrig) return aTrig ? -1 : 1
      return parseNum(a.headroomAfterCloseAssets) - parseNum(b.headroomAfterCloseAssets)
    })
  }, [data?.positions, isPoolDegraded, degradedFilter, triggerFilter, search])

  const anchorPositions = useMemo(() => {
    const list = data?.positions ?? []
    const needle = search.trim().toLowerCase()
    const filtered = list.filter((pos) => {
      if (anchorSideFilter !== 'all' && pos.side !== anchorSideFilter) return false
      if (!showAllInAnchors && !pos.isLiabilityAnchor) return false
      if (!needle) return true
      return (
        pos.account.toLowerCase().includes(needle) ||
        (pos.discordUsername?.toLowerCase().includes(needle) ?? false)
      )
    })
    return [...filtered].sort((a, b) => parseNum(b.maxProfitAssets) - parseNum(a.maxProfitAssets))
  }, [data?.positions, anchorSideFilter, showAllInAnchors, search])

  if (awaitingDeploy || (!isLoading && !isError && !data)) {
    return null
  }

  const pool = data?.pool
  const summary = data?.summary

  const statusMeta = pool ? poolStatusMeta(i18n, pool.status) : null

  const eNum = Math.max(0, parseNum(pool?.effectiveSolvencyAssets))
  const lNum = Math.max(0, parseNum(pool?.maxLiabilityAssets))
  const bNum = Math.max(0, parseNum(pool?.settlementBufferAssets))
  const headroomNum = parseNum(pool?.headroomAssets)
  const shortfallNum = Math.max(0, parseNum(pool?.recapitalizationShortfallAssets))

  const gaugeDenom = Math.max(eNum, lNum + bNum, 1)
  const liabBarPct = Math.min(100, (lNum / gaugeDenom) * 100)
  const bufBarPct = Math.min(100 - liabBarPct, (bNum / gaugeDenom) * 100)
  const effMarkerPct = Math.min(100, (eNum / gaugeDenom) * 100)
  const eToLRatio = lNum > 0 ? i18n.fmt.decimal(eNum / lNum, 3) : null

  const lLongNum = Math.max(0, parseNum(pool?.longMaxProfitAssets))
  const lShortNum = Math.max(0, parseNum(pool?.shortMaxProfitAssets))
  const sideMaxDenom = Math.max(lLongNum, lShortNum, 1)
  const longSideWidthPct = (lLongNum / sideMaxDenom) * 100
  const shortSideWidthPct = (lShortNum / sideMaxDenom) * 100
  const lFloorNum = Math.max(0, parseNum(pool?.liabilityFloorAssets))
  const floorPinnedPct = lNum > 0 ? Math.min(100, (lFloorNum / lNum) * 100) : 0

  const riskyCount = data?.positions.filter((p) => isDangerousTriggerPosition(p)).length ?? 0
  const worsensCount =
    data?.positions.filter((p) => parseNum(p.headroomDeltaAssets) < 0).length ?? 0

  const anchorScopePositions = showAllInAnchors
    ? (data?.positions ?? [])
    : (data?.positions ?? []).filter((p) => p.isLiabilityAnchor)

  const longSideCount = anchorScopePositions.filter((p) => p.side === 'long').length
  const shortSideCount = anchorScopePositions.filter((p) => p.side === 'short').length

  const triggerTotalPages = Math.max(1, Math.ceil(triggerPositions.length / POSITIONS_PAGE_SIZE))
  const safeTriggerPage = Math.min(page, triggerTotalPages)
  const visibleTriggerPositions = triggerPositions.slice(
    (safeTriggerPage - 1) * POSITIONS_PAGE_SIZE,
    safeTriggerPage * POSITIONS_PAGE_SIZE,
  )

  const anchorTotalPages = Math.max(1, Math.ceil(anchorPositions.length / POSITIONS_PAGE_SIZE))
  const safeAnchorPage = Math.min(page, anchorTotalPages)
  const visibleAnchorPositions = anchorPositions.slice(
    (safeAnchorPage - 1) * POSITIONS_PAGE_SIZE,
    safeAnchorPage * POSITIONS_PAGE_SIZE,
  )

  return (
    <section id="degraded-risk" aria-labelledby="degraded-risk-title" className="space-y-4">
      {/* Section Heading */}
      <div className="flex flex-wrap items-baseline justify-between gap-3">
        <div>
          <h2 id="degraded-risk-title" className="text-xl font-semibold">
            {i18n.t('liquidity.degradedModeRiskDangerousPositionsMonitor')}
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            {i18n.t('liquidity.authoritative')}
            <ContractLink
              contractId="cfdEngineLens"
              className="text-brand-peach underline decoration-brand-peach/55 underline-offset-2 hover:decoration-brand-peach"
            >
              {'CfdEngineLens'}
            </ContractLink>
            {i18n.t('liquidity.closeLiquidationPreviewsAgainst')}
            <ContractLink
              contractId="cfdEngineProtocolLens"
              className="text-brand-peach underline decoration-brand-peach/55 underline-offset-2 hover:decoration-brand-peach"
            >
              {'CfdEngineProtocolLens'}
            </ContractLink>
            {i18n.rich('liquidity.cashSolvencyLatchesDegradedMode', {
              value: <span className="font-mono">{i18n.t('liquidity.eL')}</span>,
              state: data?.observedBlock
                ? i18n.t('liquidity.atBlock', { observedBlock: i18n.fmt.number(BigInt(data.observedBlock)) })
                : '',
            })}
          </p>
        </div>

        {pool && summary && statusMeta ? (
          <div className="flex flex-wrap items-center gap-2">
            <StatusPill tone={statusMeta.tone} label={statusMeta.label} />
            <StatusPill
              tone={summary.completeLiabilityCoverage ? 'live' : 'degraded'}
              label={
                summary.completeLiabilityCoverage
                  ? i18n.t('liquidity.period100OfLScanned')
                  : i18n.t('liquidity.liabilityScan', {
                      long: formatBps(i18n, summary.longLiabilityCoverageBps, 1),
                      short: formatBps(i18n, summary.shortLiabilityCoverageBps, 1),
                    })
              }
            />
            <span className="border border-brand-border/30 bg-app-bg px-2.5 py-0.5 font-mono text-xs tabular-nums text-content-secondary">
              {pool.livePriceSource === 'pyth_hermes'
                ? i18n.t('liquidity.livePyth')
                : i18n.t('liquidity.onChainMark')}{' '}
              <strong className="text-content-primary">{i18n.fmt.formatPrice(pool.livePrice)}</strong>
              {pool.markDriftBps != null && pool.markDriftBps !== 0
                ? i18n.t('liquidity.vsMark', { markDriftBps: formatSignedBps(i18n, pool.markDriftBps, 2) })
                : ''}
            </span>
          </div>
        ) : null}
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError || !data || !pool || !summary ? (
        <ErrorState
          title={i18n.t('liquidity.degradedModeRiskMonitorUnavailable')}
          message={i18n.error(error, i18n.t('liquidity.couldNotEvaluateLiveCfdenginelensClose'))}
          onRetry={onRetry}
        />
      ) : (
        <div className="space-y-4">
          {/* Dynamic Operational Alert Banner */}
          {pool.degradedMode ? (
            <div
              role="alert"
              className="border border-brand-orange/50 bg-brand-orange/10 px-5 py-3 text-xs leading-5 text-brand-orange"
            >
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <strong className="font-mono text-sm uppercase tracking-wider">
                  {i18n.t('liquidity.degradedModeLatchedRecapitalizationShortfall', {
                    recapitalizationShortfallAssets: i18n.fmt.formatCompactAssets(
                      pool.recapitalizationShortfallAssets,
                    ),
                  })}
                </strong>
                <span className="font-mono text-xs text-content-primary">
                  {summary.recoveryCandidateCount > 0
                    ? i18n.t('liquidity.recoveryCandidates', {
                        recoveryCandidateCount: summary.recoveryCandidateCount,
                      })
                    : i18n.t('liquidity.noSinglePositionCloseRestoresE')}
                </span>
              </div>
              <p className="mt-1 text-content-secondary">
                {i18n.rich('liquidity.blockedNewOpensIncreasesNewLp', {
                  code: (
                    <code className="font-mono text-xs text-content-primary">
                      {i18n.t('liquidity.recapitalizepoolCleardegradedmode')}
                    </code>
                  ),
                  value: <span className="font-mono">{i18n.t('liquidity.eL2')}</span>,
                })}
              </p>
            </div>
          ) : summary.singleTriggerCount > 0 ? (
            <div
              role="alert"
              className="flex flex-wrap items-center justify-between gap-2 border border-brand-orange/50 bg-brand-orange/10 px-5 py-3 text-xs text-brand-orange"
            >
              <span className="font-mono font-semibold">
                {i18n.t('liquidity.singleTriggerCount', {
                  singleTriggerCount: summary.singleTriggerCount,
                  state:
                    summary.closeTriggerCount > 0 || summary.liquidationTriggerCount > 0
                      ? i18n.t('liquidity.closeLiquidation', {
                          closeTriggerCount: i18n.fmt.number(summary.closeTriggerCount),
                          liquidationTriggerCount: i18n.fmt.number(summary.liquidationTriggerCount),
                        })
                      : '',
                })}
              </span>
              {summary.nearTriggerCount > 0 ? (
                <span className="font-mono text-content-secondary">
                  {i18n.t('liquidity.additionalNearTriggers', {
                    nearTriggerCount: summary.nearTriggerCount,
                  })}
                </span>
              ) : null}
            </div>
          ) : summary.collectiveExceedsHeadroom && summary.minClosesToExhaustHeadroom != null ? (
            <div
              role="status"
              className="flex flex-wrap items-center justify-between gap-2 border border-brand-yellow/45 bg-brand-yellow/10 px-5 py-3 text-xs text-brand-yellow"
            >
              <span className="font-mono font-semibold">
                {i18n.t('liquidity.topWinningPositionsClosingTogetherWould', {
                  minClosesToExhaustHeadroom: i18n.fmt.number(summary.minClosesToExhaustHeadroom),
                  topExhaustionConsumedAssets: i18n.fmt.formatCompactAssets(summary.topExhaustionConsumedAssets),
                  headroomAssets: i18n.fmt.formatCompactAssets(pool.headroomAssets),
                })}
              </span>
              <span className="font-mono text-content-secondary">
                {i18n.t('liquidity.approximateAdditiveSumAcrossSequentialCloses')}
              </span>
            </div>
          ) : pool.status === 'buffer_constrained' || summary.nearTriggerCount > 0 ? (
            <div
              role="status"
              className="flex flex-wrap items-center justify-between gap-2 border border-brand-yellow/40 bg-brand-yellow/10 px-5 py-3 text-xs text-brand-yellow"
            >
              <span className="font-mono font-semibold">
                {pool.status === 'buffer_constrained'
                  ? i18n.t('liquidity.bufferConstrainedEIsWithinSettlement', {
                      settlementBufferBps: formatBps(i18n, pool.settlementBufferBps, 2),
                      settlementBufferAssets: i18n.fmt.formatCompactAssets(pool.settlementBufferAssets),
                    })
                  : i18n.t('liquidity.nearTriggerCount', {
                      nearTriggerCount: summary.nearTriggerCount,
                    })}
              </span>
              <span className="font-mono text-content-secondary">
                {i18n.t('liquidity.noSinglePositionTriggersDegradedMode')}
              </span>
            </div>
          ) : null}

          {/* Top Solvency & Liability Bar */}
          <Panel className="overflow-hidden">
            <div className="grid gap-6 p-5 lg:grid-cols-12 lg:items-center">
              {/* Left Focal Hero: Degraded Headroom (E - L) + E vs L / L+B Gauge */}
              <div className="space-y-3 lg:col-span-5 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {pool.degradedMode || headroomNum < 0
                      ? i18n.t('liquidity.recapitalizationShortfallLE')
                      : i18n.t('liquidity.degradedHeadroomEL')}
                  </p>
                  <span className="font-mono text-xs tabular-nums text-content-tertiary">
                    {i18n.t('liquidity.bufferB', {
                      settlementBufferBps: formatBps(i18n, pool.settlementBufferBps, 2),
                      settlementBufferAssets: i18n.fmt.formatCompactAssets(pool.settlementBufferAssets),
                    })}
                  </span>
                </div>

                <div className="flex flex-wrap items-baseline gap-x-3 gap-y-1">
                  <span
                    className={`font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                      pool.degradedMode || headroomNum < 0
                        ? 'text-brand-orange'
                        : pool.status === 'buffer_constrained'
                          ? 'text-brand-yellow'
                          : 'text-positive'
                    }`}
                  >
                    {pool.degradedMode || headroomNum < 0
                      ? i18n.fmt.formatCompactAssets(String(shortfallNum))
                      : i18n.fmt.formatSignedCompactAssets(pool.headroomAssets)}
                  </span>
                  {pool.headroomPctOfLiabilityBps != null ? (
                    <span className="font-mono text-xs tabular-nums text-content-secondary">
                      {i18n.t('liquidity.ofL', {
                        headroomPctOfLiabilityBps: formatSignedBps(i18n, pool.headroomPctOfLiabilityBps, 2),
                        state: eToLRatio ? ` (${eToLRatio}×)` : '',
                      })}
                    </span>
                  ) : null}
                </div>

                {/* E vs L and L + B Gauge */}
                <div className="space-y-1.5 pt-1">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs tabular-nums text-content-tertiary">
                    <span>
                      {i18n.t('liquidity.e')}
                      <strong className="text-content-primary">
                        {i18n.fmt.formatCompactAssets(pool.effectiveSolvencyAssets)}
                      </strong>
                    </span>
                    <span>
                      {i18n.rich('liquidity.lLB', {
                        strong: (
                          <strong className="text-brand-peach">
                            {i18n.fmt.formatCompactAssets(pool.maxLiabilityAssets)}
                          </strong>
                        ),
                      })}
                      <strong className="text-content-secondary">
                        {i18n.fmt.formatCompactAssets(String(lNum + bNum))}
                      </strong>
                    </span>
                  </div>
                  <div
                    className="relative h-3 w-full overflow-hidden border border-brand-border/25 bg-app-bg"
                    role="img"
                    aria-label={i18n.t('liquidity.effectiveSolvencyEComparedToMax')}
                  >
                    {liabBarPct > 0 ? (
                      <div
                        className="absolute inset-y-0 left-0 bg-brand-peach/75"
                        style={{ width: `${liabBarPct.toFixed(2)}%` }}
                        title={i18n.t('liquidity.maxLiabilityL', {
                          maxLiabilityAssets: i18n.fmt.formatCompactAssets(pool.maxLiabilityAssets),
                        })}
                      />
                    ) : null}
                    {bufBarPct > 0 ? (
                      <div
                        className="absolute inset-y-0 bg-brand-yellow/75"
                        style={{
                          left: `${liabBarPct.toFixed(2)}%`,
                          width: `${Math.max(bufBarPct, 0.4).toFixed(2)}%`,
                        }}
                        title={i18n.t('liquidity.settlementBufferB', {
                          settlementBufferAssets: i18n.fmt.formatCompactAssets(pool.settlementBufferAssets),
                        })}
                      />
                    ) : null}
                    {eNum > lNum + bNum ? (
                      <div
                        className="absolute inset-y-0 bg-positive/60"
                        style={{
                          left: `${(liabBarPct + bufBarPct).toFixed(2)}%`,
                          width: `${Math.max(0, effMarkerPct - (liabBarPct + bufBarPct)).toFixed(2)}%`,
                        }}
                        title={i18n.t('liquidity.headroomAboveLB', {
                          eNum: i18n.fmt.formatCompactAssets(String(eNum - lNum - bNum)),
                        })}
                      />
                    ) : null}
                    {/* Vertical marker for Effective Solvency E */}
                    <div
                      className={`absolute inset-y-0 w-0.5 -translate-x-1/2 ${
                        eNum < lNum ? 'bg-brand-orange' : 'bg-content-primary'
                      }`}
                      style={{ left: `${effMarkerPct.toFixed(2)}%` }}
                      title={i18n.t('liquidity.effectiveSolvencyE', {
                        effectiveSolvencyAssets: i18n.fmt.formatCompactAssets(pool.effectiveSolvencyAssets),
                      })}
                    />
                  </div>
                  {/* Compact Gauge Legend */}
                  <div className="flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-2xs text-content-tertiary">
                    <span className="inline-flex items-center gap-1">
                      <span className="inline-block h-2 w-2 bg-brand-peach/75" aria-hidden="true" />
                      {i18n.t('liquidity.l')}
                    </span>
                    <span className="inline-flex items-center gap-1">
                      <span className="inline-block h-2 w-2 bg-brand-yellow/75" aria-hidden="true" />
                      {i18n.t('liquidity.bSettlementbufferbps', {
                        settlementBufferBps: formatBps(i18n, pool.settlementBufferBps, 2),
                      })}
                    </span>
                    <span className="inline-flex items-center gap-1">
                      <span className="inline-block h-2 w-2 bg-positive/60" aria-hidden="true" />
                      {i18n.t('liquidity.lB')}
                    </span>
                    <span className="inline-flex items-center gap-1">
                      <span
                        className={`inline-block h-2.5 w-0.5 ${eNum < lNum ? 'bg-brand-orange' : 'bg-content-primary'}`}
                        aria-hidden="true"
                      />
                      {i18n.t('liquidity.eMarker')}
                    </span>
                  </div>
                </div>

                <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-xs tabular-nums text-content-tertiary">
                  <span>
                    {i18n.t('liquidity.pool2')}
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(pool.poolAssets)}
                    </strong>
                  </span>
                  <span>
                    {i18n.t('liquidity.claims')}
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(pool.totalTraderClaimsAssets)}
                    </strong>
                  </span>
                  <span>
                    {i18n.t('liquidity.free')}
                    <strong className="text-positive">{i18n.fmt.formatCompactAssets(pool.freeAssets)}</strong>
                  </span>
                </div>
              </div>

              {/* Right Column: Side-by-Side Liability Balance + Collective Trigger Risk */}
              <div className="space-y-4 lg:col-span-7">
                {/* Side-by-side L_long vs L_short */}
                <div className="space-y-2">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-secondary">
                      {i18n.t('liquidity.directionalLiabilityBalanceL')}
                      <sub>{i18n.t('liquidity.long2')}</sub>
                      {i18n.t('liquidity.vsL')}
                      <sub>{i18n.t('liquidity.short2')}</sub>)
                    </span>
                    <span className="tabular-nums text-content-tertiary">
                      {i18n.t('liquidity.l')}
                      <sub>{i18n.t('liquidity.floor')}</sub>
                      {i18n.rich('liquidity.ofLPinned', {
                        strong: (
                          <strong className="text-content-primary">
                            {i18n.fmt.formatCompactAssets(pool.liabilityFloorAssets)}
                          </strong>
                        ),
                        floorPinnedPct: i18n.fmt.percent(floorPinnedPct, 1),
                      })}
                    </span>
                  </div>

                  <div className="space-y-1.5 font-mono text-xs tabular-nums">
                    <div className="flex items-center gap-3">
                      <span className="w-16 shrink-0 text-xs font-semibold text-chart-blue">
                        {i18n.t('liquidity.long3')}
                      </span>
                      <div className="h-2 flex-1 overflow-hidden border border-brand-border/20 bg-app-bg">
                        <div
                          className="h-full bg-chart-blue/75"
                          style={{ width: `${longSideWidthPct.toFixed(1)}%` }}
                        />
                      </div>
                      <span className="w-28 shrink-0 text-right font-semibold text-content-primary">
                        {i18n.fmt.formatCompactAssets(pool.longMaxProfitAssets)}
                      </span>
                    </div>
                    <div className="flex items-center gap-3">
                      <span className="w-16 shrink-0 text-xs font-semibold text-chart-violet">
                        {i18n.t('liquidity.short3')}
                      </span>
                      <div className="h-2 flex-1 overflow-hidden border border-brand-border/20 bg-app-bg">
                        <div
                          className="h-full bg-chart-violet/75"
                          style={{ width: `${shortSideWidthPct.toFixed(1)}%` }}
                        />
                      </div>
                      <span className="w-28 shrink-0 text-right font-semibold text-content-primary">
                        {i18n.fmt.formatCompactAssets(pool.shortMaxProfitAssets)}
                      </span>
                    </div>
                  </div>
                </div>

                {/* Collective Trigger Risk + Oracle Drift Ledger */}
                <dl className="divide-y divide-brand-border/15 border-t border-brand-border/15 font-mono text-xs">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 py-2">
                    <dt className="text-content-tertiary">
                      {i18n.t('liquidity.collectiveTriggerRiskSumHeadroomConsumed')}
                    </dt>
                    <dd className="text-right tabular-nums">
                      <strong
                        className={
                          summary.collectiveExceedsHeadroom
                            ? 'text-brand-orange'
                            : parseNum(summary.collectiveHeadroomConsumedAssets) > 0
                              ? 'text-brand-yellow'
                              : 'text-positive'
                        }
                      >
                        {i18n.fmt.formatCompactAssets(summary.collectiveHeadroomConsumedAssets)}
                      </strong>{' '}
                      <span className="text-content-tertiary">
                        {i18n.t('liquidity.posL', {
                          clusterContributorCount: i18n.fmt.number(summary.clusterContributorCount),
                        })}
                        <span
                          className={
                            summary.collectiveLongExceedsHeadroom
                              ? 'font-semibold text-brand-orange'
                              : 'text-content-secondary'
                          }
                        >
                          {i18n.fmt.formatCompactAssets(summary.collectiveLongHeadroomConsumedAssets)}
                        </span>
                        {i18n.t('liquidity.s')}
                        <span
                          className={
                            summary.collectiveShortExceedsHeadroom
                              ? 'font-semibold text-brand-orange'
                              : 'text-content-secondary'
                          }
                        >
                          {i18n.fmt.formatCompactAssets(summary.collectiveShortHeadroomConsumedAssets)}
                        </span>
                        )
                      </span>
                    </dd>
                  </div>

                  <div className="flex flex-wrap items-baseline justify-between gap-2 pt-2">
                    <dt className="text-content-tertiary">{i18n.t('liquidity.livePythVsOnChainMark')}</dt>
                    <dd className="text-right tabular-nums">
                      <strong className="text-content-primary">{i18n.fmt.formatPrice(pool.livePrice)}</strong>{' '}
                      <span className="text-content-tertiary">
                        {i18n.t('liquidity.vsMarkLastmarkpriceStateState2', {
                          lastMarkPrice: i18n.fmt.formatPrice(pool.lastMarkPrice),
                          state:
                            pool.markDriftBps != null ? ` (${formatSignedBps(i18n, pool.markDriftBps, 2)})` : '',
                          state2: pool.livePricePublishTimeUtc
                            ? ` · ${i18n.fmt.formatTimeAgo(pool.livePricePublishTimeUtc)}`
                            : '',
                        })}
                      </span>
                    </dd>
                  </div>
                </dl>
              </div>
            </div>

            {/* Primary Tab Switcher + Sub-Filters + Search */}
            <div className="flex flex-col gap-3 border-t border-brand-border/20 bg-app-bg/40 px-4 py-3 sm:px-5">
              <div className="flex flex-wrap items-center justify-between gap-3">
                <SlidingGroup
                  indicatorClassName="border border-brand-peach/60 bg-brand-peach/15"
                  className="flex flex-wrap items-center gap-1.5"
                  role="tablist"
                  aria-label={i18n.t('liquidity.degradedModeRiskViews')}
                >
                  <button
                    id="degraded-tab-triggers"
                    type="button"
                    role="tab"
                    aria-selected={activeTab === 'triggers'}
                    aria-controls="degraded-panel-triggers"
                    onClick={() => {
                      setActiveTab('triggers')
                      setPage(1)
                    }}
                    className={`border px-3 py-1.5 font-mono text-xs transition-colors ${
                      activeTab === 'triggers'
                        ? 'border-transparent font-semibold text-brand-peach'
                        : 'border-brand-border/25 text-content-secondary hover:border-brand-border/50 hover:text-content-primary'
                    }`}
                  >
                    {pool.degradedMode
                      ? i18n.t('liquidity.recoveryCloseImpact', {
                          totalOpenPositions: i18n.fmt.number(summary.totalOpenPositions),
                        })
                      : i18n.t('liquidity.triggerRiskPositions', { riskyCount: i18n.fmt.number(riskyCount) })}
                  </button>
                  <button
                    id="degraded-tab-anchors"
                    type="button"
                    role="tab"
                    aria-selected={activeTab === 'anchors'}
                    aria-controls="degraded-panel-anchors"
                    onClick={() => {
                      setActiveTab('anchors')
                      setPage(1)
                    }}
                    className={`border px-3 py-1.5 font-mono text-xs transition-colors ${
                      activeTab === 'anchors'
                        ? 'border-transparent font-semibold text-brand-peach'
                        : 'border-brand-border/25 text-content-secondary hover:border-brand-border/50 hover:text-content-primary'
                    }`}
                  >
                    {i18n.t('liquidity.liabilityAnchors', { anchorCount: i18n.fmt.number(summary.anchorCount) })}
                  </button>
                </SlidingGroup>

                <input
                  type="search"
                  value={search}
                  onChange={(e) => {
                    setSearch(e.target.value)
                    setPage(1)
                  }}
                  placeholder={i18n.t('analytics.filterWalletOrHandle')}
                  aria-label={i18n.t('liquidity.filterDegradedRiskMonitorByWallet')}
                  className="min-h-touch w-52 border border-brand-border/30 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none lg:min-h-control"
                />
              </div>

              {/* Context-Specific Sub-Filters */}
              <div className="flex flex-wrap items-center justify-between gap-2">
                {activeTab === 'triggers' ? (
                  pool.degradedMode ? (
                    <SlidingGroup
                      role="group"
                      aria-label={i18n.t('liquidity.recoveryImpact')}
                      indicatorClassName="border border-brand-peach/55 bg-brand-peach/15"
                      className="flex flex-wrap items-center gap-1.5 font-mono text-xs"
                    >
                      {(
                        [
                          {
                            id: 'all',
                            label: i18n.t('liquidity.allOpen', {
                              totalOpenPositions: i18n.fmt.number(summary.totalOpenPositions),
                            }),
                          },
                          {
                            id: 'restores',
                            label: i18n.t('liquidity.restoresELRecoverycandidatecount', {
                              recoveryCandidateCount: i18n.fmt.number(summary.recoveryCandidateCount),
                            }),
                          },
                          {
                            id: 'worsens',
                            label: i18n.t('liquidity.worsensDeficitWorsenscount', {
                              worsensCount: i18n.fmt.number(worsensCount),
                            }),
                          },
                        ] as const
                      ).map((opt) => (
                        <button
                          key={opt.id}
                          aria-pressed={degradedFilter === opt.id}
                          type="button"
                          onClick={() => {
                            setDegradedFilter(opt.id)
                            setPage(1)
                          }}
                          className={`border px-2 py-0.5 transition-colors ${
                            degradedFilter === opt.id
                              ? 'border-transparent font-semibold text-brand-peach'
                              : 'border-brand-border/25 text-content-secondary hover:text-content-primary'
                          }`}
                        >
                          {opt.label}
                        </button>
                      ))}
                    </SlidingGroup>
                  ) : (
                    <SlidingGroup
                      role="group"
                      aria-label={i18n.t('liquidity.triggerRisk')}
                      indicatorClassName="border border-brand-peach/55 bg-brand-peach/15"
                      className="flex flex-wrap items-center gap-1.5 font-mono text-xs"
                    >
                      {(
                        [
                          {
                            id: 'risky',
                            label: i18n.t('liquidity.allDangerous', { riskyCount: i18n.fmt.number(riskyCount) }),
                          },
                          {
                            id: 'triggers_now',
                            label: i18n.t('liquidity.triggersNowSingletriggercount', {
                              singleTriggerCount: i18n.fmt.number(summary.singleTriggerCount),
                            }),
                          },
                          {
                            id: 'near',
                            label: i18n.t('liquidity.near12', {
                              nearTriggerCount: i18n.fmt.number(summary.nearTriggerCount),
                            }),
                          },
                        ] as const
                      ).map((opt) => (
                        <button
                          key={opt.id}
                          aria-pressed={triggerFilter === opt.id}
                          type="button"
                          onClick={() => {
                            setTriggerFilter(opt.id)
                            setPage(1)
                          }}
                          className={`border px-2 py-0.5 transition-colors ${
                            triggerFilter === opt.id
                              ? 'border-transparent font-semibold text-brand-peach'
                              : 'border-brand-border/25 text-content-secondary hover:text-content-primary'
                          }`}
                        >
                          {opt.label}
                        </button>
                      ))}
                    </SlidingGroup>
                  )
                ) : (
                  <SlidingGroup
                    role="group"
                    aria-label={i18n.t('analytics.positionSide')}
                    indicatorClassName="border border-brand-peach/55 bg-brand-peach/15"
                    className="flex flex-wrap items-center gap-2 font-mono text-xs"
                  >
                    {(
                      [
                        {
                          id: 'all',
                          label: i18n.t('liquidity.allSides', { count: i18n.fmt.number(anchorScopePositions.length) }),
                        },
                        {
                          id: 'long',
                          label: i18n.t('liquidity.longLongsidecount', { longSideCount: i18n.fmt.number(longSideCount) }),
                        },
                        {
                          id: 'short',
                          label: i18n.t('liquidity.shortShortsidecount', {
                            shortSideCount: i18n.fmt.number(shortSideCount),
                          }),
                        },
                      ] as const
                    ).map((opt) => (
                      <button
                        key={opt.id}
                        type="button"
                        aria-pressed={anchorSideFilter === opt.id}
                        onClick={() => {
                          setAnchorSideFilter(opt.id)
                          setPage(1)
                        }}
                        className={`border px-2 py-0.5 transition-colors ${
                          anchorSideFilter === opt.id
                            ? 'border-transparent font-semibold text-brand-peach'
                            : 'border-brand-border/25 text-content-secondary hover:text-content-primary'
                        }`}
                      >
                        {opt.label}
                      </button>
                    ))}
                    <label className="ml-2 inline-flex cursor-pointer items-center gap-1.5 text-content-secondary">
                      <input
                        type="checkbox"
                        checked={showAllInAnchors}
                        onChange={(e) => {
                          setShowAllInAnchors(e.target.checked)
                          setPage(1)
                        }}
                        className="accent-brand-peach"
                      />
                      <span>
                        {i18n.t('liquidity.include10OfLTotal', {
                          totalOpenPositions: i18n.fmt.number(summary.totalOpenPositions),
                        })}
                      </span>
                    </label>
                  </SlidingGroup>
                )}

                <span className="font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.t('liquidity.stressPass12TopBy', { stressPassEvaluated: i18n.fmt.number(data.stressPassEvaluated) })}
                </span>
              </div>
            </div>

            {/* Tab 1 Panel: Trigger-Risk Positions */}
            {activeTab === 'triggers' ? (
              <div
                id="degraded-panel-triggers"
                ref={tabPanel}
                role="tabpanel"
                aria-labelledby="degraded-tab-triggers"
              >
                {triggerPositions.length === 0 ? (
                  <div className="p-6">
                    <EmptyState
                      title={
                        summary.totalOpenPositions === 0
                          ? i18n.t('liquidity.noOpenPerpetualPositions')
                          : !pool.degradedMode && triggerFilter === 'risky' && !search.trim()
                            ? i18n.t('liquidity.noDangerousTriggerPositions')
                            : i18n.t('analytics.noMatchingPositionsForCurrentFilter')
                      }
                      message={
                        summary.totalOpenPositions === 0
                          ? i18n.t('liquidity.allScannedTradingAccountsAreCurrently')
                          : !pool.degradedMode && triggerFilter === 'risky' && !search.trim()
                            ? i18n.t('liquidity.noPositionsAtRisk', {
                                totalOpenPositions: summary.totalOpenPositions,
                              })
                            : i18n.t('liquidity.trySwitchingSubFiltersOrClearing')
                      }
                    />
                  </div>
                ) : (
                  <>
                    <div className="overflow-x-auto">
                      <table className="w-full text-left text-xs">
                        <caption className="sr-only">{i18n.t('liquidity.openPositionsRankedByPostClose')}</caption>
                        <thead className="border-b border-brand-border/25 bg-app-bg/50 text-xs font-medium text-content-secondary">
                          <tr>
                            <th scope="col" className="whitespace-nowrap py-2.5 pl-4 pr-2.5 sm:pl-5">
                              {i18n.t('analytics.account')}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5">
                              {i18n.t('liquidity.sideSize')}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              {i18n.t('liquidity.marginUpnlUsdg', { assetSymbol: i18n.assetSymbol })}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              {i18n.t('liquidity.outflowUsdg', { assetSymbol: i18n.assetSymbol })}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              {i18n.t('liquidity.postCloseHeadroom')}
                            </th>
                            <th scope="col" className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right sm:pr-5">
                              {i18n.t('liquidity.riskAction')}
                            </th>
                          </tr>
                        </thead>
                        <tbody>
                          {visibleTriggerPositions.map((pos) => {
                            const badge = triggerRiskBadge(i18n, pos, pool.degradedMode)
                            const pnlNum = parseNum(pos.unrealizedPnlAssets)
                            const deferredNum = parseNum(pos.deferredPayoutAssets)
                            const isLiqOnlyTrigger =
                              pos.liquidationTriggersDegradedMode && !pos.closeTriggersDegradedMode
                            const displayHeadroomAfter =
                              isLiqOnlyTrigger && pos.liquidationHeadroomAfterAssets != null
                                ? pos.liquidationHeadroomAfterAssets
                                : pos.headroomAfterCloseAssets
                            const displayOutflow =
                              isLiqOnlyTrigger && pos.liquidationFreshPayoutAssets != null
                                ? pos.liquidationFreshPayoutAssets
                                : pos.freshTraderPayoutAssets
                            const headroomAfterNum = parseNum(displayHeadroomAfter)
                            const headroomDeltaNum = parseNum(pos.headroomDeltaAssets)
                            const isRowCritical =
                              (!pool.degradedMode &&
                                (pos.closeTriggersDegradedMode || pos.liquidationTriggersDegradedMode)) ||
                              (pool.degradedMode && headroomDeltaNum < 0)
                            const isRowRecovery = pool.degradedMode && pos.resolvesDegradedMode

                            return (
                              <tr
                                key={pos.account}
                                className={`border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35 ${
                                  isRowCritical
                                    ? 'bg-brand-orange/[0.05]'
                                    : isRowRecovery
                                      ? 'bg-positive/[0.04]'
                                      : ''
                                }`}
                              >
                                <td className="whitespace-nowrap py-2.5 pl-4 pr-2.5 sm:pl-5">
                                  <TraderIdentity address={pos.account} discordUsername={pos.discordUsername} />
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 font-mono tabular-nums">
                                  <div className="flex items-center gap-1.5">
                                    <SideBadge side={pos.side} />
                                    <span className="font-semibold text-content-primary">
                                      {formatSizeCompact(i18n, pos.size)}
                                    </span>
                                  </div>
                                  <div className="mt-0.5 text-2xs text-content-tertiary">
                                    {i18n.t('liquidity.notionalassetsNot', {
                                      notionalAssets: formatCellAssets(i18n, pos.notionalAssets),
                                    })}
                                  </div>
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                  <div className="text-content-primary">
                                    {formatCellAssets(i18n, pos.marginAssets)}
                                  </div>
                                  <div
                                    className={`text-xs font-semibold ${
                                      pnlNum > 0
                                        ? 'text-positive'
                                        : pnlNum < 0
                                          ? 'text-brand-orange'
                                          : 'text-content-tertiary'
                                    }`}
                                  >
                                    {formatCellSignedAssets(i18n, pos.unrealizedPnlAssets)}
                                  </div>
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                  <div className="font-semibold text-content-primary">
                                    {pos.closePreviewValid || isLiqOnlyTrigger
                                      ? formatCellAssets(i18n, displayOutflow)
                                      : '—'}
                                  </div>
                                  {deferredNum > 0 ? (
                                    <div className="text-2xs font-semibold text-brand-orange">
                                      {i18n.t('liquidity.deferredpayoutassetsDef', {
                                        deferredPayoutAssets: formatCellAssets(i18n, pos.deferredPayoutAssets),
                                      })}
                                    </div>
                                  ) : null}
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                  <div
                                    className={`font-semibold ${
                                      headroomAfterNum < 0
                                        ? 'text-brand-orange'
                                        : headroomAfterNum < bNum
                                          ? 'text-brand-yellow'
                                          : 'text-positive'
                                    }`}
                                  >
                                    {pos.closePreviewValid || isLiqOnlyTrigger
                                      ? formatCellSignedAssets(i18n, displayHeadroomAfter)
                                      : '—'}
                                  </div>
                                  {pos.closePreviewValid ? (
                                    <div className="text-2xs">
                                      {headroomDeltaNum >= 0 ? (
                                        <span className="text-positive">
                                          {i18n.t('liquidity.improves', {
                                            headroomDeltaAssets: formatCellSignedAssets(
                                              i18n,
                                              pos.headroomDeltaAssets,
                                            ),
                                          })}
                                        </span>
                                      ) : (
                                        <span
                                          className={
                                            pos.shareOfHeadroomConsumedBps >= 10_000
                                              ? 'font-semibold text-brand-orange'
                                              : pos.shareOfHeadroomConsumedBps >= 5_000
                                                ? 'text-brand-yellow'
                                                : 'text-content-tertiary'
                                          }
                                        >
                                          {i18n.t('liquidity.used', {
                                            shareOfHeadroomConsumedBps: formatBps(
                                              i18n,
                                              pos.shareOfHeadroomConsumedBps,
                                              1,
                                            ),
                                          })}
                                        </span>
                                      )}
                                    </div>
                                  ) : null}
                                </td>
                                <td className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right sm:pr-5">
                                  <div className="inline-flex flex-col items-end gap-0.5">
                                    <StatusPill tone={badge.tone} label={badge.label} />
                                    <span className="font-mono text-2xs tabular-nums text-content-tertiary">
                                      {badge.detail
                                        ? `${actionLabel(i18n, pos.actionType)} · ${badge.detail}`
                                        : pos.liquidatableNow && pos.actionType === 'close'
                                          ? i18n.t('liquidity.closeLiquidatable')
                                          : actionLabel(i18n, pos.actionType)}
                                    </span>
                                  </div>
                                </td>
                              </tr>
                            )
                          })}
                        </tbody>
                      </table>
                    </div>
                    <TablePaginationFooter
                      label={
                        pool.degradedMode
                          ? i18n.t('liquidity.recoveryPositions')
                          : i18n.t('liquidity.triggerRiskPositions2')
                      }
                      page={safeTriggerPage}
                      totalItems={triggerPositions.length}
                      pageSize={POSITIONS_PAGE_SIZE}
                      onPageChange={setPage}
                    />
                  </>
                )}
              </div>
            ) : (
              /* Tab 2 Panel: Liability Anchors */
              <div
                id="degraded-panel-anchors"
                ref={tabPanel}
                role="tabpanel"
                aria-labelledby="degraded-tab-anchors"
              >
                {anchorPositions.length === 0 ? (
                  <div className="p-6">
                    <EmptyState
                      title={i18n.t('liquidity.noMatchingLiabilityAnchors')}
                      message={
                        !showAllInAnchors
                          ? i18n.t('liquidity.noOpenPositionCurrentlyHolds10')
                          : i18n.t('liquidity.trySwitchingSideFiltersOrClearing')
                      }
                    />
                  </div>
                ) : (
                  <>
                    <div className="overflow-x-auto">
                      <table className="w-full text-left text-xs">
                        <caption className="sr-only">
                          {i18n.t('liquidity.openPositionsRankedByMaxprofitassetsLiability')}
                        </caption>
                        <thead className="border-b border-brand-border/25 bg-app-bg/50 text-xs font-medium text-content-secondary">
                          <tr>
                            <th scope="col" className="whitespace-nowrap py-2.5 pl-4 pr-2.5 sm:pl-5">
                              {i18n.t('analytics.account')}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5">
                              {i18n.t('analytics.side')}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              {i18n.t('liquidity.maxProfitEnvUsdg', { assetSymbol: i18n.assetSymbol })}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              {i18n.t('liquidity.ofSideL')}
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              {i18n.t('liquidity.marginUpnlUsdg', { assetSymbol: i18n.assetSymbol })}
                            </th>
                            <th scope="col" className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right sm:pr-5">
                              {i18n.t('liquidity.headroomIfClosed')}
                            </th>
                          </tr>
                        </thead>
                        <tbody>
                          {visibleAnchorPositions.map((pos) => {
                            const pnlNum = parseNum(pos.unrealizedPnlAssets)
                            const headroomAfterNum = parseNum(pos.headroomAfterCloseAssets)
                            const headroomDeltaNum = parseNum(pos.headroomDeltaAssets)
                            const sideSharePct = Math.min(100, pos.maxProfitShareOfSideBps / 100)

                            return (
                              <tr
                                key={pos.account}
                                className={`border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35 ${
                                  pos.resolvesDegradedMode ? 'bg-positive/[0.04]' : ''
                                }`}
                              >
                                <td className="whitespace-nowrap py-2.5 pl-4 pr-2.5 sm:pl-5">
                                  <TraderIdentity address={pos.account} discordUsername={pos.discordUsername} />
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 font-mono">
                                  <div className="flex items-center gap-1.5">
                                    <SideBadge side={pos.side} />
                                    {pos.isLiabilityAnchor ? (
                                      <span className="text-2xs font-semibold text-brand-peach">
                                        {i18n.t('liquidity.anchor')}
                                      </span>
                                    ) : null}
                                  </div>
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                  <div className="font-semibold text-content-primary">
                                    {formatCellAssets(i18n, pos.maxProfitAssets)}
                                  </div>
                                  <div className="text-2xs text-content-tertiary">
                                    {i18n.t('liquidity.maxprofitshareofliabilitybpsOfL', {
                                      maxProfitShareOfLiabilityBps: formatBps(
                                        i18n,
                                        pos.maxProfitShareOfLiabilityBps,
                                        1,
                                      ),
                                    })}
                                  </div>
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                  <div className="font-semibold text-content-primary">
                                    {formatBps(i18n, pos.maxProfitShareOfSideBps, 1)}
                                  </div>
                                  <div className="ml-auto mt-1 h-1.5 w-20 overflow-hidden bg-app-bg">
                                    <div
                                      className={
                                        pos.side === 'long'
                                          ? 'h-full bg-chart-blue/75'
                                          : 'h-full bg-chart-violet/75'
                                      }
                                      style={{ width: `${sideSharePct.toFixed(1)}%` }}
                                    />
                                  </div>
                                </td>
                                <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                  <div className="text-content-primary">
                                    {formatCellAssets(i18n, pos.marginAssets)}
                                  </div>
                                  <div
                                    className={`text-xs font-semibold ${
                                      pnlNum > 0
                                        ? 'text-positive'
                                        : pnlNum < 0
                                          ? 'text-brand-orange'
                                          : 'text-content-tertiary'
                                    }`}
                                  >
                                    {formatCellSignedAssets(i18n, pos.unrealizedPnlAssets)}
                                  </div>
                                </td>
                                <td className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right font-mono tabular-nums sm:pr-5">
                                  <div className="inline-flex flex-col items-end gap-0.5">
                                    <span
                                      className={`font-semibold ${
                                        headroomAfterNum < 0
                                          ? 'text-brand-orange'
                                          : headroomAfterNum < bNum
                                            ? 'text-brand-yellow'
                                            : 'text-positive'
                                      }`}
                                    >
                                      {pos.closePreviewValid
                                        ? formatCellSignedAssets(i18n, pos.headroomAfterCloseAssets)
                                        : '—'}
                                    </span>
                                    {pos.resolvesDegradedMode ? (
                                      <StatusPill tone="live" label={i18n.t('liquidity.restoresEL')} />
                                    ) : pos.closePreviewValid ? (
                                      <span
                                        className={`text-2xs ${
                                          headroomDeltaNum > 0
                                            ? 'text-positive'
                                            : headroomDeltaNum < 0
                                              ? 'text-brand-orange'
                                              : 'text-content-tertiary'
                                        }`}
                                      >
                                        {i18n.t('liquidity.headroomDelta', {
                                          change: formatCellSignedAssets(i18n, pos.headroomDeltaAssets),
                                        })}
                                      </span>
                                    ) : null}
                                  </div>
                                </td>
                              </tr>
                            )
                          })}
                        </tbody>
                      </table>
                    </div>
                    <TablePaginationFooter
                      label={i18n.t('liquidity.liabilityAnchors2')}
                      page={safeAnchorPage}
                      totalItems={anchorPositions.length}
                      pageSize={POSITIONS_PAGE_SIZE}
                      onPageChange={setPage}
                    />
                  </>
                )}
              </div>
            )}
          </Panel>
        </div>
      )}
    </section>
  )
}
