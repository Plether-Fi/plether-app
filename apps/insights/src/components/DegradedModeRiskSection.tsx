import { useMemo, useState } from 'react'
import { InsightsApiError } from '../api/client'
import {
  type DegradedPoolStatus,
  type DegradedPositionRiskRecord,
  type LiquidityDegradedRiskResponse,
} from '../api/liquidity'
import { usePanelSlide } from '../hooks/usePanelSlide'
import {
  formatCompactAssets,
  formatPrice,
  formatSignedCompactAssets,
  formatTimeAgo,
} from '../utils/format'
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

function stripUsdg(formatted: string): string {
  return formatted.endsWith(' USDG') ? formatted.slice(0, -5) : formatted
}

function formatCellAssets(raw: string | null | undefined): string {
  return stripUsdg(formatCompactAssets(raw))
}

function formatCellSignedAssets(raw: string | null | undefined): string {
  return stripUsdg(formatSignedCompactAssets(raw))
}

function formatBps(bps: number | null | undefined, digits = 2): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return `${(bps / 100).toFixed(digits)}%`
}

function formatSignedBps(bps: number | null | undefined, digits = 2): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const pct = bps / 100
  const sign = pct > 0 ? '+' : ''
  return `${sign}${pct.toFixed(digits)}%`
}

function formatSizeCompact(raw18: string | null | undefined): string {
  if (!raw18 || !/^\d+$/.test(raw18)) return '—'
  const val = Number(raw18) / 1e18
  if (!Number.isFinite(val)) return '—'
  if (val === 0) return '0'
  if (val >= 1_000_000) return `${(val / 1_000_000).toFixed(2)}M`
  if (val >= 1_000) return `${(val / 1_000).toFixed(1)}k`
  return val.toFixed(2)
}

function poolStatusMeta(status: DegradedPoolStatus): { tone: StatusTone; label: string } {
  switch (status) {
    case 'degraded':
      return { tone: 'blocked', label: 'DEGRADED' }
    case 'buffer_constrained':
      return { tone: 'degraded', label: 'BUFFER CONSTRAINED' }
    case 'healthy':
      return { tone: 'live', label: 'HEALTHY' }
  }
}

function actionLabel(actionType: DegradedPositionRiskRecord['actionType']): string {
  switch (actionType) {
    case 'close_or_liquidation':
      return 'Close / Liq'
    case 'liquidation':
      return 'Liquidation'
    case 'close':
      return 'Close'
  }
}

function stressDirectionLabel(side: 'long' | 'short', magPct: 1 | 2): string {
  // LONG profits on -Δ% raw basket (+Δ% PLXY); SHORT profits on +Δ% raw basket (-Δ% PLXY)
  return side === 'long' ? `-${String(magPct)}% basket` : `+${String(magPct)}% basket`
}

function triggerRiskBadge(
  pos: DegradedPositionRiskRecord,
  isPoolDegraded: boolean,
): { tone: StatusTone; label: string; detail?: string } {
  if (!pos.closePreviewValid && !pos.liquidationTriggersDegradedMode) {
    return {
      tone: 'unknown',
      label:
        pos.closePreviewInvalidReason != null
          ? `Preview #${String(pos.closePreviewInvalidReason)}`
          : 'Preview N/A',
    }
  }

  if (isPoolDegraded) {
    if (pos.resolvesDegradedMode) {
      return { tone: 'live', label: 'Restores E ≥ L' }
    }
    const delta = parseNum(pos.headroomDeltaAssets)
    if (delta < 0) {
      return { tone: 'blocked', label: 'Worsens Deficit' }
    }
    if (delta > 0) {
      return { tone: 'ready', label: 'Reduces Deficit' }
    }
    return { tone: 'unknown', label: 'Neutral' }
  }

  if (pos.closeTriggersDegradedMode || pos.liquidationTriggersDegradedMode) {
    return { tone: 'blocked', label: 'Triggers Now' }
  }

  if (pos.triggersAtStress1Pct) {
    const check = pos.stressChecks.find(
      (s) => Math.abs(s.basketDeltaBps) === 100 && s.triggersDegradedMode,
    )
    return {
      tone: 'degraded',
      label: `Triggers at ${stressDirectionLabel(pos.side, 1)}`,
      detail: check ? `PLXY ${formatPrice(check.stressPrice)}` : undefined,
    }
  }

  if (pos.triggersAtStress2Pct) {
    const check = pos.stressChecks.find(
      (s) => Math.abs(s.basketDeltaBps) === 200 && s.triggersDegradedMode,
    )
    return {
      tone: 'degraded',
      label: `Triggers at ${stressDirectionLabel(pos.side, 2)}`,
      detail: check ? `PLXY ${formatPrice(check.stressPrice)}` : undefined,
    }
  }

  if (pos.severity === 'high') {
    return { tone: 'degraded', label: 'Near Trigger ≥50%' }
  }

  if (pos.severity === 'medium') {
    return { tone: 'degraded', label: 'Cluster' }
  }

  return { tone: 'live', label: 'Safe' }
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
  return (
    <span
      className={`inline-block border px-1.5 py-0.5 text-[10px] font-semibold uppercase ${
        side === 'long'
          ? 'border-positive/45 bg-app-bg text-positive'
          : 'border-brand-orange/50 bg-app-bg text-brand-orange'
      }`}
    >
      {side}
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
  const totalPages = Math.max(1, Math.ceil(totalItems / pageSize))
  if (totalPages <= 1) return null

  const currentPage = Math.min(Math.max(1, page), totalPages)
  const rangeStart = (currentPage - 1) * pageSize + 1
  const rangeEnd = Math.min(totalItems, currentPage * pageSize)

  return (
    <nav
      aria-label={`${label} pagination`}
      className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 bg-app-bg/30 px-4 py-2.5 font-mono text-xs sm:px-5"
    >
      <span className="tabular-nums text-content-tertiary">
        Showing {String(rangeStart)}–{String(rangeEnd)} of {String(totalItems)} · Page{' '}
        <strong className="text-content-primary">{String(currentPage)}</strong> of{' '}
        {String(totalPages)}
      </span>
      <div className="flex items-center gap-1.5">
        {currentPage > 2 ? (
          <button
            type="button"
            onClick={() => {
              onPageChange(1)
            }}
            className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-[11px] font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary"
          >
            First
          </button>
        ) : null}
        <button
          type="button"
          disabled={currentPage <= 1}
          onClick={() => {
            onPageChange(currentPage - 1)
          }}
          className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-[11px] font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
        >
          ← Prev
        </button>
        <button
          type="button"
          disabled={currentPage >= totalPages}
          onClick={() => {
            onPageChange(currentPage + 1)
          }}
          className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-[11px] font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
        >
          Next →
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

  const statusMeta = pool ? poolStatusMeta(pool.status) : null

  const eNum = Math.max(0, parseNum(pool?.effectiveSolvencyAssets))
  const lNum = Math.max(0, parseNum(pool?.maxLiabilityAssets))
  const bNum = Math.max(0, parseNum(pool?.settlementBufferAssets))
  const headroomNum = parseNum(pool?.headroomAssets)
  const shortfallNum = Math.max(0, parseNum(pool?.recapitalizationShortfallAssets))

  const gaugeDenom = Math.max(eNum, lNum + bNum, 1)
  const liabBarPct = Math.min(100, (lNum / gaugeDenom) * 100)
  const bufBarPct = Math.min(100 - liabBarPct, (bNum / gaugeDenom) * 100)
  const effMarkerPct = Math.min(100, (eNum / gaugeDenom) * 100)
  const eToLRatio = lNum > 0 ? (eNum / lNum).toFixed(3) : null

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
            Degraded Mode Risk &amp; Dangerous Positions Monitor
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            Authoritative{' '}
            <ContractLink
              contractId="cfdEngineLens"
              className="text-brand-peach underline decoration-brand-peach/55 underline-offset-2 hover:decoration-brand-peach"
            >
              CfdEngineLens
            </ContractLink>{' '}
            close &amp; liquidation previews against{' '}
            <ContractLink
              contractId="cfdEngineProtocolLens"
              className="text-brand-peach underline decoration-brand-peach/55 underline-offset-2 hover:decoration-brand-peach"
            >
              CfdEngineProtocolLens
            </ContractLink>{' '}
            cash solvency (<span className="font-mono">E &lt; L</span> latches degraded mode)
            {data?.observedBlock
              ? ` at block ${Number(data.observedBlock).toLocaleString('en-US')}`
              : ''}
          </p>
        </div>

        {pool && summary && statusMeta ? (
          <div className="flex flex-wrap items-center gap-2">
            <StatusPill tone={statusMeta.tone} label={statusMeta.label} />
            <StatusPill
              tone={summary.completeLiabilityCoverage ? 'live' : 'degraded'}
              label={
                summary.completeLiabilityCoverage
                  ? '100% of L scanned'
                  : `L scan: L ${formatBps(summary.longLiabilityCoverageBps, 1)} / S ${formatBps(summary.shortLiabilityCoverageBps, 1)}`
              }
            />
            <span className="border border-brand-border/30 bg-app-bg px-2.5 py-0.5 font-mono text-[11px] tabular-nums text-content-secondary">
              {pool.livePriceSource === 'pyth_hermes' ? 'Live Pyth' : 'On-Chain Mark'}{' '}
              <strong className="text-content-primary">{formatPrice(pool.livePrice)}</strong>
              {pool.markDriftBps != null && pool.markDriftBps !== 0
                ? ` (${formatSignedBps(pool.markDriftBps, 2)} vs mark)`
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
          title="Degraded-mode risk monitor unavailable"
          message={
            error?.message ??
            'Could not evaluate live CfdEngineLens close and liquidation solvency previews.'
          }
          onRetry={onRetry}
        />
      ) : (
        <div className="space-y-4">
          {/* Dynamic Operational Alert Banner */}
          {pool.degradedMode ? (
            <div
              role="alert"
              className="border border-brand-orange/50 bg-brand-orange/10 px-5 py-3.5 text-xs leading-5 text-brand-orange"
            >
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <strong className="font-mono text-sm uppercase tracking-wider">
                  Degraded Mode Latched — Recapitalization Shortfall{' '}
                  {formatCompactAssets(pool.recapitalizationShortfallAssets)}
                </strong>
                <span className="font-mono text-xs text-content-primary">
                  {summary.recoveryCandidateCount > 0
                    ? `${String(summary.recoveryCandidateCount)} single position close${summary.recoveryCandidateCount === 1 ? '' : 's'} can restore E ≥ L`
                    : 'No single position close restores E ≥ L alone'}
                </span>
              </div>
              <p className="mt-1 text-content-secondary">
                Blocked: new opens/increases, new LP deposit requests, and LP epoch settlements.
                Allowed: closes, liquidations, mark updates, unencumbered free-cash withdrawals,
                pending LP deposit self-cancellations, and owner{' '}
                <code className="font-mono text-[11px] text-content-primary">
                  recapitalizePool + clearDegradedMode()
                </code>{' '}
                once <span className="font-mono">E ≥ L</span>.
              </p>
            </div>
          ) : summary.singleTriggerCount > 0 ? (
            <div
              role="alert"
              className="flex flex-wrap items-center justify-between gap-2 border border-brand-orange/50 bg-brand-orange/10 px-5 py-3 text-xs text-brand-orange"
            >
              <span className="font-mono font-semibold">
                {String(summary.singleTriggerCount)} single position
                {summary.singleTriggerCount === 1 ? '' : 's'} can trigger degraded mode now
                {summary.closeTriggerCount > 0 || summary.liquidationTriggerCount > 0
                  ? ` (${String(summary.closeTriggerCount)} close · ${String(summary.liquidationTriggerCount)} liquidation)`
                  : ''}
              </span>
              {summary.nearTriggerCount > 0 ? (
                <span className="font-mono text-content-secondary">
                  + {String(summary.nearTriggerCount)} near-trigger position
                  {summary.nearTriggerCount === 1 ? '' : 's'} at ≥50% headroom or ±1–2% stress
                </span>
              ) : null}
            </div>
          ) : summary.collectiveExceedsHeadroom && summary.minClosesToExhaustHeadroom != null ? (
            <div
              role="status"
              className="flex flex-wrap items-center justify-between gap-2 border border-brand-yellow/45 bg-brand-yellow/10 px-5 py-3 text-xs text-brand-yellow"
            >
              <span className="font-mono font-semibold">
                Top {String(summary.minClosesToExhaustHeadroom)} winning positions closing together
                would exhaust headroom ({formatCompactAssets(summary.topExhaustionConsumedAssets)} /{' '}
                {formatCompactAssets(pool.headroomAssets)})
              </span>
              <span className="font-mono text-content-secondary">
                Approximate additive sum across sequential closes (actual path shifts depth &amp; L)
              </span>
            </div>
          ) : pool.status === 'buffer_constrained' || summary.nearTriggerCount > 0 ? (
            <div
              role="status"
              className="flex flex-wrap items-center justify-between gap-2 border border-brand-yellow/40 bg-brand-yellow/10 px-5 py-3 text-xs text-brand-yellow"
            >
              <span className="font-mono font-semibold">
                {pool.status === 'buffer_constrained'
                  ? `Buffer constrained: E is within ${formatBps(pool.settlementBufferBps, 2)} settlement buffer B (${formatCompactAssets(pool.settlementBufferAssets)}) of L`
                  : `${String(summary.nearTriggerCount)} position${summary.nearTriggerCount === 1 ? '' : 's'} near trigger (≥50% headroom or triggers at ±1–2% basket move)`}
              </span>
              <span className="font-mono text-content-secondary">
                No single position triggers degraded mode at live Pyth price
              </span>
            </div>
          ) : null}

          {/* Top Solvency & Liability Bar */}
          <Panel className="overflow-hidden">
            <div className="grid gap-6 p-5 lg:grid-cols-12 lg:items-center">
              {/* Left Focal Hero: Degraded Headroom (E - L) + E vs L / L+B Gauge */}
              <div className="space-y-3 lg:col-span-5 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <p className="text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
                    {pool.degradedMode || headroomNum < 0
                      ? 'Recapitalization Shortfall (L − E)'
                      : 'Degraded Headroom (E − L)'}
                  </p>
                  <span className="font-mono text-[11px] tabular-nums text-content-tertiary">
                    Buffer B = {formatBps(pool.settlementBufferBps, 2)} (
                    {formatCompactAssets(pool.settlementBufferAssets)})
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
                      ? formatCompactAssets(String(shortfallNum))
                      : formatSignedCompactAssets(pool.headroomAssets)}
                  </span>
                  {pool.headroomPctOfLiabilityBps != null ? (
                    <span className="font-mono text-xs tabular-nums text-content-secondary">
                      {formatSignedBps(pool.headroomPctOfLiabilityBps, 2)} of L
                      {eToLRatio ? ` (${eToLRatio}×)` : ''}
                    </span>
                  ) : null}
                </div>

                {/* E vs L and L + B Gauge */}
                <div className="space-y-1.5 pt-1">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-[11px] tabular-nums text-content-tertiary">
                    <span>
                      E{' '}
                      <strong className="text-content-primary">
                        {formatCompactAssets(pool.effectiveSolvencyAssets)}
                      </strong>
                    </span>
                    <span>
                      L{' '}
                      <strong className="text-brand-peach">
                        {formatCompactAssets(pool.maxLiabilityAssets)}
                      </strong>
                      {' · '}
                      L+B{' '}
                      <strong className="text-content-secondary">
                        {formatCompactAssets(String(lNum + bNum))}
                      </strong>
                    </span>
                  </div>
                  <div
                    className="relative h-3 w-full overflow-hidden border border-brand-border/25 bg-app-bg"
                    role="img"
                    aria-label="Effective solvency E compared to max liability L and buffer L plus B"
                  >
                    {liabBarPct > 0 ? (
                      <div
                        className="absolute inset-y-0 left-0 bg-brand-peach/75"
                        style={{ width: `${liabBarPct.toFixed(2)}%` }}
                        title={`Max Liability L: ${formatCompactAssets(pool.maxLiabilityAssets)}`}
                      />
                    ) : null}
                    {bufBarPct > 0 ? (
                      <div
                        className="absolute inset-y-0 bg-brand-yellow/75"
                        style={{
                          left: `${liabBarPct.toFixed(2)}%`,
                          width: `${Math.max(bufBarPct, 0.4).toFixed(2)}%`,
                        }}
                        title={`Settlement Buffer B: ${formatCompactAssets(pool.settlementBufferAssets)}`}
                      />
                    ) : null}
                    {eNum > lNum + bNum ? (
                      <div
                        className="absolute inset-y-0 bg-positive/60"
                        style={{
                          left: `${(liabBarPct + bufBarPct).toFixed(2)}%`,
                          width: `${Math.max(0, effMarkerPct - (liabBarPct + bufBarPct)).toFixed(2)}%`,
                        }}
                        title={`Headroom above L+B: ${formatCompactAssets(String(eNum - lNum - bNum))}`}
                      />
                    ) : null}
                    {/* Vertical marker for Effective Solvency E */}
                    <div
                      className={`absolute inset-y-0 w-0.5 ${
                        eNum < lNum ? 'bg-brand-orange' : 'bg-content-primary'
                      }`}
                      style={{ left: `calc(${effMarkerPct.toFixed(2)}% - 1px)` }}
                      title={`Effective Solvency E: ${formatCompactAssets(pool.effectiveSolvencyAssets)}`}
                    />
                  </div>
                  {/* Compact Gauge Legend */}
                  <div className="flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-[10px] text-content-tertiary">
                    <span className="inline-flex items-center gap-1">
                      <span className="inline-block h-2 w-2 bg-brand-peach/75" aria-hidden="true" />
                      L
                    </span>
                    <span className="inline-flex items-center gap-1">
                      <span className="inline-block h-2 w-2 bg-brand-yellow/75" aria-hidden="true" />
                      B ({formatBps(pool.settlementBufferBps, 2)})
                    </span>
                    <span className="inline-flex items-center gap-1">
                      <span className="inline-block h-2 w-2 bg-positive/60" aria-hidden="true" />
                      &gt; L+B
                    </span>
                    <span className="inline-flex items-center gap-1">
                      <span
                        className={`inline-block h-2.5 w-0.5 ${eNum < lNum ? 'bg-brand-orange' : 'bg-content-primary'}`}
                        aria-hidden="true"
                      />
                      E marker
                    </span>
                  </div>
                </div>

                <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-[11px] tabular-nums text-content-tertiary">
                  <span>
                    Pool{' '}
                    <strong className="text-content-primary">
                      {formatCompactAssets(pool.poolAssets)}
                    </strong>
                  </span>
                  <span>
                    Claims{' '}
                    <strong className="text-content-primary">
                      {formatCompactAssets(pool.totalTraderClaimsAssets)}
                    </strong>
                  </span>
                  <span>
                    Free{' '}
                    <strong className="text-positive">
                      {formatCompactAssets(pool.freeAssets)}
                    </strong>
                  </span>
                </div>
              </div>

              {/* Right Column: Side-by-Side Liability Balance + Collective Trigger Risk */}
              <div className="space-y-4 lg:col-span-7">
                {/* Side-by-side L_long vs L_short */}
                <div className="space-y-2">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-secondary">
                      Directional Liability Balance (L<sub>long</sub> vs L<sub>short</sub>)
                    </span>
                    <span className="tabular-nums text-content-tertiary">
                      L<sub>floor</sub>{' '}
                      <strong className="text-content-primary">
                        {formatCompactAssets(pool.liabilityFloorAssets)}
                      </strong>{' '}
                      ({floorPinnedPct.toFixed(1)}% of L pinned)
                    </span>
                  </div>

                  <div className="space-y-1.5 font-mono text-xs tabular-nums">
                    <div className="flex items-center gap-3">
                      <span className="w-12 shrink-0 text-[11px] font-semibold text-positive">
                        LONG
                      </span>
                      <div className="h-2 flex-1 overflow-hidden border border-brand-border/20 bg-app-bg">
                        <div
                          className="h-full bg-positive/75"
                          style={{ width: `${longSideWidthPct.toFixed(1)}%` }}
                        />
                      </div>
                      <span className="w-28 shrink-0 text-right font-semibold text-content-primary">
                        {formatCompactAssets(pool.longMaxProfitAssets)}
                      </span>
                    </div>
                    <div className="flex items-center gap-3">
                      <span className="w-12 shrink-0 text-[11px] font-semibold text-brand-orange">
                        SHORT
                      </span>
                      <div className="h-2 flex-1 overflow-hidden border border-brand-border/20 bg-app-bg">
                        <div
                          className="h-full bg-brand-orange/75"
                          style={{ width: `${shortSideWidthPct.toFixed(1)}%` }}
                        />
                      </div>
                      <span className="w-28 shrink-0 text-right font-semibold text-content-primary">
                        {formatCompactAssets(pool.shortMaxProfitAssets)}
                      </span>
                    </div>
                  </div>
                </div>

                {/* Collective Trigger Risk + Oracle Drift Ledger */}
                <dl className="divide-y divide-brand-border/15 border-t border-brand-border/15 font-mono text-xs">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 py-2">
                    <dt className="text-content-tertiary">
                      Collective Trigger Risk (sum headroom consumed)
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
                        {formatCompactAssets(summary.collectiveHeadroomConsumedAssets)}
                      </strong>{' '}
                      <span className="text-content-tertiary">
                        ({String(summary.clusterContributorCount)} pos · L{' '}
                        <span
                          className={
                            summary.collectiveLongExceedsHeadroom
                              ? 'font-semibold text-brand-orange'
                              : 'text-content-secondary'
                          }
                        >
                          {formatCompactAssets(summary.collectiveLongHeadroomConsumedAssets)}
                        </span>{' '}
                        / S{' '}
                        <span
                          className={
                            summary.collectiveShortExceedsHeadroom
                              ? 'font-semibold text-brand-orange'
                              : 'text-content-secondary'
                          }
                        >
                          {formatCompactAssets(summary.collectiveShortHeadroomConsumedAssets)}
                        </span>
                        )
                      </span>
                    </dd>
                  </div>

                  <div className="flex flex-wrap items-baseline justify-between gap-2 pt-2">
                    <dt className="text-content-tertiary">Live Pyth vs. On-Chain Mark</dt>
                    <dd className="text-right tabular-nums">
                      <strong className="text-content-primary">
                        {formatPrice(pool.livePrice)}
                      </strong>{' '}
                      <span className="text-content-tertiary">
                        vs. mark {formatPrice(pool.lastMarkPrice)}
                        {pool.markDriftBps != null
                          ? ` (${formatSignedBps(pool.markDriftBps, 2)})`
                          : ''}
                        {pool.livePricePublishTimeUtc
                          ? ` · ${formatTimeAgo(pool.livePricePublishTimeUtc)}`
                          : ''}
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
                  aria-label="Degraded mode risk views"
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
                      ? `Recovery & Close Impact (${String(summary.totalOpenPositions)})`
                      : `Trigger-Risk Positions (${String(riskyCount)})`}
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
                    Liability Anchors ({String(summary.anchorCount)})
                  </button>
                </SlidingGroup>

                <input
                  type="search"
                  value={search}
                  onChange={(e) => {
                    setSearch(e.target.value)
                    setPage(1)
                  }}
                  placeholder="Filter wallet or @handle…"
                  aria-label="Filter degraded risk monitor by wallet or Discord handle"
                  className="w-52 border border-brand-border/30 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                />
              </div>

              {/* Context-Specific Sub-Filters */}
              <div className="flex flex-wrap items-center justify-between gap-2">
                {activeTab === 'triggers' ? (
                  pool.degradedMode ? (
                    <SlidingGroup
                      role="group"
                      aria-label="Recovery impact"
                      indicatorClassName="border border-brand-peach/55 bg-brand-peach/15"
                      className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]"
                    >
                      {(
                        [
                          { id: 'all', label: `All Open (${String(summary.totalOpenPositions)})` },
                          {
                            id: 'restores',
                            label: `Restores E ≥ L (${String(summary.recoveryCandidateCount)})`,
                          },
                          {
                            id: 'worsens',
                            label: `Worsens Deficit (${String(worsensCount)})`,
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
                      aria-label="Trigger risk"
                      indicatorClassName="border border-brand-peach/55 bg-brand-peach/15"
                      className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]"
                    >
                      {(
                        [
                          { id: 'risky', label: `All Dangerous (${String(riskyCount)})` },
                          {
                            id: 'triggers_now',
                            label: `Triggers Now (${String(summary.singleTriggerCount)})`,
                          },
                          {
                            id: 'near',
                            label: `Near / ±1–2% (${String(summary.nearTriggerCount)})`,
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
                    aria-label="Position side"
                    indicatorClassName="border border-brand-peach/55 bg-brand-peach/15"
                    className="flex flex-wrap items-center gap-2 font-mono text-[11px]"
                  >
                    {(
                      [
                        {
                          id: 'all',
                          label: `All Sides (${String(anchorScopePositions.length)})`,
                        },
                        { id: 'long', label: `LONG (${String(longSideCount)})` },
                        { id: 'short', label: `SHORT (${String(shortSideCount)})` },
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
                      <span>Include &lt;10% of L ({String(summary.totalOpenPositions)} total)</span>
                    </label>
                  </SlidingGroup>
                )}

                <span className="font-mono text-[11px] tabular-nums text-content-tertiary">
                  Stress pass (±1% / ±2%): top {String(data.stressPassEvaluated)} by max profit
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
                          ? 'No open perpetual positions'
                          : !pool.degradedMode && triggerFilter === 'risky' && !search.trim()
                            ? 'No dangerous trigger positions'
                            : 'No matching positions for current filter'
                      }
                      message={
                        summary.totalOpenPositions === 0
                          ? 'All scanned Trading Accounts are currently flat on PLXY-PERP.'
                          : !pool.degradedMode && triggerFilter === 'risky' && !search.trim()
                            ? `None of the ${String(summary.totalOpenPositions)} open position${summary.totalOpenPositions === 1 ? '' : 's'} can trigger degraded mode now or within ±1–2% stress / ≥50% headroom. Switch to Liability Anchors to inspect positions pinning L.`
                            : 'Try switching sub-filters or clearing your search filter.'
                      }
                    />
                  </div>
                ) : (
                  <>
                    <div className="overflow-x-auto">
                      <table className="w-full text-left text-xs">
                        <caption className="sr-only">
                          Open positions ranked by post-close and liquidation degraded-mode risk
                        </caption>
                        <thead className="border-b border-brand-border/25 bg-app-bg/50 text-[11px] font-medium text-content-secondary">
                          <tr>
                            <th scope="col" className="whitespace-nowrap py-2.5 pl-4 pr-2.5 sm:pl-5">
                              Account
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5">
                              Side / Size
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              Margin / uPnL (USDG)
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              Outflow (USDG)
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              Post-Close Headroom
                            </th>
                            <th
                              scope="col"
                              className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right sm:pr-5"
                            >
                              Risk &amp; Action
                            </th>
                          </tr>
                        </thead>
                        <tbody>
                          {visibleTriggerPositions.map((pos) => {
                          const badge = triggerRiskBadge(pos, pool.degradedMode)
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
                              (pos.closeTriggersDegradedMode ||
                                pos.liquidationTriggersDegradedMode)) ||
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
                                <TraderIdentity
                                  address={pos.account}
                                  discordUsername={pos.discordUsername}
                                />
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 font-mono tabular-nums">
                                <div className="flex items-center gap-1.5">
                                  <SideBadge side={pos.side} />
                                  <span className="font-semibold text-content-primary">
                                    {formatSizeCompact(pos.size)}
                                  </span>
                                </div>
                                <div className="mt-0.5 text-[10px] text-content-tertiary">
                                  ${formatCellAssets(pos.notionalAssets)} not.
                                </div>
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                <div className="text-content-primary">
                                  {formatCellAssets(pos.marginAssets)}
                                </div>
                                <div
                                  className={`text-[11px] font-semibold ${
                                    pnlNum > 0
                                      ? 'text-positive'
                                      : pnlNum < 0
                                        ? 'text-brand-orange'
                                        : 'text-content-tertiary'
                                  }`}
                                >
                                  {formatCellSignedAssets(pos.unrealizedPnlAssets)}
                                </div>
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                <div className="font-semibold text-content-primary">
                                  {pos.closePreviewValid || isLiqOnlyTrigger
                                    ? formatCellAssets(displayOutflow)
                                    : '—'}
                                </div>
                                {deferredNum > 0 ? (
                                  <div className="text-[10px] font-semibold text-brand-orange">
                                    +{formatCellAssets(pos.deferredPayoutAssets)} def.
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
                                    ? formatCellSignedAssets(displayHeadroomAfter)
                                    : '—'}
                                </div>
                                {pos.closePreviewValid ? (
                                  <div className="text-[10px]">
                                    {headroomDeltaNum >= 0 ? (
                                      <span className="text-positive">
                                        Improves ({formatCellSignedAssets(pos.headroomDeltaAssets)})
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
                                        {formatBps(pos.shareOfHeadroomConsumedBps, 1)} used
                                      </span>
                                    )}
                                  </div>
                                ) : null}
                              </td>
                              <td className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right sm:pr-5">
                                <div className="inline-flex flex-col items-end gap-0.5">
                                  <StatusPill tone={badge.tone} label={badge.label} />
                                  <span className="font-mono text-[10px] tabular-nums text-content-tertiary">
                                    {badge.detail
                                      ? `${actionLabel(pos.actionType)} · ${badge.detail}`
                                      : pos.liquidatableNow && pos.actionType === 'close'
                                        ? 'Close · Liquidatable'
                                        : actionLabel(pos.actionType)}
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
                      label={pool.degradedMode ? 'Recovery positions' : 'Trigger-risk positions'}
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
                      title="No matching liability anchors"
                      message={
                        !showAllInAnchors
                          ? 'No open position currently holds ≥10% of protocol max liability L on the selected side. Enable "Include <10% of L" to view smaller positions.'
                          : 'Try switching side filters or clearing your search query.'
                      }
                    />
                  </div>
                ) : (
                  <>
                    <div className="overflow-x-auto">
                      <table className="w-full text-left text-xs">
                        <caption className="sr-only">
                          Open positions ranked by maxProfitAssets liability envelope
                        </caption>
                        <thead className="border-b border-brand-border/25 bg-app-bg/50 text-[11px] font-medium text-content-secondary">
                          <tr>
                            <th scope="col" className="whitespace-nowrap py-2.5 pl-4 pr-2.5 sm:pl-5">
                              Account
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5">
                              Side
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              Max Profit Env. (USDG)
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              % of Side L
                            </th>
                            <th scope="col" className="whitespace-nowrap px-2.5 py-2.5 text-right">
                              Margin / uPnL (USDG)
                            </th>
                            <th
                              scope="col"
                              className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right sm:pr-5"
                            >
                              Headroom if Closed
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
                                <TraderIdentity
                                  address={pos.account}
                                  discordUsername={pos.discordUsername}
                                />
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 font-mono">
                                <div className="flex items-center gap-1.5">
                                  <SideBadge side={pos.side} />
                                  {pos.isLiabilityAnchor ? (
                                    <span className="text-[10px] font-semibold text-brand-peach">
                                      Anchor
                                    </span>
                                  ) : null}
                                </div>
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                <div className="font-semibold text-content-primary">
                                  {formatCellAssets(pos.maxProfitAssets)}
                                </div>
                                <div className="text-[10px] text-content-tertiary">
                                  {formatBps(pos.maxProfitShareOfLiabilityBps, 1)} of L
                                </div>
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                <div className="font-semibold text-content-primary">
                                  {formatBps(pos.maxProfitShareOfSideBps, 1)}
                                </div>
                                <div className="ml-auto mt-1 h-1.5 w-20 overflow-hidden bg-app-bg">
                                  <div
                                    className={
                                      pos.side === 'long'
                                        ? 'h-full bg-positive/75'
                                        : 'h-full bg-brand-orange/75'
                                    }
                                    style={{ width: `${sideSharePct.toFixed(1)}%` }}
                                  />
                                </div>
                              </td>
                              <td className="whitespace-nowrap px-2.5 py-2.5 text-right font-mono tabular-nums">
                                <div className="text-content-primary">
                                  {formatCellAssets(pos.marginAssets)}
                                </div>
                                <div
                                  className={`text-[11px] font-semibold ${
                                    pnlNum > 0
                                      ? 'text-positive'
                                      : pnlNum < 0
                                        ? 'text-brand-orange'
                                        : 'text-content-tertiary'
                                  }`}
                                >
                                  {formatCellSignedAssets(pos.unrealizedPnlAssets)}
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
                                      ? formatCellSignedAssets(pos.headroomAfterCloseAssets)
                                      : '—'}
                                  </span>
                                  {pos.resolvesDegradedMode ? (
                                    <StatusPill tone="live" label="Restores E ≥ L" />
                                  ) : pos.closePreviewValid ? (
                                    <span
                                      className={`text-[10px] ${
                                        headroomDeltaNum > 0
                                          ? 'text-positive'
                                          : headroomDeltaNum < 0
                                            ? 'text-brand-orange'
                                            : 'text-content-tertiary'
                                      }`}
                                    >
                                      Δ {formatCellSignedAssets(pos.headroomDeltaAssets)}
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
                      label="Liability anchors"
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
