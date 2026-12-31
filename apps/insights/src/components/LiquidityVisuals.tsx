import { useMessages } from '../i18n/liquidity'
import { useState } from 'react'
import { Link } from 'react-router-dom'
import type { LpSettlementRecord, ReturnReportAudit } from '../api'
import {
  classifyReportBlock,
  classifySettlementBlock,
  computeResidualAccuracy,
  type ContinuityBlock,
  type ContinuityLevel,
} from '../utils/liquidityVisuals'
import { StatusPill } from './StatusPill'

function blockBgClass(level: ContinuityLevel, selected: boolean): string {
  const ring = selected ? ' ring-1 ring-content-primary ring-offset-1 ring-offset-app-bg' : ''
  switch (level) {
    case 'clear':
      return `bg-positive/85 hover:bg-positive${ring}`
    case 'warning':
      return `bg-brand-yellow/85 hover:bg-brand-yellow${ring}`
    case 'blocked':
      return `bg-brand-orange/90 hover:bg-brand-orange${ring}`
    case 'unknown':
      return `bg-content-tertiary/40 hover:bg-content-tertiary/65${ring}`
  }
}

export function SettlementContinuityStrip({
  settlements,
  reports,
}: {
  settlements: LpSettlementRecord[]
  reports?: ReturnReportAudit[]
}) {
  const i18n = useMessages()
  const mode = settlements.length > 0 ? 'settlements' : reports && reports.length > 0 ? 'reports' : 'empty'

  const blocks: ContinuityBlock[] =
    mode === 'settlements'
      ? [...settlements].reverse().map((row) => {
          const flags: string[] = []
          if (row.seniorBacklog) flags.push(i18n.t('analytics.seniorBacklog'))
          if (row.juniorBacklog) flags.push(i18n.t('analytics.juniorBacklog'))
          if (row.entriesDeferred) flags.push(i18n.t('liquidity.deferred'))
          if (row.replacementCount > 0)
            flags.push(i18n.t('liquidity.replaced', { replacementCount: i18n.fmt.number(row.replacementCount) }))
          const latency =
            row.confirmationLatencySeconds != null
              ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(row.confirmationLatencySeconds) })
              : '—'
          return {
            id: `${String(row.epoch)}-${row.txHash ?? row.createdAt}`,
            label: i18n.t('liquidity.epochEpoch', { epoch: i18n.fmt.number(row.epoch) }),
            level: classifySettlementBlock(row),
            detail: `${i18n.code(row.status)} · ${latency}${flags.length > 0 ? ` · ${flags.join(', ')}` : i18n.t('liquidity.clean2')}`,
            timestamp: row.confirmedAt ?? row.createdAt,
            epoch: row.epoch,
          }
        })
      : mode === 'reports' && reports
        ? [...reports].reverse().map((rep) => {
            const exact = rep.unexplainedUsdg === '0' || rep.unexplainedPp === 0
            return {
              id: `${rep.startBlockNumber}-${rep.endBlockNumber}`,
              label: i18n.t('liquidity.blocksStartblocknumberEndblocknumber', {
                startBlockNumber: i18n.fmt.number(BigInt(rep.startBlockNumber)),
                endBlockNumber: i18n.fmt.number(BigInt(rep.endBlockNumber)),
              }),
              level: classifyReportBlock(rep),
              detail: exact
                ? i18n.t('liquidity.schemaVExact000Residual', { schemaVersion: String(rep.schemaVersion) })
                : i18n.t('liquidity.schemaVResidual', {
                    schemaVersion: String(rep.schemaVersion),
                    unexplainedUsdg: i18n.fmt.formatCompactAssets(rep.unexplainedUsdg),
                  }),
              timestamp: rep.updatedAt,
            }
          })
        : []

  const [selectedId, setSelectedId] = useState<string | null>(null)
  if (blocks.length === 0) return null

  const activeBlock = blocks.find((b) => b.id === selectedId) ?? blocks[blocks.length - 1]
  const clearCount = blocks.filter((b) => b.level === 'clear').length
  const warnCount = blocks.filter((b) => b.level === 'warning').length
  const blockedCount = blocks.filter((b) => b.level === 'blocked').length

  return (
    <div className="space-y-3 border border-brand-border/25 bg-app-bg p-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div className="flex flex-wrap items-center gap-2">
          <span className="text-xs font-semibold uppercase tracking-kicker text-content-secondary">
            {mode === 'settlements'
              ? i18n.t('liquidity.epochSettlementContinuity')
              : i18n.t('liquidity.attributionReportContinuity')}
          </span>
          <span className="font-mono text-xs text-content-tertiary">
            {i18n.t(mode === 'settlements' ? 'liquidity.recentEpochs' : 'liquidity.recentReports', {
              count: blocks.length,
            })}
          </span>
        </div>

        <div className="flex flex-wrap items-center gap-3 font-mono text-xs tabular-nums">
          <span className="inline-flex items-center gap-1.5 text-positive">
            <span className="h-2 w-2 rounded-full bg-positive" aria-hidden="true" />
            {i18n.t('liquidity.clear', { clearCount })}
          </span>
          <span className="inline-flex items-center gap-1.5 text-brand-yellow">
            <span className="h-2 w-2 rounded-full bg-brand-yellow" aria-hidden="true" />
            {i18n.t('liquidity.warn', { warnCount })}
          </span>
          <span className="inline-flex items-center gap-1.5 text-brand-orange">
            <span className="h-2 w-2 rounded-full bg-brand-orange" aria-hidden="true" />
            {i18n.t('liquidity.blocked', { blockedCount })}
          </span>
        </div>
      </div>

      <div
        className="flex h-7 w-full items-stretch gap-1"
        role="group"
        aria-label={
          mode === 'settlements'
            ? i18n.t('liquidity.epochSettlementContinuityClearWarningsBlocked', {
                clearCount: i18n.fmt.number(clearCount),
                warnCount: i18n.fmt.number(warnCount),
                blockedCount: i18n.fmt.number(blockedCount),
              })
            : i18n.t('liquidity.attributionReportContinuityClearWarningsBlocked', {
                clearCount: i18n.fmt.number(clearCount),
                warnCount: i18n.fmt.number(warnCount),
                blockedCount: i18n.fmt.number(blockedCount),
              })
        }
      >
        {blocks.map((block) => {
          const isSelected = activeBlock.id === block.id
          const className = `min-w-1.5 flex-1 cursor-pointer transition-colors ${blockBgClass(block.level, isSelected)}`
          if (block.epoch != null) {
            return (
              <Link
                key={block.id}
                to={`/liquidity/epochs/${String(block.epoch)}`}
                onMouseEnter={() => { setSelectedId(block.id) }}
                onFocus={() => { setSelectedId(block.id) }}
                aria-label={`${block.label}: ${block.detail}`}
                title={`${block.label} · ${block.detail}`}
                className={className}
              />
            )
          }
          return (
            <button
              key={block.id}
              type="button"
              onMouseEnter={() => { setSelectedId(block.id) }}
              onFocus={() => { setSelectedId(block.id) }}
              onClick={() => { setSelectedId(block.id) }}
              aria-label={`${block.label}: ${block.detail}`}
              title={`${block.label} · ${block.detail}`}
              className={className}
            />
          )
        })}
      </div>

      <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2 text-xs">
        <div className="flex flex-wrap items-center gap-x-2 gap-y-0.5 font-mono">
          {activeBlock.epoch != null ? (
            <Link
              to={`/liquidity/epochs/${String(activeBlock.epoch)}`}
              className="font-semibold text-brand-peach hover:underline"
            >
              {activeBlock.label} →
            </Link>
          ) : (
            <span className="font-semibold text-content-primary">{activeBlock.label}</span>
          )}
          <span className="text-content-tertiary">·</span>
          <span className="text-content-secondary">{activeBlock.detail}</span>
        </div>
        <span className="font-mono text-xs text-content-tertiary">{i18n.fmt.formatUtc(activeBlock.timestamp)}</span>
      </div>
    </div>
  )
}

export function ResidualAccuracyMeter({ report }: { report: ReturnReportAudit }) {
  const i18n = useMessages()
  const accuracy = computeResidualAccuracy(report)

  if (!accuracy.available) {
    return <span className="font-mono text-xs text-content-tertiary">—</span>
  }

  const residualSevere = accuracy.residualPct != null && accuracy.residualPct >= 5

  return (
    <div className="min-w-44 space-y-1.5">
      <div className="flex items-center justify-between gap-2">
        {accuracy.exact ? (
          <StatusPill tone="ready" label={i18n.t('liquidity.exact000')} />
        ) : (
          <StatusPill
            tone={residualSevere ? 'blocked' : 'degraded'}
            label={i18n.fmt.formatCompactAssets(report.unexplainedUsdg)}
          />
        )}
        <span className="font-mono text-xs tabular-nums text-content-secondary">
          {accuracy.attributedPct != null ? i18n.fmt.percent(accuracy.attributedPct, 2) : '—'}
        </span>
      </div>

      <div
        className="flex h-1.5 w-full overflow-hidden bg-app-bg ring-1 ring-inset ring-brand-border/20"
        role="meter"
        aria-label={i18n.t('liquidity.attributionAccuracyAttributed', {
          state: accuracy.attributedPct != null ? i18n.fmt.decimal(accuracy.attributedPct, 2) : '0',
        })}
        aria-valuemin={0}
        aria-valuemax={100}
        aria-valuenow={accuracy.attributedPct != null ? Math.round(accuracy.attributedPct) : 0}
      >
        {accuracy.attributedPct != null && accuracy.attributedPct > 0 ? (
          <div
            className="bg-positive"
            style={{ width: `${String(accuracy.attributedPct)}%` }}
          />
        ) : null}
        {!accuracy.exact && accuracy.residualPct != null && accuracy.residualPct > 0 ? (
          <div
            className={residualSevere ? 'bg-brand-orange' : 'bg-brand-yellow'}
            style={{ width: `${String(accuracy.residualPct)}%`, minWidth: 'var(--space-4)' }}
          />
        ) : null}
      </div>
    </div>
  )
}
