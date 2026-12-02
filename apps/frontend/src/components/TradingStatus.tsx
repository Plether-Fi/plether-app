import { useState } from 'react'
import {
  readinessChecks,
  readinessMessage,
  readinessWorkers,
  refreshReadiness,
  useTradingReadiness,
  type ReadinessAction,
  type ReadinessStatus,
} from '../perps-aa/readiness'
import { getInsightsInfraUrl, getInsightsKeepersUrl } from '../utils/insights'
import { InsightsLinkButton } from './ui'

const ACTION_ROWS: readonly { action: ReadinessAction; label: string }[] = [
  { action: 'deposit', label: 'Deposit' },
  { action: 'open', label: 'Open' },
  { action: 'close', label: 'Close' },
  { action: 'protection', label: 'TP/SL' },
]

const WORKER_NAMES: Record<string, string> = {
  alto: 'Bundler executors',
  keeper: 'Trade keeper',
  oracle: 'Oracle updater',
  liquidation: 'Liquidation worker',
  protection: 'Protection worker',
  lp_settlement: 'LP settlement',
}

function summarizeActionStatus(
  snapshot: ReturnType<typeof useTradingReadiness>,
  action: ReadinessAction,
): ReadinessStatus {
  const checks = readinessChecks(snapshot, action)
  if (checks.some(c => c.status === 'blocked')) return 'blocked'
  if (checks.some(c => c.status !== 'ready')) return 'unknown'
  return 'ready'
}

export function TradingStatus({ action = 'open' }: { action?: ReadinessAction }) {
  const snapshot = useTradingReadiness(true)
  const checks = readinessChecks(snapshot, action)
  const issues = checks.filter(c => c.status !== 'ready' || c.reason === 'FUNDING_LOW')
  const blocked = issues.some(c => c.status === 'blocked')
  const fundingIssues = readinessWorkers(snapshot).filter(c => c.status !== 'ready' || c.reason !== 'READY')
  // Status refreshes must not remount the panel or undo the user's toggle.
  const [expanded, setExpanded] = useState(issues.length > 0 || fundingIssues.length > 0)

  const summaryStatus = blocked
    ? 'temporarily unavailable'
    : issues.length
      ? 'unverified'
      : fundingIssues.length
        ? 'ready (worker warnings)'
        : 'ready'

  const toneBorder = blocked
    ? 'border-l-brand-orange'
    : issues.length > 0 || fundingIssues.length > 0
      ? 'border-l-warning'
      : 'border-l-positive'

  const dotTone = blocked
    ? 'bg-brand-orange'
    : issues.length > 0 || fundingIssues.length > 0
      ? 'bg-warning'
      : 'bg-positive'

  return (
    <details
      open={expanded}
      onToggle={event => {
        setExpanded(event.currentTarget.open)
      }}
      className={`group border border-brand-border/25 border-l-2 bg-app-bg text-sm ${toneBorder}`}
      aria-live="polite"
    >
      <summary className="flex cursor-pointer list-none items-center justify-between gap-3 px-4 py-3 [&::-webkit-details-marker]:hidden">
        <span className="flex min-w-0 items-center gap-2.5">
          <span className={`h-2 w-2 shrink-0 rounded-full ${dotTone}`} aria-hidden="true" />
          <span className="font-semibold text-content-primary">
            {`Trading status — ${summaryStatus}`}
          </span>
        </span>
        <span className="flex shrink-0 items-center gap-2 text-xs text-content-secondary">
          <span className="hidden sm:inline">{expanded ? 'Hide details' : 'Details'}</span>
          <span
            aria-hidden="true"
            className="text-[10px] leading-none text-[#FFAB96] transition-transform group-open:rotate-180"
          >
            ▼
          </span>
        </span>
      </summary>

      <div className="space-y-3 border-t border-brand-border/15 px-4 py-3.5 text-xs text-content-secondary">
        <div className="grid grid-cols-2 gap-2 sm:grid-cols-4" aria-label="Action readiness">
          {ACTION_ROWS.map(({ action: rowAction, label }) => {
            const status = summarizeActionStatus(snapshot, rowAction)
            const pillClass =
              status === 'ready'
                ? 'border-positive/30 bg-positive/10 text-positive'
                : status === 'blocked'
                  ? 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange'
                  : 'border-brand-border/25 bg-surface-panel/60 text-content-secondary'
            const rowDot =
              status === 'ready'
                ? 'bg-positive'
                : status === 'blocked'
                  ? 'bg-brand-orange'
                  : 'bg-warning'
            const statusText =
              status === 'ready' ? 'Ready' : status === 'blocked' ? 'Unavailable' : 'Unverified'
            return (
              <div
                key={rowAction}
                className="flex min-w-0 flex-wrap items-center justify-between gap-x-2 gap-y-1 border border-brand-border/15 bg-surface-panel/40 px-2.5 py-2"
              >
                <span className="font-medium text-content-primary">{label}</span>
                <span className={`inline-flex shrink-0 items-center gap-1 border px-1.5 py-0.5 text-[10px] font-semibold uppercase ${pillClass}`}>
                  <span className={`h-1.5 w-1.5 rounded-full ${rowDot}`} aria-hidden="true" />
                  {statusText}
                </span>
              </div>
            )
          })}
        </div>

        <div className="space-y-1.5 leading-5">
          {issues.length ? (
            [...new Set(issues.map(c => c.reason))].map(reason => (
              <p key={reason} className={blocked ? 'text-brand-peach' : 'text-warning'}>
                {readinessMessage(reason)}
              </p>
            ))
          ) : (
            <p>No known blocker. Readiness does not guarantee execution.</p>
          )}
          {blocked && !snapshot?.enforcementEnabled && (
            <p>Observation mode: this status does not prevent signing.</p>
          )}
        </div>

        {fundingIssues.length > 0 && (
          <div className="space-y-2 border border-warning/35 bg-warning-bg p-3">
            <div className="flex flex-wrap items-center justify-between gap-2">
              <span className="font-semibold text-warning">Worker funding</span>
              <InsightsLinkButton
                href={getInsightsKeepersUrl()}
                size="xs"
                ariaLabel="View permissionless keepers on Plether Insights"
              />
            </div>
            <div className="space-y-1">
              {fundingIssues.map(c => (
                <p key={c.component}>
                  <span className="font-medium text-content-primary">{WORKER_NAMES[c.component]}:</span>{' '}
                  {readinessMessage(c.reason)}
                </p>
              ))}
            </div>
            <p className="text-[11px]">
              Background-worker warnings do not automatically prevent trading or closing positions.
            </p>
          </div>
        )}

        <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2.5">
          <div className="flex flex-wrap items-center gap-x-2.5 gap-y-1">
            <span className="tabular-nums">
              {snapshot
                ? `Last checked: ${new Date(snapshot.observedAt).toLocaleTimeString()}.`
                : 'No fresh observation.'}
            </span>
            <button
              type="button"
              className="font-medium text-[#FFAB96] transition-colors hover:text-content-primary hover:underline hover:underline-offset-4"
              onClick={() => {
                void refreshReadiness(true)
              }}
            >
              Refresh
            </button>
          </div>
          <InsightsLinkButton
            href={getInsightsInfraUrl()}
            size="xs"
            ariaLabel="Open infrastructure health on Plether Insights"
          />
        </div>

        <p className="text-[11px] text-content-secondary/80">
          Current service status does not explain historical transaction failures.
        </p>
      </div>
    </details>
  )
}
