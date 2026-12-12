import { useEffect, useState } from 'react'
import type { PositionProtection } from '../contracts/positionProtection'
import { PERPS_TERMINAL_REASON_LABELS } from '../contracts/perpsOrderV3'
import { currentProtectionObservation, PROTECTION_EXECUTION_COPY, type ProtectionExecutionReport } from '../utils/protectionExecution'
import { PERPS_CHAIN_ID } from '../contracts/perpsAddresses'
import { getExplorerTxUrl } from '../utils/explorer'
import { TransactionHashLink } from './ui'

export function ProtectionExecutionNotice({ protection, report, loading, error, onRefresh }: {
  protection: PositionProtection
  report?: ProtectionExecutionReport
  loading?: boolean
  error?: boolean
  onRefresh?: () => void
}) {
  const [now, setNow] = useState(Date.now)
  useEffect(() => {
    const timer = window.setInterval(() => { setNow(Date.now()) }, 1_000)
    return () => { window.clearInterval(timer) }
  }, [])
  const observation = error ? undefined : currentProtectionObservation(report, protection, now)
  const copy = observation ? PROTECTION_EXECUTION_COPY[observation.reason] : undefined
  const transaction = observation?.transactionHash
  const unavailableTitle = loading ? 'Checking automatic execution…' : error ? 'Unable to refresh execution status' : report?.observation ? 'Execution status is out of date' : 'Automatic execution status unavailable'
  const title = transaction
    ? observation.transactionAction === 'prune' ? 'Queue cleanup awaiting confirmation' : observation.transactionAction === 'retry' ? 'Retry awaiting confirmation' : 'Trigger transaction awaiting confirmation'
    : copy?.title ?? unavailableTitle
  const unavailableBody = protection.status === 2
    ? 'There is no recent worker check for this TP/SL yet. We cannot confirm that automatic execution is running. Your on-chain TP/SL is shown above.'
    : 'There is no recent worker check matching this close attempt. We cannot confirm that automatic execution is running. Your on-chain TP/SL is shown above.'
  const body = transaction
    ? 'The worker is waiting for this transaction to confirm. This does not yet mean your position has closed.'
    : copy?.body ?? (loading ? 'Reading the latest worker check. Your on-chain TP/SL is shown above.' : unavailableBody)
  const isHealthyMonitoring = !loading && !error && !transaction && observation?.reason === 'monitoring'
  const isWarning = !observation || ['operator-required', 'execution-disabled', 'check-failed', 'oracle-unavailable'].includes(observation.reason)

  if (isHealthyMonitoring) {
    return (
      <section
        aria-label="Automatic execution status"
        className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1.5 border border-brand-border/15 bg-[#250917]/30 px-3.5 py-2.5 text-xs"
      >
        <div role="status" aria-live="polite" className="flex flex-wrap items-center gap-x-2 gap-y-0.5 text-content-secondary">
          <span className="h-1.5 w-1.5 shrink-0 rounded-full bg-positive" aria-hidden="true" />
          <span className="font-medium text-content-primary">{title}</span>
          <span>
            · Checked <time dateTime={observation.checkedAt} className="tabular-nums text-content-primary">{new Date(observation.checkedAt).toLocaleTimeString('en-US')}</time> (advisory)
          </span>
        </div>
        {onRefresh ? (
          <button
            type="button"
            className="group shrink-0 cursor-pointer text-xs font-medium text-[#FFAB96] transition-colors hover:text-content-primary"
            onClick={onRefresh}
          >
            <span className="button-underline-label">Refresh execution status</span>
          </button>
        ) : null}
      </section>
    )
  }

  return <section
    aria-label="Automatic execution status"
    className={`border border-brand-border/20 border-l-2 p-3.5 ${isWarning ? 'border-l-[#F7D977] bg-[#F7D977]/5' : 'border-l-[#FFAB96]/60 bg-[#250917]/40'}`}
  >
    <div role="status" aria-live="polite">
      <p className={`text-xs font-semibold ${isWarning ? 'text-[#F7D977]' : 'text-content-primary'}`}>{title}</p>
      <p className="mt-1 text-xs leading-5 text-content-secondary">{body}</p>
    </div>
    {observation ? <div className="mt-2 space-y-1 text-xs text-content-secondary">
      {observation.outcomeReason !== undefined ? <p>Last close outcome: {PERPS_TERMINAL_REASON_LABELS[observation.outcomeReason] ?? 'Unknown failure'}</p> : null}
      <p>Last worker check: <time dateTime={observation.checkedAt} className="tabular-nums">{new Date(observation.checkedAt).toLocaleTimeString('en-US')}</time> · advisory, not an execution guarantee</p>
      {transaction ? (
        <div className="mt-1 flex flex-wrap items-center gap-1.5">
          <span>Pending transaction:</span>
          <TransactionHashLink
            hash={transaction}
            href={getExplorerTxUrl(PERPS_CHAIN_ID, transaction)}
            size="sm"
            tone="secondary"
            ariaLabel="View pending transaction on Plether Insights"
          />
        </div>
      ) : null}
    </div> : null}
    {!loading && onRefresh ? (
      <button
        type="button"
        className="group mt-2 cursor-pointer text-xs font-medium text-[#FFAB96] transition-colors hover:text-content-primary"
        onClick={onRefresh}
      >
        <span className="button-underline-label">Refresh execution status</span>
      </button>
    ) : null}
  </section>
}
