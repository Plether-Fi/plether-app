export interface RevertReasonSummaryProps {
  contractError?: string | null
  revertMessage?: string | null
  revertSelector?: string | null
  compact?: boolean
}

/**
 * Displays both the plain-English explanation and the original Solidity error
 * identifier (or 4-byte selector fallback) for reverted UserOperations in Insights.
 */
export function RevertReasonSummary({
  contractError,
  revertMessage,
  revertSelector,
  compact = false,
}: RevertReasonSummaryProps) {
  if (!contractError && !revertMessage && !revertSelector) return null

  return (
    <div className={compact ? 'space-y-1.5 whitespace-normal font-sans' : 'space-y-1.5 whitespace-normal font-sans'}>
      {revertMessage ? (
        <p className="max-w-3xl text-xs leading-5 text-content-secondary">
          {revertMessage}
        </p>
      ) : null}
      {contractError || revertSelector ? (
        <div className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]">
          {contractError ? (
            <code
              className="border border-brand-orange/35 bg-brand-orange/10 px-1.5 py-0.5 text-brand-orange break-words"
              title={contractError}
            >
              {contractError}
            </code>
          ) : null}
          {revertSelector ? (
            <code
              className="border border-brand-border/30 bg-surface-panel px-1.5 py-0.5 text-content-tertiary"
              title={`4-byte revert selector ${revertSelector}`}
            >
              {revertSelector}
            </code>
          ) : null}
        </div>
      ) : null}
    </div>
  )
}
