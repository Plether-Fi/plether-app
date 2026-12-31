import { useMessages } from '../i18n/transaction'
import messages from '../i18n/transaction/en.json'

export interface RevertReasonSummaryProps {
  contractError?: string | null
  revertMessage?: string | null
  revertSelector?: string | null
  compact?: boolean
}

/**
 * Displays both the localized explanation and the original Solidity error
 * identifier (or 4-byte selector fallback) for reverted UserOperations in Insights.
 */
export function RevertReasonSummary({
  contractError,
  revertMessage,
  revertSelector,
  compact = false,
}: RevertReasonSummaryProps) {
  const i18n = useMessages()
  if (!contractError && !revertMessage && !revertSelector) return null

  // Match Plether.AA.ContractErrors by the decoded identifier, never the prose.
  const key = 'transaction.revert.' + (contractError ?? '')
  const explanation = Object.hasOwn(messages, key)
    ? i18n.locale === 'en' && i18n.assetSymbol === 'USDG' && revertMessage
      ? revertMessage
      : i18n.t(key as keyof typeof messages, { assetSymbol: i18n.assetSymbol })
    : i18n.t('transaction.revertUnknown')

  return (
    <div className={`min-w-0 whitespace-normal font-sans wrap-anywhere ${compact ? 'space-y-1' : 'space-y-1.5'}`}>
      <p className="max-w-3xl text-xs leading-5 text-content-secondary">{explanation}</p>
      {contractError || revertSelector ? (
        <div className="flex flex-wrap items-center gap-1.5 font-mono text-xs">
          {contractError ? (
            <code
              className="border border-brand-orange/35 bg-brand-orange/10 px-1.5 py-0.5 max-w-full break-all text-brand-orange"
              dir="ltr"
              title={contractError}
            >
              {contractError}
            </code>
          ) : null}
          {revertSelector ? (
            <code
              className="border border-brand-border/30 bg-surface-panel px-1.5 py-0.5 text-content-tertiary"
              dir="ltr"
              title={i18n.t('transaction.period4ByteRevertSelector', { revertSelector })}
            >
              {revertSelector}
            </code>
          ) : null}
        </div>
      ) : null}
    </div>
  )
}
