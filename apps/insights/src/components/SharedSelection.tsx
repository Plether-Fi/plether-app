import { useMessages } from '../i18n/sharing'
import type { ShareCardOption } from '../share/types'
import { cardLabel, previewText } from '../i18n/sharing/presentation'

// Put the linked period or parameter above the page's ordinary live dashboard.
// Never replace a missing selection with the first card in the list.
export function SharedSelection({ card, loading, unavailable }: {
  card?: ShareCardOption
  loading?: boolean
  unavailable: string
}) {
  const i18n = useMessages(card && 'assetSymbol' in card.data ? card.data.assetSymbol : undefined)
  if (loading && !card) return null
  return (
    <section
      aria-label={i18n.t('analytics.sharedSelection')}
      className="space-y-2 border border-brand-border/30 bg-surface-panel p-4 sm:p-5"
    >
      <h2 className="text-sm font-semibold text-content-secondary">
        {card ? cardLabel(i18n, card) : i18n.t('analytics.sharedSelectionUnavailable')}
      </h2>
      <p className="break-words text-base leading-6 text-content-primary tabular-nums">
        {card ? previewText(i18n, card) : unavailable}
      </p>
    </section>
  )
}
