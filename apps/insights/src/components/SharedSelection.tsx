import type { ShareCardOption } from '../share/types'
import { cardText } from '../share/render'

// Put the linked period or parameter above the page's ordinary live dashboard.
// Never replace a missing selection with the first card in the list.
export function SharedSelection({ card, loading, unavailable }: {
  card?: ShareCardOption
  loading?: boolean
  unavailable: string
}) {
  if (loading && !card) return null
  return (
    <section aria-label="Shared selection" className="space-y-2 border border-brand-border/30 bg-surface-panel p-4 sm:p-5">
      <h2 className="text-sm font-semibold text-content-secondary">
        {card ? card.label : 'Shared selection unavailable'}
      </h2>
      <p className="break-words text-base leading-6 text-content-primary tabular-nums">
        {card ? cardText(card.data) : unavailable}
      </p>
    </section>
  )
}
