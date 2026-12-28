import type { Tier } from './rules'

export function TierBadge({ tier, size = 'small', showLabel = false }: {
  tier: Tier
  size?: 'small' | 'large'
  showLabel?: boolean
}) {
  return <span className={`inline-flex shrink-0 ${size === 'large' ? 'flex-col items-start gap-2' : 'items-center gap-2'}`} title={tier}>
    <img src={`/divisions/badges/${tier.toLowerCase()}.svg`} alt={showLabel ? '' : tier} className={`shrink-0 ${size === 'large' ? 'size-14 sm:size-tier' : 'size-8'}`} />
    {showLabel && <span className="font-semibold text-content-primary">{tier}</span>}
  </span>
}
