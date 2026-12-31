import { useCatalog } from '../i18n'
import messages from '../i18n/results/en.json'
import { PROFITABLE_TIER_CUTOFFS, type Tier } from './rules'

export function TierBadge({ tier, size = 'small', showLabel = false }: {
  tier: Tier
  size?: 'small' | 'large'
  showLabel?: boolean
}) {
  const { t } = useCatalog(messages)
  const label = t('results.tier', { tier })
  return <span className={`inline-flex max-w-full shrink-0 ${size === 'large' ? 'flex-col items-start gap-2' : 'items-center gap-2'}`} title={label}>
    <img src={`/divisions/badges/${tier.toLowerCase()}.svg`} alt={showLabel ? '' : label} className={`shrink-0 ${size === 'large' ? 'size-14 sm:size-tier' : 'size-8'}`} />
    {showLabel && <span className="min-w-0 wrap-anywhere font-semibold text-content-primary">{label}</span>}
  </span>
}

export function TierRequirement({ tier }: { tier: Tier }) {
  const { t, fmt } = useCatalog(messages)
  const cutoff = PROFITABLE_TIER_CUTOFFS.find(entry => entry.tier === tier)
  if (cutoff) return t('results.requirement.top', { percent: fmt.percent(cutoff.percent, 0) })
  return t(tier === 'Iron' ? 'results.requirement.iron' : 'results.requirement.bronze')
}
