import { useCatalog } from '../i18n'
import messages from '../i18n/results/en.json'
import { TierBadge } from './Badge'
import type { Tier } from './rules'

export function CurrentBadge({ tier, loading, unavailable }: { tier: Tier | undefined; loading: boolean; unavailable: boolean }) {
  const { t } = useCatalog(messages)
  if (tier) return <TierBadge tier={tier} showLabel />
  return <span className="text-xs text-content-tertiary">
    {loading ? t('results.badgeLoading') : unavailable ? t('results.badgeUnavailable') : t('results.badgePending')}
  </span>
}
