import type { Competition, Standing } from '../api/types'
import { manualFeeShareApproval } from '../feeShareApprovals'
import { useMessages } from '../i18n/archive'
import { eligibilityPresentation } from '../utils/eligibility'

export function EligibilityBadge({
  standing,
  competitionStatus,
  competitionSlug,
}: {
  standing: Pick<Standing, 'address' | 'eligible' | 'eligibilityStatus'>
  competitionStatus: Competition['status']
  competitionSlug: string
}) {
  const { t } = useMessages()
  const { label, neutral, explanation } = eligibilityPresentation(standing, competitionStatus, competitionSlug, t)
  const eligible = standing.eligible || !!manualFeeShareApproval(competitionSlug, standing.address)
  return (
    <span
      title={explanation ?? undefined}
      className={`inline-flex max-w-full items-center gap-1.5 wrap-anywhere rounded-full border px-2.5 py-1 text-xs font-semibold ${neutral ? 'border-brand-border/35 bg-surface-panel text-content-secondary' : eligible ? 'border-positive/35 bg-positive/10 text-positive' : 'border-negative/40 bg-negative/10 text-negative'}`}
    >
      <span
        className={`h-1.5 w-1.5 shrink-0 rounded-full ${neutral ? 'bg-content-secondary' : eligible ? 'bg-positive' : 'bg-negative'}`}
      />
      {label}
    </span>
  )
}

export function ProvisionalNotice() {
  const { t, rich } = useMessages()
  return (
    <div className="flex gap-3 border border-warning/40 bg-warning/10 px-4 py-3 text-sm text-warning" role="status">
      <span aria-hidden="true">●</span>
      <p>{rich('archive.provisional.explain', { title: <strong>{t('archive.provisional.title')}</strong> })}</p>
    </div>
  )
}

export function IntegrityNotice({ competition }: { competition: Pick<Competition, 'integrityStatus'> }) {
  const { t, rich } = useMessages()
  if (competition.integrityStatus !== 'pending' && competition.integrityStatus !== 'stale') return null
  return (
    <div className="border border-warning/40 bg-warning/10 px-4 py-3 text-sm text-warning" role="status">
      {rich('archive.checks.explain', { title: <strong>{t('archive.checks.title')}</strong> })}
    </div>
  )
}
