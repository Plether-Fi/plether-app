import type { Messages } from '../i18n/archive'
import { manualFeeShareApproval } from '../feeShareApprovals'
import type { Competition, Standing } from '../api/types'

export function eligibilityPresentation(
  standing: Pick<Standing, 'address' | 'eligible' | 'eligibilityStatus'>,
  competitionStatus: Competition['status'],
  competitionSlug: string,
  t: Messages['t'],
) {
  if (manualFeeShareApproval(competitionSlug, standing.address)) {
    return {
      label: t('archive.eligibility.manual'),
      neutral: false,
      explanation: t('archive.eligibility.fee', { explanation: t('archive.fees.explanation') }),
    }
  }
  if (standing.eligible) return { label: t('archive.eligibility.prize'), neutral: false, explanation: null }
  if (standing.eligibilityStatus === 'pending') {
    const beforeReview = competitionStatus === 'scheduled' || competitionStatus === 'live'
    return {
      label: beforeReview ? t('archive.eligibility.registered') : t('archive.eligibility.awaiting'),
      neutral: beforeReview,
      explanation: beforeReview ? t('archive.eligibility.before') : t('archive.eligibility.after'),
    }
  }
  if (standing.eligibilityStatus === 'under_review') {
    return { label: t('archive.eligibility.review'), neutral: false, explanation: null }
  }
  return { label: t('archive.eligibility.no'), neutral: false, explanation: null }
}

// Organizer notes are original source text. Locally derived eligibility
// conditions stay structured until the wallet renders them.
export function eligibilityReason(reason: Standing['eligibilityReasons'][number], t: Messages['t']) {
  if (typeof reason === 'string') return reason
  switch (reason.code) {
    case 'score_pending':
      return t('archive.eligibility.snapshot')
    case 'below_threshold':
      return t('archive.eligibility.profit')
    case 'active_days':
      return t('archive.eligibility.days', { active: reason.activeDays, minimum: reason.minimumDays })
    case 'under_review':
      return t('archive.eligibility.integrity')
    case 'ineligible':
      return t('archive.eligibility.denied')
  }
}
