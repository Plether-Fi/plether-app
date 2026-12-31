import { REFERRAL_PAGE_SIZE } from '../api/referrals'
import { useMessages } from '../i18n/analytics'

export function ReferralPagination({
  page,
  total,
  onChange,
}: {
  page: number
  total: number
  onChange: (page: number) => void
}) {
  const { t } = useMessages()
  if (total <= REFERRAL_PAGE_SIZE) return null
  const start = page * REFERRAL_PAGE_SIZE + 1
  const end = Math.min((page + 1) * REFERRAL_PAGE_SIZE, total)
  const button =
    'min-h-control min-w-touch border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40 max-lg:min-h-touch'
  return (
    <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/20 px-4 py-3 text-xs text-content-secondary">
      <span>
        {start === end
          ? t('analytics.referrals.last', { entry: start, total })
          : t('analytics.referrals.range', { start, end, total })}
      </span>
      <div className="flex flex-wrap items-center gap-2">
        <button
          type="button"
          disabled={page === 0}
          onClick={() => {
            onChange(Math.max(0, page - 1))
          }}
          className={button}
        >
          {t('analytics.referrals.previous')}
        </button>
        <button
          type="button"
          disabled={end >= total}
          onClick={() => {
            onChange(page + 1)
          }}
          className={button}
        >
          {t('analytics.referrals.next')}
        </button>
      </div>
    </div>
  )
}
