import { useMessages } from '../i18n/archive'
import { manualFeeShareApprovals } from '../feeShareApprovals'
import { Panel, WalletIdentity } from './ui'

export function ManualFeeShareCategory({ competitionSlug }: { competitionSlug: string }) {
  const { t, rich, fmt } = useMessages()
  const approvals = manualFeeShareApprovals.filter((approval) => approval.competitionSlug === competitionSlug)
  if (!approvals.length) return null
  return (
    <Panel className="space-y-4 border-positive/30 p-5 sm:p-7">
      <div>
        <p className="text-xs font-semibold uppercase tracking-wider text-positive">{t('archive.fees.title')}</p>
        <h2 className="mt-2 text-xl font-semibold">{t('archive.eligibility.manual')}</h2>
        <p className="mt-2 text-sm leading-6 text-content-secondary">
          {t('archive.fees.scope', { explanation: t('archive.fees.explanation') })}
        </p>
      </div>
      <ul className="grid gap-4 sm:grid-cols-2">
        {approvals.map((approval) => (
          <li key={approval.address}>
            <WalletIdentity
              address={approval.address}
              displayName={approval.handle}
              competitionSlug={competitionSlug}
            />
            <p className="mt-1 text-xs text-content-tertiary">
              {rich('archive.fees.approved', {
                date: <time dateTime={approval.approvedAt}>{fmt.calendarDay(approval.approvedAt)}</time>,
              })}
            </p>
          </li>
        ))}
      </ul>
    </Panel>
  )
}
