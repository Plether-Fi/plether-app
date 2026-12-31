import { Link } from 'react-router-dom'
import { Panel } from '../components/ui'
import { TierBadge, TierRequirement } from '../divisions/Badge'
import { TIERS } from '../divisions/rules'
import { useCatalog } from '../i18n'
import messages from '../i18n/methodology/en.json'

export function MethodologyPage() {
  const { t, rich, fmt } = useCatalog(messages)
  return (
    <article className="mx-auto max-w-4xl space-y-6 wrap-anywhere">
      <div>
        <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">{t('methodology.brand')}</p>
        <h1 className="mt-3 text-3xl font-semibold sm:text-4xl">{t('methodology.title')}</h1>
        <p className="mt-4 text-base leading-7 text-content-secondary">{t('methodology.intro')}</p>
      </div>
      <Panel className="space-y-4 p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.schedule.title')}</h2>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.schedule.times')}</p>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.schedule.launch')}</p>
      </Panel>
      <Panel className="space-y-4 p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.returns.title')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {t('methodology.returns.basis')}
        </p>
        <div
          dir="ltr"
          className="space-y-3 border-s-2 border-brand-orange bg-app-bg/60 p-4 font-mono text-xs leading-5 sm:space-y-1 sm:text-sm"
        >
          <p>{rich('methodology.returns.equity', { term: <strong>{t('methodology.returns.equityTerm')}</strong> })}</p>
          <p>{rich('methodology.returns.pnl', { term: <strong>{t('methodology.returns.pnlTerm')}</strong> })}</p>
          <p>
            {rich('methodology.returns.rate', {
              term: <strong>{t('methodology.returns.rateTerm')}</strong>,
              percent: fmt.percent(100, 0),
            })}
          </p>
        </div>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.returns.included')}</p>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.returns.ranking')}</p>
      </Panel>
      <Panel className="space-y-4 p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.qualification.title')}</h2>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.qualification.criteria')}</p>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.qualification.sessions')}</p>
      </Panel>
      <Panel className="p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.tiers.title')}</h2>
        <div className="mt-4 overflow-x-auto">
          <table className="w-full text-start text-sm">
            <thead>
              <tr className="text-content-tertiary">
                <th scope="col" className="pb-3 pe-4 text-start">
                  {t('methodology.tiers.tier')}
                </th>
                <th scope="col" className="pb-3 text-start">
                  {t('methodology.tiers.requirement')}
                </th>
              </tr>
            </thead>
            <tbody>
              {TIERS.map((tier) => (
                <tr key={tier} className="border-t border-brand-border/15">
                  <td className="whitespace-nowrap py-3 pe-4">
                    <TierBadge tier={tier} showLabel />
                  </td>
                  <td className="py-3 text-content-secondary">
                    <TierRequirement tier={tier} />
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        <p className="mt-4 text-sm leading-6 text-content-secondary">{t('methodology.tiers.percentiles')}</p>
      </Panel>
      <Panel className="space-y-4 p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.promotion.title')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {t('methodology.promotion.award', { percent: fmt.percent(5, 0) })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.promotion.demote')}</p>
      </Panel>
      <Panel className="space-y-4 p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.referrals.title')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {rich('methodology.referrals.eligibility', {
            link: (
              <Link to="/referrals" className="text-brand-peach underline">
                {t('methodology.referrals.page')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.referrals.attribution')}</p>
      </Panel>
      <Panel className="space-y-4 p-4 sm:p-6">
        <h2 className="text-xl font-semibold">{t('methodology.discord.title')}</h2>
        <p className="text-sm leading-6 text-content-secondary">
          {rich('methodology.discord.link', {
            link: (
              <Link to="/register" className="text-brand-peach underline">
                {t('methodology.discord.connect')}
              </Link>
            ),
          })}
        </p>
        <p className="text-sm leading-6 text-content-secondary">{t('methodology.discord.announcement')}</p>
      </Panel>
      <Link to="/divisions" className="inline-flex border primary-action px-5 py-3 text-sm font-semibold">
        {t('methodology.view')}
      </Link>
    </article>
  )
}
