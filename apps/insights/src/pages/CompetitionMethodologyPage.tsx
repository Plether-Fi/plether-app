import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { MOCK_USDC } from '../competitionRules'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { useCatalog } from '../i18n'
import messages from '../i18n/archiveRules/en.json'
import { Panel } from '../components/ui'

function Rule({ number, title, children }: { number: string; title: string; children: ReactNode }) {
  return (
    <div className="grid gap-2 border-b border-brand-border/15 px-5 py-6 last:border-b-0 sm:grid-cols-[var(--space-48)_minmax(0,1fr)] sm:gap-4 sm:px-7">
      <span className="font-mono text-sm font-semibold text-brand-detail">{number}</span>
      <div>
        <h2 className="text-xl font-semibold">{title}</h2>
        <div className="mt-2 space-y-2 text-sm leading-6 text-content-secondary">{children}</div>
      </div>
    </div>
  )
}

export function CompetitionMethodologyPage() {
  const { t, rich, fmt } = useCatalog(messages)
  const prizes = [600, 500, 400, 300, 200].map((amount) => fmt.decimal(amount, 2)).join(' / ') + ' USDC'
  return (
    <div className="space-y-6 wrap-anywhere">
      <PageBreadcrumbBar
        items={[
          { label: t('archiveRules.nav.divisions'), to: '/divisions' },
          { label: t('archiveRules.nav.archive'), to: '/archive/september-2026' },
          { label: t('archiveRules.nav.rules') },
        ]}
      />
      <article className="mx-auto max-w-4xl">
        <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">{t('archiveRules.kicker')}</p>
        <h1 className="mt-3 text-3xl font-semibold sm:text-4xl">{t('archiveRules.heading')}</h1>
        <p className="mt-4 max-w-3xl text-base leading-7 text-content-secondary">{t('archiveRules.intro')}</p>

        <Panel className="mt-8">
          <Rule number={fmt.number(1, { minimumIntegerDigits: 2 })} title={t('archiveRules.start')}>
            <p>
              {rich('archiveRules.baseline', {
                balance: <strong className="text-content-primary">{fmt.formatAssets('100000000000', MOCK_USDC)}</strong>,
              })}
            </p>
          </Rule>
          <Rule number={fmt.number(2, { minimumIntegerDigits: 2 })} title={t('archiveRules.ranking')}>
            <p>{t('archiveRules.score')}</p>
            <div className="mt-3 border-s-2 border-brand-orange bg-app-bg/60 px-4 py-3 font-mono text-xs leading-6 text-content-primary sm:text-sm">
              {t('archiveRules.equation')}
            </div>
            <p>{t('archiveRules.accountValue')}</p>
            <p>{t('archiveRules.vpi')}</p>
            <h3 className="pt-3 text-base font-semibold text-content-primary">{t('archiveRules.history')}</h3>
            <p>{t('archiveRules.history.results')}</p>
            <p>{rich('archiveRules.history.fee', { fee: <strong>{t('archiveRules.fee')}</strong> })}</p>
            <p>{t('archiveRules.history.breakdown')}</p>
            <p>{t('archiveRules.history.positions')}</p>
            <h3 className="pt-3 text-base font-semibold text-content-primary">{t('archiveRules.changes')}</h3>
            <p>{t('archiveRules.changes.settlement')}</p>
            <p>{t('archiveRules.changes.scoring')}</p>
          </Rule>
          <Rule number={fmt.number(3, { minimumIntegerDigits: 2 })} title={t('archiveRules.eligibility')}>
            <p>
              {rich('archiveRules.threshold', {
                profit: <strong className="text-positive">{fmt.formatSignedAssets('1000000', MOCK_USDC)}</strong>,
                days: <strong className="text-content-primary">{t('archiveRules.fiveDays')}</strong>,
              })}
            </p>
            <p>{t('archiveRules.precision')}</p>
          </Rule>
          <Rule number={fmt.number(4, { minimumIntegerDigits: 2 })} title={t('archiveRules.active')}>
            <p>{t('archiveRules.sessions')}</p>
            <p>{t('archiveRules.sessions.exclusions')}</p>
          </Rule>
          <Rule number={fmt.number(5, { minimumIntegerDigits: 2 })} title={t('archiveRules.schedule')}>
            <p>
              {rich('archiveRules.window', {
                open: <strong className="text-content-primary">{t('archiveRules.opens')}</strong>,
                close: <strong className="text-content-primary">{t('archiveRules.closes')}</strong>,
              })}
            </p>
            <p>
              {rich('archiveRules.payout', {
                results: <strong className="text-content-primary">{t('archiveRules.results')}</strong>,
                prizes: <strong className="text-content-primary">{prizes}</strong>,
              })}
            </p>
            <p>{t('archiveRules.ties')}</p>
          </Rule>
          <Rule number={fmt.number(6, { minimumIntegerDigits: 2 })} title={t('archiveRules.integrity')}>
            <p>{t('archiveRules.review')}</p>
            <p>{t('archiveRules.evidence')}</p>
          </Rule>
        </Panel>

        <div className="mt-6 border border-brand-yellow/35 bg-brand-yellow/10 p-5 text-sm leading-6 text-brand-yellow">
          {rich('archiveRules.finality', { title: <strong>{t('archiveRules.finality.title')}</strong> })}
        </div>

        <Link
          to="/archive/september-2026"
          className="mt-8 inline-flex min-h-touch items-center border primary-action lg:min-h-control px-5 py-2.5 text-sm font-semibold"
        >
          {t('archiveRules.view')}
        </Link>
      </article>
    </div>
  )
}
