import { useI18n } from '../i18n'
import { NAV_PILLARS } from '../navigation/routes'
import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { SlidingGroup } from './SlidingGroup'

export interface BreadcrumbItem {
  label: string
  to?: string
}

export interface PageBreadcrumbBarProps {
  items: readonly BreadcrumbItem[]
  rightSlot?: ReactNode
}

/**
 * Unified top-of-page hierarchy bar for all drill-down detail pages.
 * Replaces inconsistent ad-hoc `← Back to ...` and far-right cross-link strips.
 */
export function PageBreadcrumbBar({ items, rightSlot }: PageBreadcrumbBarProps) {
  const { t } = useI18n()
  // Only the root names the section. A later link to the same URL can name a tab.
  const section = NAV_PILLARS.find(pillar => pillar.to === items[0]?.to)
  return (
    <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-2.5 border-b border-brand-border/25 pb-4 text-sm">
      <nav aria-label={t('shared.breadcrumb')} className="min-w-0">
        <ol className="flex flex-wrap items-center gap-2 font-mono">
          {items.map((item, idx) => {
            const isLast = idx === items.length - 1
            return (
              <li key={`${item.label}-${String(idx)}`} className="inline-flex items-center gap-2">
                {idx > 0 ? (
                  <span aria-hidden="true" className="text-content-tertiary/70 select-none">
                    ›
                  </span>
                ) : null}
                {item.to && !isLast ? (
                  <Link
                    to={item.to}
                    className="text-content-secondary transition-colors hover:text-brand-peach hover:underline hover:underline-offset-4"
                  >
                    {idx === 0 && section ? t(section.labelId) : item.label}
                  </Link>
                ) : (
                  <span
                    aria-current={isLast ? 'page' : undefined}
                    className={
                      isLast
                        ? 'font-semibold text-content-primary'
                        : 'text-content-secondary'
                    }
                  >
                    {item.label}
                  </span>
                )}
              </li>
            )
          })}
        </ol>
      </nav>
      {rightSlot ? <div className="flex min-w-0 max-w-full flex-wrap items-center gap-2">{rightSlot}</div> : null}
    </div>
  )
}

export type WalletPerspective = 'wallet' | 'smart-account' | 'divisions'

/**
 * Compact bordered navigation link for PageBreadcrumbBar's rightSlot so
 * cross-entity links share the exact height and chrome of segmented switchers
 * and pagination controls instead of floating as bare text.
 */
export function BreadcrumbActionLink({
  to,
  children,
}: {
  to: string
  children: ReactNode
}) {
  return (
    <Link
      to={to}
      className="inline-flex min-h-touch items-center gap-1.5 lg:min-h-control border border-brand-border/35 bg-app-bg px-3 font-mono text-xs font-semibold leading-none text-content-secondary transition-colors hover:border-brand-peach/70 hover:bg-surface-panel hover:text-brand-peach"
    >
      {children}
    </Link>
  )
}

/**
 * Compact segmented entity switcher for navigating between the 3 views of a
 * single 0x trading account address without scattered ad-hoc links.
 */
export function WalletPerspectiveSwitcher({
  address,
  smartAccountAddress,
  active,
  showDivisions = true,
}: {
  address: string
  smartAccountAddress?: string | null
  active: WalletPerspective
  showDivisions?: boolean
}) {
  const { t } = useI18n()
  const normalized = address.trim().toLowerCase()
  const trimmedSmart = smartAccountAddress?.trim()
  const kernelAddress = (trimmedSmart && trimmedSmart.length > 0 ? trimmedSmart : normalized).toLowerCase()
  const items: { id: WalletPerspective; label: string; to: string }[] = [
    { id: 'wallet', label: t('shared.ledger'), to: `/wallets/${normalized}` },
    { id: 'smart-account', label: 'Kernel v4', to: `/trading-accounts/${kernelAddress}` },
    ...(showDivisions
      ? [{ id: 'divisions' as const, label: 'Divisions', to: `/divisions/wallets/${kernelAddress}` }]
      : []),
  ]

  return (
    <SlidingGroup
      indicatorClassName="selected-control"
      className="inline-flex max-w-full flex-wrap items-center border border-brand-border/30 bg-app-bg p-0.5 font-mono text-xs"
      role="navigation"
      aria-label={t('shared.accountViews')}
    >
      {items.map((item) => {
        const isCurrent = item.id === active
        return isCurrent ? (
          <span
            key={item.id}
            aria-current="page"
            className="inline-flex min-h-touch items-center px-2.5 py-1 lg:min-h-control font-semibold text-brand-peach"
          >
            {item.label}
          </span>
        ) : (
          <Link
            key={item.id}
            to={item.to}
            className="inline-flex min-h-touch items-center px-2.5 py-1 lg:min-h-control text-content-secondary transition-colors hover:text-content-primary"
          >
            {item.label}
          </Link>
        )
      })}
    </SlidingGroup>
  )
}
