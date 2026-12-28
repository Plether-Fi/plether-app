import { Link, useLocation } from 'react-router-dom'
import { getInsightsDivisionsUrl } from '../../utils/insights'

const navLinks = [
  { path: '/', label: 'Perps', icon: 'trending_up', color: 'positive' },
  { path: '/vaults', label: 'Vaults', icon: 'account_balance', color: 'brand-peach' },
]

const leaderboardUrl = getInsightsDivisionsUrl()

const colorStyles: Record<string, { active: string; hover: string }> = {
  'brand-peach': {
    active: 'text-brand-peach bg-brand-peach/10',
    hover: 'hover:text-[#FFAB96]',
  },
  'positive': {
    active: 'text-positive bg-positive/10',
    hover: 'hover:text-positive',
  },
}

export function MobileNav() {
  const location = useLocation()

  return (
    <nav className="safe-area-bottom fixed inset-x-0 bottom-0 z-40 border-t border-brand-border/30 bg-surface-panel lg:hidden">
      <div className="flex min-h-mobile-nav items-stretch justify-around">
        {navLinks.map(({ path, label, icon, color }) => {
          const isActive = location.pathname === path ||
            (path === '/vaults' && location.pathname.startsWith('/vaults/'))
          const styles = colorStyles[color]
          return (
            <Link
              key={path}
              to={path}
              aria-current={isActive ? 'page' : undefined}
              className={`
                flex min-h-mobile-nav flex-1 flex-col items-center justify-center gap-0.5 px-3 py-1 transition-colors
                ${isActive
                  ? styles.active
                  : `text-content-secondary ${styles.hover}`
                }
              `}
            >
              <span aria-hidden="true" className="material-symbols-outlined text-lg">{icon}</span>
              <span className="text-[11px] font-medium">{label}</span>
            </Link>
          )
        })}
        <a
          href={leaderboardUrl}
          target="_blank"
          rel="noopener"
          className="flex min-h-mobile-nav flex-1 flex-col items-center justify-center gap-0.5 px-3 py-1 text-content-secondary transition-colors hover:text-brand-yellow"
        >
          <span aria-hidden="true" className="material-symbols-outlined text-lg">leaderboard</span>
          <span className="text-[11px] font-medium">Leaderboard</span>
        </a>
      </div>
    </nav>
  )
}
