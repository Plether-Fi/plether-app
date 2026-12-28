import { Link, useLocation } from 'react-router-dom'
import { ConnectButton } from '../wallet/ConnectButton'
import { PendingTxBadge } from '../PendingTxBadge'
import { getInsightsDivisionsUrl } from '../../utils/insights'
import { useHydrated } from '../../hooks/useHydrated'

const navLinks = [
  { path: '/', label: 'Perps' },
  { path: '/vaults', label: 'Vaults' },
]

const leaderboardUrl = getInsightsDivisionsUrl()

export function Header() {
  const location = useLocation()
  const hydrated = useHydrated()

  return (
    <header className="border-b border-brand-border/30 bg-surface-panel py-1.5 sm:py-4">
      <div className={`flex w-full min-w-0 items-center justify-between gap-2 ${location.pathname === '/' ? 'panel-padding-x' : 'page-gutter'}`}>
        <div className="flex min-w-0 items-center gap-4 lg:gap-10">
          <Link to="/" className="flex shrink-0 items-center gap-2 py-0.5 transition-opacity hover:opacity-90 sm:gap-2.5">
            <img src="/logomark.svg" width="211" height="211" alt="Plether" className="h-7 w-7 sm:h-8 sm:w-8" />
            <img src="/logotype.svg" width="297" height="77" alt="" aria-hidden="true" className="hidden h-6 w-auto min-[340px]:block sm:h-7" />
          </Link>

          <nav className="hidden min-w-0 items-center gap-1 lg:flex">
            {navLinks.map(({ path, label }) => {
              const isActive = path === '/vaults'
                ? location.pathname === '/vaults' || location.pathname.startsWith('/vaults/')
                : location.pathname === path
              return (
                <Link
                  key={path}
                  to={path}
                  aria-current={isActive ? 'page' : undefined}
                  className={`
                    group max-w-36 truncate whitespace-nowrap border px-4 py-2 text-sm font-semibold transition-colors duration-[240ms] motion-reduce:transition-none
                    ${
                      isActive
                        ? 'border-[#FF572D] bg-[#FF572D] text-app-bg'
                        : 'border-transparent text-content-secondary hover:border-[#FF572D]/50 hover:bg-[#FF572D]/15 hover:text-[#FFF5F9]'
                    }
                  `}
                >
                  <span className="button-underline-label">{label}</span>
                </Link>
              )
            })}
            <a
              href={leaderboardUrl}
              target="_blank"
              rel="noopener"
              className="group inline-flex shrink-0 items-center gap-1.5 whitespace-nowrap border border-transparent px-4 py-2 text-sm font-semibold text-content-secondary transition-colors duration-[240ms] hover:border-[#FF572D]/50 hover:bg-[#FF572D]/15 hover:text-[#FFF5F9] motion-reduce:transition-none"
            >
              <span className="button-underline-label">
                Leaderboard
              </span>
              <span
                aria-hidden="true"
                className="material-symbols-outlined !text-[15px] !leading-none"
              >
                open_in_new
              </span>
            </a>
          </nav>
        </div>

        <div className="flex min-h-11 min-w-0 items-center justify-end gap-1.5 text-sm sm:gap-3 lg:gap-4">
          {hydrated && <PendingTxBadge />}
          {hydrated && <ConnectButton />}
        </div>
      </div>
    </header>
  )
}
