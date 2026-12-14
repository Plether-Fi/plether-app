import { Suspense, useState } from 'react'
import { lazyWithRetry as lazy } from '../../utils/lazyWithRetry'
import { Link } from 'react-router-dom'
import { BUILD_COMMIT } from '../../config/buildInfo'

const BuildDetailsModal = lazy(() => import('./BuildDetailsModal').then((module) => ({ default: module.BuildDetailsModal })))

export function Footer() {
  const [showBuildDetails, setShowBuildDetails] = useState(false)
  const footerLinkClass = 'group transition-colors hover:text-content-primary'

  return (
    <>
      <footer className="border-t border-brand-border/30 bg-surface-panel/50 pb-[calc(var(--spacing-mobile-nav)+1px+env(safe-area-inset-bottom))] lg:pb-0">
        <div className="mx-auto flex max-w-7xl flex-col items-center justify-between gap-3 page-gutter py-4 text-center text-xs text-content-secondary lg:flex-row lg:text-left">
          <span>&copy; 2026 Plether Labs Limited. All rights reserved.</span>
          <nav className="flex flex-wrap justify-center gap-x-4 gap-y-2 lg:justify-end">
            <a href="https://docs.plether.com" target="_blank" rel="noopener noreferrer" className={footerLinkClass}>
              <span className="button-underline-label">Docs</span>
            </a>
            <a href="https://plether.com/discord" target="_blank" rel="noopener noreferrer" className={footerLinkClass}>
              <span className="button-underline-label">Discord</span>
            </a>
            <Link to="/terms" className={footerLinkClass}>
              <span className="button-underline-label">Terms of Service</span>
            </Link>
            <Link to="/privacy" className={footerLinkClass}>
              <span className="button-underline-label">Privacy Policy</span>
            </Link>
            <Link to="/risk" className={footerLinkClass}>
              <span className="button-underline-label">Risk Disclosure</span>
            </Link>
            <a
              href="https://www.tradingview.com/"
              target="_blank"
              rel="noopener"
              className={footerLinkClass}
            >
              <span className="button-underline-label">Charts by TradingView</span>
            </a>
            <button
              type="button"
              className={`cursor-pointer font-mono tabular-nums ${footerLinkClass}`}
              title={`Git commit ${BUILD_COMMIT}`}
              onClick={() => {
                setShowBuildDetails(true)
              }}
            >
              <span className="button-underline-label">Build {BUILD_COMMIT}</span>
            </button>
          </nav>
        </div>
      </footer>
      {showBuildDetails ? (
        <Suspense fallback={null}>
          <BuildDetailsModal
            isOpen={showBuildDetails}
            onClose={() => {
              setShowBuildDetails(false)
            }}
          />
        </Suspense>
      ) : null}
    </>
  )
}
