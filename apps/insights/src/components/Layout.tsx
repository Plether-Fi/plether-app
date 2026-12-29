import { useEffect, useRef, useState, type ReactNode } from 'react'
import { Link, useLocation } from 'react-router-dom'
import { useOverview } from '../api/infra'
import { useInsightsStatus } from '../api/queries'
import { selectPrimaryMacroEvent, useMacroManifest } from '../api/macro'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { usePresence } from '../hooks/usePresence'
import { MacroCountdown } from '../macro/MacroCountdown'
import { dateLabel, eventTime, symbol } from '../macro/desk/format'
import {
  NAV_PILLARS,
  resolveActivePillar,
  resolveRouteTitle,
  resolveSectionSubNav,
} from '../navigation/routes'
import { resolvePerpsChain, withInsightsSource } from '../utils/chain'
import { formatUtc } from '../utils/format'
import { AnalyticsConsentBanner, AnalyticsSettings } from './AnalyticsConsent'
import { GlobalSearch } from './GlobalSearch'
import { ThemeToggle } from './InsightsTheme'
import { SlidingGroup } from './SlidingGroup'

const pageOrder = NAV_PILLARS.flatMap(pillar => pillar.tabs.length ? pillar.tabs.map(tab => tab.to) : [pillar.to])

function pillarLinkClass(isActive: boolean): string {
  return [
    'whitespace-nowrap border px-2 py-2 text-sm font-semibold leading-5 transition-colors focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-interactive xl:px-3',
    isActive
      ? 'border-transparent text-interactive'
      : 'border-transparent text-content-secondary hover:border-interactive/45 hover:bg-interactive/10 hover:text-content-primary',
  ].join(' ')
}

function SectionSubNav() {
  const location = useLocation()
  const { pillar, activeTab, show } = resolveSectionSubNav(location.pathname)

  if (!show || pillar.tabs.length === 0) {
    return null
  }

  return (
    <div className="border-b border-brand-border/30 bg-surface-panel/70">
      <SlidingGroup
        as="nav"
        key={pillar.id}
        indicatorClassName="border-b-2 border-interactive"
        aria-label={`${pillar.label} sections`}
        className="insights-shell flex flex-wrap items-center gap-x-1 sm:gap-x-2"
      >
        {pillar.tabs.map((tab) => {
          const isCurrent = activeTab?.to === tab.to
          return (
            <Link
              key={tab.to}
              to={tab.to}
              aria-current={isCurrent ? 'page' : undefined}
              aria-label={tab.label}
              className={`relative flex min-h-touch grow items-center justify-center whitespace-nowrap border-b-2 max-xs:basis-1/4 px-2 py-2 text-xs font-semibold transition-colors sm:grow-0 sm:px-3 sm:text-sm lg:px-4 ${
                isCurrent
                  ? 'border-transparent text-content-primary'
                  : 'border-transparent text-content-secondary hover:border-brand-border/60 hover:text-content-primary'
              }`}
            >
              <span className="lg:hidden">{tab.shortLabel}</span>
              <span className="hidden lg:inline">{tab.label}</span>
            </Link>
          )
        })}
      </SlidingGroup>
    </div>
  )
}

function MacroNavPill({ onNavigate, compact = false }: { onNavigate?: () => void; compact?: boolean }) {
  const manifestQuery = useMacroManifest()
  const manifest = manifestQuery.data?.manifest
  const offsetMs = manifestQuery.data?.serverClockOffsetMs ?? 0
  const referenceNowMs = manifestQuery.data ? manifestQuery.data.fetchedAtMs + offsetMs : 0
  const primary = selectPrimaryMacroEvent(manifest, referenceNowMs)
  if (!primary) return null

  const cat = manifest?.catalysts.find((c) => c.key === primary.event.catalyst)
  const fullLabel = cat?.shortTitle ?? primary.event.catalyst.toUpperCase()
  const desktopLabel = symbol(primary.event.catalyst)
  return (
    <Link
      to={`/macro/${primary.event.slug}`}
      onClick={onNavigate}
      title={`${cat?.title ?? fullLabel} (${primary.event.slug})`}
      className={`min-h-header-action shrink-0 items-center gap-2 whitespace-nowrap border px-2.5 py-1.5 font-mono text-xs transition-colors ${
        primary.kind === 'live'
          ? 'border-interactive/60 bg-interactive/10 text-interactive hover:bg-interactive/20'
          : 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-interactive hover:text-interactive'
      } ${compact ? 'inline-flex w-full flex-wrap justify-between' : 'hidden xl:inline-flex'}`}
    >
      <span className="font-semibold text-content-primary">
        {primary.kind === 'live' ? `LIVE · ${desktopLabel}` : primary.kind === 'replay' ? `Replay · ${desktopLabel}` :
          compact ? `Next · ${desktopLabel}` : `${desktopLabel} · ${dateLabel(eventTime(primary.event))}`}
      </span>
      {compact && (primary.kind !== 'replay' ? (
        <MacroCountdown
          effectiveAt={primary.event.effectiveAt}
          schedulingStatus={primary.event.schedulingStatus}
          timingPrecision={primary.event.timingPrecision}
          sessionWindowLabel={primary.event.sessionWindow?.label}
          windowPostMinutes={primary.event.windowPostMinutes ?? 60}
          serverClockOffsetMs={offsetMs}
          compact
        />
      ) : (
        <span className="text-brand-peach">
          {(primary.event.effectiveAt ?? primary.event.originalScheduledAt).slice(0, 10)} →
        </span>
      ))}
    </Link>
  )
}

function Header() {
  const location = useLocation()
  const path = location.pathname.replace(/\/$/, '') || '/'
  const visiblePillars = NAV_PILLARS
  const { pillar: activePillar } = resolveSectionSubNav(location.pathname)
  const [drawerOpenAtPath, setDrawerOpenAtPath] = useState<string | null>(null)
  const mobileOpen = drawerOpenAtPath === location.pathname
  const drawer = usePresence(mobileOpen, 120)
  const menuButton = useRef<HTMLButtonElement>(null)

  useEffect(() => {
    if (!mobileOpen) return
    const header = menuButton.current?.closest('header')
    function dismissOutside(event: Event) {
      if (event.target instanceof Node && !header?.contains(event.target)) setDrawerOpenAtPath(null)
    }
    function onKeyDown(e: KeyboardEvent) {
      if (e.key === 'Escape') {
        setDrawerOpenAtPath(null)
        menuButton.current?.focus({ preventScroll: true })
      }
    }
    document.addEventListener('keydown', onKeyDown)
    document.addEventListener('pointerdown', dismissOutside)
    document.addEventListener('focusin', dismissOutside)
    return () => {
      document.removeEventListener('keydown', onKeyDown)
      document.removeEventListener('pointerdown', dismissOutside)
      document.removeEventListener('focusin', dismissOutside)
    }
  }, [mobileOpen])

  return (
    <header className="insights-header sticky top-0 z-40 border-b border-brand-border/30 bg-surface-panel">
      <div className="insights-shell flex items-center justify-between gap-3 py-3 sm:gap-4 sm:py-4">
        <div className="flex min-w-0 shrink-0 items-center gap-3 xl:gap-5">
          <Link
            to="/"
            className="flex min-h-header-action min-w-header-action shrink-0 items-center gap-2.5 transition-opacity hover:opacity-90"
            aria-label="Plether Insights home"
          >
            <img src="/logomark.svg" width="211" height="211" alt="" className="h-7 w-7 shrink-0" />
            <img src="/logotype.svg" width="297" height="77" alt="Plether" className="hidden h-5 w-auto sm:block lg:max-xl:hidden" />
            <span className="insights-wordmark hidden items-center border-l border-brand-border/35 pl-2.5 xs:flex">
              <img
                src="/insights-logotype.svg"
                width="304"
                height="77"
                alt="Insights"
                className="h-5 w-auto shrink-0"
              />
            </span>
          </Link>

          <SlidingGroup
            as="nav"
            className="hidden shrink-0 items-center gap-0.5 lg:flex xl:gap-1"
            aria-label="Primary navigation"
          >
            {visiblePillars.map((pillar) => {
              const isActive = activePillar.id === pillar.id
              return (
                <Link
                  key={pillar.id}
                  to={pillar.to}
                  aria-current={isActive ? 'page' : undefined}
                  className={pillarLinkClass(isActive)}
                >
                  <span className="insights-label">{pillar.label}</span>
                </Link>
              )
            })}
          </SlidingGroup>
        </div>

        <div className="flex min-w-0 flex-1 items-center justify-end gap-2 sm:flex-initial">
          {activePillar.id !== 'macro' ? <MacroNavPill /> : null}
          <GlobalSearch className="w-full min-w-0 xs:max-w-64 sm:w-56 lg:w-40 xl:w-48" />
          <button
            ref={menuButton}
            type="button"
            aria-label={mobileOpen ? 'Close navigation menu' : 'Open navigation menu'}
            aria-expanded={mobileOpen}
            aria-controls="mobile-nav-drawer"
            onClick={() => {
              setDrawerOpenAtPath((prev) => (prev === location.pathname ? null : location.pathname))
            }}
            className="inline-flex size-header-action shrink-0 cursor-pointer items-center justify-center border border-brand-border/35 bg-app-bg font-mono text-base text-content-primary transition-colors hover:border-interactive hover:text-interactive lg:hidden"
          >
            <span aria-hidden="true">{mobileOpen ? '✕' : '☰'}</span>
          </button>
          <ThemeToggle />
        </div>
      </div>

      {drawer.mounted ? (
        <nav
          id="mobile-nav-drawer"
          aria-label="Mobile navigation"
          inert={drawer.exiting}
          aria-hidden={drawer.exiting || undefined}
          className="insights-drawer absolute inset-x-0 top-full max-h-[calc(100dvh-100%)] overflow-y-auto overscroll-contain border-y border-brand-border/25 bg-surface-panel py-4 lg:hidden"
        >
          <div className="insights-shell space-y-4">
            <MacroNavPill
              compact
              onNavigate={() => {
                setDrawerOpenAtPath(null)
              }}
            />
            {visiblePillars.map((pillar) => {
              const isActivePillar = activePillar.id === pillar.id
              if (pillar.tabs.length === 0) {
                const isCurrent = path === pillar.to
                return (
                  <div key={pillar.id}>
                    <Link
                      to={pillar.to}
                      aria-current={isCurrent ? 'page' : undefined}
                      onClick={() => {
                        setDrawerOpenAtPath(null)
                      }}
                      className={`flex min-h-touch items-center border px-3 py-2 text-sm font-semibold transition-colors ${
                        isCurrent
                          ? 'selected-control'
                          : 'border-brand-border/25 bg-app-bg text-content-primary hover:border-interactive'
                      }`}
                    >
                      <span className="insights-label">{pillar.label}</span>
                    </Link>
                  </div>
                )
              }

              const activeTab = pillar.tabs.find(tab => path === tab.to)
                ?? pillar.tabs.find(tab => path.startsWith(`${tab.to}/`))
              const activeGroup = isActivePillar && !activeTab
              return (
                <div key={pillar.id} className="space-y-1.5">
                  <p
                    className="flex items-center justify-between font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail"
                    aria-current={activeGroup ? 'location' : undefined}
                  >
                    {pillar.label}
                    {activeGroup ? (
                      <span className="text-2xs normal-case tracking-normal text-interactive">Active</span>
                    ) : null}
                  </p>
                  <div className="grid gap-1 sm:grid-cols-2">
                    {pillar.tabs.map((tab) => {
                      const isTabActive = activeTab === tab
                      return (
                        <Link
                          key={tab.to}
                          to={tab.to}
                          aria-current={path === tab.to ? 'page' : isTabActive ? 'location' : undefined}
                          onClick={() => {
                            setDrawerOpenAtPath(null)
                          }}
                          className={`block border px-3 py-2 transition-colors ${
                            isTabActive
                              ? 'selected-control'
                              : 'border-brand-border/20 bg-app-bg/60 text-content-secondary hover:border-brand-border/45 hover:text-content-primary'
                          }`}
                        >
                          <div className="flex items-center justify-between text-xs font-semibold">
                            <span className="insights-label">{tab.label}</span>
                            {isTabActive ? (
                              <span className="font-mono text-2xs text-interactive">Active</span>
                            ) : null}
                          </div>
                          <p className="mt-0.5 text-xs leading-4 text-content-tertiary">
                            {tab.description}
                          </p>
                        </Link>
                      )
                    })}
                  </div>
                </div>
              )
            })}
          </div>
        </nav>
      ) : null}
    </header>
  )
}

function Footer() {
  const { pathname } = useLocation()
  const pillar = resolveActivePillar(pathname)
  const statusQuery = useInsightsStatus()
  // Observe the page's shared query without starting another request or timer.
  const overview = useOverview({ enabled: false })
  const protocol = pathname === '/' || ['markets', 'liquidity', 'system'].includes(pillar.id)
  const archive = pathname.startsWith('/archive/') || pathname.startsWith('/competitions/')
  const data = protocol ? overview.data : undefined
  const indexer = archive ? statusQuery.data : undefined
  const network = data?.network
  const chain = resolvePerpsChain(network?.chainId ?? statusQuery.data?.chainId)
  const block = data?.headBlock ?? indexer?.latestIndexedBlock
  const observedAt = data?.observedAt ?? indexer?.latestIndexedAt
  const failed = protocol ? overview.isError : archive && statusQuery.isError
  const source = archive ? 'Competition indexer' : 'Protocol'
  const observation = block != null
    ? `${source} #${Number(block).toLocaleString('en-US')}`
    : observedAt ? `${source} snapshot` : null
  const linkClass =
    'text-content-secondary transition-colors hover:text-content-primary'

  return (
    <footer className="mt-auto border-t border-brand-border/30 bg-surface-panel/50">
      <div className="insights-shell flex flex-col gap-3 py-5 text-xs text-content-secondary lg:flex-row lg:items-center lg:justify-between">
        <div className="flex flex-wrap items-center gap-x-4 gap-y-2">
          <span>© 2026 Plether Labs Limited</span>
          <a href={withInsightsSource(chain.tradeAppUrl)} className={linkClass}>
            <span className="insights-label">Trade ({chain.shortName})</span> ↗
          </a>
          <a href={`${chain.tradeAppUrl}/terms`} target="_blank" rel="noopener" className={linkClass}>
            <span className="insights-label">Terms</span>
          </a>
          <a href={`${chain.tradeAppUrl}/privacy`} target="_blank" rel="noopener" className={linkClass}>
            <span className="insights-label">Privacy</span>
          </a>
          <a href={`${chain.tradeAppUrl}/risk`} target="_blank" rel="noopener" className={linkClass}>
            <span className="insights-label">Risk Disclosure</span>
          </a>
          <AnalyticsSettings />
        </div>
        <div className="flex flex-wrap items-baseline gap-x-3 gap-y-1 font-mono tabular-nums text-content-secondary lg:justify-end">
          <span>
            {chain.shortName}
            {observation ? <> · <span className="inline-block">{observation}</span></> : null}
          </span>
          {observation ? (
            <span>{observedAt ? `Observed ${formatUtc(observedAt)}` : 'Observation time unavailable'}</span>
          ) : null}
          {failed ? (
            <span className="text-warning">{source} refresh failed</span>
          ) : null}
        </div>
      </div>
    </footer>
  )
}

export function Layout({ children }: { children: ReactNode }) {
  const location = useLocation()
  const { pillar, activeTab } = resolveSectionSubNav(location.pathname)
  const content = usePanelSlide<HTMLElement>(pageOrder.indexOf(activeTab?.to ?? pillar.to))

  useEffect(() => {
    document.title = resolveRouteTitle(location.pathname)
  }, [location.pathname])

  return (
    <div className="insights-layout flex min-h-screen min-h-dvh flex-col overflow-x-clip bg-app-bg text-content-primary">
      <Header />
      <SectionSubNav />
      <AnalyticsConsentBanner />
      <main ref={content} className="insights-shell flex-1 py-5 sm:py-7">
        {children}
      </main>
      <Footer />
    </div>
  )
}
