import { useEffect, useRef, useState, type ReactNode } from 'react'
import { Link, useLocation } from 'react-router-dom'
import { useInsightsStatus } from '../api'
import { selectPrimaryMacroEvent, useMacroManifest } from '../api/macro'
import { useLiveDivisionsSummary } from '../divisions/query'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { usePresence } from '../hooks/usePresence'
import { MacroCountdown } from '../macro/MacroCountdown'
import { dateLabel, eventTime, symbol } from '../macro/desk/format'
import {
  NAV_PILLARS,
  resolveRouteTitle,
  resolveSectionSubNav,
} from '../navigation/routes'
import { resolvePerpsChain, withInsightsSource } from '../utils/chain'
import { formatUtc } from '../utils/format'
import { GlobalSearch } from './GlobalSearch'
import { ThemeToggle } from './InsightsTheme'
import { SlidingGroup } from './SlidingGroup'

const pageOrder = NAV_PILLARS.flatMap(pillar => pillar.tabs.length ? pillar.tabs.map(tab => tab.to) : [pillar.to])

function pillarLinkClass(isActive: boolean): string {
  return [
    'whitespace-nowrap border px-2 py-2 text-sm font-semibold leading-5 transition-colors focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-brand-peach xl:px-3',
    isActive
      ? 'border-transparent text-brand-peach'
      : 'border-transparent text-content-secondary hover:border-brand-orange/45 hover:bg-brand-orange/10 hover:text-content-primary',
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
        indicatorClassName="border-b-2 border-brand-orange"
        aria-label={`${pillar.label} sections`}
        className="scrollbar-none mx-auto flex max-w-7xl items-center gap-1 overflow-x-auto px-3 sm:gap-2 sm:px-6 lg:px-8"
      >
        {pillar.tabs.map((tab) => {
          const isCurrent = activeTab?.to === tab.to
          return (
            <Link
              key={tab.to}
              to={tab.to}
              aria-current={isCurrent ? 'page' : undefined}
              className={`relative shrink-0 whitespace-nowrap border-b-2 px-2.5 py-3 text-[13px] font-semibold transition-colors sm:px-3.5 sm:text-sm ${
                isCurrent
                  ? 'border-transparent text-content-primary'
                  : 'border-transparent text-content-secondary hover:border-brand-border/60 hover:text-content-primary'
              }`}
            >
              {tab.label}
            </Link>
          )
        })}
        {pillar.id === 'macro' ? (
          <Link to="/macro/methodology" className="ml-auto shrink-0 py-3 text-xs font-semibold text-content-tertiary hover:text-brand-peach">
            Methodology
          </Link>
        ) : null}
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
      className={`shrink-0 items-center gap-2 whitespace-nowrap border px-2.5 py-1.5 font-mono text-xs transition-colors ${
        primary.kind === 'live'
          ? 'border-positive/60 bg-positive/10 text-positive hover:bg-positive/20'
          : 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-content-primary'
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
  const visiblePillars = NAV_PILLARS
  const { pillar: activePillar, activeTab } = resolveSectionSubNav(location.pathname)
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
      <div className="mx-auto flex max-w-7xl items-center justify-between gap-4 px-3 py-3 sm:px-6 sm:py-3.5 lg:px-8">
        <div className="flex min-w-0 shrink-0 items-center gap-3 xl:gap-5">
          <Link
            to="/"
            className="flex shrink-0 items-center gap-2.5 py-0.5 transition-opacity hover:opacity-90"
            aria-label="Plether Insights home"
          >
            <img src="/logomark.svg" alt="" className="h-7 w-7 shrink-0" />
            <img src="/logotype.svg" alt="Plether" className="hidden h-5 w-auto sm:block lg:max-[1090px]:hidden" />
            <span className="insights-wordmark flex items-center border-l border-brand-border/35 pl-2.5">
              <img
                src="/insights-logotype.svg"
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

        <div className="flex min-w-0 flex-1 items-center justify-end gap-2.5 sm:flex-initial">
          {activePillar.id !== 'macro' ? <MacroNavPill /> : null}
          <GlobalSearch className="w-full min-w-0 max-w-[210px] sm:w-48 lg:w-44 xl:w-48" />
          <button
            ref={menuButton}
            type="button"
            aria-label={mobileOpen ? 'Close navigation menu' : 'Open navigation menu'}
            aria-expanded={mobileOpen}
            aria-controls="mobile-nav-drawer"
            onClick={() => {
              setDrawerOpenAtPath((prev) => (prev === location.pathname ? null : location.pathname))
            }}
            className="inline-flex h-9 w-9 shrink-0 cursor-pointer items-center justify-center border border-brand-border/35 bg-app-bg font-mono text-base text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach lg:hidden"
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
          className="insights-drawer absolute inset-x-0 top-full max-h-[calc(100dvh-100%)] overflow-y-auto overscroll-contain border-y border-brand-border/25 bg-surface-panel px-4 py-4 lg:hidden"
        >
          <div className="mx-auto max-w-7xl space-y-4">
            <MacroNavPill
              compact
              onNavigate={() => {
                setDrawerOpenAtPath(null)
              }}
            />
            {visiblePillars.map((pillar) => {
              const isActivePillar = activePillar.id === pillar.id
              if (pillar.tabs.length === 0) {
                return (
                  <div key={pillar.id}>
                    <Link
                      to={pillar.to}
                      aria-current={isActivePillar ? 'page' : undefined}
                      onClick={() => {
                        setDrawerOpenAtPath(null)
                      }}
                      className={`block border px-3 py-2 text-sm font-semibold transition-colors ${
                        isActivePillar
                          ? 'selected-control'
                          : 'border-brand-border/25 bg-app-bg text-content-primary hover:border-brand-peach'
                      }`}
                    >
                      <span className="insights-label">{pillar.label}</span>
                    </Link>
                  </div>
                )
              }

              return (
                <div key={pillar.id} className="space-y-1.5">
                  <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
                    {pillar.label}
                  </p>
                  <div className="grid gap-1 sm:grid-cols-2">
                    {pillar.tabs.map((tab) => {
                      const isTabActive = pillar.id === 'macro'
                        ? isActivePillar && (activeTab?.to ?? '/macro') === tab.to
                        : location.pathname === tab.to || location.pathname.startsWith(`${tab.to}/`)
                      return (
                        <Link
                          key={tab.to}
                          to={tab.to}
                          aria-current={isTabActive ? 'page' : undefined}
                          onClick={() => {
                            setDrawerOpenAtPath(null)
                          }}
                          className={`block border px-3 py-2 transition-colors ${
                            isTabActive
                              ? 'border-brand-orange/60 bg-brand-orange/15 text-content-primary'
                              : 'border-brand-border/20 bg-app-bg/60 text-content-secondary hover:border-brand-border/45 hover:text-content-primary'
                          }`}
                        >
                          <div className="flex items-center justify-between text-xs font-semibold">
                            <span className="insights-label">{tab.label}</span>
                            {isTabActive ? (
                              <span className="font-mono text-[10px] text-brand-peach">Active</span>
                            ) : null}
                          </div>
                          <p className="mt-0.5 text-[11px] leading-4 text-content-tertiary">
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
  const statusQuery = useInsightsStatus()
  const live = useLiveDivisionsSummary()
  const chain = resolvePerpsChain(statusQuery.data?.chainId)
  const snapshot = live.data?.status === 'ready' ? live.data : null
  const blockNumber = snapshot?.snapshotBlock ?? statusQuery.data?.latestIndexedBlock ?? null
  const observedAt = snapshot?.snapshotAt ?? statusQuery.data?.latestIndexedAt ?? null
  const healthy = snapshot !== null || statusQuery.data?.healthy === true
  const checking = live.isLoading && statusQuery.isLoading
  const linkClass =
    'text-content-secondary transition-colors hover:text-content-primary'

  return (
    <footer className="mt-auto border-t border-brand-border/30 bg-surface-panel/50">
      <div className="mx-auto flex max-w-7xl flex-col gap-3 px-4 py-5 text-xs text-content-secondary sm:flex-row sm:items-center sm:justify-between sm:px-6 lg:px-8">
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
        </div>
        <div
          className="flex items-center gap-2 font-mono text-content-secondary"
          title={observedAt ? `Observed ${formatUtc(observedAt)}` : undefined}
        >
          <span
            className={`h-2 w-2 rounded-full ${
              healthy ? 'bg-positive' : checking ? 'bg-brand-yellow' : 'bg-brand-orange'
            }`}
          />
          {checking
            ? 'Checking protocol telemetry'
            : blockNumber != null
              ? `${chain.shortName} · Block ${Number(blockNumber).toLocaleString('en-US')}`
              : live.isError && statusQuery.isError
                ? 'Protocol telemetry unavailable'
                : 'Syncing protocol telemetry'}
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
      <main ref={content} className="mx-auto w-full max-w-7xl flex-1 px-3 py-5 sm:px-6 sm:py-7 lg:px-8">
        {children}
      </main>
      <Footer />
    </div>
  )
}
