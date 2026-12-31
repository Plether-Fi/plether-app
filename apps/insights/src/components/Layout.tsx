import { useContext, useEffect, useLayoutEffect, useRef, useState, type ReactNode } from 'react'
import { Link, useLocation } from 'react-router-dom'
import { useOverview } from '../api/infra'
import { useInsightsStatus } from '../api/queries'
import { selectPrimaryMacroEvent, useMacroManifest } from '../api/macro'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { usePresence } from '../hooks/usePresence'
import { useI18n } from '../i18n'
import { LanguageLoadError, LanguageSelector } from '../i18n/LanguageSelector'
import { hasLanguageChoice } from '../i18n/locales'
import { MacroCountdown } from '../macro/MacroCountdown'
import { eventTime, symbol } from '../macro/desk/format'
import {
  NAV_PILLARS,
  macroSeriesNames,
  resolveActivePillar,
  resolveRouteTitle,
  resolveSectionSubNav,
} from '../navigation/routes'
import { ThemeContext } from '../theme'
import { resolvePerpsChain, withInsightsSource } from '../utils/chain'
import { AnalyticsConsentBanner, AnalyticsSettings } from './AnalyticsConsent'
import { GlobalSearch } from './GlobalSearch'
import { ThemeToggle } from './InsightsTheme'
import { SlidingGroup } from './SlidingGroup'

const pageOrder = NAV_PILLARS.flatMap(pillar => pillar.tabs.length ? pillar.tabs.map(tab => tab.to) : [pillar.to])

function pillarLinkClass(isActive: boolean): string {
  return [
    'whitespace-nowrap border px-2 py-2 text-sm font-semibold leading-5 transition-colors focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-interactive',
    isActive
      ? 'border-transparent text-interactive'
      : 'border-transparent text-content-secondary hover:border-interactive/45 hover:bg-interactive/10 hover:text-content-primary',
  ].join(' ')
}

function SectionSubNav() {
  const { t } = useI18n()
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
        aria-label={t('shell.nav.sections', { pillar: t(pillar.labelId) })}
        className="insights-shell flex flex-wrap items-center gap-x-1 sm:gap-x-2"
      >
        {pillar.tabs.map((tab) => {
          const isCurrent = activeTab?.to === tab.to
          return (
            <Link
              key={tab.to}
              to={tab.to}
              aria-current={isCurrent ? 'page' : undefined}
              aria-label={t(tab.labelId)}
              className={`relative flex min-h-touch grow items-center justify-center whitespace-nowrap border-b-2 max-xs:basis-1/4 px-2 py-2 text-xs font-semibold transition-colors sm:grow-0 sm:px-3 sm:text-sm lg:px-4 ${
                isCurrent
                  ? 'border-transparent text-content-primary'
                  : 'border-transparent text-content-secondary hover:border-brand-border/60 hover:text-content-primary'
              }`}
            >
              <span className="lg:hidden">{t(tab.shortLabelId)}</span>
              <span className="hidden lg:inline">{t(tab.labelId)}</span>
            </Link>
          )
        })}
      </SlidingGroup>
    </div>
  )
}

function MacroNavPill({ onNavigate, compact = false }: { onNavigate?: () => void; compact?: boolean }) {
  const { t, fmt } = useI18n()
  const manifestQuery = useMacroManifest()
  const manifest = manifestQuery.data?.manifest
  const offsetMs = manifestQuery.data?.serverClockOffsetMs ?? 0
  const referenceNowMs = manifestQuery.data ? manifestQuery.data.fetchedAtMs + offsetMs : 0
  const primary = selectPrimaryMacroEvent(manifest, referenceNowMs)
  if (!primary) return null

  const { catalyst, slug, sessionWindow } = primary.event
  const tokyoTime = (iso: string) => fmt.date(new Date(iso), {
    timeZone: 'Asia/Tokyo', hour: '2-digit', minute: '2-digit', hourCycle: 'h23',
  })
  const series = symbol(catalyst)
  const date = new Date(eventTime(primary.event))
  const label = primary.kind === 'live' ? t('shell.release.live', { series })
    : primary.kind === 'replay' ? t('shell.release.replay', { series })
      : compact ? t('shell.release.next', { series })
        : t('shell.release.date', { series, date: fmt.date(date, { day: 'numeric', month: 'short' }) })
  return (
    <Link
      to={`/macro/${primary.event.slug}`}
      onClick={onNavigate}
      title={t('shell.release.title', { name: t(macroSeriesNames[catalyst].full), slug })}
      className={`min-h-header-action shrink-0 items-center gap-2 border px-2.5 py-1.5 font-mono text-xs transition-colors ${
        primary.kind === 'live'
          ? 'border-interactive/60 bg-interactive/10 text-interactive hover:bg-interactive/20'
          : 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-interactive hover:text-interactive'
      } ${compact ? 'inline-flex w-full flex-wrap justify-between' : 'hidden whitespace-nowrap xl:inline-flex'}`}
    >
      <span className="font-semibold text-content-primary">{label}</span>
      {compact && (primary.kind !== 'replay' ? (
        <MacroCountdown
          effectiveAt={primary.event.effectiveAt}
          schedulingStatus={primary.event.schedulingStatus}
          timingPrecision={primary.event.timingPrecision}
          sessionWindowLabel={primary.event.timingPrecision === 'day_only' && sessionWindow
            ? t('shell.release.tokyoSession', { start: tokyoTime(sessionWindow.startAt), end: tokyoTime(sessionWindow.endAt) })
            : null}
          windowPostMinutes={primary.event.windowPostMinutes ?? 60}
          serverClockOffsetMs={offsetMs}
          compact
        />
      ) : (
        <span className="text-brand-peach">
          {fmt.date(date, { day: 'numeric', month: 'short', year: 'numeric' })} →
        </span>
      ))}
    </Link>
  )
}

function Header() {
  const { t } = useI18n()
  const location = useLocation()
  const path = location.pathname.replace(/\/$/, '') || '/'
  const { pillar: activePillar, activeTab: section } = resolveSectionSubNav(location.pathname)
  const activeLocation = path === activePillar.to || section ? 'page' : 'location'
  const hasSettings = useContext(ThemeContext) !== null || hasLanguageChoice
  const [panel, setPanel] = useState<{ name: 'mobile' | 'settings'; path: string } | null>(null)
  if (panel && panel.path !== path) setPanel(null)
  const mobileOpen = panel?.name === 'mobile'
  const settingsOpen = panel?.name === 'settings'
  const drawer = usePresence(mobileOpen, 120)
  const settings = usePresence(settingsOpen, 120)
  const menuButton = useRef<HTMLButtonElement>(null)
  const settingsButton = useRef<HTMLButtonElement>(null)

  useEffect(() => {
    if (!panel) return
    const trigger = panel.name === 'mobile' ? menuButton.current : settingsButton.current
    const root = panel.name === 'mobile' ? trigger?.closest('header') : trigger?.parentElement
    const desktop = window.matchMedia('(min-width: 64rem)')
    function close() {
      setPanel(null)
    }
    function dismissOutside(event: Event) {
      if (event.target instanceof Node && !root?.contains(event.target)) close()
    }
    function onKeyDown(e: KeyboardEvent) {
      if (e.key === 'Escape') {
        close()
        trigger?.focus({ preventScroll: true })
      }
    }
    desktop.addEventListener('change', close)
    document.addEventListener('keydown', onKeyDown)
    document.addEventListener('pointerdown', dismissOutside)
    document.addEventListener('focusin', dismissOutside)
    return () => {
      desktop.removeEventListener('change', close)
      document.removeEventListener('keydown', onKeyDown)
      document.removeEventListener('pointerdown', dismissOutside)
      document.removeEventListener('focusin', dismissOutside)
    }
  }, [panel])

  return (
    <header className="insights-header sticky top-0 z-40 border-b border-brand-border/30 bg-surface-panel">
      <div className="insights-shell flex items-center justify-between gap-2 py-3 xs:gap-3 sm:gap-4 sm:py-4">
        <div className="flex min-w-0 shrink-0 items-center gap-3 lg:shrink xl:gap-5">
          <Link
            to="/"
            className="flex min-h-header-action min-w-header-action shrink-0 items-center gap-2.5 transition-opacity hover:opacity-90"
            aria-label={t('shell.nav.home')}
          >
            <img src="/logomark.svg" width="211" height="211" alt="" className="h-7 w-7 shrink-0" />
            <img src="/logotype.svg" width="297" height="77" alt="Plether" className="hidden h-5 w-auto sm:block lg:max-xl:hidden" />
            <span className="insights-wordmark hidden items-center border-s border-brand-border/35 ps-2.5 xs:flex">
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
            className="hidden min-w-0 flex-wrap items-center gap-0.5 lg:flex"
            aria-label={t('shell.nav.primary')}
          >
            {NAV_PILLARS.map((pillar) => {
              const isActive = activePillar.id === pillar.id
              return (
                <Link
                  key={pillar.id}
                  to={pillar.to}
                  aria-current={isActive ? activeLocation : undefined}
                  className={pillarLinkClass(isActive)}
                >
                  <span className="insights-label">{t(pillar.labelId)}</span>
                </Link>
              )
            })}
          </SlidingGroup>
        </div>

        <div className="flex min-w-0 flex-1 items-center justify-end gap-1 xs:gap-2 sm:flex-initial lg:shrink-0">
          {activePillar.id !== 'macro' ? <MacroNavPill /> : null}
          <GlobalSearch className="w-full min-w-0 xs:max-w-64 sm:w-56 lg:w-40 xl:w-44" />
          <button
            ref={menuButton}
            type="button"
            aria-label={mobileOpen ? t('shell.nav.close') : t('shell.nav.open')}
            aria-expanded={mobileOpen}
            aria-controls="mobile-nav-drawer"
            onClick={() => {
              setPanel(mobileOpen ? null : { name: 'mobile', path })
            }}
            className="inline-flex size-header-action shrink-0 cursor-pointer items-center justify-center border border-brand-border/35 bg-app-bg font-mono text-base text-content-primary transition-colors hover:border-interactive hover:text-interactive lg:hidden"
          >
            <span aria-hidden="true">{mobileOpen ? '✕' : '☰'}</span>
          </button>
          {hasSettings && (
            <div className="relative hidden shrink-0 lg:block">
              <button
                ref={settingsButton}
                type="button"
                aria-label={t('shell.nav.settings')}
                title={t('shell.nav.settings')}
                aria-controls="header-settings"
                aria-expanded={settingsOpen}
                onClick={() => {
                  setPanel(settingsOpen ? null : { name: 'settings', path })
                }}
                className="flex size-header-action cursor-pointer items-center justify-center border border-brand-border/35 bg-app-bg text-content-secondary transition-colors hover:border-interactive hover:text-interactive aria-expanded:border-interactive aria-expanded:text-interactive"
              >
                <svg aria-hidden="true" viewBox="0 1 24 24" fill="none" stroke="currentColor" strokeWidth="1.7" strokeLinejoin="round" className="size-5">
                  <path d="M10 2h4l.6 2.6 1.7.7 2.3-1.4 2.8 2.8L20 9l.7 1.7 2.3.5v3.6l-2.3.5L20 17l1.4 2.3-2.8 2.8-2.3-1.4-1.7.7L14 24h-4l-.6-2.6-1.7-.7-2.3 1.4-2.8-2.8L4 17l-.7-1.7-2.3-.5v-3.6l2.3-.5L4 9 2.6 6.7l2.8-2.8 2.3 1.4 1.7-.7Z" />
                  <circle cx="12" cy="13" r="3.5" />
                </svg>
              </button>
              {settings.mounted && (
                <div
                  id="header-settings"
                  role="group"
                  aria-label={t('shell.nav.settings')}
                  inert={settings.exiting}
                  aria-hidden={settings.exiting || undefined}
                  className="insights-drawer absolute end-0 top-full mt-2 w-max min-w-56 max-w-72 space-y-2 border border-brand-border/35 bg-surface-panel p-2"
                >
                  <LanguageSelector />
                  {settingsOpen && <LanguageLoadError />}
                  <ThemeToggle />
                </div>
              )}
            </div>
          )}
        </div>
      </div>

      {/* Keep retry reachable when the desktop popover would cover the header alert. */}
      {!settingsOpen && <LanguageLoadError className="insights-shell justify-end pb-2" />}
      {drawer.mounted ? (
        <nav
          id="mobile-nav-drawer"
          aria-label={t('shell.nav.mobile')}
          inert={drawer.exiting}
          aria-hidden={drawer.exiting || undefined}
          className="insights-drawer absolute inset-x-0 top-full max-h-[calc(100dvh-100%)] overflow-y-auto overscroll-contain border-y border-brand-border/25 bg-surface-panel py-4 lg:hidden"
        >
          <div className="insights-shell space-y-4">
            <LanguageSelector />
            <ThemeToggle />
            <MacroNavPill
              compact
              onNavigate={() => {
                setPanel(null)
              }}
            />
            {NAV_PILLARS.map((pillar) => {
              const isActivePillar = activePillar.id === pillar.id
              if (pillar.tabs.length === 0) {
                const isCurrent = path === pillar.to
                return (
                  <div key={pillar.id}>
                    <Link
                      to={pillar.to}
                      aria-current={isCurrent ? 'page' : undefined}
                      onClick={() => {
                        setPanel(null)
                      }}
                      className={`flex min-h-touch items-center border px-3 py-2 text-sm font-semibold transition-colors ${
                        isCurrent
                          ? 'selected-control'
                          : 'border-brand-border/25 bg-app-bg text-content-primary hover:border-interactive'
                      }`}
                    >
                      <span className="insights-label">{t(pillar.labelId)}</span>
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
                    {t(pillar.labelId)}
                    {activeGroup ? (
                      <span className="text-2xs normal-case tracking-normal text-interactive">{t('shell.nav.active')}</span>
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
                            setPanel(null)
                          }}
                          className={`block border px-3 py-2 transition-colors ${
                            isTabActive
                              ? 'selected-control'
                              : 'border-brand-border/20 bg-app-bg/60 text-content-secondary hover:border-brand-border/45 hover:text-content-primary'
                          }`}
                        >
                          <div className="flex items-center justify-between text-xs font-semibold">
                            <span className="insights-label">{t(tab.labelId)}</span>
                            {isTabActive ? (
                              <span className="font-mono text-2xs text-interactive">{t('shell.nav.active')}</span>
                            ) : null}
                          </div>
                          <p className="mt-0.5 text-xs leading-4 text-content-tertiary">
                            {t(tab.descriptionId)}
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
  const { t, fmt } = useI18n()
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
  const head = data?.headBlock
  const block = head && /^\d+$/.test(head) ? BigInt(head) : indexer?.latestIndexedBlock
  const observedAt = data?.observedAt ?? indexer?.latestIndexedAt
  const failed = protocol ? overview.isError : archive && statusQuery.isError
  const source = archive ? t('shell.footer.archive') : t('shell.footer.protocol')
  const observation = block != null
    ? t('shell.footer.block', { source, block: fmt.number(block) })
    : observedAt ? t('shell.footer.snapshot', { source }) : null
  const linkClass =
    'text-content-secondary transition-colors hover:text-content-primary'

  return (
    <footer className="mt-auto border-t border-brand-border/30 bg-surface-panel/50">
      <div className="insights-shell flex flex-col gap-3 py-5 text-xs text-content-secondary lg:flex-row lg:items-center lg:justify-between">
        <div className="flex flex-wrap items-center gap-x-4 gap-y-2">
          <span>{t('shell.footer.copyright')}</span>
          <a href={withInsightsSource(chain.tradeAppUrl)} className={linkClass}>
            <span className="insights-label">{t('shell.footer.trade', { network: chain.shortName })}</span> ↗
          </a>
          <a href={`${chain.tradeAppUrl}/terms`} target="_blank" rel="noopener" className={linkClass}>
            <span className="insights-label">{t('shell.footer.terms')}</span>
          </a>
          <a href={`${chain.tradeAppUrl}/privacy`} target="_blank" rel="noopener" className={linkClass}>
            <span className="insights-label">{t('shell.footer.privacy')}</span>
          </a>
          <a href={`${chain.tradeAppUrl}/risk`} target="_blank" rel="noopener" className={linkClass}>
            <span className="insights-label">{t('shell.footer.risk')}</span>
          </a>
          <AnalyticsSettings />
        </div>
        <div className="flex flex-wrap items-baseline gap-x-3 gap-y-1 font-mono tabular-nums text-content-secondary lg:justify-end">
          <span>
            {chain.shortName}
            {observation ? <> · <span className="inline-block">{observation}</span></> : null}
          </span>
          {observation ? (
            <span>{observedAt ? t('shell.footer.observed', { time: fmt.formatUtc(observedAt) }) : t('shell.footer.timeUnknown')}</span>
          ) : null}
          {failed ? (
            <span className="text-warning">{t('shell.footer.failed', { source })}</span>
          ) : null}
        </div>
      </div>
    </footer>
  )
}

export function Layout({ children }: { children: ReactNode }) {
  const { t, fmt } = useI18n()
  const location = useLocation()
  const { pillar, activeTab } = resolveSectionSubNav(location.pathname)
  const content = usePanelSlide<HTMLElement>(pageOrder.indexOf(activeTab?.to ?? pillar.to))

  useLayoutEffect(() => {
    document.title = resolveRouteTitle(location.pathname, t, fmt)
  }, [location.pathname, t, fmt])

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
