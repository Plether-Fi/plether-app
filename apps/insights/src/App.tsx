import { lazy, Suspense, useCallback, useMemo, useState, type ReactNode } from 'react'
import { usePrefetchQuery, useQueryClient } from '@tanstack/react-query'
import { BrowserRouter, Link, Navigate, Route, Routes, useLocation, useMatch, useParams } from 'react-router-dom'
import { DEFAULT_COMPETITION_SLUG } from './api/client'
import { macroManifestOptions, useMacroManifest } from './api/macro'
import { Layout } from './components/Layout'
import { Analytics } from './analytics/Analytics'
import { LoadingState, Panel } from './components/ui'
import { RegistrationWalletContext } from './wallet/context'
import { useI18n } from './i18n'
import { LocaleProvider } from './i18n/LocaleProvider'

const AccountPage = lazy(() => import('./pages/AccountPage').then(m => ({ default: m.AccountPage })))
const CompetitionArchivePage = lazy(() => import('./pages/CompetitionArchivePage').then(m => ({ default: m.CompetitionArchivePage })))
const CompetitionMethodologyPage = lazy(() => import('./pages/CompetitionMethodologyPage').then(m => ({ default: m.CompetitionMethodologyPage })))
const ContractDetailPage = lazy(() => import('./pages/ContractDetailPage').then(m => ({ default: m.ContractDetailPage })))
const DivisionsWalletPage = lazy(() => import('./pages/DivisionsWalletPage').then(m => ({ default: m.DivisionsWalletPage })))
const ExecutionPage = lazy(() => import('./pages/ExecutionPage').then(m => ({ default: m.ExecutionPage })))
const InfraPage = lazy(() => import('./pages/InfraPage').then(m => ({ default: m.InfraPage })))
const KeeperDetailPage = lazy(() => import('./pages/KeeperDetailPage').then(m => ({ default: m.KeeperDetailPage })))
const KeepersPage = lazy(() => import('./pages/KeepersPage').then(m => ({ default: m.KeepersPage })))
const LeaderboardPage = lazy(() => import('./pages/LeaderboardPage').then(m => ({ default: m.LeaderboardPage })))
const LiquidityEpochPage = lazy(() => import('./pages/LiquidityEpochPage').then(m => ({ default: m.LiquidityEpochPage })))
const LiquidityOpsPage = lazy(() => import('./pages/LiquidityOpsPage').then(m => ({ default: m.LiquidityOpsPage })))
const MethodologyPage = lazy(() => import('./pages/MethodologyPage').then(m => ({ default: m.MethodologyPage })))
const OracleFeedDetailPage = lazy(() => import('./pages/OracleFeedDetailPage').then(m => ({ default: m.OracleFeedDetailPage })))
const OraclePage = lazy(() => import('./pages/OraclePage').then(m => ({ default: m.OraclePage })))
const OracleUpdateDetailPage = lazy(() => import('./pages/OracleUpdateDetailPage').then(m => ({ default: m.OracleUpdateDetailPage })))
const OverviewPage = lazy(() => import('./pages/OverviewPage').then(m => ({ default: m.OverviewPage })))
const PositionLifecyclePage = lazy(() => import('./pages/PositionLifecyclePage').then(m => ({ default: m.PositionLifecyclePage })))
const ProtocolPage = lazy(() => import('./pages/ProtocolPage').then(m => ({ default: m.ProtocolPage })))
const ReferralsPage = lazy(() => import('./pages/ReferralsPage').then(m => ({ default: m.ReferralsPage })))
const SponsoredPage = lazy(() => import('./pages/SponsoredPage').then(m => ({ default: m.SponsoredPage })))
const TradingAccountDetailPage = lazy(() => import('./pages/TradingAccountDetailPage').then(m => ({ default: m.TradingAccountDetailPage })))
const TradingAccountsPage = lazy(() => import('./pages/TradingAccountsPage').then(m => ({ default: m.TradingAccountsPage })))
const TransactionPage = lazy(() => import('./pages/TransactionPage').then(m => ({ default: m.TransactionPage })))
const TreasuryPage = lazy(() => import('./pages/TreasuryPage').then(m => ({ default: m.TreasuryPage })))
const WalletPage = lazy(() => import('./pages/WalletPage').then(m => ({ default: m.WalletPage })))
const WeeklyResultsPage = lazy(() => import('./pages/WeeklyResultsPage').then(m => ({ default: m.WeeklyResultsPage })))
const WalletProvider = lazy(() => import('./wallet/WalletProvider').then(m => ({ default: m.WalletProvider })))
const DivisionsRegistrationPage = lazy(() =>
  import('./pages/DivisionsRegistrationPage').then(m => ({ default: m.DivisionsRegistrationPage })),
)
const MacroHubPage = lazy(() =>
  import('./pages/MacroHubPage').then((mod) => ({ default: mod.MacroHubPage })),
)
const MacroSeriesPage = lazy(() =>
  import('./pages/MacroSeriesPage').then((mod) => ({ default: mod.MacroSeriesPage })),
)
const MacroEventPage = lazy(() =>
  import('./pages/MacroEventPage').then((mod) => ({ default: mod.MacroEventPage })),
)
const MacroMethodologyPage = lazy(() =>
  import('./pages/MacroMethodologyPage').then((mod) => ({ default: mod.MacroMethodologyPage })),
)
const FxSandboxPage = lazy(() => import('./pages/FxSandboxPage'))

function RegistrationWallet({ children }: { children: ReactNode }) {
  const queryClient = useQueryClient()
  const matchingRegister = useMatch('/register')
  const matchingReferrals = useMatch('/referrals')
  const needsWallet = matchingRegister !== null || matchingReferrals !== null
  const [enabled, setEnabled] = useState(needsWallet)
  const [pendingConnect, setPendingConnect] = useState(false)
  // Wagmi caches connectors for this tab. Once wallet features load, keep
  // their provider and signing guard together across route changes.
  if (needsWallet && !enabled) setEnabled(true)

  const handleDeferredConnect = useCallback(() => {
    setPendingConnect(true)
    setEnabled(true)
  }, [])

  const deferredContext = useMemo(
    () => ({
      configured: Boolean((import.meta.env.VITE_PRIVY_APP_ID as string | undefined)?.trim()),
      ready: true,
      isSelecting: false,
      connect: handleDeferredConnect,
      selectWallet: () => { /* Wallet provider mounts on demand before selection. */ },
      wallets: [],
      error: null,
    }),
    [handleDeferredConnect],
  )

  if (enabled) {
    return (
      <WalletProvider queryClient={queryClient} autoConnect={pendingConnect}>
        {children}
      </WalletProvider>
    )
  }

  return (
    <RegistrationWalletContext.Provider value={deferredContext}>
      {children}
    </RegistrationWalletContext.Provider>
  )
}

function PageFallback() {
  return (
    <Panel>
      <LoadingState rows={6} />
    </Panel>
  )
}

function MacroHubRoute({ view }: { view: 'events' | 'risk' }) {
  // Start the schedule request while the browser downloads the charts.
  usePrefetchQuery(macroManifestOptions)
  return <MacroHubPage view={view} />
}

function MacroSlugRoute() {
  const { slug = '' } = useParams()
  const manifestQuery = useMacroManifest()

  if (manifestQuery.isLoading && !manifestQuery.data) {
    return <PageFallback />
  }

  const manifest = manifestQuery.data?.manifest
  if (!manifest?.features.enabled) {
    return <NotFoundPage />
  }

  const matchedCatalyst = manifest.catalysts.find((c) => c.key === slug)
  if (matchedCatalyst) {
    return <MacroSeriesPage catalystKey={matchedCatalyst.key} />
  }

  if (manifest.events.some((e) => e.slug === slug)) {
    return <MacroEventPage slug={slug} />
  }

  return <NotFoundPage />
}

function LegacyHedgeRedirect() {
  const { search, hash } = useLocation()
  return <Navigate to={{ pathname: '/sandbox', search, hash }} replace />
}

function LegacyCompetitionWalletRedirect() {
  const { address = '' } = useParams()
  return <Navigate to={`/competitions/${DEFAULT_COMPETITION_SLUG}/wallets/${address}`} replace />
}

function NotFoundPage() {
  const location = useLocation()
  const { t, rich } = useI18n()
  return (
    <Panel className="mx-auto max-w-2xl p-8 text-center">
      <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
        {t('shared.notFound.code')}
      </p>
      <h1 data-insights-not-found="" className="mt-2 text-2xl font-semibold text-content-primary sm:text-3xl">
        {t('shared.notFound.heading')}
      </h1>
      <p className="mt-3 text-sm leading-6 text-content-secondary">
        {rich('shared.notFound.body', {
          path: <code dir="ltr" className="inline-block max-w-full wrap-anywhere border border-brand-border/25 bg-app-bg px-1.5 py-0.5 font-mono text-xs text-content-primary">
            {location.pathname}
          </code>,
        })}
      </p>
      <div className="mt-6 grid grid-cols-2 justify-center gap-3 text-sm font-semibold sm:flex [&>a]:inline-flex [&>a]:min-h-touch [&>a]:items-center [&>a]:justify-center lg:[&>a]:min-h-control">
        <Link
          to="/"
          className="border primary-action px-4 py-2 transition-colors"
        >
          {t('shared.notFound.overview')}
        </Link>
        <Link
          to="/execution"
          className="border border-brand-border/35 px-4 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
        >
          {t('shared.notFound.execution')}
        </Link>
        <Link
          to="/liquidity"
          className="border border-brand-border/35 px-4 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
        >
          {t('shared.notFound.liquidity')}
        </Link>
        <Link
          to="/divisions"
          className="border border-brand-border/35 px-4 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
        >
          {t('shared.notFound.divisions')}
        </Link>
      </div>
    </Panel>
  )
}

function AppRoutes() {
  return (
    <Routes>
      <Route path="/" element={<OverviewPage />} />
      <Route path="/execution" element={<ExecutionPage />} />
      <Route path="/macro" element={<MacroHubRoute view="events" />} />
      <Route path="/macro/risk-scanner" element={<MacroHubRoute view="risk" />} />
      <Route path="/macro/methodology" element={<MacroMethodologyPage />} />
      <Route path="/macro/:slug" element={<MacroSlugRoute />} />
      <Route path="/sandbox" element={<FxSandboxPage />} />
      <Route path="/hedge" element={<LegacyHedgeRedirect />} />
      <Route path="/oracle" element={<OraclePage />} />
      <Route path="/oracle/updates/:id" element={<OracleUpdateDetailPage />} />
      <Route path="/oracle/feeds/:feedId" element={<OracleFeedDetailPage />} />
      <Route path="/liquidity" element={<LiquidityOpsPage />} />
      <Route path="/liquidity/epochs/:epoch" element={<LiquidityEpochPage />} />
      <Route path="/keepers" element={<KeepersPage />} />
      <Route path="/keepers/:address" element={<KeeperDetailPage />} />
      <Route path="/sponsored" element={<SponsoredPage />} />
      <Route path="/trading-accounts" element={<TradingAccountsPage />} />
      <Route path="/trading-accounts/:address" element={<TradingAccountDetailPage />} />
      <Route path="/treasury" element={<TreasuryPage />} />
      <Route path="/protocol" element={<ProtocolPage />} />
      <Route path="/protocol/contracts/:contractId" element={<ContractDetailPage />} />
      <Route path="/infra" element={<InfraPage />} />
      <Route path="/wallets/:address" element={<AccountPage />} />
      <Route
        path="/wallets/:address/positions/:positionId"
        element={<PositionLifecyclePage />}
      />
      <Route path="/tx/:txHash" element={<TransactionPage />} />
      <Route path="/divisions" element={<LeaderboardPage />} />
      <Route path="/divisions/wallets/:address" element={<DivisionsWalletPage />} />
      <Route path="/results" element={<WeeklyResultsPage />} />
      <Route path="/referrals" element={<ReferralsPage />} />
      <Route path="/register" element={<DivisionsRegistrationPage />} />
      <Route path="/competitions/:slug/register" element={<Navigate to="/archive/september-2026" replace />} />
      <Route path="/archive/september-2026" element={<CompetitionArchivePage />} />
      <Route path="/archive/september-2026/methodology" element={<CompetitionMethodologyPage />} />
      <Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} />
      <Route path="/archive/wallets/:address" element={<LegacyCompetitionWalletRedirect />} />
      <Route path="/methodology" element={<MethodologyPage />} />
      <Route path="*" element={<NotFoundPage />} />
    </Routes>
  )
}

export default function App() {
  return (
    <BrowserRouter>
      <Analytics />
      <LocaleProvider>
        <Layout>
          <Suspense fallback={<PageFallback />}>
            <RegistrationWallet>
              <AppRoutes />
            </RegistrationWallet>
          </Suspense>
        </Layout>
      </LocaleProvider>
    </BrowserRouter>
  )
}
