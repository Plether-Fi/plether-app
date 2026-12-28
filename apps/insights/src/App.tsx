import { lazy, Suspense } from 'react'
import { BrowserRouter, Link, Navigate, Route, Routes, useLocation, useParams } from 'react-router-dom'
import { DEFAULT_COMPETITION_SLUG } from './api'
import { useMacroManifest } from './api/macro'
import { Layout } from './components/Layout'
import { LoadingState, Panel } from './components/ui'
import { AccountPage } from './pages/AccountPage'
import { CompetitionArchivePage } from './pages/CompetitionArchivePage'
import { CompetitionMethodologyPage } from './pages/CompetitionMethodologyPage'
import { ContractDetailPage } from './pages/ContractDetailPage'
import { DivisionsRegistrationPage } from './pages/DivisionsRegistrationPage'
import { DivisionsWalletPage } from './pages/DivisionsWalletPage'
import { ExecutionPage } from './pages/ExecutionPage'
import { InfraPage } from './pages/InfraPage'
import { KeeperDetailPage } from './pages/KeeperDetailPage'
import { KeepersPage } from './pages/KeepersPage'
import { LeaderboardPage } from './pages/LeaderboardPage'
import { LiquidityEpochPage } from './pages/LiquidityEpochPage'
import { LiquidityOpsPage } from './pages/LiquidityOpsPage'
import { MethodologyPage } from './pages/MethodologyPage'
import { OracleFeedDetailPage } from './pages/OracleFeedDetailPage'
import { OraclePage } from './pages/OraclePage'
import { OracleUpdateDetailPage } from './pages/OracleUpdateDetailPage'
import { OverviewPage } from './pages/OverviewPage'
import { PositionLifecyclePage } from './pages/PositionLifecyclePage'
import { ProtocolPage } from './pages/ProtocolPage'
import { SponsoredPage } from './pages/SponsoredPage'
import { TradingAccountDetailPage } from './pages/TradingAccountDetailPage'
import { TradingAccountsPage } from './pages/TradingAccountsPage'
import { TransactionPage } from './pages/TransactionPage'
import { TreasuryPage } from './pages/TreasuryPage'
import { WalletPage } from './pages/WalletPage'
import { WeeklyResultsPage } from './pages/WeeklyResultsPage'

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

function MacroLazyFallback() {
  return (
    <Panel>
      <LoadingState rows={4} />
    </Panel>
  )
}

function MacroSlugRoute() {
  const { slug = '' } = useParams()
  const manifestQuery = useMacroManifest()

  if (manifestQuery.isLoading && !manifestQuery.data) {
    return <MacroLazyFallback />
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
  return (
    <Panel className="mx-auto max-w-2xl p-8 text-center">
      <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
        404 · Not Found
      </p>
      <h1 className="mt-2 text-2xl font-semibold text-content-primary sm:text-3xl">
        Page not found
      </h1>
      <p className="mt-3 text-sm leading-6 text-content-secondary">
        No Insights view exists at{' '}
        <code className="inline-block max-w-full wrap-anywhere border border-brand-border/25 bg-app-bg px-1.5 py-0.5 font-mono text-xs text-content-primary">
          {location.pathname}
        </code>
        .
      </p>
      <div className="mt-6 grid grid-cols-2 justify-center gap-3 text-sm font-semibold sm:flex [&>a]:inline-flex [&>a]:min-h-touch [&>a]:items-center [&>a]:justify-center lg:[&>a]:min-h-control">
        <Link
          to="/"
          className="border primary-action px-4 py-2 transition-colors"
        >
          Overview
        </Link>
        <Link
          to="/execution"
          className="border border-brand-border/35 px-4 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
        >
          Execution
        </Link>
        <Link
          to="/liquidity"
          className="border border-brand-border/35 px-4 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
        >
          Liquidity
        </Link>
        <Link
          to="/divisions"
          className="border border-brand-border/35 px-4 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
        >
          Divisions
        </Link>
      </div>
    </Panel>
  )
}

export default function App() {
  return (
    <BrowserRouter>
      <Layout>
        <Routes>
          <Route path="/" element={<OverviewPage />} />
          <Route path="/execution" element={<ExecutionPage />} />
          <Route
            path="/macro"
            element={
              <Suspense fallback={<MacroLazyFallback />}>
                <MacroHubPage />
              </Suspense>
            }
          />
          <Route
            path="/macro/risk-scanner"
            element={
              <Suspense fallback={<MacroLazyFallback />}>
                <MacroHubPage view="risk" />
              </Suspense>
            }
          />
          <Route
            path="/macro/methodology"
            element={
              <Suspense fallback={<MacroLazyFallback />}>
                <MacroMethodologyPage />
              </Suspense>
            }
          />
          <Route
            path="/macro/:slug"
            element={
              <Suspense fallback={<MacroLazyFallback />}>
                <MacroSlugRoute />
              </Suspense>
            }
          />
          <Route
            path="/sandbox"
            element={
              <Suspense fallback={<LoadingState />}>
                <FxSandboxPage />
              </Suspense>
            }
          />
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
          <Route path="/register" element={<DivisionsRegistrationPage />} />
          <Route path="/competitions/:slug/register" element={<Navigate to="/archive/september-2026" replace />} />
          <Route path="/archive/september-2026" element={<CompetitionArchivePage />} />
          <Route path="/archive/september-2026/methodology" element={<CompetitionMethodologyPage />} />
          <Route path="/competitions/:slug/wallets/:address" element={<WalletPage />} />
          <Route path="/archive/wallets/:address" element={<LegacyCompetitionWalletRedirect />} />
          <Route path="/methodology" element={<MethodologyPage />} />
          <Route path="*" element={<NotFoundPage />} />
        </Routes>
      </Layout>
    </BrowserRouter>
  )
}
