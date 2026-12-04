import { Suspense } from 'react'
import { lazyWithRetry as lazy } from './utils/lazyWithRetry'
import { BrowserRouter, Routes, Route } from 'react-router-dom'
import { Layout } from './components/layout'
import { TransactionModal } from './components/TransactionModal'
import { Spinner } from './components/ui/Spinner'
import { isSepoliaDeployment } from './utils/deployment'

const Perps = lazy(() => import('./pages/Perps'))
const Vaults = lazy(() => import('./pages/Vaults'))
const Terms = lazy(() => import('./pages/Terms'))
const Privacy = lazy(() => import('./pages/Privacy'))
const RiskDisclosurePage = lazy(() => import('./pages/RiskDisclosure'))
const WalletTermsAcceptanceModal = lazy(() =>
  import('./components/WalletTermsAcceptanceModal').then((module) => ({ default: module.WalletTermsAcceptanceModal }))
)
const TestnetWelcomeModal = lazy(() => import('./components/TestnetWelcomeModal').then((module) => ({ default: module.TestnetWelcomeModal })))
const AnalyticsConsentBanner = lazy(() => import('./components/AnalyticsConsentBanner').then((module) => ({ default: module.AnalyticsConsentBanner })))

function App() {
  return (
    <BrowserRouter>
      <Layout>
        <Suspense fallback={<div className="flex items-center justify-center min-h-[50vh]"><Spinner size="lg" /></div>}>
          <Routes>
            <Route path="/" element={<Perps />} />
            <Route path="/vaults" element={<Vaults />} />
            <Route path="/vaults/:trancheId" element={<Vaults />} />
            <Route path="/terms" element={<Terms />} />
            <Route path="/privacy" element={<Privacy />} />
            <Route path="/risk" element={<RiskDisclosurePage />} />
          </Routes>
        </Suspense>
      </Layout>
      <TransactionModal />
      <Suspense fallback={null}>
        <WalletTermsAcceptanceModal />
        {isSepoliaDeployment() ? <TestnetWelcomeModal /> : null}
        <AnalyticsConsentBanner />
      </Suspense>
    </BrowserRouter>
  )
}

export default App
