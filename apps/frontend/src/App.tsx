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
const RiskDisclaimer = lazy(() => import('./components/RiskDisclaimer').then((module) => ({ default: module.RiskDisclaimer })))
const TestnetWelcomeModal = lazy(() => import('./components/TestnetWelcomeModal').then((module) => ({ default: module.TestnetWelcomeModal })))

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
        {isSepoliaDeployment() ? <TestnetWelcomeModal /> : <RiskDisclaimer />}
      </Suspense>
    </BrowserRouter>
  )
}

export default App
