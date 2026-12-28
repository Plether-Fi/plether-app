import { Suspense, type ComponentType } from 'react'
import { lazyWithRetry as lazy } from './utils/lazyWithRetry'
import { Routes, Route } from 'react-router-dom'
import type { QueryClient } from '@tanstack/react-query'
import { PerpsAaProvider } from './perps-aa/PerpsAaProvider'
import { DeferredWalletProvider } from './wallet/DeferredWalletProvider'
import { useAccount } from 'wagmi'
import { AnalyticsConsentBanner } from './components/AnalyticsConsentBanner'
import { useLegalTermsGateStore } from './stores/legalTermsGateStore'
import { Layout } from './components/layout'
import { Spinner } from './components/ui/Spinner'
import { useTransactionModal } from './hooks/useTransactionModal'
import { isSepoliaDeployment } from './utils/deployment'

const pages = {
  Vaults: lazy(() => import('./pages/Vaults')),
  Terms: lazy(() => import('./pages/Terms')),
  Privacy: lazy(() => import('./pages/Privacy')),
  RiskDisclosure: lazy(() => import('./pages/RiskDisclosure')),
}
const Perps = lazy(() => import('./pages/Perps'))
const TransactionModal = lazy(() =>
  import('./components/TransactionModal').then((module) => ({ default: module.TransactionModal }))
)
const WalletTermsAcceptanceModal = lazy(() =>
  import('./components/WalletTermsAcceptanceModal').then((module) => ({ default: module.WalletTermsAcceptanceModal }))
)
const SponsoredTransactionsModal = lazy(() =>
  import('./components/SponsoredTransactionsModal').then((module) => ({ default: module.SponsoredTransactionsModal }))
)
const TestnetWelcomeModal = lazy(() => import('./components/TestnetWelcomeModal').then((module) => ({ default: module.TestnetWelcomeModal })))

function WalletPrompts() {
  const { isConnected } = useAccount()
  // Keep the terms controller mounted through disconnect so it can clear the gate.
  const activeGate = useLegalTermsGateStore((state) => state.status !== 'idle')
  if (!isConnected && !activeGate) return null
  return (
    <Suspense fallback={null}>
      <WalletTermsAcceptanceModal />
      <SponsoredTransactionsModal />
    </Suspense>
  )
}

function LazyTransactionModal() {
  const isOpen = useTransactionModal((state) => state.isOpen)
  if (!isOpen) return null
  return (
    <Suspense fallback={null}>
      <TransactionModal />
    </Suspense>
  )
}

interface AppProps {
  queryClient: QueryClient
  // The build supplies synchronous components to avoid streaming placeholders.
  staticPages?: Record<keyof typeof pages, ComponentType>
}

function App({ queryClient, staticPages }: AppProps) {
  const { Vaults, Terms, Privacy, RiskDisclosure } = staticPages ?? pages
  return (
    <DeferredWalletProvider queryClient={queryClient}>
      <PerpsAaProvider>
        <Layout>
          <Suspense fallback={<div className="flex min-h-dvh justify-center pt-[30vh]" role="status" aria-label="Loading page"><Spinner size="lg" /></div>}>
            <Routes>
              <Route path="/" element={<Perps />} />
              <Route path="/vaults" element={<Vaults />} />
              <Route path="/vaults/:trancheId" element={<Vaults />} />
              <Route path="/terms" element={<Terms />} />
              <Route path="/privacy" element={<Privacy />} />
              <Route path="/risk" element={<RiskDisclosure />} />
            </Routes>
          </Suspense>
        </Layout>
        <LazyTransactionModal />
        <WalletPrompts />
        {isSepoliaDeployment() ? <Suspense fallback={null}><TestnetWelcomeModal /></Suspense> : null}
        <AnalyticsConsentBanner />
      </PerpsAaProvider>
    </DeferredWalletProvider>
  )
}

export default App
