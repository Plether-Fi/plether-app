import { StrictMode } from 'react'
import { createRoot, hydrateRoot, type RootOptions } from 'react-dom/client'
import { BrowserRouter } from 'react-router-dom'
import { QueryClient } from '@tanstack/react-query'
import '@fontsource/uncut-sans/latin-400.css'
import '@fontsource/uncut-sans/latin-500.css'
import '@fontsource/uncut-sans/latin-600.css'
import '@fontsource/uncut-sans/latin-700.css'
import './index.css'
import App from './App'
import { captureEntryAttribution, captureInsightsAttributionOnce } from './analytics/attribution'
import { captureFrontendLog, captureReactException, scheduleAnalyticsInitialization } from './analytics/client'
import { AppErrorBoundary } from './components/AppErrorBoundary'
import { perpsBasketLatestOptions } from './api/hooks'
import { PERPS_RELEASE_IS_DEPLOYED } from './contracts/perpsAddresses'
import { captureReferralFromUrl } from './utils/referralCookie'

captureEntryAttribution()
captureInsightsAttributionOnce()
captureReferralFromUrl()
scheduleAnalyticsInitialization()

const queryClient = new QueryClient({
  defaultOptions: {
    queries: {
      retry: (failureCount, error) => {
        const status = (error as { status?: number }).status;
        if (status && status >= 400 && status < 500) {
          return false;
        }
        return failureCount < 3;
      },
    },
  },
})

// Fetch the public mark in parallel with the trading UI. The mounted query
// shares this request and retains its normal freshness and polling rules.
const pathname = window.location.pathname
if (pathname === '/') {
  void import('./pages/Perps')
  if (PERPS_RELEASE_IS_DEPLOYED) void queryClient.prefetchQuery(perpsBasketLatestOptions())
} else if (pathname === '/vaults' || pathname.startsWith('/vaults/')) {
  void import('./pages/Vaults')
}

const PRELOAD_RELOAD_KEY = 'plether:app:preload-reload'

window.addEventListener('vite:preloadError', (event) => {
  const currentUrl = window.location.pathname + window.location.search
  try {
    if (window.sessionStorage.getItem(PRELOAD_RELOAD_KEY) === currentUrl) {
      return
    }
    window.sessionStorage.setItem(PRELOAD_RELOAD_KEY, currentUrl)
  } catch {
    return
  }
  event.preventDefault()
  window.location.reload()
})

const rootElement = document.getElementById('root')
if (!rootElement) {
  throw new Error('Root element not found')
}

const errorHandlers: RootOptions = {
  // AppErrorBoundary reports caught errors once, with its visible support ID.
  // Suppress React's default raw-error console logging for these caught errors.
  onCaughtError: () => { /* Reported by AppErrorBoundary with sanitized context. */ },
  onUncaughtError: (error, info) => {
    captureReactException(error, info, 'uncaught')
    captureFrontendLog('fatal', 'react render error uncaught', {
      component: 'react_root',
      operation: 'render',
      outcome: 'failure',
      error_category: 'uncaught_error',
    })
  },
  onRecoverableError: (error, info) => {
    captureReactException(error, info, 'recoverable')
    captureFrontendLog('warn', 'react render error recovered', {
      component: 'react_root',
      operation: 'render',
      outcome: 'recovered',
      error_category: 'recoverable_error',
    })
  },
}

const app = (
  <StrictMode>
    <AppErrorBoundary>
      <BrowserRouter>
        <App queryClient={queryClient} />
      </BrowserRouter>
    </AppErrorBoundary>
  </StrictMode>
)

if (rootElement.dataset.route === window.location.pathname) {
  hydrateRoot(rootElement, app, errorHandlers)
} else {
  createRoot(rootElement, errorHandlers).render(app)
}
