import { StrictMode } from 'react'
import { createRoot } from 'react-dom/client'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import '@fontsource/uncut-sans/latin.css'
import './index.css'
import App from './App'
import { InsightsThemeProvider } from './components/InsightsTheme'
import { InsightsApiError } from './api/client'
import { captureReferralFromUrl } from './utils/referralCookie'

captureReferralFromUrl()

const queryClient = new QueryClient({
  defaultOptions: {
    queries: {
      retry: (failureCount, error) => {
        if (error instanceof InsightsApiError && error.status >= 400 && error.status < 500) return false
        return failureCount < 2
      },
      refetchOnWindowFocus: false,
    },
  },
})

const PRELOAD_RELOAD_KEY = 'plether:insights:preload-reload'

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

const root = document.getElementById('root')
if (!root) throw new Error('Root element not found')

createRoot(root).render(
  <StrictMode>
    <InsightsThemeProvider>
      <QueryClientProvider client={queryClient}>
        <App />
      </QueryClientProvider>
    </InsightsThemeProvider>
  </StrictMode>,
)
