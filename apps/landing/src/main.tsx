import '@fontsource/uncut-sans/400.css'
import '@fontsource/uncut-sans/500.css'
import '@fontsource/uncut-sans/600.css'
import '@fontsource/uncut-sans/700.css'
import { StrictMode } from 'react'
import { createRoot, hydrateRoot } from 'react-dom/client'
import { App } from './App'
import './styles.css'

// Local development fallback when Cloudflare Pages _worker.js is not running.
if (typeof window !== 'undefined' && (window.location.hostname === 'localhost' || window.location.hostname === '127.0.0.1')) {
  const params = new URLSearchParams(window.location.search)
  const rawRef = params.get('ref')?.trim().toLowerCase()
  if (rawRef && /^[a-z0-9][a-z0-9_-]{2,31}$/.test(rawRef)) {
    document.cookie = `plether_ref=${rawRef}; Path=/; Max-Age=2592000; SameSite=Lax`
    params.delete('ref')
    const nextSearch = params.toString()
    window.history.replaceState(
      window.history.state,
      '',
      window.location.pathname + (nextSearch ? `?${nextSearch}` : '') + window.location.hash,
    )
  }
}

const rootElement = document.getElementById('root')!
const app = (
  <StrictMode>
    <App />
  </StrictMode>
)

if (rootElement.hasChildNodes()) {
  hydrateRoot(rootElement, app)
} else {
  createRoot(rootElement).render(app)
}
