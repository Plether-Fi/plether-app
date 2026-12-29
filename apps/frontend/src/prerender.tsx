import { QueryClient } from '@tanstack/react-query'
import { renderToString } from 'react-dom/server'
import { MemoryRouter } from 'react-router-dom'
import App from './App'
import Terms from './pages/Terms'
import Privacy from './pages/Privacy'
import RiskDisclosure from './pages/RiskDisclosure'
import Vaults from './pages/Vaults'

// Render the public, disconnected state only. React effects and live queries
// start in the browser, so the static HTML never contains cached balances.
export const pages: Record<string, string> = {}
for (const route of ['/terms', '/privacy', '/risk', '/vaults', '/vaults/senior', '/vaults/junior']) {
  pages[route] = renderToString(
    <MemoryRouter initialEntries={[route]}>
      <App queryClient={new QueryClient()} staticPages={{ Terms, Privacy, RiskDisclosure, Vaults }} />
    </MemoryRouter>,
  )
}
