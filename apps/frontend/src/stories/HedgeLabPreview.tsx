import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useState } from 'react'
import { MemoryRouter } from 'react-router-dom'
import '@fontsource/uncut-sans/latin-400.css'
import '@fontsource/uncut-sans/latin-500.css'
import '@fontsource/uncut-sans/latin-600.css'
import '@fontsource/uncut-sans/latin-700.css'
import archive from '../../../insights/public/hedge-data/ecb.json'
import { Layout } from '../../../insights/src/components/Layout'
import { referenceMarket } from '../../../insights/src/hedge/basket'
import type { LabTheme, Preferences } from '../../../insights/src/hedge/preferences'
import { HedgeLabExperience } from '../../../insights/src/pages/HedgeLabPage'
import './InsightsPositionBreakdown.css'

const data = { markets: archive.map(referenceMarket), snapshot: true }

interface Props {
  initial: Preferences
  theme?: LabTheme
}

// Use the real Insights header and footer. Only the local rate snapshot is
// needed for the scenarios, and the story never writes browser preferences.
export function HedgeLabPreview({ initial, theme }: Props) {
  const [client] = useState(() => new QueryClient({ defaultOptions: { queries: { enabled: false } } }))
  return (
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={['/hedge']}>
        <Layout>
          <HedgeLabExperience data={data} initial={initial} initialTheme={theme} />
        </Layout>
      </MemoryRouter>
    </QueryClientProvider>
  )
}
