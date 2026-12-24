import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useState } from 'react'
import { MemoryRouter } from 'react-router-dom'
import archive from '../../../insights/public/hedge-data/ecb.json'
import { referenceMarket } from '../../../insights/src/hedge/basket'
import type { InsightsTheme } from '../../../insights/src/theme'
import type { Preferences } from '../../../insights/src/hedge/preferences'
import { FxSandboxExperience } from '../../../insights/src/pages/FxSandboxPage'
import { InsightsPreviewLayout } from './InsightsPreviewLayout'

const data = { markets: archive.map(referenceMarket), snapshot: true }

interface Props {
  initial: Preferences
  theme?: InsightsTheme
}

// Use the real Insights header and footer. Only the local rate snapshot is
// needed for the scenarios, and the story never writes browser preferences.
export function FxSandboxPreview({ initial, theme }: Props) {
  const [client] = useState(() => new QueryClient({ defaultOptions: { queries: { enabled: false } } }))
  return (
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={['/sandbox']}>
        <InsightsPreviewLayout theme={theme}>
          <FxSandboxExperience data={data} initial={initial} />
        </InsightsPreviewLayout>
      </MemoryRouter>
    </QueryClientProvider>
  )
}
