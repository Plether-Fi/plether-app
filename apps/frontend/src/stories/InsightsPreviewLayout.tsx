import type { ReactNode } from 'react'
import '@fontsource/uncut-sans/latin-400.css'
import '@fontsource/uncut-sans/latin-500.css'
import '@fontsource/uncut-sans/latin-600.css'
import '@fontsource/uncut-sans/latin-700.css'
import { InsightsThemeProvider } from '../../../insights/src/components/InsightsTheme'
import { Layout } from '../../../insights/src/components/Layout'
import { LocaleProvider } from '../../../insights/src/i18n/LocaleProvider'
import type { InsightsTheme } from '../../../insights/src/theme'
import './InsightsPositionBreakdown.css'

// Exercise the real header without reading or writing a visitor's theme choice.
export function InsightsPreviewLayout({ children, theme = 'plum' }: { children: ReactNode; theme?: InsightsTheme }) {
  return (
    <InsightsThemeProvider initial={theme}>
      <LocaleProvider initial="en">
        <Layout>{children}</Layout>
      </LocaleProvider>
    </InsightsThemeProvider>
  )
}
