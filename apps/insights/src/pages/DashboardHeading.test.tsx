import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { render, screen, within } from '@testing-library/react'
import { afterEach, expect, it, vi } from 'vitest'
import App from '../App'
import { NAV_PILLARS } from '../navigation/routes'

// Exercise the real route tree. New dashboards in these pillars inherit the check.
const dashboards = NAV_PILLARS
  .filter(pillar => ['markets', 'liquidity', 'system'].includes(pillar.id))
  .flatMap(pillar => pillar.tabs.map(tab => tab.to))

afterEach(() => {
  vi.unstubAllGlobals()
  window.history.replaceState(null, '', '/')
})

it.each(dashboards)('%s keeps the dashboard heading hierarchy before data arrives', async path => {
  window.history.replaceState(null, '', path)
  vi.stubGlobal('fetch', vi.fn(() => Promise.resolve(new Response(null, { status: 503 }))))
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } })
  render(<QueryClientProvider client={client}><App /></QueryClientProvider>)
  const title = await within(screen.getByRole('main')).findByRole('heading', { level: 1 })
  expect(title).toHaveClass('text-3xl', 'sm:text-4xl')
  expect(title.parentElement).toHaveClass('space-y-3')
  expect(title.previousElementSibling).toHaveClass('text-xs')
  expect(title.nextElementSibling).toHaveClass('text-sm')
  expect(title.closest('header')).toBeInTheDocument()
})
