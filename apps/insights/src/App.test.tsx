import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen } from '@testing-library/react'
import { Link } from 'react-router-dom'
import { afterEach, expect, it, vi } from 'vitest'
import App from './App'

const walletLoaded = vi.hoisted(() => vi.fn())
vi.mock('./wallet/WalletProvider', () => {
  walletLoaded()
  return {
    WalletProvider: ({ children }: { children: React.ReactNode }) =>
      <div data-testid="wallet">{children}</div>,
  }
})
vi.mock('./components/Layout', () => ({
  Layout: ({ children }: { children: React.ReactNode }) => <>{children}</>,
}))
vi.mock('./pages/DivisionsRegistrationPage', () => ({
  DivisionsRegistrationPage: () => <Link to="/macro">View events</Link>,
}))
vi.mock('./pages/MacroHubPage', () => ({
  MacroHubPage: () => <Link to="/register">Register</Link>,
}))

afterEach(() => {
  vi.unstubAllGlobals()
  window.history.replaceState(null, '', '/')
})

it('starts Macro without the wallet SDK and retains the same provider after registration', async () => {
  window.history.replaceState(null, '', '/macro')
  const fetch = vi.fn(() => Promise.resolve(new Response(null, { status: 503 })))
  vi.stubGlobal('fetch', fetch)
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } })
  render(<QueryClientProvider client={client}><App /></QueryClientProvider>)

  const register = await screen.findByRole('link', { name: 'Register' })
  expect(fetch).toHaveBeenCalledWith('/macro/current.json', expect.anything())
  expect(walletLoaded).not.toHaveBeenCalled()
  fireEvent.click(register)
  const events = await screen.findByRole('link', { name: 'View events' })
  const wallet = screen.getByTestId('wallet')
  expect(wallet).toContainElement(events)
  fireEvent.click(events)
  fireEvent.click(await screen.findByRole('link', { name: 'Register' }))
  expect(wallet).toContainElement(await screen.findByRole('link', { name: 'View events' }))
  expect(screen.getByTestId('wallet')).toBe(wallet)
})
