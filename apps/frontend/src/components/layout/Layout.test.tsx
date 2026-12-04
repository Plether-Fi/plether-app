import { render, screen, fireEvent } from '@testing-library/react'
import { MemoryRouter, Link, Route, Routes } from 'react-router-dom'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { Layout } from './Layout'

vi.mock('wagmi', () => ({
  useAccount: () => ({ isConnected: false }),
}))

vi.mock('./Header', () => ({
  Header: () => <header>Header</header>,
}))

vi.mock('./Footer', () => ({
  Footer: () => <footer>Footer</footer>,
}))

vi.mock('./MobileNav', () => ({
  MobileNav: () => <nav>MobileNav</nav>,
}))

vi.mock('./SepoliaNoticeBar', () => ({
  SepoliaNoticeBar: () => null,
}))

vi.mock('../wallet/WrongNetworkBanner', () => ({
  WrongNetworkBanner: () => null,
}))

vi.mock('../../utils/deployment', () => ({
  isSepoliaDeployment: () => false,
}))

vi.mock('../../stores/transactionStore', () => ({
  useTransactionStore: (selector: (s: { cleanupOldTransactions: () => void }) => unknown) =>
    selector({ cleanupOldTransactions: () => undefined }),
}))

describe('Layout scroll restoration on route change', () => {
  const scrollToSpy = vi.fn()

  beforeEach(() => {
    scrollToSpy.mockReset()
    vi.stubGlobal('scrollTo', scrollToSpy)
  })

  afterEach(() => {
    vi.unstubAllGlobals()
  })

  it('scrolls to top on page navigation without a hash and preserves hash navigation', () => {
    render(
      <MemoryRouter initialEntries={['/terms']}>
        <Layout>
          <Routes>
            <Route
              path="/terms"
              element={
                <div>
                  <Link to="/privacy">Go Privacy</Link>
                  <Link to="/privacy#privacy-preferences">Go Privacy Choices</Link>
                </div>
              }
            />
            <Route
              path="/privacy"
              element={
                <div>
                  <Link to="/risk">Go Risk</Link>
                </div>
              }
            />
            <Route path="/risk" element={<div>Risk Page</div>} />
          </Routes>
        </Layout>
      </MemoryRouter>
    )

    expect(scrollToSpy).toHaveBeenCalledWith(0, 0)
    scrollToSpy.mockClear()

    fireEvent.click(screen.getByRole('link', { name: 'Go Privacy Choices' }))
    expect(scrollToSpy).not.toHaveBeenCalled()

    fireEvent.click(screen.getByRole('link', { name: 'Go Risk' }))
    expect(scrollToSpy).toHaveBeenCalledTimes(1)
    expect(scrollToSpy).toHaveBeenCalledWith(0, 0)
  })
})
