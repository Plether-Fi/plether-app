import type { Meta, StoryObj } from '@storybook/react-vite'
import { MemoryRouter, Link, useLocation } from 'react-router-dom'

const meta: Meta = {
  title: 'Layout/Header',
  tags: ['autodocs'],
}

export default meta
type Story = StoryObj

const navLinks = [
  { path: '/', label: 'Perps' },
  { path: '/vaults', label: 'Vaults' },
]

function MockConnectButton() {
  return (
    <button className="group flex items-center gap-2 bg-[#FF572D] text-[#FFF5F9] hover:bg-[#FF572D]/90 px-4 py-2 transition-colors border border-[#FF572D]/25 font-medium text-sm">
      <span className="material-symbols-outlined text-lg">account_balance_wallet</span>
      <span className="button-underline-label">Connect Wallet</span>
    </button>
  )
}

function MockConnectedButton() {
  return (
    <div className="flex items-center gap-2">
      <span className="px-2 py-0.5 text-xs font-medium border bg-warning-bg text-warning border-warning/30">
        Arbitrum Sepolia
      </span>
      <button className="flex items-center gap-2 bg-[#FF572D] text-[#FFF5F9] hover:bg-[#FF572D]/90 px-4 py-2 transition-colors border border-[#FF572D]/25 group">
        <div className="w-2 h-2 rounded-full bg-positive" />
        <span className="button-underline-label font-medium text-xs sm:text-sm">0x1234...5678</span>
      </button>
    </div>
  )
}

function MockPendingTxBadge({ count = 0 }: { count?: number }) {
  if (count === 0) return null
  return (
    <button className="group flex items-center gap-1.5 border border-brand-border/30 bg-surface-muted px-3 py-1.5 transition-colors hover:border-[#FFAB96]/50 hover:bg-[#3B212D]">
      <span className="material-symbols-outlined text-lg text-brand-peach animate-spin">progress_activity</span>
      <span className="button-underline-label text-sm text-content-primary">{count} pending</span>
    </button>
  )
}

function MockHeader({ connected = false, pendingTx = 0 }: { connected?: boolean; pendingTx?: number }) {
  const location = useLocation()

  return (
    <header className="border-b border-brand-border/30 bg-surface-panel py-4 sticky top-0 z-50">
      <div className="w-full px-6 lg:px-8 flex items-center justify-between">
        <div className="flex items-center gap-10">
          <Link to="/" className="flex items-center gap-2.5">
            <img src="/logomark.svg" alt="Plether" className="h-8 w-8" />
            <img src="/logotype.svg" alt="" aria-hidden="true" className="h-7 w-auto" />
          </Link>

          <nav className="hidden md:flex items-center gap-1">
            {navLinks.map(({ path, label }) => {
              const isActive = path === '/vaults'
                ? location.pathname === '/vaults' || location.pathname.startsWith('/vaults/')
                : location.pathname === path
              return (
                <Link
                  key={path}
                  to={path}
                  className={`
                    group border px-4 py-2 text-sm font-semibold transition-colors duration-[240ms] motion-reduce:transition-none
                    ${
                      isActive
                        ? 'border-[#FF572D] bg-[#FF572D] text-[#FFF5F9]'
                        : 'border-transparent text-content-secondary hover:border-[#FF572D]/50 hover:bg-[#FF572D]/15 hover:text-[#FFF5F9]'
                    }
                  `}
                >
                  <span className="button-underline-label">{label}</span>
                </Link>
              )
            })}
            <a
              href="https://insights.plether.com/divisions"
              target="_blank"
              rel="noopener noreferrer"
              className="group inline-flex shrink-0 items-center gap-1.5 whitespace-nowrap border border-transparent px-4 py-2 text-sm font-semibold text-content-secondary transition-colors duration-[240ms] hover:border-[#FF572D]/50 hover:bg-[#FF572D]/15 hover:text-[#FFF5F9] motion-reduce:transition-none"
            >
              <span className="button-underline-label">
                Leaderboard
              </span>
              <span
                aria-hidden="true"
                className="material-symbols-outlined !text-[15px] !leading-none"
              >
                open_in_new
              </span>
            </a>
          </nav>
        </div>

        <div className="flex items-center gap-4 text-sm">
          <MockPendingTxBadge count={pendingTx} />
          {connected ? <MockConnectedButton /> : <MockConnectButton />}
        </div>
      </div>
    </header>
  )
}

export const Default: Story = {
  render: () => (
    <MemoryRouter initialEntries={['/']}>
      <MockHeader />
    </MemoryRouter>
  ),
}

export const Connected: Story = {
  render: () => (
    <MemoryRouter initialEntries={['/']}>
      <MockHeader connected />
    </MemoryRouter>
  ),
}

export const WithPendingTransactions: Story = {
  render: () => (
    <MemoryRouter initialEntries={['/']}>
      <MockHeader connected pendingTx={2} />
    </MemoryRouter>
  ),
}

export const OnVaultsPage: Story = {
  render: () => (
    <MemoryRouter initialEntries={['/vaults']}>
      <MockHeader connected />
    </MemoryRouter>
  ),
}
