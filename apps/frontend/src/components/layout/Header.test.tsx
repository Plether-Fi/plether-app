import { render, screen } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it, vi } from 'vitest'
import { Header } from './Header'

vi.mock('../wallet/ConnectButton', () => ({
  ConnectButton: () => <button type="button">Connect Wallet</button>,
}))

vi.mock('../PendingTxBadge', () => ({
  PendingTxBadge: () => null,
}))

describe('Header', () => {
  it('renders the Leaderboard link with an aria-hidden external link icon', () => {
    render(
      <MemoryRouter initialEntries={['/']}>
        <Header />
      </MemoryRouter>,
    )

    const leaderboardLink = screen.getByRole('link', { name: 'Leaderboard' })
    expect(leaderboardLink).toHaveAttribute('target', '_blank')
    expect(leaderboardLink).toHaveAttribute('rel', 'noopener noreferrer')

    const icon = leaderboardLink.querySelector('.material-symbols-outlined')
    expect(icon).not.toBeNull()
    expect(icon).toHaveAttribute('aria-hidden', 'true')
    expect(icon).toHaveTextContent('open_in_new')
  })
})
