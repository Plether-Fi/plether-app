import { render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'

import { PERPS_SETTLEMENT_TOKEN, PERPS_SETTLEMENT_TOKEN_LABEL } from '../../contracts/perpsAddresses'

vi.mock('../../config/wagmi', () => ({ syncAppKitModalStyleOverrides: vi.fn() }))

import { PerpsClaimPanel } from '../PerpsClaimPanel'
import { PerpsReviewFooter } from '../PerpsReviewFooter'
import { TestnetWelcomeModalView } from '../TestnetWelcomeModal'
import { TokenAmount } from '../ui'

const account = '0x6b72fE6CC52201a1eb7892A813C6C10cCe62745c'

describe('USDG perps display', () => {
  it('labels perps balances from configuration without changing default token labels', () => {
    expect(PERPS_SETTLEMENT_TOKEN.name).toBe('Mock USDG')
    expect(PERPS_SETTLEMENT_TOKEN_LABEL).toBe('USDG')
    const view = render(<PerpsClaimPanel claimAssets="25.00" status="waiting" tradingAccountAddress={account} />)
    expect(screen.getByText('USDG')).toBeInTheDocument()
    expect(screen.queryByText('USDC')).not.toBeInTheDocument()

    view.rerender(<TokenAmount amount="25.00" />)
    expect(screen.getByText('USDC')).toBeInTheDocument()
  })

  it('uses the configured label in commitment carry explanations', () => {
    render(<PerpsReviewFooter preparing={false} refreshing={false} slow={false} changes={[]}
      canConfirm direction="long" commitmentCarryAssets="0.10"
      onConfirm={vi.fn()} onCancel={vi.fn()} />)
    expect(screen.getByText(/Carry collected when the order is committed/)).toHaveTextContent('0.10 USDG')
  })

  it.each(['idle', 'deposited'] as const)('keeps a completed backend allocation from minting again in %s phase', (fundingPhase) => {
    const onRequestFunds = vi.fn()
    render(<TestnetWelcomeModalView isOpen isWalletConnected isTradingAccountRecipient
      walletAddress={account} fundingPhase={fundingPhase}
      claim={{ address: account, amount: '100000000000', token: account, txHash: null, status: 'minted' }}
      onClose={vi.fn()} onWalletAddressChange={vi.fn()} onConnectWallet={vi.fn()} onRequestFunds={onRequestFunds} />)

    expect(screen.queryByRole('button', { name: 'Get 100,000 USDG' })).not.toBeInTheDocument()
    const nextAction = screen.getByRole('button', { name: fundingPhase === 'deposited' ? 'Start trading' : 'Deposit' })
    expect(nextAction).toBeEnabled()
    expect(nextAction).toHaveClass('bg-positive')
    expect(screen.getByText(/Plether covers gas for minting/)).toHaveTextContent('You do not need Arbitrum Sepolia ETH for this funding flow.')
    expect(onRequestFunds).not.toHaveBeenCalled()
  })
})
