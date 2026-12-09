import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'

vi.mock('../../wallet/useWalletActions', () => ({
  useWalletActions: () => ({ connect: vi.fn(), ready: true, configured: true }),
}))

import { TestnetWelcomeModalView } from '../TestnetWelcomeModal'
import { TESTNET_FAUCET_TIMEOUT_MESSAGE } from '../../api/client'
import { replaceTextNodes } from '../../test/replaceTextNodes'

const walletAddress = '0x6b72fE6CC52201a1eb7892A813C6C10cCe62745c'

describe('TestnetWelcomeModalView wallet connection states', () => {
  it('keeps the faucet unavailable until wallet connection is ready', () => {
    const onConnectWallet = vi.fn()
    const onRequestFunds = vi.fn()
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected={false}
        isWalletConnectionReady={false}
        walletConnectionStatus="Preparing wallet connection…"
        walletAddress=""
        onClose={vi.fn()}
        onWalletAddressChange={vi.fn()}
        onConnectWallet={onConnectWallet}
        onRequestFunds={onRequestFunds}
      />
    )

    const connectButton = screen.getByRole('button', { name: 'Connect wallet' })
    expect(connectButton).toBeDisabled()
    fireEvent.click(connectButton)
    expect(onConnectWallet).not.toHaveBeenCalled()
    expect(onRequestFunds).not.toHaveBeenCalled()
    expect(screen.getByRole('status')).toHaveTextContent('Preparing wallet connection…')
  })

  it('keeps translated button labels safe through wallet and funding transitions', () => {
    const props = { isOpen: true, isWalletConnected: false, isTradingAccountRecipient: true,
      walletAddress: '', onClose: vi.fn(), onWalletAddressChange: vi.fn(),
      onConnectWallet: vi.fn(), onRequestFunds: vi.fn() }
    const view = render(<TestnetWelcomeModalView {...props} />)
    const transition = (next: React.ComponentProps<typeof TestnetWelcomeModalView>, label: string) => {
      replaceTextNodes(screen.getByRole('button', { name: /Connect wallet|Preparing Trading Account|Get 100,000 USDG|Waiting for USDG|Start trading/ }))
      expect(() => view.rerender(<TestnetWelcomeModalView {...next} />)).not.toThrow()
      return screen.getByRole('button', { name: label })
    }
    const connected = { ...props, isWalletConnected: true }
    expect(transition(connected, 'Preparing Trading Account')).toBeDisabled()
    const ready = { ...connected, walletAddress }
    fireEvent.click(transition(ready, 'Get 100,000 USDG'))
    expect(props.onRequestFunds).toHaveBeenCalledOnce()
    expect(transition({ ...ready, isSubmitting: true, fundingPhase: 'waiting' }, 'Waiting for USDG')).toBeDisabled()
    expect(transition({ ...ready, fundingPhase: 'deposited' }, 'Start trading')).toBeEnabled()
    fireEvent.click(transition(props, 'Connect wallet'))
    expect(props.onConnectWallet).toHaveBeenCalledOnce()
  })

  it('prompts a disconnected user to connect their wallet without showing the address field', () => {
    const onConnectWallet = vi.fn()
    const onRequestFunds = vi.fn()

    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected={false}
        isTradingAccountRecipient
        walletAddress=""
        onClose={() => {}}
        onWalletAddressChange={() => {}}
        onConnectWallet={onConnectWallet}
        onRequestFunds={onRequestFunds}
      />
    )

    expect(screen.queryByRole('textbox')).not.toBeInTheDocument()
    expect(
      screen.queryByRole('button', { name: 'Get 100,000 USDG' })
    ).not.toBeInTheDocument()

    const connectButton = screen.getByRole('button', { name: 'Connect wallet' })
    expect(connectButton).toHaveClass('bg-brand-peach')
    const laterButton = screen.getByRole('button', { name: 'Maybe later' })
    expect(laterButton.compareDocumentPosition(connectButton) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy()

    fireEvent.click(connectButton)

    expect(onConnectWallet).toHaveBeenCalledOnce()
    expect(onRequestFunds).not.toHaveBeenCalled()
  })

  it('explains direct funding without wallet approval', () => {
    render(<TestnetWelcomeModalView isOpen isWalletConnected isTradingAccountRecipient
      walletAddress={walletAddress} onClose={() => {}} onConnectWallet={() => {}}
      onWalletAddressChange={() => {}} onRequestFunds={() => {}} />)
    expect(screen.getByText(/directly to your Margin Account. No wallet approval is needed/)).toBeInTheDocument()
    expect(screen.getByText(/You do not need Arbitrum Sepolia ETH/)).toBeInTheDocument()
  })

  it('explains that a completed Kernel margin allocation leaves ETH gas funding separate', () => {
    render(<TestnetWelcomeModalView isOpen isWalletConnected isTradingAccountRecipient isKernelAccount
      walletAddress={walletAddress} fundingPhase="deposited"
      claim={{ address: walletAddress, token: walletAddress, amount: '100000000000',
        destination: 'margin', status: 'margin_funded', txHash: null }}
      onClose={() => {}} onConnectWallet={() => {}} onWalletAddressChange={() => {}} onRequestFunds={() => {}} />)

    expect(screen.getByText('USDG deposited into your Margin Account.')).toBeInTheDocument()
    expect(screen.getByText(/add Arbitrum Sepolia ETH to your Trading Account/)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Start trading' })).toBeEnabled()
  })

  it('offers checking pending direct funding without opening a deposit', () => {
    render(<TestnetWelcomeModalView isOpen isWalletConnected isTradingAccountRecipient
      walletAddress={walletAddress} claim={{address:walletAddress,token:walletAddress,amount:'100000000000',
        destination:'margin',status:'submitted',txHash:null}} onClose={() => {}} onConnectWallet={() => {}}
      onWalletAddressChange={() => {}} onRequestFunds={() => {}} />)
    expect(screen.getByRole('button',{name:'Check funding'})).toBeEnabled()
    expect(screen.queryByRole('button',{name:'Deposit'})).not.toBeInTheDocument()
  })

  it('shows the connected wallet address and the green funding action', () => {
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        walletAddress={walletAddress}
        onClose={() => {}}
        onWalletAddressChange={() => {}}
        onConnectWallet={() => {}}
        onRequestFunds={() => {}}
      />
    )

    expect(screen.getByRole('textbox')).toHaveValue(walletAddress)
    expect(screen.getByRole('textbox')).toBeDisabled()
    expect(screen.queryByRole('button', { name: 'Connect wallet' })).not.toBeInTheDocument()

    const fundingButton = screen.getByRole('button', { name: 'Get 100,000 USDG' })
    expect(fundingButton).toHaveClass('bg-positive')
  })

  it('waits to show the field and green action until the Trading Account is ready', () => {
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        walletAddress=""
        onClose={() => {}}
        onWalletAddressChange={() => {}}
        onConnectWallet={() => {}}
        onRequestFunds={() => {}}
      />
    )

    expect(screen.queryByRole('textbox')).not.toBeInTheDocument()

    const preparingButton = screen.getByRole('button', { name: 'Preparing Trading Account' })
    expect(preparingButton).toBeDisabled()
    expect(preparingButton).toHaveClass('bg-app-bg')
  })

  it('explains why the Trading Account could not be prepared', () => {
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        walletAddress=""
        recipientError="The connected chain does not match Arbitrum Sepolia."
        onClose={() => {}}
        onWalletAddressChange={() => {}}
        onConnectWallet={() => {}}
        onRequestFunds={() => {}}
      />
    )

    expect(
      screen.getByText('The connected chain does not match Arbitrum Sepolia.')
    ).toBeInTheDocument()
    expect(
      screen.getByRole('button', { name: 'Trading Account unavailable' })
    ).toBeDisabled()
  })

  it('shows a recovered legacy claim without inventing a transaction link', () => {
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        walletAddress="0x18718947c3Ef215DEeaDdbB501CfdED63f95b3A5"
        claim={{
          address: '0x18718947c3ef215deeadb501cfded63f95b3a5',
          amount: '100000000000',
          token: '0x4b44312d1f94d3d79a36a875691d768dd6c0575f',
          txHash: null,
          status: 'already_funded',
        }}
        onClose={vi.fn()}
        onWalletAddressChange={vi.fn()}
        onConnectWallet={vi.fn()}
        onRequestFunds={vi.fn()}
      />
    )

    expect(screen.getByText('USDG is already available for this wallet.')).toBeInTheDocument()
    expect(screen.queryByRole('link', { name: /^0x/ })).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Deposit' })).toBeInTheDocument()
  })

  it('keeps a submitted faucet transaction pending and rechecks it idempotently', () => {
    const onRequestFunds = vi.fn()
    const pendingTxHash = `0x${'a'.repeat(64)}`

    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        walletAddress={walletAddress}
        claim={{
          address: walletAddress,
          amount: '100000000000',
          token: '0x4b44312d1f94d3d79a36a875691d768dd6c0575f',
          txHash: pendingTxHash,
          status: 'submitted',
        }}
        onClose={vi.fn()}
        onWalletAddressChange={vi.fn()}
        onConnectWallet={vi.fn()}
        onRequestFunds={onRequestFunds}
      />
    )

    expect(
      screen.getByText('Faucet transaction submitted. Waiting for Arbitrum Sepolia confirmation.')
    ).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Deposit' })).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Close' })).toBeInTheDocument()
    const txLink = screen.getByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(txLink).toHaveAttribute('href', `https://insights.plether.com/tx/${pendingTxHash}`)
    expect(txLink).toHaveTextContent('0xaaaa…aaaa')
    expect(screen.getByRole('button', { name: 'Copy tx hash' })).toBeInTheDocument()

    const checkButton = screen.getByRole('button', { name: 'Check confirmation' })
    expect(checkButton).toBeEnabled()
    fireEvent.click(checkButton)
    expect(onRequestFunds).toHaveBeenCalledOnce()
  })

  it.each(['waiting', 'depositing'] as const)('shows automatic %s progress without a separate Deposit action', (phase) => {
    const onDeposit = vi.fn()
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        isSubmitting
        fundingPhase={phase}
        walletAddress={walletAddress}
        claim={{ address: walletAddress, amount: '100000000000', token: walletAddress, txHash: null, status: 'minted' }}
        onClose={vi.fn()}
        onWalletAddressChange={vi.fn()}
        onConnectWallet={vi.fn()}
        onRequestFunds={vi.fn()}
        onDeposit={onDeposit}
      />
    )
    expect(screen.getByRole('button', {
      name: phase === 'waiting' ? 'Waiting for USDG' : 'Depositing USDG',
    })).toBeDisabled()
    expect(screen.queryByRole('button', { name: 'Deposit' })).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Close' }))
    expect(onDeposit).not.toHaveBeenCalled()
  })

  it('shows confirmed deposit success and offers to start trading', () => {
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        fundingPhase="deposited"
        walletAddress={walletAddress}
        claim={{ address: walletAddress, amount: '100000000000', token: walletAddress, txHash: null, status: 'minted' }}
        onClose={vi.fn()}
        onWalletAddressChange={vi.fn()}
        onConnectWallet={vi.fn()}
        onRequestFunds={vi.fn()}
        onDeposit={vi.fn()}
      />
    )
    expect(screen.getByText('USDG deposited into your Margin Account. You are ready to trade.')).toBeInTheDocument()
    const startTradingButton = screen.getByRole('button', { name: 'Start trading' })
    expect(startTradingButton).toBeEnabled()
    expect(startTradingButton).toHaveClass('bg-positive')
    expect(screen.queryByRole('button', { name: 'USDG deposited' })).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Deposit' })).not.toBeInTheDocument()
  })

  it('shows an actionable faucet timeout and leaves retry available', () => {
    render(
      <TestnetWelcomeModalView
        isOpen
        isWalletConnected
        isTradingAccountRecipient
        walletAddress={walletAddress}
        submitError={TESTNET_FAUCET_TIMEOUT_MESSAGE}
        onClose={() => {}}
        onWalletAddressChange={() => {}}
        onConnectWallet={() => {}}
        onRequestFunds={() => {}}
      />
    )

    expect(screen.getByText(TESTNET_FAUCET_TIMEOUT_MESSAGE)).toBeInTheDocument()
    expect(
      screen.getByRole('button', { name: 'Get 100,000 USDG' })
    ).toBeEnabled()
  })
})
