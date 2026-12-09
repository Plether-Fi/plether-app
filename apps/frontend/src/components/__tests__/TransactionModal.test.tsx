import { useEffect } from 'react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { act, render, screen, waitFor, within } from '@testing-library/react'
import userEvent from '@testing-library/user-event'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { WagmiProvider } from 'wagmi'
import { config } from '../../config/wagmi'
import { WalletProvider } from '../../wallet/WalletProvider'
import { useTransactionModal } from '../../hooks/useTransactionModal'
import { useTransactionStore } from '../../stores/transactionStore'
import { TransactionModal } from '../TransactionModal'

const animatedSteps = [
  'Approve USDG',
  'Confirming approval',
  'Request Senior Vault deposit',
  'Awaiting confirmation',
] as const

function renderModal() {
  const queryClient = new QueryClient({
    defaultOptions: { queries: { retry: false } },
  })
  return render(
    <WagmiProvider config={config}>
      <QueryClientProvider client={queryClient}>
        <TransactionModal />
      </QueryClientProvider>
    </WagmiProvider>,
  )
}

describe('TransactionModal', () => {
  beforeEach(() => {
    useTransactionModal.getState().reset()
    useTransactionStore.getState().clearTransactions()
  })

  afterEach(() => {
    useTransactionModal.getState().reset()
    useTransactionStore.getState().clearTransactions()
  })

  it('opens a centered dialog, tracks steps, and handles retry on failure', async () => {
    const user = userEvent.setup()
    const onRetry = vi.fn()
    renderModal()

    const transactionId = 'tx-error-1'
    act(() => {
      useTransactionStore.getState().addTransaction({
        id: transactionId,
        type: 'supply',
        status: 'pending',
        title: 'Depositing into Senior Vault',
        chainId: 421614,
        steps: animatedSteps.map((label) => ({ label, status: 'pending' })),
      })
      useTransactionModal.getState().open({ transactionId, onRetry })
    })

    const dialog = await screen.findByRole('dialog', { name: 'Depositing into Senior Vault' })
    expect(dialog).toBeInTheDocument()
    expect(within(dialog).queryByRole('button', { name: 'Try again' })).not.toBeInTheDocument()

    act(() => {
      useTransactionStore.getState().setStepInProgress(transactionId, 0)
    })
    const step0Row = within(dialog).getByText('1. Approve USDG').parentElement!
    expect(step0Row.querySelector('.animate-spin')).toBeInTheDocument()

    act(() => {
      useTransactionStore.getState().setStepError(transactionId, 1, 'User rejected the transaction')
    })

    expect(within(dialog).getByRole('alert')).toHaveTextContent(/declined.*wallet/i)
    await user.click(within(dialog).getByRole('button', { name: 'Try again' }))
    expect(onRetry).toHaveBeenCalledOnce()
    await waitFor(() => {
      expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    })
  })

  it('keeps Try again as primary accent action and shows the standardized transaction link on failure with a tx hash', async () => {
    const onRetry = vi.fn()
    const transactionId = 'tx-error-hash'
    const transactionHash = `0x${'cd'.repeat(32)}`
    renderModal()

    act(() => {
      useTransactionStore.getState().addTransaction({
        id: transactionId,
        type: 'supply',
        status: 'pending',
        title: 'Depositing into Senior Vault',
        chainId: 421614,
        hash: transactionHash,
        steps: animatedSteps.map((label) => ({ label, status: 'pending' })),
      })
      useTransactionStore.getState().setStepError(transactionId, 1, 'Execution reverted')
      useTransactionModal.getState().open({ transactionId, onRetry })
    })

    const dialog = await screen.findByRole('dialog', { name: 'Depositing into Senior Vault' })
    const txLink = within(dialog).getByRole('link', { name: 'Open transaction on Plether Insights' })
    const retryButton = within(dialog).getByRole('button', { name: 'Try again' })
    expect(txLink).toHaveAttribute('href', `https://insights.plether.com/tx/${transactionHash}`)
    expect(txLink).toHaveTextContent('0xcdcd…cdcd')
    expect(within(dialog).getByRole('button', { name: 'Copy tx hash' })).toBeInTheDocument()
    expect(retryButton).toHaveClass('bg-brand-peach')
  })

  it('shows explorer link and copy icon on success and closes via Escape', async () => {
    const user = userEvent.setup()
    renderModal()

    const transactionId = 'tx-success-1'
    const transactionHash = `0x${'ab'.repeat(32)}`
    act(() => {
      useTransactionStore.getState().addTransaction({
        id: transactionId,
        type: 'supply',
        status: 'pending',
        title: 'Depositing into Senior Vault',
        chainId: 421614,
        steps: animatedSteps.map((label) => ({ label, status: 'pending' })),
      })
      useTransactionModal.getState().open({ transactionId })
    })

    const dialog = await screen.findByRole('dialog', { name: 'Depositing into Senior Vault' })
    act(() => {
      useTransactionStore.getState().setStepSuccess(transactionId, transactionHash)
    })

    const link = within(dialog).getByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(link).toHaveAttribute('href', `https://insights.plether.com/tx/${transactionHash}`)
    expect(link).toHaveTextContent('0xabab…abab')
    expect(within(dialog).getByRole('button', { name: 'Copy tx hash' })).toBeInTheDocument()

    await user.keyboard('{Escape}')
    await waitFor(() => {
      expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    })
  })

  it('replicates Storybook AnimatedDemo decorator stack', async () => {
    function AnimatedDemo() {
      const modal = useTransactionModal()
      useEffect(() => {
        modal.reset()
        useTransactionStore.getState().clearTransactions()
        return () => {
          modal.reset()
          useTransactionStore.getState().clearTransactions()
        }
        // eslint-disable-next-line react-hooks/exhaustive-deps
      }, [])
      return <TransactionModal />
    }

    const previewQueryClient = new QueryClient({ defaultOptions: { queries: { retry: false } } })
    const storyQueryClient = new QueryClient({ defaultOptions: { queries: { retry: false } } })
    render(
      <WalletProvider queryClient={previewQueryClient}>
        <div className="bg-surface-panel border border-brand-border/50 max-w-md mx-auto">
          <WagmiProvider config={config}>
            <QueryClientProvider client={storyQueryClient}>
              <AnimatedDemo />
            </QueryClientProvider>
          </WagmiProvider>
        </div>
      </WalletProvider>,
    )

    const transactionId = crypto.randomUUID()
    act(() => {
      useTransactionStore.getState().addTransaction({
        id: transactionId,
        type: 'supply',
        status: 'pending',
        title: 'Depositing into Senior Vault',
        chainId: 421614,
        steps: animatedSteps.map((label) => ({ label, status: 'pending' })),
      })
      useTransactionModal.getState().open({ transactionId })
    })

    const dialog = await within(document.body).findByRole('dialog', { name: 'Depositing into Senior Vault' })
    expect(dialog).toBeInTheDocument()
  })
})
