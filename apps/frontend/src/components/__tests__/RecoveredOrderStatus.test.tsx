import { render, screen } from '@testing-library/react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import type { Address, Hex } from 'viem'
import type { PerpsOrderHistoryRow } from '../../hooks/usePerpsHistory'
import { RecoveredOrderStatus } from '../RecoveredOrderStatus'
import { PERPS_LIFECYCLE_STATUS } from '../../contracts/perpsOrderV3'

const history = vi.hoisted(() => ({
  orderHistory: [] as PerpsOrderHistoryRow[],
  orderHistoryError: null as string | null,
  refetch: vi.fn(),
}))
const readOrderLifecycleOutcome = vi.hoisted(() => vi.fn())
vi.mock('../../hooks/usePerpsHistory', () => ({ usePerpsHistory: () => history }))
vi.mock('../../hooks/usePerpsTrading', () => ({ usePerpsTrading: () => ({ readOrderLifecycleOutcome }) }))
const accountAddress = '0x1111111111111111111111111111111111111111' as Address
const transactionHash = `0x${'a'.repeat(64)}` as Hex
const row = { account: accountAddress, commitTxHash: transactionHash,
  clientOrderId: `0x${'b'.repeat(64)}` as Hex, orderId: 12n, side: 'Long', size: '$100', status: 'Committed',
} as PerpsOrderHistoryRow

describe('recovered order execution', () => {
  beforeEach(() => {
    history.orderHistory = []
    history.orderHistoryError = null
  })
  it('shows pending execution instead of treating a confirmed commit as a filled trade', () => {
    history.orderHistory = [row]
    render(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.getByText('Awaiting execution')).toBeVisible()
    expect(screen.getByRole('button', { name: 'Refresh order status' })).toBeVisible()
  })
  it('shows the matching terminal outcome directly without a refresh button unless history failed', () => {
    history.orderHistory = [{ ...row, status: 'Failed: Slippage' }]
    const view = render(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.getByText('Failed: Slippage')).toBeVisible()
    expect(screen.queryByRole('button', { name: 'Refresh order status' })).not.toBeInTheDocument()

    history.orderHistory = [{ ...row, status: 'Executed' }]
    view.rerender(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.getByText('Executed')).toBeVisible()
    expect(screen.queryByRole('button', { name: 'Refresh order status' })).not.toBeInTheDocument()

    history.orderHistoryError = 'Network error'
    view.rerender(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.getByRole('button', { name: 'Refresh order status' })).toBeVisible()
  })
  it('shows a matching live fill while indexed history still says the order is committed', async () => {
    history.orderHistory = [row]
    const client = new QueryClient()
    readOrderLifecycleOutcome.mockResolvedValueOnce({
      account: row.account, clientOrderId: row.clientOrderId, status: PERPS_LIFECYCLE_STATUS.EXECUTED,
    })
    render(<QueryClientProvider client={client}>
      <RecoveredOrderStatus accountAddress={row.account} transactionHash={transactionHash}
        clientOrderId={row.clientOrderId} liveOrderId={row.orderId} />
    </QueryClientProvider>)
    expect(await screen.findByText('Executed')).toBeVisible()
    expect(readOrderLifecycleOutcome).toHaveBeenCalledWith(row.orderId)
    // A subsequent refetch after the 1,000-block log window slides past must not regress Executed to Awaiting execution.
    readOrderLifecycleOutcome.mockResolvedValueOnce(undefined)
    await client.refetchQueries({ queryKey: ['perps', 'live-order-outcome'] })
    expect(screen.getByText('Executed')).toBeVisible()
  })
  it('does not assign another account’s order or an ambiguous batch outcome to this attempt', () => {
    history.orderHistory = [{ ...row, account: '0x2222222222222222222222222222222222222222' }]
    const view = render(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.getByText(/Execution status is not available yet/)).toBeVisible()
    history.orderHistory = [row, { ...row, orderId: 13n }]
    view.rerender(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.getByText(/Execution status is not available yet/)).toBeVisible()
  })

  it('hides Insights links until a position or reveal tx exists, then links them explicitly', () => {
    history.orderHistory = [row]
    const view = render(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    expect(screen.queryByRole('link')).not.toBeInTheDocument()

    const revealTxHash = `0x${'c'.repeat(64)}` as Hex
    history.orderHistory = [{ ...row, status: 'Executed', revealTxHash }]
    view.rerender(<RecoveredOrderStatus accountAddress={accountAddress} transactionHash={transactionHash} />)
    const positionLink = screen.getByRole('link', { name: 'Inspect position on Plether Insights' })
    expect(positionLink).toHaveAttribute('href', `https://insights.plether.com/wallets/${accountAddress.toLowerCase()}/positions/12`)
    expect(positionLink).toHaveTextContent('Position on Insights')
    const revealLink = screen.getByRole('link', { name: 'Open reveal transaction on Plether Insights' })
    expect(revealLink).toHaveAttribute('href', `https://insights.plether.com/tx/${revealTxHash}`)
    expect(revealLink).toHaveTextContent('0xcccc…cccc')
    expect(screen.getByRole('button', { name: 'Copy tx hash' })).toBeInTheDocument()
  })
})
