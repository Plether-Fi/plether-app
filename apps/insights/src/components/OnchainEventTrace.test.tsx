import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it, vi } from 'vitest'
import type { OnchainEventItem } from '../api/events'
import { OnchainEventTrace } from './OnchainEventTrace'

const TX_A = `0x${'a'.repeat(64)}`
const TX_B = `0x${'b'.repeat(64)}`
const WALLET_A = `0x${'1'.repeat(40)}`

const SAMPLE_EVENTS: OnchainEventItem[] = [
  {
    id: `perps:${TX_A}:54`,
    source: 'perps',
    eventName: 'PositionOpened',
    contractAddress: '0xca18000000000000000000000000000000006baa',
    contractLabel: 'CfdEngine',
    txHash: TX_A,
    blockNumber: '333462755',
    logIndex: 54,
    occurredAt: '2026-11-28T18:30:12Z',
    account: WALLET_A,
    orderId: '501',
    data: { size: '500000000000000000000', price: '94740000', side: 'long' },
  },
  {
    id: `vault-xfer:${TX_B}:12`,
    source: 'vault',
    eventName: 'SharesMinted',
    contractAddress: '0x9999000000000000000000000000000000009999',
    contractLabel: 'Junior Vault',
    txHash: TX_B,
    blockNumber: '333462700',
    logIndex: 12,
    occurredAt: '2026-11-28T18:28:00Z',
    account: WALLET_A,
    orderId: null,
    data: { shares: '1250000000' },
  },
]

describe('OnchainEventTrace', () => {
  it('places Tx as column #2 right after Time (UTC), expands JSON payloads, and invokes filter callbacks', () => {
    const onFilterChange = vi.fn()
    render(
      <MemoryRouter>
        <OnchainEventTrace
          title="Live on-chain protocol events"
          events={SAMPLE_EVENTS}
          filters={[
            { id: 'all', label: 'All' },
            { id: 'positions', label: 'Positions' },
          ]}
          activeFilter="all"
          onFilterChange={onFilterChange}
        />
      </MemoryRouter>,
    )

    const table = screen.getByRole('table', { name: 'Live on-chain protocol events' })
    const headers = within(table)
      .getAllByRole('columnheader')
      .map((th) => th.textContent)
    expect(headers).toEqual(['Time (UTC)', 'Tx', 'Event', 'Contract', 'Account', 'Decoded data'])

    const txLink = within(table).getByRole('link', { name: '0xaaaa…aaaa' })
    expect(txLink).toHaveAttribute('href', `/tx/${TX_A}?log=54`)
    expect(within(table).getByText('PositionOpened')).toBeInTheDocument()
    expect(within(table).getByText('CfdEngine')).toBeInTheDocument()

    // Expand JSON payload
    const jsonButtons = within(table).getAllByRole('button', { name: 'JSON' })
    fireEvent.click(jsonButtons[0])
    expect(screen.getByText(/"side": "long"/)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Hide JSON' }))
    expect(screen.queryByText(/"side": "long"/)).not.toBeInTheDocument()

    // Filter pill click
    fireEvent.click(screen.getByRole('button', { name: 'Positions' }))
    expect(onFilterChange).toHaveBeenCalledWith('positions')
  })

  it('hides the Account column when hideAccountColumn is enabled and handles 404 awaitingDeploy gracefully', () => {
    const { rerender } = render(
      <MemoryRouter>
        <OnchainEventTrace
          title="Wallet event log"
          events={SAMPLE_EVENTS}
          hideAccountColumn
        />
      </MemoryRouter>,
    )

    const table = screen.getByRole('table', { name: 'Wallet event log' })
    const headers = within(table)
      .getAllByRole('columnheader')
      .map((th) => th.textContent)
    expect(headers).toEqual(['Time (UTC)', 'Tx', 'Event', 'Contract', 'Decoded data'])

    rerender(
      <MemoryRouter>
        <OnchainEventTrace
          title="Wallet event log"
          events={[]}
          awaitingDeploy
        />
      </MemoryRouter>,
    )
    expect(screen.getByText('On-chain event feed awaiting backend deployment')).toBeInTheDocument()
  })
})
