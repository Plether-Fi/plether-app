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

  it('paginates client-side at 10 events per page by default with Prev, Next, and Latest controls', () => {
    const manyEvents: OnchainEventItem[] = Array.from({ length: 24 }, (_, idx) => ({
      ...SAMPLE_EVENTS[0],
      id: `ev-${String(idx)}`,
      orderId: String(1000 - idx),
      blockNumber: String(333463000 - idx),
      logIndex: idx,
    }))

    render(
      <MemoryRouter>
        <OnchainEventTrace title="Protections & order failure events" events={manyEvents} />
      </MemoryRouter>,
    )

    // Page 1 shows only the 10 latest events
    const table = screen.getByRole('table', { name: 'Protections & order failure events' })
    expect(within(table).getAllByRole('row')).toHaveLength(11) // 1 header + 10 rows
    expect(screen.getByText(/Showing 1–10 of 24/i)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '← Prev' })).toBeDisabled()
    expect(screen.getByRole('button', { name: 'Next →' })).toBeEnabled()

    // Go to Page 2
    fireEvent.click(screen.getByRole('button', { name: 'Next →' }))
    expect(screen.getByText(/Showing 11–20 of 24/i)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '← Prev' })).toBeEnabled()

    // Go to Page 3 (4 remaining events) and verify Latest jump button appears
    fireEvent.click(screen.getByRole('button', { name: 'Next →' }))
    expect(screen.getByText(/Showing 21–24 of 24/i)).toBeInTheDocument()
    expect(within(table).getAllByRole('row')).toHaveLength(5) // 1 header + 4 rows
    expect(screen.getByRole('button', { name: 'Next →' })).toBeDisabled()

    fireEvent.click(screen.getByRole('button', { name: 'Latest' }))
    expect(screen.getByText(/Showing 1–10 of 24/i)).toBeInTheDocument()
  })

  it('supports server-side cursor pagination callbacks', () => {
    const onPrevPage = vi.fn()
    const onNextPage = vi.fn()
    const onFirstPage = vi.fn()

    render(
      <MemoryRouter>
        <OnchainEventTrace
          title="Live on-chain protocol events"
          events={SAMPLE_EVENTS}
          pageSize={10}
          page={3}
          hasMore
          onPrevPage={onPrevPage}
          onNextPage={onNextPage}
          onFirstPage={onFirstPage}
        />
      </MemoryRouter>,
    )

    expect(screen.getByText(/Showing 21–22/i)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: '← Prev' }))
    expect(onPrevPage).toHaveBeenCalledTimes(1)
    fireEvent.click(screen.getByRole('button', { name: 'Next →' }))
    expect(onNextPage).toHaveBeenCalledTimes(1)
    fireEvent.click(screen.getByRole('button', { name: 'Latest' }))
    expect(onFirstPage).toHaveBeenCalledTimes(1)
  })
})
