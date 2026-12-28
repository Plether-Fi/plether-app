import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { InsightsApiError } from '../api/client'
import { resolvePerpsChain } from '../utils/chain'
import { KeepersPage } from './KeepersPage'

const protocolContext = vi.hoisted(() => vi.fn())
const keepersQuery = vi.hoisted(() => vi.fn())
const activityQuery = vi.hoisted(() => vi.fn())

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: protocolContext }))
vi.mock('../api', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../api')>()),
  useKeepersStatus: keepersQuery,
  useKeepersActivity: activityQuery,
}))

const keeperOne = `0x${'1'.repeat(40)}`
const keeperTwo = `0x${'2'.repeat(40)}`

beforeEach(() => {
  protocolContext.mockReturnValue({
    chainId: 421614,
    chain: resolvePerpsChain(421614),
    releaseVersion: 'v2.0.0',
    blockNumber: '332879274',
    observedAt: '2026-11-26T11:37:00Z',
  })
  keepersQuery.mockReturnValue({
    data: {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-26T12:00:00Z',
      summary: {
        activeKeepers24h: 2,
        executions24h: 100,
        latencyP50Seconds: 3,
        latencyP95Seconds: 7,
        bountiesPaid24hAssets: '1500000',
      },
      keepers: [
        {
          address: keeperOne,
          roles: ['order_execution', 'liquidation'],
          executions24h: 75,
          shareBps: 7500,
          latencyP50Seconds: 3,
          latencyP95Seconds: 6,
          ethBalanceWei: '500000000000000000',
          bountiesEarnedAssets: '1500000',
          lastActiveBlock: '332879270',
          lastActiveAt: '2026-11-26T11:59:00Z',
        },
        {
          address: keeperTwo,
          roles: ['lp_settlement'],
          executions24h: 25,
          shareBps: 2500,
          latencyP50Seconds: 4,
          latencyP95Seconds: 8,
          ethBalanceWei: '5000000000000000',
          bountiesEarnedAssets: '0',
          lastActiveBlock: '332879260',
          lastActiveAt: '2026-11-26T11:55:00Z',
        },
      ],
    },
    isLoading: false,
    isError: false,
  })
  activityQuery.mockReturnValue({
    data: {
      network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
      observedAt: '2026-11-26T12:00:00Z',
      activity: [
        {
          role: 'liquidation',
          keeperAddress: keeperOne,
          txHash: `0x${'a'.repeat(64)}`,
          blockNumber: '332879270',
          occurredAt: '2026-11-26T11:59:00Z',
          latencySeconds: 3,
          bountyAssets: '1500000',
        },
        {
          role: 'lp_settlement',
          keeperAddress: keeperTwo,
          txHash: `0x${'b'.repeat(64)}`,
          blockNumber: '332879260',
          occurredAt: '2026-11-26T11:55:00Z',
          latencySeconds: 4,
          bountyAssets: null,
        },
      ],
    },
    isLoading: false,
    isError: false,
  })
})

function show() {
  render(
    <MemoryRouter>
      <KeepersPage />
    </MemoryRouter>,
  )
}

describe('KeepersPage (Stage 2 Permissionless Keepers)', () => {
  it('displays every detected on-chain keeper identically with ETH balance, low-ETH flag, share, and filters', () => {
    show()
    expect(screen.getByText('3s / 7s')).toHaveClass('text-content-primary')

    const table = screen.getByRole('table', { name: /Permissionless on-chain keepers/ })
    expect(within(table).getByText('0.5000 ETH')).toBeInTheDocument()
    expect(within(table).getByText('0.0050 ETH')).toHaveClass('text-content-primary')
    expect(within(table).getByText('Low')).toHaveClass('text-warning')
    expect(within(table).getByText('75.00%')).toBeInTheDocument()
    expect(within(table).getByText('25.00%')).toBeInTheDocument()
    expect(screen.queryByText('Alto Bundler')).not.toBeInTheDocument()
    const indexed = screen.getAllByText('Indexed')
    expect(indexed).toHaveLength(4)
    for (const badge of indexed) expect(badge).toHaveClass('text-neutral-info')
    expect(screen.getByText('Indexer pending')).toHaveClass('text-warning')

    const liqBtn = screen.getByRole('button', { name: 'Liquidation' })
    fireEvent.click(liqBtn)
    expect(liqBtn).toHaveAttribute('aria-pressed', 'true')
    expect(within(table).getByText('0.5000 ETH')).toBeInTheDocument()
    expect(within(table).queryByText('0.0050 ETH')).not.toBeInTheDocument()
  })

  it('aligns numeric headings and figures, including rows with an ETH warning or share bar', () => {
    show()
    for (const table of screen.getAllByRole('table')) {
      const headings = within(table).getAllByRole('columnheader')
      const rows = within(table).getAllByRole('row').slice(1)
      headings.forEach((heading, index) => {
        const numeric = /^(Executions|Share|Latency|ETH balance|Bount|Last active|Block)/.test(heading.textContent)
        expect(heading.classList.contains('text-right')).toBe(numeric)
        for (const row of rows) {
          expect(within(row).getAllByRole('cell')[index].classList.contains('text-right')).toBe(numeric)
        }
      })
    }
    const keepers = screen.getByRole('table', { name: /Permissionless on-chain keepers/ })
    const activity = screen.getByRole('table', { name: /Recent on-chain permissionless keeper executions/ })
    for (const table of [keepers, activity]) {
      expect(within(table).getByText('0x1111…1111').closest('td')).toHaveClass('whitespace-nowrap')
    }
    for (const value of ['75.00%', '0.0050 ETH']) {
      const figure = within(keepers).getByText(value)
      expect(figure.parentElement).toHaveClass('justify-end')
      expect(figure.nextElementSibling).toBeNull()
    }
  })

  it('distinguishes an inactive fleet from a filter with no matches', () => {
    const status = keepersQuery()
    keepersQuery.mockReturnValue({
      ...status,
      data: {
        ...status.data,
        keepers: [],
        summary: {
          ...status.data.summary,
          activeKeepers24h: 0,
          executions24h: 0,
          latencyP50Seconds: null,
          latencyP95Seconds: null,
        },
      },
    })
    activityQuery.mockReturnValue({ data: { ...activityQuery().data, activity: [] } })
    show()
    expect(screen.getByText('0 active keepers (24h)')).toHaveClass('text-warning')
    expect(screen.getByText('0')).toHaveClass('text-content-primary')
    expect(screen.getByText('0 active keepers')).toHaveClass('text-content-secondary')
    expect(screen.getByText('Unavailable')).toHaveClass('text-content-tertiary')
    expect(screen.getByText('No active keepers')).toBeInTheDocument()
    expect(screen.getByText('No recent keeper activity')).toBeInTheDocument()
    expect(screen.queryByRole('table')).not.toBeInTheDocument()
  })

  it('fails closed cleanly when Stage 2 Keepers endpoints return 404', () => {
    const notFound = new InsightsApiError('Not found', 404)
    keepersQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true, error: notFound })
    activityQuery.mockReturnValue({ data: undefined, isLoading: false, isError: true, error: notFound })
    show()
    expect(screen.getByText(/Connected backend does not serve Stage 2 Keepers endpoints yet/i)).toBeInTheDocument()
    expect(screen.getAllByText('Unavailable').length).toBeGreaterThanOrEqual(1)
  })
})
