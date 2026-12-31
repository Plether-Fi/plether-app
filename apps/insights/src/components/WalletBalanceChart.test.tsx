import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import type { BalanceHistoryPoint } from '../api/wallets'
import { WalletBalanceChart } from './WalletBalanceChart'

const NOW = 1_800_000_000
const OBSERVED = new Date(NOW * 1000).toISOString()

const SAMPLE_POINTS: BalanceHistoryPoint[] = [
  {
    occurredAt: new Date((NOW - 60 * 86_400) * 1000).toISOString(),
    timestamp: NOW - 60 * 86_400,
    blockNumber: '330000000',
    balanceAssets: '1000000000', // 1,000 USDG
    eventType: 'Deposit',
    source: 'transfer',
  },
  {
    occurredAt: new Date((NOW - 15 * 86_400) * 1000).toISOString(),
    timestamp: NOW - 15 * 86_400,
    blockNumber: '331500000',
    balanceAssets: '1250000000', // 1,250 USDG
    eventType: 'Close',
    source: 'receipt',
  },
  {
    occurredAt: new Date((NOW - 2 * 86_400) * 1000).toISOString(),
    timestamp: NOW - 2 * 86_400,
    blockNumber: '332700000',
    balanceAssets: '1400000000', // 1,400 USDG
    eventType: 'Close',
    source: 'receipt',
  },
  {
    occurredAt: OBSERVED,
    timestamp: NOW,
    blockNumber: '332885000',
    balanceAssets: '1400000000',
    netEquityAssets: '1450000000',
    eventType: 'Live',
    source: 'ledger',
  },
]

describe('WalletBalanceChart', () => {
  it('retains the focused point if a longer localized readout moves the plot off the pointer', () => {
    render(<WalletBalanceChart points={SAMPLE_POINTS} observedAt={OBSERVED} releaseVersion="v2.0.0" />)
    const chart = screen.getByRole('slider')
    chart.focus()
    fireEvent.keyDown(chart, { key: 'Home' })
    fireEvent.pointerLeave(chart, { pointerType: 'mouse' })
    expect(chart).toHaveAttribute('aria-valuenow', '0')
    fireEvent.keyDown(chart, { key: 'ArrowRight' })
    expect(chart).toHaveAttribute('aria-valuenow', '1')
    fireEvent.blur(chart)
    expect(chart.getAttribute('aria-valuenow')).toEqual(chart.getAttribute('aria-valuemax'))
  })

  it('switches between 7D, 30D, and 90D timeframes and updates period deltas accurately', () => {
    render(
      <WalletBalanceChart
        points={SAMPLE_POINTS}
        observedAt={OBSERVED}
        releaseVersion="v2.0.0"
      />,
    )

    // Default 30D: baseline from 60d ago (1,000 USDG) -> latest 1,400 USDG (+400.00 USDG, +40.00%)
    expect(screen.getByRole('button', { name: '30D' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByText(/\+400\.00 USDG \(\+40\.00%\)/)).toBeInTheDocument()
    expect(screen.getByRole('slider', { name: 'Wallet balance chart over 30d' })).toBeInTheDocument()

    // Switch to 7D: baseline from 15d ago (1,250 USDG) -> latest 1,400 USDG (+150.00 USDG, +12.00%)
    fireEvent.click(screen.getByRole('button', { name: '7D' }))
    expect(screen.getByRole('button', { name: '7D' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByText(/\+150\.00 USDG \(\+12\.00%\)/)).toBeInTheDocument()
    expect(screen.getByRole('slider', { name: 'Wallet balance chart over 7d' })).toBeInTheDocument()

    // Switch to 90D: starts at 1,000 USDG -> 1,400 USDG (+400.00 USDG, +40.00%)
    fireEvent.click(screen.getByRole('button', { name: '90D' }))
    expect(screen.getByRole('button', { name: '90D' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByText(/\+400\.00 USDG \(\+40\.00%\)/)).toBeInTheDocument()
  })

  it('fails closed cleanly when awaiting backend deploy or when no points exist', () => {
    render(<WalletBalanceChart points={[]} awaitingDeploy />)
    expect(screen.getByText('Wallet balance history awaiting Stage 3 backend')).toBeInTheDocument()
  })

  it('uses the sign of each fill even when the worst close is profitable', () => {
    render(
      <WalletBalanceChart
        points={SAMPLE_POINTS}
        observedAt={OBSERVED}
        activity={['250000000', '50000000'].map((pnlAssets, i) => ({
          id: `0x1:${i}`,
          activityType: 'Close',
          side: 'short',
          pnlAssets,
          txHash: `0x${'a'.repeat(64)}`,
          blockNumber: SAMPLE_POINTS[i + 1].blockNumber,
          occurredAt: SAMPLE_POINTS[i + 1].occurredAt,
        }))}
      />,
    )
    fireEvent.click(screen.getByRole('button', { name: 'Cumulative PnL' }))
    expect(screen.getByText('+250.00 USDG')).toHaveClass('text-positive')
    expect(screen.getByText('+50.00 USDG')).toHaveClass('text-positive')
  })

  it('keeps fill colors on hover, keyboard and touch, independent of the period total', () => {
    render(
      <WalletBalanceChart
        points={SAMPLE_POINTS}
        observedAt={OBSERVED}
        activity={['1700000', '0', '-16140000'].map((pnlAssets, i) => ({
          id: `0x1:${i}`,
          activityType: 'Close',
          pnlAssets,
          txHash: `0x${'a'.repeat(64)}`,
          blockNumber: SAMPLE_POINTS[i + 1].blockNumber,
          occurredAt: SAMPLE_POINTS[i + 1].occurredAt,
        }))}
      />,
    )
    fireEvent.click(screen.getByRole('button', { name: 'Cumulative PnL' }))
    fireEvent.click(screen.getByRole('button', { name: 'ALL' }))
    const chart = screen.getByRole('slider', { name: /Cumulative realized PnL chart over all/ })
    chart.getBoundingClientRect = () => new DOMRect(100, 0, 360, 276)
    const marker = () => chart.querySelector('circle:last-of-type')
    expect(screen.getByText('-14.44 USDG')).toHaveClass('text-brand-orange')
    expect(chart.querySelector('circle')).toHaveAttribute('fill', 'var(--color-positive-dark)')
    expect(marker()).toHaveAttribute('fill', 'var(--color-negative)')

    fireEvent.pointerMove(chart, { pointerType: 'mouse', clientX: 104 })
    expect(chart.getAttribute('aria-valuetext')).toContain('fill +1.70 USDG, cumulative +1.70 USDG')
    expect(marker()).toHaveAttribute('fill', 'var(--color-positive-dark)')
    fireEvent.pointerLeave(chart, { pointerType: 'mouse' })
    expect(chart).toHaveAttribute('aria-valuenow', '2')

    fireEvent.pointerDown(chart, { pointerType: 'touch', clientX: 104 })
    fireEvent.pointerLeave(chart, { pointerType: 'touch' })
    expect(chart).toHaveAttribute('aria-valuenow', '0')
    expect(marker()).toHaveAttribute('fill', 'var(--color-positive-dark)')
    fireEvent.keyDown(chart, { key: 'ArrowRight' })
    expect(marker()).toHaveAttribute('fill', 'var(--color-neutral-info)')
    fireEvent.keyDown(chart, { key: 'Escape' })
    expect(marker()).toHaveAttribute('fill', 'var(--color-negative)')
  })

  it('toggles cleanly between Balance and Cumulative PnL views with win rate stats', () => {
    render(
      <WalletBalanceChart
        points={SAMPLE_POINTS}
        activity={[
          {
            id: '0x1:1',
            activityType: 'Close',
            side: 'long',
            pnlAssets: '250000000',
            txHash: `0x${'a'.repeat(64)}`,
            blockNumber: '331500000',
            occurredAt: new Date((NOW - 15 * 86_400) * 1000).toISOString(),
          },
          {
            id: '0x1:2',
            activityType: 'Close',
            side: 'short',
            pnlAssets: '-50000000',
            txHash: `0x${'b'.repeat(64)}`,
            blockNumber: '332700000',
            occurredAt: new Date((NOW - 2 * 86_400) * 1000).toISOString(),
          },
        ]}
        observedAt={OBSERVED}
        releaseVersion="v2.0.0"
      />,
    )

    fireEvent.click(screen.getByRole('button', { name: 'Cumulative PnL' }))
    expect(screen.getByRole('button', { name: 'Cumulative PnL' })).toHaveAttribute('aria-pressed', 'true')
    const chart = screen.getByRole('slider', { name: 'Cumulative realized PnL chart over 30d' })
    expect(chart).toHaveAttribute('tabindex', '0')
    expect(screen.getByText('+200.00 USDG')).toBeInTheDocument()
    expect(screen.getByText(/1W \/ 1L \(50\.0%\)/)).toBeInTheDocument()

    // A losing close stays negative even when the running and final totals are positive.
    fireEvent.keyDown(chart, { key: 'Home' })
    fireEvent.keyDown(chart, { key: 'ArrowRight' })
    expect(chart.getAttribute('aria-valuetext')).toContain('fill -50.00 USDG, cumulative +200.00 USDG')
    expect(chart.querySelector('circle:last-of-type')).toHaveAttribute('fill', 'var(--color-negative)')
  })
})
