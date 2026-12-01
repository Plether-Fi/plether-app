import { act, render, screen } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { AnimatedCarryAmount } from '../AnimatedCarryAmount'
import type { PerpsCarryAccrual } from '../../utils/perpsCarry'

// 4M USDG maxProfit @ 5.00% APR => ~0.006342 USDG/s (~1 cent every 1.58s).
const LIVE_ACCRUAL: PerpsCarryAccrual = {
  basePendingCarryAssets: 73_730_000n,
  maxProfitAssets: 4_000_000_000_000n,
  baseCarryBps: 500n,
  lastCarryIndex: 5_287_315_765_581n,
  unsettledCarryAssets: 0n,
}

describe('AnimatedCarryAmount', () => {
  beforeEach(() => {
    vi.useFakeTimers()
    vi.setSystemTime(new Date('2026-11-30T12:00:00.000Z'))
  })

  afterEach(() => {
    vi.useRealTimers()
  })

  it('falls back to static summary formatting when live accrual metadata is missing', () => {
    const { container } = render(<AnimatedCarryAmount pendingCarryAssets={73_730_000n} />)
    expect(container).toHaveTextContent('73.73')
    expect(container.querySelector('[data-live-carry="true"]')).toBeNull()
  })

  it('falls back to static formatting when carry rate is zero', () => {
    const { container } = render(
      <AnimatedCarryAmount
        pendingCarryAssets={1_250_000n}
        carryAccrual={{ ...LIVE_ACCRUAL, basePendingCarryAssets: 1_250_000n, maxProfitAssets: 0n }}
      />,
    )
    expect(container).toHaveTextContent('1.25')
    expect(container.querySelector('[data-live-carry="true"]')).toBeNull()
  })

  it('smoothly increments at standard 2-decimal precision without waiting for API updates', () => {
    const { container } = render(
      <AnimatedCarryAmount
        pendingCarryAssets={LIVE_ACCRUAL.basePendingCarryAssets}
        carryAccrual={LIVE_ACCRUAL}
      />,
    )

    const liveEl = container.querySelector('[data-live-carry="true"]')
    expect(liveEl).not.toBeNull()
    expect(liveEl).toHaveTextContent('73.73')

    // After 2 seconds at ~0.006342 USDG/s, 73.7300 -> 73.7426 (displays 73.74).
    act(() => {
      vi.advanceTimersByTime(2_000)
    })

    expect(liveEl).toHaveTextContent('73.74')
    const rollingDigits = container.querySelectorAll('.carry-digit-roll')
    expect(rollingDigits).toHaveLength(1)
    expect(rollingDigits[0]).toHaveAttribute('data-prev', '3')
    expect(rollingDigits[0]).toHaveTextContent('4')
  })

  it('does not jump backwards when a slightly stale snapshot arrives from polling', () => {
    const { container, rerender } = render(
      <AnimatedCarryAmount
        pendingCarryAssets={LIVE_ACCRUAL.basePendingCarryAssets}
        carryAccrual={LIVE_ACCRUAL}
      />,
    )

    const liveEl = container.querySelector('[data-live-carry="true"]')
    act(() => {
      vi.advanceTimersByTime(2_000)
    })
    expect(liveEl).toHaveTextContent('73.74')

    // Poll returns only +1s of chain time (73.736342 -> 73.73) while display is already at 73.74.
    rerender(
      <AnimatedCarryAmount
        pendingCarryAssets={73_736_342n}
        carryAccrual={{
          ...LIVE_ACCRUAL,
          basePendingCarryAssets: 73_736_342n,
          anchorTimeMs: Date.now(),
        }}
      />,
    )

    act(() => {
      vi.advanceTimersByTime(50)
    })

    const valueAfterPoll = Number((liveEl?.textContent ?? '').replaceAll(' ', ''))
    expect(valueAfterPoll).toBeGreaterThanOrEqual(73.74)
  })

  it('resets immediately without rolling when carry is settled on a new checkpoint', () => {
    const { container, rerender } = render(
      <AnimatedCarryAmount
        pendingCarryAssets={LIVE_ACCRUAL.basePendingCarryAssets}
        carryAccrual={LIVE_ACCRUAL}
      />,
    )

    act(() => {
      vi.advanceTimersByTime(2_000)
    })
    expect(container.querySelector('[data-live-carry="true"]')).toHaveTextContent('73.74')

    rerender(
      <AnimatedCarryAmount
        pendingCarryAssets={0n}
        carryAccrual={{
          ...LIVE_ACCRUAL,
          basePendingCarryAssets: 0n,
          lastCarryIndex: 5_400_000_000_000n,
          anchorTimeMs: Date.now(),
        }}
      />,
    )

    act(() => {
      vi.advanceTimersByTime(50)
    })

    expect(screen.getByTitle(/Live estimate/)).toHaveTextContent('0.00')
    expect(container.querySelectorAll('.carry-digit-roll')).toHaveLength(0)
  })
})
