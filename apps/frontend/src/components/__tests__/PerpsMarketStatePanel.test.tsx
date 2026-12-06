import { act, cleanup, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { PerpsMarketStatePanel } from '../PerpsMarketStatePanel'

afterEach(() => {
  cleanup()
  vi.useRealTimers()
})

describe('PerpsMarketStatePanel', () => {
  it('updates the countdown and waits for the reported phase at the Friday boundary', () => {
    vi.useFakeTimers()
    vi.setSystemTime(new Date('2026-07-17T20:49:00Z'))
    const { container, rerender } = render(<PerpsMarketStatePanel currentPhase="open" />)
    expect(container).toHaveTextContent('Market is open for another 1m. Then close-only for 2d 0h 15m.')

    act(() => { vi.advanceTimersByTime(30_000) })
    expect(screen.getByText('<1m')).toBeInTheDocument()

    act(() => { vi.advanceTimersByTime(30_000) })
    expect(container).toHaveTextContent('Market is open.')
    expect(container).not.toHaveTextContent('for another')
    expect(container).not.toHaveTextContent('Then')

    rerender(<PerpsMarketStatePanel currentPhase="close-only" />)
    expect(container).toHaveTextContent('Market is close-only for another 2d 0h 15m. Then open for 4d 23h 45m.')
  })

  it('groups each sentence as an inline-block so wrapping breaks after the first sentence', () => {
    const { container } = render(
      <PerpsMarketStatePanel
        currentPhase="open"
        currentDuration="1h 5m"
        nextPhase="close-only"
        nextDuration="2d 0h 15m"
      />
    )
    const paragraph = container.querySelector('p')
    expect(paragraph).not.toBeNull()
    const sentences = Array.from(paragraph!.children)
    expect(sentences).toHaveLength(2)
    expect(sentences[0]).toHaveClass('inline-block')
    expect(sentences[0]).toHaveTextContent('Market is open for another 1h 5m.')
    expect(sentences[1]).toHaveClass('inline-block')
    expect(sentences[1]).toHaveTextContent('Then close-only for 2d 0h 15m.')
    expect(paragraph).toHaveTextContent('Market is open for another 1h 5m. Then close-only for 2d 0h 15m.')
  })

  it.each(['closed', 'degraded', 'paused', 'close-only'] as const)(
    'does not promise a scheduled recovery for an unscheduled %s state',
    (phase) => {
      const { container } = render(
        <PerpsMarketStatePanel currentPhase={phase} now={new Date('2026-07-20T12:00:00Z')} />
      )
      expect(container).toHaveTextContent(`Market is ${phase}.`)
      expect(container).not.toHaveTextContent('for another')
      expect(container).not.toHaveTextContent('Then')
    }
  )
})
