import { render } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { ChartTimeAxis } from './ChartTimeAxis'

const start = Date.parse('2026-09-24T13:00:00Z') / 1000
const day = 86_400

function axis(plotWidth: number, duration: number) {
  return (
    <svg>
      <ChartTimeAxis start={start} end={start + duration} left={12} right={12 + plotWidth} top={18} bottom={230} />
    </svg>
  )
}

describe('ChartTimeAxis', () => {
  it('keeps the endpoints and stacks UTC times below the dates as a 7D plot narrows', () => {
    const { container, rerender } = render(axis(800, 7 * day))
    const ticks = () => Array.from(container.querySelectorAll('text[aria-label]'))
    expect(ticks()).toHaveLength(5)
    expect(ticks()[0]).toHaveTextContent('Sep 24, 13:00')
    expect(container.querySelector('tspan')).toBeNull()

    for (const width of [228, 158]) {
      rerender(axis(width, 7 * day))
      expect(ticks().map(t => t.getAttribute('aria-label'))).toEqual([
        'Sep 24, 13:00 UTC', 'Sep 28, 01:00 UTC', 'Oct 1, 13:00 UTC',
      ])
      expect(ticks().map(t => t.getAttribute('text-anchor'))).toEqual(['start', 'middle', 'end'])
      expect(ticks().map(t => t.querySelector('tspan')?.textContent)).toEqual(['13:00', '01:00', '13:00'])
      const positions = ['12', String(12 + width / 2), String(12 + width)]
      expect(ticks().map(t => t.getAttribute('x'))).toEqual(positions)
      expect(Array.from(container.querySelectorAll('line'), line => line.getAttribute('x1'))).toEqual(positions)
    }
  })

  it.each([30, 90])('keeps %i-day plots date-only on phones', days => {
    const { container } = render(axis(158, days * day))
    expect(container.querySelectorAll('text')).toHaveLength(3)
    expect(container.querySelector('tspan')).toBeNull()
    expect(container).not.toHaveTextContent('UTC')
  })

  it('centres one timestamp over a single snapshot', () => {
    const { container } = render(axis(158, 0))
    expect(container.querySelectorAll('line')).toHaveLength(1)
    const tick = container.querySelector('text[aria-label]')
    expect(tick).toHaveAttribute('x', '91')
    expect(tick).toHaveAttribute('text-anchor', 'middle')
  })

  it('distinguishes trades a second apart without inventing duplicate ticks', () => {
    const { container } = render(axis(800, 1))
    expect(Array.from(container.querySelectorAll('text[aria-label]'), t => t.textContent)).toEqual([
      'Sep 24, 13:00:00', 'Sep 24, 13:00:01',
    ])
  })
})
