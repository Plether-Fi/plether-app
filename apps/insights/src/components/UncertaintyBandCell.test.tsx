import { render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import {
  computeAggregateBasketUncertaintyBps,
  computeComponentBasketImpactBps,
} from '../utils/uncertainty'
import { UncertaintyBandCell } from './UncertaintyBandCell'

describe('UncertaintyBandCell', () => {
  it('renders tight feed uncertainty with ± prefix, centered green pin, and weighted basket impact', () => {
    render(<UncertaintyBandCell confidenceBps={0.3} basketImpactBps={0.17} basketCapBps={25} />)

    expect(screen.getByText('±0.3 bps')).toBeInTheDocument()
    expect(screen.getByText('Basket: ±0.17 bps')).toBeInTheDocument()

    const meter = screen.getByRole('meter', {
      name: 'Feed uncertainty ±0.3 bps (±0.17 bps weighted impact toward ±25 bps basket cap; narrower is tighter)',
    })
    expect(meter).toHaveAttribute('aria-valuemin', '0')
    expect(meter).toHaveAttribute('aria-valuemax', '25')
    expect(meter).toHaveAttribute('aria-valuenow', '0.3')

    const fill = screen.getByTestId('uncertainty-band-fill')
    expect(fill).toHaveClass('bg-positive')
    expect(fill).toHaveStyle({ left: '50%', width: '6%' })
  })

  it('highlights a wide individual feed in yellow while showing its small weighted basket impact', () => {
    render(<UncertaintyBandCell confidenceBps={42} basketImpactBps={1.68} basketCapBps={50} />)

    expect(screen.getByText('±42.0 bps')).toHaveClass('text-brand-yellow')
    expect(screen.getByText('Basket: ±1.68 bps')).toHaveClass('text-content-tertiary')
    expect(screen.getByTestId('uncertainty-band-fill')).toHaveClass('bg-brand-yellow')
    expect(screen.getByTestId('uncertainty-band-fill')).toHaveStyle({ width: '84%' })
  })

  it('uses orange alert styling when the aggregate basket cap is exceeded', () => {
    render(
      <UncertaintyBandCell
        confidenceBps={30}
        basketImpactBps={17.1}
        basketCapBps={25}
        basketExceeded
      />,
    )

    expect(screen.getByText('±30.0 bps')).toHaveClass('text-brand-orange')
    expect(screen.getByText('Basket: ±17.1 bps')).toHaveClass('text-brand-orange')
    expect(screen.getByTestId('uncertainty-band-fill')).toHaveClass('bg-brand-orange')
    expect(screen.getByTestId('uncertainty-band-fill')).toHaveStyle({ width: '100%' })
  })

  it('formats tiny non-zero weighted basket impacts as <±0.01 bps', () => {
    render(<UncertaintyBandCell confidenceBps={0.1} basketImpactBps={0.003} basketCapBps={25} />)

    expect(screen.getByText('Basket: <±0.01 bps')).toBeInTheDocument()
  })

  it('handles missing confidence values gracefully', () => {
    render(<UncertaintyBandCell confidenceBps={null} basketImpactBps={null} basketCapBps={25} />)

    expect(screen.getByText('—')).toBeInTheDocument()
    expect(screen.queryByRole('meter')).not.toBeInTheDocument()
  })

  it('computes weighted component impacts and aggregate basket uncertainty', () => {
    expect(computeComponentBasketImpactBps(4, 5629)).toBeCloseTo(2.2516, 4)
    expect(computeComponentBasketImpactBps(42, 399)).toBeCloseTo(1.6758, 4)

    const aggregate = computeAggregateBasketUncertaintyBps([
      { confidenceBps: 4, effectiveShareBps: 5629, weightBps: 5760 },
      { confidenceBps: 2, effectiveShareBps: 1473, weightBps: 1360 },
      { confidenceBps: 3, effectiveShareBps: 1188, weightBps: 1190 },
      { confidenceBps: 3, effectiveShareBps: 942, weightBps: 910 },
      { confidenceBps: 42, effectiveShareBps: 399, weightBps: 420 },
      { confidenceBps: 4, effectiveShareBps: 370, weightBps: 360 },
    ])
    expect(aggregate).toBeCloseTo(5.009, 3)
  })
})
