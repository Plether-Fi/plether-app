import { render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { VpiImpact } from './VpiImpact'

describe('trader VPI and frozen-close spread', () => {
  it('distinguishes a sub-cent charge from zero and missing data', () => {
    const { rerender } = render(<VpiImpact vpiAssets="245" />)
    const charge = screen.getByText('Charge −<0.01 USDG')
    expect(charge).toHaveClass('text-negative')
    expect(charge).toHaveAttribute('title', '−0.000245 USDG')
    rerender(<VpiImpact vpiAssets="0" />)
    expect(screen.getByText('0.00 USDG')).toHaveClass('text-content-primary')
    rerender(<VpiImpact vpiAssets={null} />)
    expect(screen.getByText('—')).toBeInTheDocument()
    rerender(<VpiImpact vpiAssets="invalid" />)
    expect(screen.getByText('—')).toBeInTheDocument()
  })

  it.each(['0', null, '-50000'])('keeps a spread visible with VPI %s', (vpiAssets) => {
    render(<VpiImpact vpiAssets={vpiAssets} frozenCloseSpreadAssets="250000" />)
    expect(screen.getByText('Spread −0.25 USDG')).toHaveClass('text-negative')
    if (vpiAssets === '-50000') {
      expect(screen.getByText('Rebate +0.05 USDG')).toHaveClass('text-positive')
    }
  })
})
