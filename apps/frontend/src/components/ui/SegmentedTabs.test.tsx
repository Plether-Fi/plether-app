import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'
import { SegmentedTabs } from './SegmentedTabs'

const THREE_TABS = [
  { id: 'direct', label: 'Arbitrum USDG' },
  { id: 'bridge', label: 'Bridge / Swap' },
  { id: 'transfer', label: 'Transfer / CEX' },
] as const

describe('SegmentedTabs', () => {
  it('positions the sliding indicator across 3 tabs and updates selection on click', () => {
    const onChange = vi.fn()
    const { container, rerender } = render(
      <SegmentedTabs
        ariaLabel="Deposit funding method"
        tabs={THREE_TABS}
        value="direct"
        onChange={onChange}
      />,
    )

    const tablist = screen.getByRole('tablist', { name: 'Deposit funding method' })
    expect(tablist).toBeInTheDocument()

    const indicator = container.querySelector('[data-segmented-tab-indicator]') as HTMLElement | null
    expect(indicator).not.toBeNull()
    expect(indicator).toHaveAttribute('aria-hidden', 'true')
    expect(indicator).toHaveAttribute('data-segmented-tab-indicator', 'direct')
    expect(indicator?.style.width).toBe(`${String(100 / 3)}%`)
    expect(indicator?.style.transform).toBe('translate3d(0%, 0, 0)')

    expect(screen.getByRole('tab', { name: 'Arbitrum USDG', selected: true })).toBeInTheDocument()
    expect(screen.getByRole('tab', { name: 'Bridge / Swap', selected: false })).toBeInTheDocument()
    expect(screen.getByRole('tab', { name: 'Transfer / CEX', selected: false })).toBeInTheDocument()
    expect(screen.getAllByText('Transfer / CEX')).toHaveLength(1)

    fireEvent.click(screen.getByRole('tab', { name: 'Transfer / CEX' }))
    expect(onChange).toHaveBeenCalledWith('transfer')

    rerender(
      <SegmentedTabs
        ariaLabel="Deposit funding method"
        tabs={THREE_TABS}
        value="transfer"
        onChange={onChange}
      />,
    )

    expect(indicator).toHaveAttribute('data-segmented-tab-indicator', 'transfer')
    expect(indicator?.style.transform).toBe('translate3d(200%, 0, 0)')
    expect(screen.getByRole('tab', { name: 'Transfer / CEX', selected: true })).toBeInTheDocument()
  })

  it('supports 2-tab layouts and disabled state', () => {
    const onChange = vi.fn()
    const { container } = render(
      <SegmentedTabs
        ariaLabel="Deposit funding method"
        tabs={THREE_TABS.slice(0, 2)}
        value="bridge"
        disabled
        onChange={onChange}
      />,
    )

    const indicator = container.querySelector('[data-segmented-tab-indicator]') as HTMLElement | null
    expect(indicator?.style.width).toBe('50%')
    expect(indicator?.style.transform).toBe('translate3d(100%, 0, 0)')
    expect(indicator).toHaveClass('opacity-50')

    const directTab = screen.getByRole('tab', { name: 'Arbitrum USDG' })
    expect(directTab).toBeDisabled()
    fireEvent.click(directTab)
    expect(onChange).not.toHaveBeenCalled()
  })
})
