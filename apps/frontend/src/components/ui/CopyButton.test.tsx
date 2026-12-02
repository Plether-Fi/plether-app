import { act, fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { CopyButton } from './CopyButton'

describe('CopyButton', () => {
  afterEach(() => {
    vi.useRealTimers()
    vi.restoreAllMocks()
  })

  it('copies the value to the clipboard and shows transient copied feedback', () => {
    vi.useFakeTimers()
    const writeText = vi.fn().mockResolvedValue(undefined)
    Object.defineProperty(navigator, 'clipboard', {
      configurable: true,
      value: { writeText },
    })

    render(<CopyButton value="0x1234" ariaLabel="Copy Trading Account address" />)

    const button = screen.getByRole('button', { name: 'Copy Trading Account address' })
    expect(button).toHaveAttribute('title', 'Copy Trading Account address')

    fireEvent.click(button)
    expect(writeText).toHaveBeenCalledWith('0x1234')
    expect(button).toHaveAttribute('title', 'Copied')
    expect(button).toHaveAttribute('aria-label', 'Copy Trading Account address (Copied)')

    act(() => {
      vi.advanceTimersByTime(1_800)
    })
    expect(button).toHaveAttribute('title', 'Copy Trading Account address')
    expect(button).toHaveAttribute('aria-label', 'Copy Trading Account address')
  })
})
