import { act, fireEvent, render, screen, waitFor } from '@testing-library/react'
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
    expect(button).toHaveAttribute('data-copied', 'false')
    expect(button.querySelector('.copy-button-icon-return')).toBeNull()
    expect(button.querySelector('.copy-button-ring')).toBeNull()

    fireEvent.click(button)
    expect(writeText).toHaveBeenCalledWith('0x1234')
    expect(button).toHaveAttribute('title', 'Copied')
    expect(button).toHaveAttribute('aria-label', 'Copy Trading Account address (Copied)')
    expect(button).toHaveAttribute('data-copied', 'true')
    expect(button.querySelector('.copy-button-check-enter')).toHaveTextContent('check')
    expect(button.querySelector('.copy-button-ring')).not.toBeNull()

    act(() => {
      vi.advanceTimersByTime(1_800)
    })
    expect(button).toHaveAttribute('title', 'Copy Trading Account address')
    expect(button).toHaveAttribute('aria-label', 'Copy Trading Account address')
    expect(button).toHaveAttribute('data-copied', 'false')
    expect(button.querySelector('.copy-button-ring')).toBeNull()
    expect(button.querySelector('.copy-button-icon-return')).toHaveTextContent('content_copy')
  })

  it('delegates to onCopy and only shows copied feedback when it returns true', async () => {
    const onCopy = vi.fn<() => Promise<boolean>>().mockResolvedValueOnce(false).mockResolvedValueOnce(true)
    render(<CopyButton value="0x1234" ariaLabel="Copy funding address" onCopy={onCopy} />)

    const button = screen.getByRole('button', { name: 'Copy funding address' })
    fireEvent.click(button)
    await waitFor(() => expect(onCopy).toHaveBeenCalledTimes(1))
    expect(button).toHaveAttribute('title', 'Copy funding address')

    fireEvent.click(button)
    await waitFor(() => expect(button).toHaveAttribute('title', 'Copied'))
    expect(onCopy).toHaveBeenCalledTimes(2)
  })
})
