import { act, fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { TransactionHashLink } from './TransactionHashLink'

const SAMPLE_HASH = '0x92f7f20a3a8eb3b1234567890abcdef1234567890abcdef1234567890abcedf4'

describe('TransactionHashLink', () => {
  afterEach(() => {
    vi.useRealTimers()
    vi.restoreAllMocks()
  })

  it('renders a shortened monospace link to Plether Insights with a copy icon', () => {
    render(<TransactionHashLink hash={SAMPLE_HASH} />)

    const link = screen.getByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(link).toHaveAttribute('href', `https://insights.plether.com/tx/${SAMPLE_HASH}`)
    expect(link).toHaveAttribute('target', '_blank')
    expect(link).toHaveAttribute('rel', 'noopener')
    expect(link).toHaveAttribute('title', `Open ${SAMPLE_HASH} on Plether Insights`)
    expect(link).toHaveTextContent('0x92f7…edf4')
    expect(link).toHaveClass('font-mono', 'group')
    expect(link).not.toHaveClass('underline')
    expect(link.querySelector('.button-underline-label')).toHaveTextContent('0x92f7…edf4')

    const copyButton = screen.getByRole('button', { name: 'Copy tx hash' })
    expect(copyButton).toHaveTextContent('content_copy')
    expect(copyButton).toHaveClass('border')
    expect(copyButton).toHaveAttribute('data-copied', 'false')
    expect(screen.queryByText('Insights')).not.toBeInTheDocument()
  })

  it('copies the full hash and shows transient checkmark feedback', () => {
    vi.useFakeTimers()
    const writeText = vi.fn().mockResolvedValue(undefined)
    Object.defineProperty(navigator, 'clipboard', {
      value: { writeText },
      configurable: true,
    })

    render(<TransactionHashLink hash={SAMPLE_HASH} />)

    fireEvent.click(screen.getByRole('button', { name: 'Copy tx hash' }))
    expect(writeText).toHaveBeenCalledWith(SAMPLE_HASH)

    const copiedButton = screen.getByRole('button', { name: 'Copy tx hash (Copied)' })
    expect(copiedButton).toHaveTextContent('check')

    act(() => {
      vi.advanceTimersByTime(1_800)
    })

    expect(screen.getByRole('button', { name: 'Copy tx hash' })).toHaveTextContent('content_copy')
  })

  it('keeps short hashes intact and supports custom href and aria labels', () => {
    render(
      <TransactionHashLink
        hash="0xabc"
        href="https://insights.plether.com/tx/0xabc"
        ariaLabel="Open custom transaction"
        copyAriaLabel="Copy custom hash"
      />
    )

    const link = screen.getByRole('link', { name: 'Open custom transaction' })
    expect(link).toHaveTextContent('0xabc')
    expect(link).toHaveAttribute('rel', 'noopener')
    expect(screen.getByRole('button', { name: 'Copy custom hash' })).toBeInTheDocument()
  })

  it('retains noreferrer for third-party explorer links', () => {
    render(
      <TransactionHashLink
        hash={SAMPLE_HASH}
        href={`https://arbiscan.io/tx/${SAMPLE_HASH}`}
        ariaLabel="Open on Arbiscan"
      />
    )

    expect(screen.getByRole('link', { name: 'Open on Arbiscan' })).toHaveAttribute('rel', 'noopener noreferrer')
  })
})
