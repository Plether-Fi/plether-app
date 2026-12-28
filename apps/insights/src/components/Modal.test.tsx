import { act, fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'
import { useState } from 'react'
import { Modal } from './Modal'

function StackedModalsHarness() {
  const [parentOpen, setParentOpen] = useState(true)
  const [childOpen, setChildOpen] = useState(true)

  return (
    <div>
      <button type="button">Background action</button>
      <Modal
        isOpen={parentOpen}
        onClose={() => { setParentOpen(false) }}
        title="Parent dialog"
      >
        <p>Parent body</p>
      </Modal>
      <Modal
        isOpen={childOpen}
        onClose={() => { setChildOpen(false) }}
        title="Child dialog"
      >
        <p>Child body</p>
      </Modal>
    </div>
  )
}

describe('Insights Modal', () => {
  it('restores focus immediately, keeps the last preview while exiting and handles a quick reopen', () => {
    vi.useFakeTimers()
    try {
      const onClose = vi.fn()
      const dialog = (preview?: string) => (
        <>
          <button type="button">Open preview</button>
          <Modal isOpen={!!preview} onClose={onClose} title="Preview">
            {preview && <p>{preview}</p>}
          </Modal>
        </>
      )
      const { rerender } = render(dialog())
      const trigger = screen.getByRole('button')
      trigger.focus()
      rerender(dialog('Card A'))
      expect(screen.getByRole('dialog')).toHaveFocus()
      rerender(dialog())
      expect(trigger).toHaveFocus()
      expect(document.body.style.overflow).toBe('')
      expect(screen.queryByRole('dialog')).toBeNull()
      expect(screen.getByText('Card A').closest('[inert]')).toHaveAttribute('aria-hidden', 'true')
      fireEvent.keyDown(document, { key: 'Escape' })
      expect(onClose).not.toHaveBeenCalled()

      act(() => { vi.advanceTimersByTime(75) })
      rerender(dialog('Card B'))
      act(() => { vi.advanceTimersByTime(150) })
      expect(screen.getByRole('dialog')).toHaveTextContent('Card B')
      expect(screen.getByRole('dialog')).toHaveFocus()
      rerender(dialog())
      act(() => { vi.advanceTimersByTime(150) })
      expect(screen.queryByText('Card B')).toBeNull()
    } finally {
      vi.useRealTimers()
    }
  })

  it('unmounts on close without an exit delay when the user requests less motion', () => {
    const media = window.matchMedia('(prefers-reduced-motion: reduce)')
    vi.spyOn(media, 'matches', 'get').mockReturnValue(true)
    vi.spyOn(window, 'matchMedia').mockReturnValue(media)
    try {
      const dialog = (open: boolean) => <Modal isOpen={open} onClose={vi.fn()}>Preview body</Modal>
      const { rerender } = render(dialog(true))
      expect(screen.getByRole('dialog')).toBeInTheDocument()
      rerender(dialog(false))
      expect(screen.queryByText('Preview body')).toBeNull()
    } finally {
      vi.restoreAllMocks()
    }
  })

  it('renders accessible dialog chrome without a header close icon and dismisses via Escape and backdrop', () => {
    const onClose = vi.fn()
    const { rerender } = render(
      <Modal isOpen onClose={onClose} title="Shareable social card">
        <p>Preview body</p>
      </Modal>,
    )

    const dialog = screen.getByRole('dialog', { name: 'Shareable social card' })
    expect(dialog).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: /close/i })).not.toBeInTheDocument()
    expect(document.body.style.overflow).toBe('hidden')

    const backdrop = document.body.querySelector('[data-modal-backdrop="true"]')
    expect(backdrop).not.toBeNull()
    fireEvent.click(backdrop!)
    expect(onClose).toHaveBeenCalledTimes(1)

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(onClose).toHaveBeenCalledTimes(2)

    rerender(
      <Modal isOpen={false} onClose={onClose} title="Shareable social card">
        <p>Preview body</p>
      </Modal>,
    )
    expect(document.body.style.overflow).toBe('')
  })

  it('closes only the topmost stacked modal on Escape and preserves body scroll lock until all close', () => {
    render(<StackedModalsHarness />)

    expect(screen.getByRole('dialog', { name: 'Child dialog' })).toBeInTheDocument()
    expect(document.body.style.overflow).toBe('hidden')

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('dialog', { name: 'Child dialog' })).not.toBeInTheDocument()
    expect(screen.getByRole('dialog', { name: 'Parent dialog' })).toBeInTheDocument()
    expect(document.body.style.overflow).toBe('hidden')

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('dialog', { name: 'Parent dialog' })).not.toBeInTheDocument()
    expect(document.body.style.overflow).toBe('')
  })
})
