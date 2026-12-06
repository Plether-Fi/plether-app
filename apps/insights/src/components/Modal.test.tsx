import { fireEvent, render, screen } from '@testing-library/react'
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
