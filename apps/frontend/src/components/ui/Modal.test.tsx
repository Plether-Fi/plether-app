import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { Button } from './Button'
import { Modal } from './Modal'
import { ModalActions } from './ModalActions'

const analyticsMock = vi.hoisted(() => ({
  trackPerpsModalOpened: vi.fn(),
  trackPerpsModalClosed: vi.fn(),
}))

vi.mock('../../analytics/perps', () => ({
  trackPerpsModalOpened: analyticsMock.trackPerpsModalOpened,
  trackPerpsModalClosed: analyticsMock.trackPerpsModalClosed,
}))

describe('Modal', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    vi.restoreAllMocks()
    document.body.style.overflow = ''
  })

  it('captures open and close dwell time from Escape dismissal', async () => {
    const onClose = vi.fn()

    const { rerender } = render(
      <Modal isOpen onClose={onClose} title="Tracked" analyticsId="tracked_modal">
        Body
      </Modal>
    )

    expect(analyticsMock.trackPerpsModalOpened).toHaveBeenCalledWith('tracked_modal', {
      surface: 'perps',
    })
    expect(screen.queryByRole('button', { name: 'Close dialog' })).not.toBeInTheDocument()

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(onClose).toHaveBeenCalledWith('escape')

    rerender(
      <Modal isOpen={false} onClose={onClose} title="Tracked" analyticsId="tracked_modal">
        Body
      </Modal>
    )

    await waitFor(() => {
      expect(analyticsMock.trackPerpsModalClosed).toHaveBeenCalledWith('tracked_modal', {
        surface: 'perps',
        close_reason: 'escape',
        duration_ms: expect.any(Number),
      })
    })
    expect(analyticsMock.trackPerpsModalClosed.mock.calls[0][1].duration_ms).toBeGreaterThanOrEqual(0)
  })

  it('captures Escape, backdrop, and unmount close paths', () => {
    const onClose = vi.fn()
    const { rerender, unmount } = render(
      <Modal isOpen onClose={onClose} title="Tracked" analyticsId="tracked_modal">
        Body
      </Modal>
    )

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(onClose).toHaveBeenLastCalledWith('escape')

    const backdrop = document.body.querySelector('[data-modal-backdrop="true"]')
    expect(backdrop).not.toBeNull()
    fireEvent.click(backdrop!)
    expect(onClose).toHaveBeenLastCalledWith('backdrop')

    rerender(
      <Modal isOpen={false} onClose={onClose} title="Tracked" analyticsId="tracked_modal">
        Body
      </Modal>
    )
    rerender(
      <Modal isOpen onClose={onClose} title="Tracked" analyticsId="tracked_modal">
        Body
      </Modal>
    )
    unmount()

    expect(analyticsMock.trackPerpsModalClosed).toHaveBeenLastCalledWith('tracked_modal', expect.objectContaining({
      close_reason: 'state_change',
    }))
  })

  it('names the dialog, traps focus, defaults inertBackground to true, and restores the trigger', async () => {
    const onClose = vi.fn()
    const { container, rerender } = render(
      <>
        <button type="button">Open preview</button>
        <Modal isOpen={false} onClose={onClose} title="Accessible preview">
          <button type="button">Secondary action</button>
          <button type="button">Confirm action</button>
        </Modal>
      </>
    )

    const trigger = screen.getByRole('button', { name: 'Open preview' })
    trigger.focus()

    rerender(
      <>
        <button type="button">Open preview</button>
        <Modal isOpen onClose={onClose} title="Accessible preview">
          <button type="button">Secondary action</button>
          <button type="button">Confirm action</button>
        </Modal>
      </>
    )

    const dialog = screen.getByRole('dialog', { name: 'Accessible preview' })
    const secondaryButton = screen.getByRole('button', { name: 'Secondary action' })
    const confirmButton = screen.getByRole('button', { name: 'Confirm action' })
    expect(dialog).toBeInTheDocument()
    expect(container).toHaveAttribute('inert')
    expect(container).toHaveAttribute('aria-hidden', 'true')
    await waitFor(() => {
      expect(dialog).toHaveFocus()
    })

    fireEvent.keyDown(document, { key: 'Tab', shiftKey: true })
    expect(confirmButton).toHaveFocus()

    dialog.focus()
    fireEvent.keyDown(document, { key: 'Tab' })
    expect(secondaryButton).toHaveFocus()

    rerender(
      <>
        <button type="button">Open preview</button>
        <Modal isOpen={false} onClose={onClose} title="Accessible preview">
          <button type="button">Confirm action</button>
        </Modal>
      </>
    )

    await waitFor(() => {
      expect(container).not.toHaveAttribute('inert')
      expect(screen.getByRole('button', { name: 'Open preview' })).toHaveFocus()
    })
  })

  it('preserves autoFocus on form inputs inside the dialog by default', async () => {
    render(
      <Modal isOpen onClose={vi.fn()} title="Deposit margin">
        <input aria-label="Amount" autoFocus />
      </Modal>
    )

    await waitFor(() => {
      expect(screen.getByRole('textbox', { name: 'Amount' })).toHaveFocus()
    })
  })

  it('supports explicit initialFocus="first-focusable"', async () => {
    render(
      <Modal isOpen onClose={vi.fn()} title="Focus first" initialFocus="first-focusable">
        <button type="button">Confirm action</button>
      </Modal>
    )

    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm action' })).toHaveFocus()
    })
  })

  it('atomically locks close controls when dismissible={false} or busy={true}', () => {
    const onClose = vi.fn()
    const { rerender } = render(
      <Modal isOpen onClose={onClose} title="Mandatory gate" dismissible={false}>
        Must accept
      </Modal>
    )

    expect(screen.queryByRole('button', { name: 'Close dialog' })).not.toBeInTheDocument()
    fireEvent.keyDown(document, { key: 'Escape' })
    fireEvent.click(document.body.querySelector('[data-modal-backdrop="true"]')!)
    expect(onClose).not.toHaveBeenCalled()

    rerender(
      <Modal isOpen onClose={onClose} title="Submitting" busy>
        Please wait
      </Modal>
    )

    const dialog = screen.getByRole('dialog', { name: 'Submitting' })
    expect(dialog).toHaveAttribute('aria-busy', 'true')
    fireEvent.keyDown(document, { key: 'Escape' })
    fireEvent.click(document.body.querySelector('[data-modal-backdrop="true"]')!)
    expect(onClose).not.toHaveBeenCalled()
  })

  it('coordinates stacked modals so Escape closes only the top layer and body scroll stays locked until all close', () => {
    const closeParent = vi.fn()
    const closeChild = vi.fn()

    const { rerender } = render(
      <>
        <Modal isOpen onClose={closeParent} title="Parent modal">
          Parent body
        </Modal>
        <Modal isOpen onClose={closeChild} title="Child modal">
          Child body
        </Modal>
      </>
    )

    expect(document.body.style.overflow).toBe('hidden')

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(closeChild).toHaveBeenCalledWith('escape')
    expect(closeParent).not.toHaveBeenCalled()

    rerender(
      <>
        <Modal isOpen onClose={closeParent} title="Parent modal">
          Parent body
        </Modal>
        <Modal isOpen={false} onClose={closeChild} title="Child modal">
          Child body
        </Modal>
      </>
    )

    // Scroll must remain locked while the parent modal is still open.
    expect(document.body.style.overflow).toBe('hidden')

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(closeParent).toHaveBeenCalledWith('escape')

    rerender(
      <>
        <Modal isOpen={false} onClose={closeParent} title="Parent modal">
          Parent body
        </Modal>
        <Modal isOpen={false} onClose={closeChild} title="Child modal">
          Child body
        </Modal>
      </>
    )

    expect(document.body.style.overflow).toBe('')
  })

  it('renders ModalActions with secondary on the left and primary on the right', () => {
    render(
      <Modal
        isOpen
        onClose={vi.fn()}
        title="Confirm action"
        footer={
          <ModalActions
            secondary={<Button variant="secondary">Cancel</Button>}
            primary={<Button variant="accent">Confirm</Button>}
          />
        }
      >
        Body
      </Modal>
    )

    const dialog = screen.getByRole('dialog', { name: 'Confirm action' })
    const buttons = within(dialog).getAllByRole('button')
    expect(buttons.map((button) => button.textContent)).toEqual(['Cancel', 'Confirm'])
  })

  it('animates modal height transitions when content height or footer changes and supports footerClassName', () => {
    vi.useFakeTimers()
    try {
      let currentBodyHeight = 320
      let currentFooterHeight = 76
      let currentModalHeight = 460

      const rectSpy = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
        if (this.getAttribute('role') === 'dialog') {
          return { height: currentModalHeight, width: 448, top: 0, left: 0, right: 448, bottom: currentModalHeight, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
        }
        if (this.tagName === 'HEADER') {
          return { height: 60, width: 448, top: 0, left: 0, right: 448, bottom: 60, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
        }
        if (this.className.includes('panel-padding') && !this.className.includes('border-t')) {
          return { height: currentBodyHeight, width: 448, top: 0, left: 0, right: 448, bottom: currentBodyHeight, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
        }
        if (this.className.includes('border-t') && this.className.includes('shrink-0')) {
          return { height: currentFooterHeight, width: 448, top: 0, left: 0, right: 448, bottom: currentFooterHeight, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
        }
        return { height: 0, width: 0, top: 0, left: 0, right: 0, bottom: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
      })

      const { rerender } = render(
        <Modal
          isOpen
          onClose={vi.fn()}
          title="Deposit margin"
          footerClassName="modal-footer-transition-visible"
          scrollResetKey="direct"
          footer={<div>Footer actions</div>}
        >
          Direct tab
        </Modal>,
      )

      const dialog = screen.getByRole('dialog', { name: 'Deposit margin' })
      expect(dialog).toHaveClass('modal-panel-resizable')
      expect(dialog.style.height).toBe('')
      expect(screen.getByText('Footer actions').parentElement).toHaveClass('modal-footer-transition-visible')

      // Switch to a shorter tab without footer: modal transitions height smoothly to the new measured height.
      currentBodyHeight = 220
      currentFooterHeight = 0
      currentModalHeight = 280

      rerender(
        <Modal
          isOpen
          onClose={vi.fn()}
          title="Deposit margin"
          scrollResetKey="bridge"
        >
          Bridge tab
        </Modal>,
      )

      expect(dialog.style.height).toBe('280px')

      // After transition finishes, inline height releases back to auto.
      vi.advanceTimersByTime(360)
      expect(dialog.style.height).toBe('')

      rectSpy.mockRestore()
    } finally {
      vi.useRealTimers()
    }
  })

  it('fades out with frozen content on close and unmounts after the exit duration', () => {
    vi.useFakeTimers()
    try {
      const { rerender } = render(
        <Modal isOpen onClose={vi.fn()} title="Deposit margin" size="lg">
          <p>Active deposit form</p>
        </Modal>,
      )

      const dialog = screen.getByRole('dialog', { name: 'Deposit margin' })
      expect(dialog).toHaveClass('modal-panel-enter')
      expect(document.body.querySelector('.modal-backdrop-enter')).not.toBeNull()

      // Close while parent simultaneously clears its open-state title and body.
      rerender(
        <Modal isOpen={false} onClose={vi.fn()} title="Withdraw margin" size="sm">
          <p>Cleared body</p>
        </Modal>,
      )

      // Immediately hidden from assistive tech / role queries, pointer-events disabled.
      expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
      expect(document.body.querySelector('[data-modal-backdrop="true"]')).toBeNull()

      const exitingBackdrop = document.body.querySelector('.modal-backdrop-exit')
      const exitingPanel = document.body.querySelector('.modal-panel-exit')
      expect(exitingBackdrop).not.toBeNull()
      expect(exitingPanel).not.toBeNull()
      expect(exitingPanel).toHaveClass('max-w-lg')
      expect(exitingPanel?.parentElement).toHaveAttribute('aria-hidden', 'true')
      expect(exitingPanel?.parentElement).toHaveClass('pointer-events-none')

      // Last-open title and body stay frozen during the fade-out instead of flashing cleared props.
      expect(exitingPanel).toHaveTextContent('Deposit margin')
      expect(exitingPanel).toHaveTextContent('Active deposit form')
      expect(exitingPanel).not.toHaveTextContent('Withdraw margin')

      act(() => {
        vi.advanceTimersByTime(150)
      })

      expect(document.body.querySelector('.modal-panel-exit')).toBeNull()
      expect(document.body.querySelector('.modal-backdrop-exit')).toBeNull()
    } finally {
      vi.useRealTimers()
    }
  })

  it('unmounts immediately on close when prefers-reduced-motion is enabled', () => {
    const matchMediaSpy = vi.spyOn(window, 'matchMedia').mockImplementation(
      (query: string) =>
        ({
          matches: query === '(prefers-reduced-motion: reduce)',
          media: query,
          onchange: null,
          addListener: vi.fn(),
          removeListener: vi.fn(),
          addEventListener: vi.fn(),
          removeEventListener: vi.fn(),
          dispatchEvent: vi.fn(),
        }) as MediaQueryList,
    )

    try {
      const { rerender } = render(
        <Modal isOpen onClose={vi.fn()} title="Reduced motion">
          Body
        </Modal>,
      )

      expect(screen.getByRole('dialog', { name: 'Reduced motion' })).toBeInTheDocument()

      rerender(
        <Modal isOpen={false} onClose={vi.fn()} title="Reduced motion">
          Body
        </Modal>,
      )

      expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
      expect(document.body.querySelector('.modal-panel-exit')).toBeNull()
      expect(document.body.querySelector('.modal-backdrop-exit')).toBeNull()
    } finally {
      matchMediaSpy.mockRestore()
    }
  })
})
