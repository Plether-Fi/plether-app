import { act, fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { Tooltip } from './Tooltip'
import { resetTooltipGroupState } from './tooltipGroup'

const DOCS_LINK = {
  href: 'https://docs.plether.com/example',
  title: '“Helpful” context',
}
const DOCS_LINK_TEXT = `Read: ${DOCS_LINK.title}`

function renderTooltip(props?: { title?: string }) {
  render(
    <Tooltip content="Helpful context" title={props?.title} docsLink={DOCS_LINK}>
      <button type="button">Details</button>
    </Tooltip>,
  )

  return screen.getByRole('button', { name: 'Details' })
}

describe('Tooltip', () => {
  afterEach(() => {
    resetTooltipGroupState()
    vi.useRealTimers()
    vi.restoreAllMocks()
  })

  it('renders an optional title, caret, and external Read docs footer with animated underline', () => {
    vi.useFakeTimers()
    const trigger = renderTooltip({ title: 'Margin ratio' })

    fireEvent.mouseEnter(trigger)
    // Hover-intent delay avoids flashing on brief cursor passes.
    act(() => {
      vi.advanceTimersByTime(250)
    })
    expect(screen.queryByRole('tooltip')).not.toBeInTheDocument()

    act(() => {
      vi.advanceTimersByTime(50)
    })

    const tooltip = screen.getByRole('tooltip')
    expect(tooltip).toHaveTextContent('Margin ratio')
    expect(tooltip.querySelector('[data-tooltip-caret]')).not.toBeNull()
    expect(trigger.parentElement).toHaveAttribute('data-tooltip-open', 'true')

    const link = screen.getByRole('link', { name: DOCS_LINK_TEXT })
    expect(link).toHaveAttribute('href', DOCS_LINK.href)
    expect(link).toHaveAttribute('target', '_blank')
    expect(link).toHaveAttribute('rel', 'noopener noreferrer')
    expect(link.querySelector('.button-underline-label')).not.toBeNull()
    expect(screen.queryByRole('link', { name: 'Learn more...' })).not.toBeInTheDocument()
    expect(screen.getByText(DOCS_LINK.title)).toHaveClass('italic')
  })

  it('stays open while the pointer moves from the trigger into the tooltip and fades out on leave', () => {
    vi.useFakeTimers()
    const trigger = renderTooltip()

    fireEvent.mouseEnter(trigger)
    act(() => {
      vi.advanceTimersByTime(300)
    })
    const tooltip = screen.getByRole('tooltip')

    fireEvent.mouseLeave(trigger.parentElement!)
    fireEvent.mouseEnter(tooltip)
    act(() => {
      vi.advanceTimersByTime(200)
    })

    expect(screen.getByRole('tooltip')).toBeInTheDocument()

    fireEvent.mouseLeave(tooltip)
    act(() => {
      vi.advanceTimersByTime(180)
    })

    // Immediately leaves the accessibility tree while running its 120ms fade-out.
    expect(screen.queryByRole('tooltip')).not.toBeInTheDocument()
    expect(trigger.parentElement).toHaveAttribute('data-tooltip-open', 'false')
    const exitingNode = document.body.querySelector('[data-tooltip-state="exiting"]')
    expect(exitingNode).not.toBeNull()
    expect(exitingNode).toHaveClass('popover-exit', 'pointer-events-none')

    act(() => {
      vi.advanceTimersByTime(120)
    })
    expect(document.body.querySelector('[data-tooltip-state="exiting"]')).toBeNull()
  })

  it('uses a shorter delay between neighboring tooltips when the hover group is warm', () => {
    vi.useFakeTimers()
    render(
      <div>
        <Tooltip content="First metric">
          <button type="button">Metric A</button>
        </Tooltip>
        <Tooltip content="Second metric">
          <button type="button">Metric B</button>
        </Tooltip>
      </div>,
    )

    const first = screen.getByRole('button', { name: 'Metric A' })
    const second = screen.getByRole('button', { name: 'Metric B' })

    // Cold hover waits 300ms.
    fireEvent.mouseEnter(first)
    expect(screen.queryByRole('tooltip')).not.toBeInTheDocument()
    act(() => {
      vi.advanceTimersByTime(300)
    })
    expect(screen.getByRole('tooltip')).toHaveTextContent('First metric')

    // Moving straight to a neighboring tooltip opens after the shorter 80ms warm delay.
    fireEvent.mouseLeave(first.parentElement!)
    fireEvent.mouseEnter(second)
    expect(screen.getByRole('tooltip')).toHaveTextContent('First metric')
    act(() => {
      vi.advanceTimersByTime(80)
    })
    expect(screen.getByRole('tooltip')).toHaveTextContent('Second metric')
  })

  it('keeps the tooltip open when focus moves to its portaled link and dismisses on Escape', () => {
    vi.useFakeTimers()
    const trigger = renderTooltip()

    fireEvent.focus(trigger)
    const docsLink = screen.getByRole('link', { name: DOCS_LINK_TEXT })

    fireEvent.blur(trigger, { relatedTarget: docsLink })
    fireEvent.focus(docsLink, { relatedTarget: trigger })
    act(() => {
      vi.advanceTimersByTime(200)
    })

    expect(screen.getByRole('tooltip')).toBeInTheDocument()

    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('tooltip')).not.toBeInTheDocument()
  })

  it('applies directional entrance animation classes, tracks caret offset, and reflects viewport flips', () => {
    const rectSpy = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.getAttribute('role') === 'tooltip') {
        return { left: 0, top: 0, width: 120, height: 48, right: 120, bottom: 48, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
      }
      // Trigger near the top edge (y=10) so a 'top' tooltip flips to 'bottom'.
      return { left: 200, top: 10, width: 24, height: 24, right: 224, bottom: 34, x: 200, y: 10, toJSON: () => ({}) } as DOMRect
    })

    try {
      const trigger = renderTooltip()
      fireEvent.focus(trigger)
      const tooltip = screen.getByRole('tooltip')
      expect(tooltip).toHaveClass('tooltip-surface', 'popover-enter', 'popover-enter-bottom', 'motion-reduce:animate-none')
      expect(tooltip).toHaveAttribute('data-tooltip-placement', 'bottom')
      const caret = tooltip.querySelector('[data-tooltip-caret="bottom"]') as HTMLElement
      expect(caret).not.toBeNull()
      expect(caret.style.left).toBe('60px')
    } finally {
      rectSpy.mockRestore()
    }
  })

  it('does not dismiss when a hide timer fires while the trigger is still hovered', () => {
    vi.useFakeTimers()
    const trigger = renderTooltip()

    fireEvent.mouseEnter(trigger)
    act(() => {
      vi.advanceTimersByTime(300)
    })
    const tooltip = screen.getByRole('tooltip')
    const triggerWrapper = trigger.parentElement!

    const origMatches = Element.prototype.matches
    vi.spyOn(Element.prototype, 'matches').mockImplementation(function (this: Element, selector: string) {
      if (selector === ':hover' && this === triggerWrapper) return true
      return origMatches.call(this, selector)
    })

    // Even if a stray mouseLeave fires on the tooltip, active :hover on the trigger keeps it open.
    fireEvent.mouseLeave(tooltip)
    act(() => {
      vi.advanceTimersByTime(250)
    })

    expect(screen.getByRole('tooltip')).toBeInTheDocument()
  })

  it('respects custom max-w-* classes and caps default width without an inline maxWidth override', () => {
    const { rerender } = render(
      <Tooltip content="Default width tooltip">
        <button type="button">Default</button>
      </Tooltip>,
    )

    fireEvent.focus(screen.getByRole('button', { name: 'Default' }))
    const defaultTooltip = screen.getByRole('tooltip')
    expect(defaultTooltip.style.maxWidth).toBe('')
    expect(defaultTooltip).toHaveClass('max-w-[min(20rem,calc(100vw-1rem))]')

    rerender(
      <Tooltip content="Compact vault tooltip" className="max-w-72 whitespace-normal">
        <button type="button">Default</button>
      </Tooltip>,
    )

    const compactTooltip = screen.getByRole('tooltip')
    expect(compactTooltip.style.maxWidth).toBe('')
    expect(compactTooltip).toHaveClass('max-w-72')
    expect(compactTooltip).not.toHaveClass('max-w-[min(20rem,calc(100vw-1rem))]')
  })
})
