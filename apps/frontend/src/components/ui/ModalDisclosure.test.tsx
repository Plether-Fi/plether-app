import { act, fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { Disclosure } from './Disclosure'
import { ModalDisclosure } from './ModalDisclosure'

function mockDisclosureRects(options: { summaryHeight: number; contentHeight: number }) {
  return vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
    if (this.tagName === 'SUMMARY') {
      return {
        left: 0,
        top: 0,
        width: 360,
        height: options.summaryHeight,
        right: 360,
        bottom: options.summaryHeight,
        x: 0,
        y: 0,
        toJSON: () => ({}),
      } as DOMRect
    }
    if (this.classList.contains('modal-disclosure-content')) {
      return {
        left: 0,
        top: options.summaryHeight,
        width: 360,
        height: options.contentHeight,
        right: 360,
        bottom: options.summaryHeight + options.contentHeight,
        x: 0,
        y: options.summaryHeight,
        toJSON: () => ({}),
      } as DOMRect
    }
    if (this.tagName === 'DETAILS') {
      const parsed = parseFloat(this.style.height)
      const height = Number.isFinite(parsed) && parsed > 0
        ? parsed
        : this.hasAttribute('open')
          ? options.summaryHeight + options.contentHeight
          : options.summaryHeight
      return {
        left: 0,
        top: 0,
        width: 360,
        height,
        right: 360,
        bottom: height,
        x: 0,
        y: 0,
        toJSON: () => ({}),
      } as DOMRect
    }
    return { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
  })
}

describe('ModalDisclosure', () => {
  afterEach(() => {
    vi.restoreAllMocks()
    vi.useRealTimers()
  })

  it('animates height and content smoothly on open and close, releasing inline styles on transitionend', () => {
    vi.useFakeTimers()
    mockDisclosureRects({ summaryHeight: 44, contentHeight: 96 })
    const onToggle = vi.fn()

    render(
      <ModalDisclosure summary="Execution details" onToggle={onToggle}>
        <p>Deposit details</p>
      </ModalDisclosure>,
    )

    const summary = screen.getByText('Execution details')
    const details = summary.closest('details')!
    const content = details.querySelector('.modal-disclosure-content') as HTMLElement

    expect(details).not.toHaveAttribute('open')

    // Open
    fireEvent.click(summary)
    expect(details).toHaveAttribute('open')
    expect(details.style.height).toBe('140px')
    expect(details.style.overflow).toBe('hidden')
    expect(content.style.opacity).toBe('1')
    expect(onToggle).toHaveBeenCalledTimes(1)
    expect(onToggle).toHaveBeenLastCalledWith(true)

    const openEnd = new Event('transitionend') as TransitionEvent
    Object.defineProperty(openEnd, 'propertyName', { value: 'height' })
    details.dispatchEvent(openEnd)

    expect(details.style.height).toBe('')
    expect(details.style.overflow).toBe('')
    expect(content.style.opacity).toBe('')

    // Close
    fireEvent.click(summary)
    expect(details).toHaveAttribute('open')
    expect(details).toHaveAttribute('data-closing', 'true')
    expect(details.style.height).toBe('44px')
    expect(details.style.overflow).toBe('hidden')
    expect(content.style.opacity).toBe('0')

    act(() => {
      vi.advanceTimersByTime(280)
    })

    expect(details).not.toHaveAttribute('open')
    expect(details).not.toHaveAttribute('data-closing')
    expect(details.style.height).toBe('')
    expect(details.style.overflow).toBe('')
    expect(onToggle).toHaveBeenCalledTimes(2)
    expect(onToggle).toHaveBeenLastCalledWith(false)
  })

  it('reverses smoothly back to open if clicked mid-collapse', () => {
    vi.useFakeTimers()
    mockDisclosureRects({ summaryHeight: 44, contentHeight: 100 })

    render(
      <ModalDisclosure summary="Account details" defaultOpen>
        <p>Address info</p>
      </ModalDisclosure>,
    )

    const summary = screen.getByText('Account details')
    const details = summary.closest('details')!

    expect(details).toHaveAttribute('open')
    fireEvent.click(summary)
    expect(details).toHaveAttribute('data-closing', 'true')
    expect(details.style.height).toBe('44px')

    // Re-open before close finishes
    fireEvent.click(summary)
    expect(details).toHaveAttribute('open')
    expect(details).not.toHaveAttribute('data-closing')
    expect(details.style.height).toBe('144px')

    act(() => {
      vi.advanceTimersByTime(280)
    })
    expect(details).toHaveAttribute('open')
    expect(details.style.height).toBe('')
  })

  it('skips height animation when prefers-reduced-motion is enabled', () => {
    mockDisclosureRects({ summaryHeight: 44, contentHeight: 96 })
    vi.spyOn(window, 'matchMedia').mockReturnValue({
      matches: true,
      media: '(prefers-reduced-motion: reduce)',
      onchange: null,
      addListener: vi.fn(),
      removeListener: vi.fn(),
      addEventListener: vi.fn(),
      removeEventListener: vi.fn(),
      dispatchEvent: vi.fn(),
    })

    render(
      <ModalDisclosure summary="Execution details">
        <p>Deposit details</p>
      </ModalDisclosure>,
    )

    const summary = screen.getByText('Execution details')
    const details = summary.closest('details')!

    fireEvent.click(summary)
    expect(details).toHaveAttribute('open')
    expect(details.style.height).toBe('')

    fireEvent.click(summary)
    expect(details).not.toHaveAttribute('open')
    expect(details.style.height).toBe('')
  })

  it('includes details vertical padding and content top margin in height math and keeps user close state across rerenders', () => {
    vi.useFakeTimers()
    mockDisclosureRects({ summaryHeight: 20, contentHeight: 60 })
    const origGetComputedStyle = window.getComputedStyle.bind(window)
    vi.spyOn(window, 'getComputedStyle').mockImplementation((element: Element) => {
      const base = origGetComputedStyle(element)
      if (element.tagName === 'DETAILS') {
        return {
          ...base,
          borderTopWidth: '1px',
          borderBottomWidth: '0px',
          paddingTop: '10px',
          paddingBottom: '0px',
        } as CSSStyleDeclaration
      }
      if (element.classList.contains('modal-disclosure-content')) {
        return {
          ...base,
          marginTop: '12px',
          marginBottom: '0px',
          opacity: (element as HTMLElement).style.opacity || '1',
        } as CSSStyleDeclaration
      }
      return base
    })

    const { rerender } = render(
      <Disclosure
        defaultOpen
        summary="Technical details"
        className="border-t pt-2.5"
        contentClassName="mt-3"
      >
        <p>UserOp hash</p>
      </Disclosure>,
    )

    const summary = screen.getByText('Technical details')
    const details = summary.closest('details')!
    expect(details).toHaveAttribute('open')

    // Close smoothly to border(1) + paddingTop(10) + summary(20) = 31px.
    fireEvent.click(summary)
    expect(details).toHaveAttribute('data-closing', 'true')
    expect(details.style.height).toBe('31px')

    act(() => {
      vi.advanceTimersByTime(280)
    })
    expect(details).not.toHaveAttribute('open')

    // Parent rerender with defaultOpen still true must NOT reopen the disclosure.
    rerender(
      <Disclosure
        defaultOpen
        summary="Technical details"
        className="border-t pt-2.5"
        contentClassName="mt-3"
      >
        <p>UserOp hash updated</p>
      </Disclosure>,
    )
    expect(details).not.toHaveAttribute('open')

    // Re-open smoothly to 31 + marginTop(12) + content(60) = 103px.
    fireEvent.click(summary)
    expect(details).toHaveAttribute('open')
    expect(details.style.height).toBe('103px')
  })
})
