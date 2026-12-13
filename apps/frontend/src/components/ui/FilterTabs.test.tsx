import { act, fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { FilterTabs } from './FilterTabs'

const OPTIONS = [
  { id: 'all', label: 'All' },
  { id: 'confirmed', label: 'Confirmed' },
  { id: 'failed', label: 'Failed' },
  { id: 'other', label: 'Other' },
] as const

type OptionId = (typeof OPTIONS)[number]['id']

describe('FilterTabs', () => {
  afterEach(() => {
    vi.unstubAllGlobals()
    vi.restoreAllMocks()
  })

  it('animates the sliding indicator across variable-width options without re-observing or flushing on clicks', () => {
    let flushCount = 0
    const resizeCallbacks: ResizeObserverCallback[] = []
    let observeCount = 0

    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.hasAttribute('data-filter-tab-indicator')) {
        flushCount += 1
      }
      if (this.getAttribute('aria-label') === 'Filter recent activity') {
        return { left: 10, top: 20, width: 240, height: 24, right: 250, bottom: 44, x: 10, y: 20, toJSON: () => ({}) } as DOMRect
      }
      if (this.tagName === 'BUTTON') {
        switch (this.textContent) {
          case 'All':
            return { left: 10, top: 20, width: 34, height: 24, right: 44, bottom: 44, x: 10, y: 20, toJSON: () => ({}) } as DOMRect
          case 'Confirmed':
            return { left: 44, top: 20, width: 84, height: 24, right: 128, bottom: 44, x: 44, y: 20, toJSON: () => ({}) } as DOMRect
          case 'Failed':
            return { left: 128, top: 20, width: 58, height: 24, right: 186, bottom: 44, x: 128, y: 20, toJSON: () => ({}) } as DOMRect
          case 'Other':
            // Simulate wrapping to a second row on a narrow container
            return { left: 10, top: 44, width: 56, height: 24, right: 66, bottom: 68, x: 10, y: 44, toJSON: () => ({}) } as DOMRect
        }
      }
      return { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
    })

    class ImmediateResizeObserver {
      private callback: ResizeObserverCallback
      constructor(callback: ResizeObserverCallback) {
        this.callback = callback
        resizeCallbacks.push(callback)
      }
      observe() {
        observeCount += 1
        this.callback([], this as unknown as ResizeObserver)
      }
      unobserve() {}
      disconnect() {}
    }
    vi.stubGlobal('ResizeObserver', ImmediateResizeObserver)

    const onChange = vi.fn()
    const { container, rerender } = render(
      <FilterTabs<OptionId>
        options={[...OPTIONS]}
        value="all"
        onChange={onChange}
        ariaLabel="Filter recent activity"
        size="xs"
        indicatorDataAttribute="data-activity-filter-indicator"
      />,
    )

    expect(screen.getByRole('group', { name: 'Filter recent activity' })).toBeInTheDocument()
    const indicator = container.querySelector('[data-activity-filter-indicator]') as HTMLElement | null
    expect(indicator).not.toBeNull()
    expect(indicator).toHaveAttribute('aria-hidden', 'true')
    expect(indicator).toHaveAttribute('data-filter-tab-indicator', 'all')
    expect(indicator).toHaveAttribute('data-activity-filter-indicator', 'all')
    expect(indicator?.style.transform).toBe('translate3d(0px, 0px, 0)')
    expect(indicator?.style.width).toBe('34px')
    expect(indicator?.style.height).toBe('24px')

    const observeCountAfterMount = observeCount
    const flushesAfterMount = flushCount

    fireEvent.click(screen.getByRole('button', { name: 'Confirmed' }))
    expect(onChange).toHaveBeenCalledWith('confirmed')

    // Pass a new array literal with the same option IDs to ensure ResizeObserver stays stable
    rerender(
      <FilterTabs<OptionId>
        options={[...OPTIONS]}
        value="confirmed"
        onChange={onChange}
        ariaLabel="Filter recent activity"
        size="xs"
        indicatorDataAttribute="data-activity-filter-indicator"
      />,
    )

    expect(observeCount).toBe(observeCountAfterMount)
    expect(flushCount).toBe(flushesAfterMount)
    expect(indicator?.style.transition).toBe('')
    expect(indicator).toHaveAttribute('data-activity-filter-indicator', 'confirmed')
    expect(indicator?.style.transform).toBe('translate3d(34px, 0px, 0)')
    expect(indicator?.style.width).toBe('84px')
    expect(screen.getByRole('button', { name: 'Confirmed' })).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByRole('button', { name: 'All' })).toHaveAttribute('aria-pressed', 'false')

    // Wrapped second-row option updates both x and y cleanly
    rerender(
      <FilterTabs<OptionId>
        options={[...OPTIONS]}
        value="other"
        onChange={onChange}
        ariaLabel="Filter recent activity"
        size="xs"
        indicatorDataAttribute="data-activity-filter-indicator"
      />,
    )
    expect(indicator?.style.transform).toBe('translate3d(0px, 24px, 0)')
    expect(indicator?.style.width).toBe('56px')

    // Subsequent ResizeObserver notification snaps without leaving transition disabled
    act(() => {
      for (const callback of resizeCallbacks) {
        callback([], {} as ResizeObserver)
      }
    })
    expect(flushCount).toBeGreaterThan(flushesAfterMount)
    expect(indicator?.style.transition).toBe('')
  })

  it('snaps without animating when prefers-reduced-motion is enabled', () => {
    let flushCount = 0
    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.hasAttribute('data-filter-tab-indicator')) {
        flushCount += 1
      }
      if (this.getAttribute('aria-label') === 'Filter recent activity') {
        return { left: 0, top: 0, width: 200, height: 24, right: 200, bottom: 24, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
      }
      if (this.tagName === 'BUTTON') {
        return this.textContent === 'All'
          ? ({ left: 0, top: 0, width: 40, height: 24, right: 40, bottom: 24, x: 0, y: 0, toJSON: () => ({}) } as DOMRect)
          : ({ left: 40, top: 0, width: 70, height: 24, right: 110, bottom: 24, x: 40, y: 0, toJSON: () => ({}) } as DOMRect)
      }
      return { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
    })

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

    const { container, rerender } = render(
      <FilterTabs<OptionId>
        options={OPTIONS}
        value="all"
        onChange={vi.fn()}
        ariaLabel="Filter recent activity"
      />,
    )

    const flushesAfterMount = flushCount
    rerender(
      <FilterTabs<OptionId>
        options={OPTIONS}
        value="failed"
        onChange={vi.fn()}
        ariaLabel="Filter recent activity"
      />,
    )

    const indicator = container.querySelector('[data-filter-tab-indicator]') as HTMLElement | null
    expect(flushCount).toBeGreaterThan(flushesAfterMount)
    expect(indicator?.style.transform).toBe('translate3d(40px, 0px, 0)')
    expect(indicator?.style.transition).toBe('')
  })
})
