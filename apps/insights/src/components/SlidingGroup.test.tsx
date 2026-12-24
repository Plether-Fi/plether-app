import { render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { SlidingGroup } from './SlidingGroup'

afterEach(() => {
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
})

function Filters({ value }: { value?: string }) {
  return (
    <SlidingGroup role="group" aria-label="Period">
      <button aria-pressed={value === 'week'}>Week</button>
      <button aria-pressed={value === 'month'}>Month</button>
    </SlidingGroup>
  )
}

describe('SlidingGroup', () => {
  it('slides between rows, snaps on resize, and leaves no indicator for a custom value', () => {
    let resize: () => void = () => {}
    const disconnect = vi.fn()
    vi.stubGlobal('ResizeObserver', class {
      constructor(callback: () => void) { resize = callback }
      observe() {}
      disconnect = disconnect
    })
    let month = new DOMRect(14, 58, 90.5, 28)
    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.getAttribute('role') === 'group') return new DOMRect(10, 20, 128, 72)
      return this.textContent === 'Week' ? new DOMRect(14, 24, 55, 30) : month
    })

    const view = render(<Filters value="week" />)
    const group = screen.getByRole('group')
    const indicator = group.querySelector<HTMLElement>('[aria-hidden="true"]')!
    expect(indicator.style.transition).toBe('none')
    expect(indicator.style.width).toBe('55px')
    expect(indicator.style.transform).toBe('translate3d(4px, 4px, 0)')

    view.rerender(<Filters value="month" />)
    expect(indicator.style.transition).toBe('')
    expect(indicator.style.transform).toBe('translate3d(4px, 38px, 0)')
    expect(indicator.style.width).toBe('90.5px')
    expect(indicator.style.height).toBe('28px')
    view.rerender(<Filters value="month" />)
    resize()
    expect(indicator.style.transition).toBe('')
    expect(disconnect).not.toHaveBeenCalled()

    month = new DOMRect(74, 24, 104, 30)
    resize()
    expect(indicator.style.transition).toBe('none')
    expect(indicator.style.transform).toBe('translate3d(64px, 4px, 0)')
    expect(indicator.style.width).toBe('104px')

    view.rerender(<Filters />)
    expect(indicator.hidden).toBe(true)
    view.rerender(<Filters value="week" />)
    expect(indicator.hidden).toBe(false)
    expect(indicator.style.transition).toBe('none')
    view.unmount()
    expect(disconnect).toHaveBeenCalledOnce()
  })

  it('accounts for a scrolled and bordered navigation bar and reveals the selected link', () => {
    function Navigation({ last }: { last: boolean }) {
      return (
        <SlidingGroup as="nav">
          <a href="/first" aria-current={last ? undefined : 'page'}>First</a>
          <a href="/last" aria-current={last ? 'page' : undefined}>Last</a>
        </SlidingGroup>
      )
    }
    const view = render(<Navigation last={false} />)
    const group = screen.getByRole('navigation')
    const indicator = group.querySelector<HTMLElement>('[aria-hidden="true"]')!
    const link = screen.getByRole('link', { name: 'Last' })
    Object.defineProperties(group, {
      clientLeft: { value: 1 }, clientTop: { value: 1 },
      clientWidth: { value: 160 }, scrollWidth: { value: 480 }, scrollLeft: { value: 70 },
    })
    vi.spyOn(group, 'getBoundingClientRect').mockReturnValue(new DOMRect(10, 32, 162, 46))
    vi.spyOn(link, 'getBoundingClientRect').mockReturnValue(new DOMRect(151, 34, 96, 42))
    const scroll = vi.spyOn(group, 'scrollTo').mockImplementation(() => {})

    view.rerender(<Navigation last />)
    expect(indicator.style.transform).toBe('translate3d(210px, 1px, 0)')
    expect(scroll).toHaveBeenCalledWith({ left: 178, behavior: 'auto' })
  })
})
