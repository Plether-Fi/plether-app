import { render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { usePanelSlide } from './usePanelSlide'

function Panel({ index }: { index: number }) {
  const panel = usePanelSlide(index, { resize: true })
  return <div ref={panel}><input aria-label="Amount" defaultValue="40" /></div>
}

afterEach(() => { vi.restoreAllMocks() })

describe('usePanelSlide', () => {
  it('only slides on changes, reverses direction, and keeps focus through rapid switches', () => {
    const animate = vi.spyOn(HTMLElement.prototype, 'animate')
    const view = render(<Panel index={0} />)
    const input = screen.getByRole('textbox')
    input.focus()
    input.value = '72'
    view.rerender(<Panel index={0} />)
    expect(animate).not.toHaveBeenCalled()

    view.rerender(<Panel index={2} />)
    expect(animate).toHaveBeenCalledWith([
      { opacity: 0.01, transform: 'translate3d(6px, 0, 0)' },
      { opacity: 1, transform: 'translate3d(0, 0, 0)' },
    ], { duration: 220, easing: 'cubic-bezier(0.22, 1, 0.36, 1)' })
    const cancel = vi.spyOn(animate.mock.results[0].value, 'cancel')
    view.rerender(<Panel index={1} />)
    expect(cancel).toHaveBeenCalled()
    expect(animate.mock.lastCall?.[0]).toContainEqual({ opacity: 0.01, transform: 'translate3d(-6px, 0, 0)' })
    expect(input).toHaveFocus()
    expect(input).toHaveValue('72')
    view.unmount()
  })

  it('switches immediately with reduced motion', () => {
    const media = window.matchMedia('(prefers-reduced-motion: reduce)')
    vi.spyOn(media, 'matches', 'get').mockReturnValue(true)
    vi.spyOn(window, 'matchMedia').mockReturnValue(media)
    const animate = vi.spyOn(HTMLElement.prototype, 'animate')
    const view = render(<Panel index={0} />)
    view.rerender(<Panel index={1} />)
    expect(animate).not.toHaveBeenCalled()
  })
})
