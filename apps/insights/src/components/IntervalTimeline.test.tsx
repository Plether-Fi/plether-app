import { useState } from 'react'
import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'
import { IntervalTimeline } from './IntervalTimeline'

const intervals = Array.from({ length: 48 }, (_, index) => ({ bucketStart: String(index + 1) }))

function Timeline() {
  const [index, setIndex] = useState(47)
  return (
    <IntervalTimeline
      label="Half-hour intervals"
      intervals={intervals}
      index={index}
      onSelect={setIndex}
      describe={(bucket) => `Interval ${bucket.bucketStart}`}
      color={() => 'bg-neutral-info'}
    />
  )
}

describe('IntervalTimeline', () => {
  it('exposes every interval through two touch controls and one keyboard stop for the strip', () => {
    render(<Timeline />)
    const slider = screen.getByRole('slider')
    const previous = screen.getByRole('button', { name: /Previous interval/ })
    const next = screen.getByRole('button', { name: /Next interval/ })
    expect(screen.getAllByRole('button')).toHaveLength(2)
    expect(previous).toHaveClass('size-touch')
    expect(next).toHaveClass('size-touch')
    expect(slider).toHaveClass('h-touch')
    expect(next).toBeDisabled()
    fireEvent.keyDown(slider, { key: 'Home' })
    expect(previous).toBeDisabled()
    for (let i = 1; i <= 48; i++) {
      expect(slider).toHaveAttribute('aria-valuenow', String(i))
      expect(slider).toHaveAttribute('aria-valuetext', `Interval ${String(i)}`)
      fireEvent.click(next)
    }
    fireEvent.keyDown(slider, { key: 'ArrowUp' })
    expect(slider).toHaveAttribute('aria-valuenow', '48')
    fireEvent.keyDown(slider, { key: 'ArrowDown' })
    expect(slider).toHaveAttribute('aria-valuenow', '47')
    fireEvent.keyDown(slider, { key: 'End' })
    expect(slider).toHaveAttribute('aria-valuenow', '48')
  })

  it('maps taps and horizontal drags into equal time intervals and clamps both edges', () => {
    render(<Timeline />)
    const slider = screen.getByRole('slider')
    vi.spyOn(slider, 'getBoundingClientRect').mockReturnValue(new DOMRect(80, 0, 116, 44))
    slider.setPointerCapture = vi.fn()
    fireEvent.pointerDown(slider, { pointerType: 'touch', button: 0, clientX: 85 })
    fireEvent.pointerMove(slider, { pointerType: 'touch', buttons: 1, clientX: 85, movementY: 10 })
    fireEvent.pointerCancel(slider)
    expect(slider).toHaveAttribute('aria-valuenow', '48')
    for (let i = 0; i < 48; i++) {
      const clientX = Math.round(80 + (i + 0.5) * 116 / 48)
      const tap = { pointerType: 'touch', button: 0, clientX }
      fireEvent.pointerDown(slider, tap)
      fireEvent.pointerUp(slider, tap)
      expect(slider).toHaveAttribute('aria-valuenow', String(i + 1))
    }
    fireEvent.pointerDown(slider, { button: 0, clientX: 100 })
    fireEvent.pointerMove(slider, { buttons: 1, clientX: 40 })
    expect(slider).toHaveAttribute('aria-valuenow', '1')
    fireEvent.pointerMove(slider, { buttons: 1, clientX: 220 })
    expect(slider).toHaveAttribute('aria-valuenow', '48')
  })
})
