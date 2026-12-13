import { useRef } from 'react'
import { act, render } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { useAnimatedHeight } from '../useAnimatedHeight'

interface HarnessProps {
  triggerKey?: string
  enabled?: boolean
  animateOnResize?: boolean
  suppressOverflow?: boolean
  overflowAxis?: 'both' | 'y'
  preservedTransitionProperty?: string
  resetOnWindowResize?: boolean
  cleanupDelayMs?: number
  getHeight: () => number
}

function AnimatedHeightHarness({
  triggerKey = 'a',
  enabled = true,
  animateOnResize = false,
  suppressOverflow = true,
  overflowAxis = 'both',
  preservedTransitionProperty = 'none',
  resetOnWindowResize = false,
  cleanupDelayMs = 300,
  getHeight,
}: HarnessProps) {
  const containerRef = useRef<HTMLDivElement>(null)
  const innerRef = useRef<HTMLDivElement>(null)
  const scrollRef = useRef<HTMLDivElement>(null)

  useAnimatedHeight({
    containerRef,
    observeRefs: [innerRef],
    measure: () => ({ targetHeight: getHeight(), suppressOverflow }),
    enabled,
    triggerKey,
    animateOnResize,
    overflowTargetRef: overflowAxis === 'y' ? scrollRef : undefined,
    overflowAxis,
    preservedTransitionProperty,
    resetOnWindowResize,
    cleanupDelayMs,
  })

  return (
    <div ref={containerRef} data-testid="container">
      <div ref={scrollRef} data-testid="scroll">
        <div ref={innerRef} data-testid="inner">
          {triggerKey}
        </div>
      </div>
    </div>
  )
}

describe('useAnimatedHeight', () => {
  let resizeCallbacks: ResizeObserverCallback[]

  beforeEach(() => {
    vi.useFakeTimers()
    resizeCallbacks = []
    class MockResizeObserver {
      constructor(callback: ResizeObserverCallback) {
        resizeCallbacks.push(callback)
      }
      observe() {}
      unobserve() {}
      disconnect() {}
    }
    vi.stubGlobal('ResizeObserver', MockResizeObserver)
  })

  afterEach(() => {
    vi.unstubAllGlobals()
    vi.restoreAllMocks()
    vi.useRealTimers()
  })

  it('animates height on triggerKey change, suppresses overflow, and releases back to auto after cleanup', () => {
    let height = 300
    const { getByTestId, rerender } = render(
      <AnimatedHeightHarness triggerKey="position" getHeight={() => height} />,
    )

    const container = getByTestId('container')
    // Initial mount captures baseline height without locking inline height.
    expect(container.style.height).toBe('')
    expect(container.style.overflow).toBe('')

    height = 180
    rerender(<AnimatedHeightHarness triggerKey="openOrders" getHeight={() => height} />)

    expect(container.style.height).toBe('180px')
    expect(container.style.overflow).toBe('hidden')

    act(() => {
      vi.advanceTimersByTime(300)
    })

    expect(container.style.height).toBe('')
    expect(container.style.overflow).toBe('')
  })

  it('releases inline height immediately when height transitionend fires on the container', () => {
    let height = 400
    const { getByTestId, rerender } = render(
      <AnimatedHeightHarness triggerKey="a" getHeight={() => height} />,
    )

    const container = getByTestId('container')
    height = 240
    rerender(<AnimatedHeightHarness triggerKey="b" getHeight={() => height} />)

    expect(container.style.height).toBe('240px')

    // Child or unrelated property transitionend must be ignored.
    const unrelatedEvent = new Event('transitionend') as TransitionEvent
    Object.defineProperty(unrelatedEvent, 'propertyName', { value: 'opacity' })
    container.dispatchEvent(unrelatedEvent)
    expect(container.style.height).toBe('240px')

    const heightEvent = new Event('transitionend') as TransitionEvent
    Object.defineProperty(heightEvent, 'propertyName', { value: 'height' })
    container.dispatchEvent(heightEvent)
    expect(container.style.height).toBe('')
  })

  it('supports animateOnResize with y-axis overflow suppression and preserves max-width transitions', () => {
    let height = 500
    const { getByTestId } = render(
      <AnimatedHeightHarness
        animateOnResize
        overflowAxis="y"
        preservedTransitionProperty="max-width"
        getHeight={() => height}
      />,
    )

    const container = getByTestId('container')
    const scroll = getByTestId('scroll')
    expect(container.style.height).toBe('')

    height = 620
    act(() => {
      for (const callback of resizeCallbacks) {
        callback([], {} as ResizeObserver)
      }
    })

    expect(container.style.height).toBe('620px')
    expect(scroll.style.overflowY).toBe('hidden')
    expect(container.style.transitionProperty).toBe('')

    act(() => {
      vi.advanceTimersByTime(300)
    })

    expect(container.style.height).toBe('')
    expect(scroll.style.overflowY).toBe('')
  })

  it('passively updates baseline height on ResizeObserver when animateOnResize is false', () => {
    let height = 320
    const { getByTestId, rerender } = render(
      <AnimatedHeightHarness triggerKey="a" animateOnResize={false} getHeight={() => height} />,
    )

    const container = getByTestId('container')
    height = 460
    act(() => {
      for (const callback of resizeCallbacks) {
        callback([], {} as ResizeObserver)
      }
    })

    // Passive resize does not animate height.
    expect(container.style.height).toBe('')

    // Subsequent triggerKey change animates from the updated baseline (460 -> 200).
    height = 200
    rerender(<AnimatedHeightHarness triggerKey="b" animateOnResize={false} getHeight={() => height} />)
    expect(container.style.height).toBe('200px')
  })

  it('skips inline height animation when prefers-reduced-motion is enabled or disabled/re-enabled', () => {
    let height = 300
    const matchMediaSpy = vi.spyOn(window, 'matchMedia').mockReturnValue({
      matches: true,
      media: '(prefers-reduced-motion: reduce)',
      onchange: null,
      addListener: vi.fn(),
      removeListener: vi.fn(),
      addEventListener: vi.fn(),
      removeEventListener: vi.fn(),
      dispatchEvent: vi.fn(),
    })

    const { getByTestId, rerender } = render(
      <AnimatedHeightHarness triggerKey="a" getHeight={() => height} />,
    )
    const container = getByTestId('container')

    height = 180
    rerender(<AnimatedHeightHarness triggerKey="b" getHeight={() => height} />)
    expect(container.style.height).toBe('')

    matchMediaSpy.mockRestore()

    rerender(<AnimatedHeightHarness triggerKey="b" enabled={false} getHeight={() => height} />)
    height = 420
    rerender(<AnimatedHeightHarness triggerKey="c" enabled getHeight={() => height} />)
    // Re-enabling snaps cleanly to the new baseline without animating from closed state.
    expect(container.style.height).toBe('')
  })

  it('re-targets mid-flight from current rendered height and clears inline styles on window resize or disable', () => {
    let height = 300
    const { getByTestId, rerender } = render(
      <AnimatedHeightHarness triggerKey="a" resetOnWindowResize getHeight={() => height} />,
    )

    const container = getByTestId('container')
    const heightsAtReflow: string[] = []
    let renderedHeight = 300
    vi.spyOn(container, 'getBoundingClientRect').mockImplementation(() => {
      if (container.style.height) {
        heightsAtReflow.push(container.style.height)
      }
      return {
        x: 0,
        y: 0,
        top: 0,
        left: 0,
        right: 400,
        bottom: renderedHeight,
        width: 400,
        height: renderedHeight,
        toJSON: () => ({}),
      }
    })

    // Start first animation: 300 -> 500
    height = 500
    rerender(<AnimatedHeightHarness triggerKey="b" resetOnWindowResize getHeight={() => height} />)
    expect(heightsAtReflow).toEqual(['300px'])
    expect(container.style.height).toBe('500px')

    // Interrupt mid-flight while container is rendered at 390px -> target 220px
    heightsAtReflow.length = 0
    renderedHeight = 390
    height = 220
    rerender(<AnimatedHeightHarness triggerKey="c" resetOnWindowResize getHeight={() => height} />)
    // First call reads current rendered height (500px was set from prior animation), second call forces reflow at 390px
    expect(heightsAtReflow).toEqual(['500px', '390px'])
    expect(container.style.height).toBe('220px')
    expect(container.style.overflow).toBe('hidden')

    // Window resize immediately releases inline height & overflow
    act(() => {
      window.dispatchEvent(new Event('resize'))
    })
    expect(container.style.height).toBe('')
    expect(container.style.overflow).toBe('')

    // Start another animation and toggle enabled=false mid-flight on the mounted container
    height = 360
    rerender(<AnimatedHeightHarness triggerKey="d" resetOnWindowResize getHeight={() => height} />)
    expect(container.style.height).toBe('360px')
    expect(container.style.overflow).toBe('hidden')

    rerender(<AnimatedHeightHarness triggerKey="d" enabled={false} resetOnWindowResize getHeight={() => height} />)
    expect(container.style.height).toBe('')
    expect(container.style.overflow).toBe('')
  })
})
