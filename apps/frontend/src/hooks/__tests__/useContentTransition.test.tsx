import { act, renderHook } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { useContentTransition } from '../useContentTransition'

describe('useContentTransition', () => {
  beforeEach(() => {
    vi.useFakeTimers()
    vi.spyOn(window, 'requestAnimationFrame').mockImplementation((callback) =>
      window.setTimeout(() => { callback(performance.now()) }, 16),
    )
    vi.spyOn(window, 'cancelAnimationFrame').mockImplementation((id) => {
      window.clearTimeout(id)
    })
  })

  afterEach(() => {
    vi.restoreAllMocks()
    vi.useRealTimers()
  })

  it('fades out the outgoing key before swapping and fading in the incoming key', () => {
    const { result, rerender } = renderHook(
      ({ targetKey, active }: { targetKey: string; active?: boolean }) =>
        useContentTransition(targetKey, { active, exitDurationMs: 110 }),
      { initialProps: { targetKey: 'direct', active: true } },
    )

    expect(result.current.displayedKey).toBe('direct')
    expect(result.current.phase).toBe('visible')
    expect(result.current.className).toContain('modal-content-transition-visible')
    expect(result.current.footerClassName).toContain('modal-footer-transition-visible')

    rerender({ targetKey: 'bridge', active: true })

    expect(result.current.displayedKey).toBe('direct')
    expect(result.current.phase).toBe('exiting')
    expect(result.current.className).toContain('modal-content-transition-exiting')
    expect(result.current.className).toContain('pointer-events-none')
    expect(result.current.footerClassName).toContain('modal-footer-transition-exiting')

    act(() => {
      vi.advanceTimersByTime(110)
    })

    expect(result.current.displayedKey).toBe('bridge')
    expect(result.current.phase).toBe('entering')
    expect(result.current.className).toContain('modal-content-transition-entering')

    act(() => {
      vi.advanceTimersByTime(32)
    })

    expect(result.current.displayedKey).toBe('bridge')
    expect(result.current.phase).toBe('visible')
    expect(result.current.className).toContain('modal-content-transition-visible')
  })

  it('redirects to the latest target key during an in-flight exit without resetting the fade', () => {
    const { result, rerender } = renderHook(
      ({ targetKey }: { targetKey: string }) => useContentTransition(targetKey, { exitDurationMs: 110 }),
      { initialProps: { targetKey: 'direct' } },
    )

    rerender({ targetKey: 'bridge' })
    expect(result.current.phase).toBe('exiting')

    act(() => {
      vi.advanceTimersByTime(50)
    })

    rerender({ targetKey: 'transfer' })
    expect(result.current.displayedKey).toBe('direct')
    expect(result.current.phase).toBe('exiting')

    act(() => {
      vi.advanceTimersByTime(60)
    })

    expect(result.current.displayedKey).toBe('transfer')
    expect(result.current.phase).toBe('entering')
  })

  it('cancels exit and fades back in if the user returns to the still-displayed key', () => {
    const { result, rerender } = renderHook(
      ({ targetKey }: { targetKey: string }) => useContentTransition(targetKey, { exitDurationMs: 110 }),
      { initialProps: { targetKey: 'direct' } },
    )

    rerender({ targetKey: 'bridge' })
    expect(result.current.phase).toBe('exiting')

    rerender({ targetKey: 'direct' })
    expect(result.current.displayedKey).toBe('direct')
    expect(result.current.phase).toBe('visible')
  })

  it('snaps immediately when inactive or when reduced motion is preferred', () => {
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

    const { result, rerender } = renderHook(
      ({ targetKey, active }: { targetKey: string; active: boolean }) =>
        useContentTransition(targetKey, { active }),
      { initialProps: { targetKey: 'direct', active: true } },
    )

    rerender({ targetKey: 'transfer', active: true })
    expect(result.current.displayedKey).toBe('transfer')
    expect(result.current.phase).toBe('visible')

    matchMediaSpy.mockRestore()

    rerender({ targetKey: 'transfer', active: false })
    rerender({ targetKey: 'direct', active: true })
    expect(result.current.displayedKey).toBe('direct')
    expect(result.current.phase).toBe('visible')
  })
})
