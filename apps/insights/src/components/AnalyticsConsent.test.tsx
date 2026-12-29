import { act, fireEvent, render, screen, within } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { analyticsAvailable, getConsent, setConsent } from '../analytics/consent'
import { AnalyticsConsentBanner, AnalyticsSettings } from './AnalyticsConsent'

vi.mock('../analytics/consent', () => {
  const listeners = new Set<() => void>()
  return {
    analyticsAvailable: vi.fn(),
    getConsent: vi.fn(),
    setConsent: vi.fn((choice: 'granted' | 'denied') => {
      vi.mocked(getConsent).mockReturnValue(choice)
      listeners.forEach(listener => { listener() })
    }),
    subscribeConsent(listener: () => void) {
      listeners.add(listener)
      return () => listeners.delete(listener)
    },
  }
})

function renderControls() {
  return render(<><AnalyticsConsentBanner /><AnalyticsSettings /></>)
}

describe('Insights analytics consent', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    vi.mocked(analyticsAvailable).mockReturnValue(true)
    vi.mocked(getConsent).mockReturnValue('unset')
  })

  it('omits both controls when analytics is unavailable', () => {
    vi.mocked(analyticsAvailable).mockReturnValue(false)
    expect(renderControls().container).toBeEmptyDOMElement()
  })

  it.each([['Allow', 'granted'], ['Decline', 'denied']])('offers %s without blocking navigation', (button, choice) => {
    renderControls()
    const banner = screen.getByRole('region', { name: 'Optional analytics' })
    expect(banner).toHaveTextContent('anonymous ID in this browser')
    expect(banner).toHaveTextContent('wallet addresses, transaction hashes and search text')
    expect(within(banner).getByRole('link', { name: 'Privacy policy' })).toHaveAttribute('href', expect.stringMatching(/\/privacy$/))
    expect(screen.queryByRole('dialog')).toBeNull()
    expect(setConsent).not.toHaveBeenCalled()
    fireEvent.click(within(banner).getByRole('button', { name: button }))
    expect(setConsent).toHaveBeenCalledExactlyOnceWith(choice)
    expect(banner).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Analytics settings' })).toBeVisible()
  })

  it('lets visitors withdraw consent, enable it again or cancel without changing it', () => {
    vi.mocked(getConsent).mockReturnValue('granted')
    renderControls()
    expect(screen.queryByRole('region')).toBeNull()
    const trigger = screen.getByRole('button', { name: 'Analytics settings' })
    trigger.focus()
    fireEvent.click(trigger)
    const dialog = screen.getByRole('dialog', { name: 'Analytics settings' })
    expect(dialog).toHaveTextContent('on in this browser')
    fireEvent.click(within(dialog).getByRole('button', { name: 'Cancel' }))
    expect(trigger).toHaveFocus()
    expect(setConsent).not.toHaveBeenCalled()
    fireEvent.click(trigger)
    fireEvent.click(screen.getByRole('button', { name: 'Turn off' }))
    expect(setConsent).toHaveBeenLastCalledWith('denied')
    expect(trigger).toHaveFocus()
    fireEvent.click(trigger)
    expect(screen.getByRole('dialog')).toHaveTextContent('off in this browser')
    fireEvent.click(screen.getByRole('button', { name: 'Turn on' }))
    expect(setConsent).toHaveBeenLastCalledWith('granted')
    expect(screen.queryByRole('dialog')).toBeNull()
  })

  it('reacts to consent changes while the settings dialog is open', () => {
    renderControls()
    fireEvent.click(screen.getByRole('button', { name: 'Analytics settings' }))
    act(() => { setConsent('granted') })
    expect(screen.getByRole('button', { name: 'Turn off' })).toBeVisible()
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('region')).toBeNull()
    expect(setConsent).toHaveBeenCalledTimes(1)
  })
})
