import { fireEvent, render, screen } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it } from 'vitest'
import { Privacy } from './Privacy'
import { useSettingsStore } from '../stores/settingsStore'

describe('Privacy page', () => {
  beforeEach(() => {
    localStorage.clear()
    useSettingsStore.setState({ analyticsConsent: 'unset' })
  })

  it('lets users opt in and opt out of PostHog analytics directly from the policy page', () => {
    render(
      <MemoryRouter initialEntries={['/privacy#privacy-preferences']}>
        <Privacy />
      </MemoryRouter>,
    )

    expect(screen.getByText(/Status: Disabled \(default until you opt in\)/)).toBeInTheDocument()
    expect(screen.getByText(/Plether Insights asks separately/)).toHaveTextContent('Analytics settings')
    expect(screen.getByText(/after 90 days/)).toHaveTextContent('Neither identifier is linked to a wallet or login')

    fireEvent.click(screen.getByRole('button', { name: 'Enable optional analytics' }))
    expect(useSettingsStore.getState().analyticsConsent).toBe('granted')
    expect(screen.getByText(/Status: Enabled \(opted in\)/)).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Disable / Opt out' }))
    expect(useSettingsStore.getState().analyticsConsent).toBe('denied')
    expect(screen.getByText(/Status: Disabled \(opted out\)/)).toBeInTheDocument()
  })
})
