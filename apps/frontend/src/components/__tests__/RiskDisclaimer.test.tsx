import { fireEvent, render, screen } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it } from 'vitest'
import { RiskDisclaimer } from '../RiskDisclaimer'
import { CURRENT_LEGAL_VERSION, useSettingsStore } from '../../stores/settingsStore'

describe('RiskDisclaimer', () => {
  beforeEach(() => {
    localStorage.clear()
    useSettingsStore.setState({
      riskAccepted: false,
      legalAcceptedVersion: null,
      legalAcceptedAt: null,
      analyticsConsent: 'unset',
    })
  })

  it('blocks non-legal routes until the user accepts the current legal version', () => {
    render(
      <MemoryRouter initialEntries={['/']}>
        <RiskDisclaimer />
      </MemoryRouter>,
    )

    expect(screen.getByRole('dialog', { name: 'Legal Notice & Risk Acknowledgment' })).toBeInTheDocument()
    const proceed = screen.getByRole('button', { name: 'Accept & Proceed' })
    expect(proceed).toBeDisabled()

    const checkboxes = screen.getAllByRole('checkbox')
    expect(checkboxes).toHaveLength(2)
    expect(checkboxes[1]).not.toBeChecked()

    fireEvent.click(checkboxes[0])
    expect(proceed).toBeEnabled()
    fireEvent.click(proceed)

    expect(useSettingsStore.getState()).toMatchObject({
      riskAccepted: true,
      legalAcceptedVersion: CURRENT_LEGAL_VERSION,
      analyticsConsent: 'denied',
    })
  })

  it('records granted analytics consent when the optional checkbox is opted in', () => {
    render(
      <MemoryRouter initialEntries={['/']}>
        <RiskDisclaimer />
      </MemoryRouter>,
    )

    const [legalCheckbox, analyticsCheckbox] = screen.getAllByRole('checkbox')
    fireEvent.click(legalCheckbox)
    fireEvent.click(analyticsCheckbox)
    fireEvent.click(screen.getByRole('button', { name: 'Accept & Proceed' }))

    expect(useSettingsStore.getState().analyticsConsent).toBe('granted')
  })

  it.each(['/terms', '/privacy', '/risk'])(
    'does not block legal document route %s before acceptance',
    (route) => {
      render(
        <MemoryRouter initialEntries={[route]}>
          <RiskDisclaimer />
        </MemoryRouter>,
      )

      expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    },
  )

  it('re-prompts legacy users who accepted an older version without legalAcceptedVersion', () => {
    useSettingsStore.setState({ riskAccepted: true, legalAcceptedVersion: null })

    render(
      <MemoryRouter initialEntries={['/vaults']}>
        <RiskDisclaimer />
      </MemoryRouter>,
    )

    expect(screen.getByRole('dialog', { name: 'Legal Notice & Risk Acknowledgment' })).toBeInTheDocument()
  })
})
