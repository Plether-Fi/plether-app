import { render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { InsightsLinkButton } from './InsightsLinkButton'

describe('InsightsLinkButton', () => {
  it('renders the default Insights label with secure external link attributes', () => {
    render(
      <InsightsLinkButton
        href="https://insights.plether.com/tx/0xabc"
        ariaLabel="Open transaction on Plether Insights"
      />
    )

    const link = screen.getByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(link).toHaveAttribute('href', 'https://insights.plether.com/tx/0xabc')
    expect(link).toHaveAttribute('target', '_blank')
    expect(link).toHaveAttribute('rel', 'noopener noreferrer')
    expect(link).toHaveTextContent('Insights')
  })

  it('supports custom labels and sizes while hiding the icon from accessible names', () => {
    render(
      <InsightsLinkButton
        href="https://insights.plether.com/protocol?contract=0x1234#contracts"
        size="md"
      >
        View transaction
      </InsightsLinkButton>
    )

    const link = screen.getByRole('link', { name: 'View transaction' })
    expect(link).toHaveAttribute('href', 'https://insights.plether.com/protocol?contract=0x1234#contracts')
  })
})
