import { render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it } from 'vitest'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { PageBreadcrumbBar, WalletPerspectiveSwitcher } from './PageBreadcrumbBar'

describe('PageBreadcrumbBar', () => {
  it('uses the translated navigation root and preserves subsequent links and identifiers', async () => {
    render(
      <MemoryRouter initialEntries={['/tx/0xabc']}>
        <LocaleProvider initial="de-DE">
          <PageBreadcrumbBar items={[
            { label: 'Markets', to: '/execution' },
            { label: 'Execution', to: '/execution' },
            { label: '0xabc' },
          ]} />
        </LocaleProvider>
      </MemoryRouter>,
    )
    const nav = await screen.findByRole('navigation', { name: 'Navigationspfad' })
    expect(within(nav).getByRole('link', { name: 'Märkte' })).toHaveAttribute('href', '/execution')
    expect(within(nav).getByRole('link', { name: 'Execution' })).toHaveAttribute('href', '/execution')
    expect(within(nav).getByText('0xabc')).toHaveAttribute('aria-current', 'page')
  })

  it('renders hierarchical breadcrumbs with clickable ancestors and current page state', () => {
    render(
      <MemoryRouter>
        <PageBreadcrumbBar
          items={[
            { label: 'Markets', to: '/execution' },
            { label: '@inshogami', to: '/wallets/0x1111111111111111111111111111111111111111' },
            { label: 'Position #412' },
          ]}
        />
      </MemoryRouter>,
    )

    const nav = screen.getByRole('navigation', { name: 'Breadcrumb' })
    expect(within(nav).getByRole('link', { name: 'Markets' })).toHaveAttribute('href', '/execution')
    expect(within(nav).getByRole('link', { name: '@inshogami' })).toHaveAttribute(
      'href',
      '/wallets/0x1111111111111111111111111111111111111111',
    )
    const current = within(nav).getByText('Position #412')
    expect(current).toHaveAttribute('aria-current', 'page')
  })

  it('renders WalletPerspectiveSwitcher with active perspective and sibling links', () => {
    const addr = '0x1111111111111111111111111111111111111111'
    render(
      <MemoryRouter>
        <WalletPerspectiveSwitcher address={addr} active="wallet" />
      </MemoryRouter>,
    )

    const switcher = screen.getByRole('navigation', { name: 'Account views' })
    expect(within(switcher).getByText('Wallet Ledger')).toHaveAttribute('aria-current', 'page')
    expect(within(switcher).getByRole('link', { name: 'Kernel v4' })).toHaveAttribute(
      'href',
      `/trading-accounts/${addr}`,
    )
    expect(within(switcher).getByRole('link', { name: 'Divisions' })).toHaveAttribute(
      'href',
      `/divisions/wallets/${addr}`,
    )
  })

  it('links Kernel v4 and Divisions to the resolved smartAccountAddress when viewing an owner EOA', () => {
    const owner = '0x3f7f587a990f049eae243d3b42409d8a96d13642'
    const smart = '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6'
    render(
      <MemoryRouter>
        <WalletPerspectiveSwitcher address={owner} smartAccountAddress={smart} active="wallet" />
      </MemoryRouter>,
    )

    const switcher = screen.getByRole('navigation', { name: 'Account views' })
    expect(within(switcher).getByRole('link', { name: 'Kernel v4' })).toHaveAttribute(
      'href',
      `/trading-accounts/${smart}`,
    )
    expect(within(switcher).getByRole('link', { name: 'Divisions' })).toHaveAttribute(
      'href',
      `/divisions/wallets/${smart}`,
    )
  })
})
