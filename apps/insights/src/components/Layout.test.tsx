import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolveActivePillar, resolveSectionSubNav } from '../navigation/routes'
import { DataFreshnessBanner } from './DataFreshnessBanner'
import { Layout } from './Layout'

const overview = vi.hoisted(() => vi.fn())

vi.mock('../api/infra', () => ({ useOverview: overview }))
vi.mock('../api/queries', () => ({
  useInsightsStatus: () => ({
    data: {
      healthy: true,
      latestIndexedBlock: 325000000,
      latestIndexedAt: '2026-11-26T10:00:00Z',
      chainId: 421614,
    },
  }),
}))

beforeEach(() => {
  overview.mockReturnValue({
    data: {
      network: { chainId: 421614, releaseVersion: 'v2.3.0' },
      headBlock: '340697640',
      observedAt: '2026-12-24T21:59:00Z',
    },
  })
})

function ProtocolPage() {
  const { chain, releaseVersion, blockNumber, observedAt } = useProtocolContext()
  return (
    <DataFreshnessBanner networkName={chain.name} isTestnet={chain.isTestnet} tone="live"
      statusLabel="Live" blockNumber={blockNumber} observedAt={observedAt} releaseVersion={releaseVersion} />
  )
}

describe('Source and freshness', () => {
  it('reserves the observation line while loading without showing a preliminary block', () => {
    const props = { networkName: 'Arbitrum', blockNumber: 12345 }
    const view = render(<DataFreshnessBanner {...props} tone="unknown" statusLabel="Scanning on-chain keepers" />)
    expect(screen.getByRole('status')).toHaveTextContent('Scanning on-chain keepers')
    expect(screen.queryByText(/Block/)).not.toBeInTheDocument()
    view.rerender(<DataFreshnessBanner {...props} tone="live" statusLabel="Live" />)
    expect(screen.getByText('Block 12,345')).toBeVisible()
  })

  it('uses the protocol observation for the page and footer, including healthy pages', () => {
    render(<MemoryRouter initialEntries={['/keepers']}><Layout><ProtocolPage /></Layout></MemoryRouter>)
    const main = screen.getByRole('main')
    expect(main).toHaveTextContent('Arbitrum Sepolia · Testnet')
    expect(main).toHaveTextContent('Block 340,697,640')
    expect(main).toHaveTextContent('Observed 24 Dec 2026, 21:59 UTC')
    const footer = screen.getByRole('contentinfo')
    expect(footer).toHaveTextContent('Protocol #340,697,640')
    expect(footer).toHaveTextContent('Observed 24 Dec 2026, 21:59 UTC')
    expect(footer).not.toHaveTextContent('325,000,000')
    expect(overview).toHaveBeenCalledWith({ enabled: false })
  })

  it('does not replace failed protocol telemetry with a competition block', () => {
    overview.mockReturnValue({ isError: true })
    render(<MemoryRouter initialEntries={['/keepers']}><Layout><ProtocolPage /></Layout></MemoryRouter>)
    expect(screen.getByRole('contentinfo')).toHaveTextContent('Protocol refresh failed')
    expect(screen.queryByText(/325,000,000/)).not.toBeInTheDocument()
  })

  it('labels the protocol snapshot even when the RPC head is missing', () => {
    overview.mockReturnValue({ data: { headBlock: null, observedAt: '2026-12-25T19:42:00Z' } })
    render(<MemoryRouter initialEntries={['/keepers']}><Layout>Keepers</Layout></MemoryRouter>)
    const footer = screen.getByRole('contentinfo')
    expect(footer).toHaveTextContent('Arb Sepolia · Protocol snapshot')
    expect(footer).toHaveTextContent('Observed 25 Dec 2026, 19:42 UTC')
    expect(footer).not.toHaveTextContent('325,000,000')
  })

  it('keeps network context when the overview response has no network or block', () => {
    overview.mockReturnValue({ data: {} })
    render(<MemoryRouter initialEntries={['/oracle']}><Layout><ProtocolPage /></Layout></MemoryRouter>)
    expect(screen.getByRole('main')).toHaveTextContent('Arbitrum Sepolia · Testnet')
    expect(screen.getByRole('contentinfo')).toHaveTextContent('Arb Sepolia')
    expect(screen.queryByText(/325,000,000/)).not.toBeInTheDocument()
  })

  it('identifies the competition indexer and its date only on the archive', () => {
    render(<MemoryRouter initialEntries={['/archive/september-2026']}><Layout>Archive</Layout></MemoryRouter>)
    const footer = screen.getByRole('contentinfo')
    expect(footer).toHaveTextContent('Competition indexer #325,000,000')
    expect(footer).toHaveTextContent('Observed 26 Nov 2026, 10:00 UTC')
    expect(footer).not.toHaveTextContent('340,697,640')
  })

  it('does not reuse cached protocol or competition observations for the weekly standings', () => {
    render(<MemoryRouter initialEntries={['/divisions']}><Layout>Divisions</Layout></MemoryRouter>)
    expect(screen.getByRole('contentinfo')).not.toHaveTextContent(/340,697,640|325,000,000/)
  })
})

describe('Layout unified navigation', () => {
  it.each([
    ['/wallets/0x123', 'Markets', 'location'],
    ['/tx/0x123', 'Markets', 'location'],
    ['/competitions/test/wallets/0x123', 'Divisions', 'location'],
    ['/keepers/0x123', 'Keepers', 'location'],
    ['/keepers/', 'Keepers', 'page'],
    ['/oracle', 'Oracle & FX Calendar', 'page'],
    ['/macro', 'Events', 'page'],
    ['/macro/risk-scanner', 'Risk scanner', 'page'],
    ['/macro/nfp-2027-01-08', 'Events', 'location'],
  ])('marks the active mobile location for %s', (path, label, current) => {
    render(<MemoryRouter initialEntries={[path]}><Layout>Page</Layout></MemoryRouter>)
    fireEvent.click(screen.getByRole('button', { name: 'Open navigation menu' }))
    const drawer = screen.getByRole('navigation', { name: 'Mobile navigation' })
    const active = drawer.querySelectorAll('[aria-current]')
    expect(active).toHaveLength(1)
    expect(active[0]).toHaveTextContent(label)
    expect(active[0]).toHaveTextContent('Active')
    expect(active[0]).toHaveAttribute('aria-current', current)
    if (current === 'page') expect(active[0].tagName).toBe('A')
  })

  it('renders the top-level pillars, global header search, and collapsible mobile drawer', () => {
    render(
      <MemoryRouter initialEntries={['/']}>
        <Layout>
          <div>body</div>
        </Layout>
      </MemoryRouter>,
    )

    const primaryNav = screen.getByRole('navigation', { name: 'Primary navigation' })
    expect(within(primaryNav).getByRole('link', { name: 'Overview' })).toHaveAttribute('aria-current', 'page')
    expect(within(primaryNav).getByRole('link', { name: 'Markets' })).toHaveAttribute('href', '/execution')
    expect(within(primaryNav).getByRole('link', { name: 'Macro' })).toHaveAttribute('href', '/macro')
    expect(within(primaryNav).getByRole('link', { name: 'FX Sandbox' })).toHaveAttribute('href', '/sandbox')
    expect(within(primaryNav).getByRole('link', { name: 'Liquidity' })).toHaveAttribute('href', '/liquidity')
    expect(within(primaryNav).getByRole('link', { name: 'System' })).toHaveAttribute('href', '/protocol')
    expect(within(primaryNav).getByRole('link', { name: 'Divisions' })).toHaveAttribute('href', '/divisions')

    // No Tier-2 section sub-nav on Overview
    expect(screen.queryByRole('navigation', { name: /sections$/i })).not.toBeInTheDocument()

    // Global header search is present
    expect(screen.getByRole('search', { name: /Search accounts/i })).toBeInTheDocument()

    // Collapsible mobile drawer opens and closes cleanly on Escape
    const menuBtn = screen.getByRole('button', { name: 'Open navigation menu' })
    expect(menuBtn).toHaveAttribute('aria-expanded', 'false')
    expect(screen.queryByRole('navigation', { name: 'Mobile navigation' })).not.toBeInTheDocument()

    fireEvent.click(menuBtn)
    expect(menuBtn).toHaveAttribute('aria-expanded', 'true')
    const drawer = screen.getByRole('navigation', { name: 'Mobile navigation' })
    expect(within(drawer).getByRole('link', { current: 'page' })).toHaveAccessibleName('Overview')
    expect(within(drawer).getByRole('link', { name: 'FX Sandbox' })).toHaveAttribute('href', '/sandbox')
    expect(within(drawer).getByRole('link', { name: /Oracle & FX Calendar/i })).toHaveAttribute('href', '/oracle')
    expect(within(drawer).getByRole('link', { name: /^Events/ })).toHaveAttribute('href', '/macro')
    expect(within(drawer).getByRole('link', { name: /^Risk scanner/ })).toHaveAttribute('href', '/macro/risk-scanner')
    expect(within(drawer).getByRole('link', { name: /Weekly Results/i })).toHaveAttribute('href', '/results')
    expect(within(drawer).getByRole('link', { name: /AWS Infra/i })).toHaveAttribute('href', '/infra')

    within(drawer).getByRole('link', { name: 'FX Sandbox' }).focus()
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(menuBtn).toHaveFocus()
    expect(screen.queryByRole('navigation', { name: 'Mobile navigation' })).not.toBeInTheDocument()

    fireEvent.click(menuBtn)
    fireEvent.pointerDown(screen.getByRole('main'))
    expect(menuBtn).toHaveAttribute('aria-expanded', 'false')
  })

  it('shows Tier-2 section tabs on pillar pages and hides them on drill-down detail pages', () => {
    const { unmount } = render(
      <MemoryRouter initialEntries={['/oracle']}>
        <Layout>
          <div>oracle body</div>
        </Layout>
      </MemoryRouter>,
    )

    const primaryNav = screen.getByRole('navigation', { name: 'Primary navigation' })
    expect(within(primaryNav).getByRole('link', { name: 'Markets' })).toHaveAttribute('aria-current', 'page')

    const subNav = screen.getByRole('navigation', { name: 'Markets sections' })
    expect(within(subNav).getByRole('link', { name: 'Execution & FAD Risk' })).toHaveAttribute('href', '/execution')
    expect(within(subNav).getByRole('link', { name: 'Oracle & FX Calendar' })).toHaveAttribute('aria-current', 'page')

    unmount()

    // Detail page highlights Markets pillar in Tier-1 but omits Tier-2 section tabs (page renders PageBreadcrumbBar)
    render(
      <MemoryRouter initialEntries={['/wallets/0x1111111111111111111111111111111111111111/positions/412']}>
        <Layout>
          <div>position detail</div>
        </Layout>
      </MemoryRouter>,
    )

    const detailPrimary = screen.getByRole('navigation', { name: 'Primary navigation' })
    expect(within(detailPrimary).getByRole('link', { name: 'Markets' })).toHaveAttribute('aria-current', 'page')
    expect(screen.queryByRole('navigation', { name: 'Markets sections' })).not.toBeInTheDocument()
  })

  it('places Events and Risk scanner under a single active Macro pillar', () => {
    render(
      <MemoryRouter initialEntries={['/macro/risk-scanner?side=short']}>
        <Layout><div>scanner</div></Layout>
      </MemoryRouter>,
    )
    expect(screen.getByRole('link', { name: 'Macro' })).toHaveAttribute('aria-current', 'page')
    const sections = screen.getByRole('navigation', { name: 'Macro sections' })
    expect(within(sections).getAllByRole('link')).toHaveLength(2)
    expect(within(sections).getByRole('link', { name: 'Events' })).not.toHaveAttribute('aria-current')
    expect(within(sections).getByRole('link', { name: 'Risk scanner' })).toHaveAttribute('aria-current', 'page')
    fireEvent.click(screen.getByRole('button', { name: 'Open navigation menu' }))
    const drawer = screen.getByRole('navigation', { name: 'Mobile navigation' })
    expect(within(drawer).getByRole('link', { name: /^Events/ })).not.toHaveAttribute('aria-current')
    expect(within(drawer).getByRole('link', { name: /^Risk scanner/ })).toHaveAttribute('aria-current', 'page')
  })

  it('maps every route in Plether Insights to an unambiguous parent pillar', () => {
    const cases: [string, string, boolean][] = [
      ['/', 'overview', false],
      ['/execution', 'markets', true],
      ['/sandbox', 'hedge', false],
      ['/oracle', 'markets', true],
      ['/macro', 'macro', true],
      ['/macro/risk-scanner', 'macro', true],
      ['/macro/nfp', 'macro', false],
      ['/macro/cpi', 'macro', false],
      ['/macro/methodology', 'macro', false],
      ['/macro/nfp-2027-01-08', 'macro', false],
      ['/oracle/updates/2026935', 'markets', false],
      ['/wallets/0x1111111111111111111111111111111111111111', 'markets', false],
      ['/wallets/0x1111111111111111111111111111111111111111/positions/12', 'markets', false],
      ['/tx/0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa', 'markets', false],
      ['/liquidity', 'liquidity', true],
      ['/liquidity/epochs/496900', 'liquidity', false],
      ['/treasury', 'liquidity', true],
      ['/protocol', 'system', true],
      ['/keepers', 'system', true],
      ['/keepers/0x1111111111111111111111111111111111111111', 'system', false],
      ['/trading-accounts', 'system', true],
      ['/trading-accounts/0x1111111111111111111111111111111111111111', 'system', false],
      ['/sponsored', 'system', true],
      ['/infra', 'system', true],
      ['/divisions', 'divisions', true],
      ['/divisions/wallets/0x1111111111111111111111111111111111111111', 'divisions', false],
      ['/results', 'divisions', true],
      ['/register', 'divisions', true],
      ['/methodology', 'divisions', true],
      ['/archive/september-2026', 'divisions', true],
      ['/archive/september-2026/methodology', 'divisions', false],
      ['/competitions/september-2026/wallets/0x1111111111111111111111111111111111111111', 'divisions', false],
    ]

    for (const [path, expectedPillar, expectedSubNav] of cases) {
      expect(resolveActivePillar(path).id).toBe(expectedPillar)
      expect(resolveSectionSubNav(path).show).toBe(expectedSubNav)
    }
  })

  it('preserves first-party referrers and tags Insights-to-App links with ?src=insights', () => {
    render(
      <MemoryRouter initialEntries={['/']}>
        <Layout>
          <div>body</div>
        </Layout>
      </MemoryRouter>,
    )

    const footer = screen.getByRole('contentinfo')
    expect(within(footer).getByRole('link', { name: /Trade \(Arb Sepolia\)/i })).toHaveAttribute(
      'href',
      'https://app.sepolia.plether.com/?src=insights',
    )
    for (const label of ['Terms', 'Privacy', 'Risk Disclosure']) {
      const link = within(footer).getByRole('link', { name: label })
      expect(link).toHaveAttribute('target', '_blank')
      expect(link).toHaveAttribute('rel', 'noopener')
    }
  })
})
