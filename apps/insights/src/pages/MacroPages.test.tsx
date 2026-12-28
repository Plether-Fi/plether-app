import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { MemoryRouter } from 'react-router-dom'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { buildMacroArtifacts } from '../macro/builder.ts'
import type {
  MacroCatalystsCatalog,
  MacroEventsCatalog,
  MacroLiveWindowResponse,
  MacroMinuteCandle,
} from '../macro/types.ts'
import { ARBITRUM_ONE_CHAIN_ID } from '../utils/chain'
import { MacroEventPage } from './MacroEventPage'
import { MacroHubPage } from './MacroHubPage'
import { MacroMethodologyPage } from './MacroMethodologyPage'
import { MacroSeriesPage } from './MacroSeriesPage'

vi.mock('../hooks/useProtocolContext', () => ({
  useProtocolContext: () => ({
    chainId: ARBITRUM_ONE_CHAIN_ID,
    chain: {
      chainId: ARBITRUM_ONE_CHAIN_ID,
      name: 'Arbitrum One',
      shortName: 'Arbitrum',
      isTestnet: false,
      explorerName: 'Arbiscan',
      explorerBaseUrl: 'https://arbiscan.io',
      tradeAppUrl: 'https://app.plether.com',
      defaultAssetSymbol: 'USDG',
    },
    releaseVersion: 'v2.3.0',
    blockNumber: '400000000',
    observedAt: '2026-12-23T11:30:00Z',
  }),
}))

const TEST_CATALYSTS: MacroCatalystsCatalog = {
  schemaVersion: 1,
  reservedSlugs: ['nfp', 'cpi', 'methodology'],
  catalysts: [
    {
      key: 'nfp',
      title: 'US Nonfarm Payrolls (NFP)',
      shortTitle: 'US Payrolls (NFP)',
      currency: 'USD',
      reporter: 'BLS',
      seriesDefinition: 'First reported SA monthly change in nonfarm payrolls.',
      reportingUnit: 'thousands of jobs',
      unitShort: 'k',
      decimalScale: 0,
      comparisonRuleVersion: 'macro-compare-v1',
      officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
      archiveUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
      surpriseLabels: { positive: 'Above consensus', zero: 'In line', negative: 'Below consensus' },
      consensusPolicy: 'Requires dated pre-release survey estimate.',
    },
    {
      key: 'cpi',
      title: 'US Consumer Price Index (CPI)',
      shortTitle: 'US CPI',
      currency: 'USD',
      reporter: 'BLS',
      seriesDefinition: 'First reported SA monthly change in all-items CPI-U.',
      reportingUnit: 'tenths of a percentage point',
      unitShort: '%',
      decimalScale: 1,
      comparisonRuleVersion: 'macro-compare-v1',
      officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
      archiveUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
      surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
      consensusPolicy: 'Requires dated pre-release survey estimate.',
    },
  ],
}

function makeTestCandles(effectiveAt: string, maxOffset = 60): MacroMinuteCandle[] {
  const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
  const cap = 200_000_000n
  const out: MacroMinuteCandle[] = []
  for (let off = -15; off <= maxOffset; off += 1) {
    const ts = tSec + (off - 1) * 60
    const display = off <= 0 ? 1.0 : 1.0 + 0.0025 * Math.min(off, 15) / 15
    const dClose = BigInt(Math.round(display * 1e8))
    const raw = (cap - dClose).toString()
    out.push({
      timestamp: ts,
      offsetMinutes: off,
      rawOpenPrice: raw,
      rawHighPrice: (cap - dClose + 40_000n).toString(),
      rawLowPrice: (cap - dClose - 60_000n).toString(),
      rawClosePrice: raw,
      sampleCount: 12,
      quality: 'observed',
      revision: 12,
      priceComplete: true,
      volumeComplete: true,
      tradeCount: 0,
    })
  }
  return out
}

function makeBuiltFixtures(overrides?: Partial<MacroEventsCatalog>) {
  const decNfpEffective = '2026-12-04T13:30:00Z'
  const decT = Math.floor(Date.parse(decNfpEffective) / 1000)
  const windows = new Map([
    [
      'nfp-2026-12-04/1',
      {
        slug: 'nfp-2026-12-04',
        revision: 1,
        effectiveAt: decNfpEffective,
        windowStart: decT - 960,
        windowEnd: decT + 3600,
        intervalSeconds: 60 as const,
        chainId: 42161,
        seriesId: 'dxy-v1',
        configurationHash: 'sha256:test',
        displayPriceCap: '200000000',
        sourceType: 'published_candles' as const,
        datasetGeneration: 10,
        coverageStart: decT - 86400,
        coverageEnd: decT + 86400,
        finalizedThrough: decT + 7200,
        collectedAt: '2026-12-23T11:00:00Z',
        inputCursors: [1796400000],
        inputDigest: `sha256:${'b'.repeat(64)}`,
        calculationVersion: 'macro-calc-v1',
        candles: makeTestCandles(decNfpEffective, 60),
        missingOffsets: [],
      },
    ],
  ])

  const eventsCatalog: MacroEventsCatalog = {
    schemaVersion: 1,
    publicationId: 'macro-test-r1',
    asOf: '2026-12-23T12:00:00Z',
    network: 'mainnet',
    features: { enabled: true, liveEnabled: true, exportsEnabled: true },
    expectedBasket: {
      seriesId: 'dxy-v1',
      configurationHash: 'sha256:test',
      displayPriceCap: '200000000',
    },
    events: [
      {
        slug: 'nfp-2027-01-08',
        catalyst: 'nfp',
        referencePeriod: '2026-12',
        originalScheduledAt: '2027-01-08T13:30:00Z',
        effectiveAt: '2027-01-08T13:30:00Z',
        schedulingStatus: 'scheduled',
        scheduleNotice: null,
        scheduleHistory: [],
        scheduleSource: { label: 'BLS Schedule', url: 'https://www.bls.gov/schedule/2027/01_sched.htm' },
        checkedAt: '2026-12-23T11:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'all',
        liveEnabled: true,
        overlappingReleases: [],
        values: {
          previousAsKnown: {
            scaledInt: -6,
            sourceLabel: 'BLS',
            sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
            publishedAt: '2026-12-04T13:30:00Z',
            capturedAt: '2026-12-23T11:00:00Z',
          },
          consensus: {
            scaledInt: 140,
            sourceLabel: 'Survey',
            sourceUrl: 'https://www.reuters.com/',
            publishedAt: '2027-01-07T12:00:00Z',
            capturedAt: '2027-01-07T12:00:00Z',
            pollDefinition: 'Median poll',
            vintageAt: '2027-01-07T12:00:00Z',
            lockedAt: '2027-01-08T13:30:00Z',
          },
          firstActual: null,
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: null,
        frozenComparisonSet: null,
      },
      {
        slug: 'nfp-2026-12-04',
        catalyst: 'nfp',
        referencePeriod: '2026-11',
        originalScheduledAt: decNfpEffective,
        effectiveAt: decNfpEffective,
        schedulingStatus: 'released',
        scheduleNotice: null,
        scheduleHistory: [],
        scheduleSource: { label: 'BLS Schedule', url: 'https://www.bls.gov/schedule/2026/12_sched.htm' },
        checkedAt: '2026-12-23T11:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'all',
        liveEnabled: false,
        overlappingReleases: [],
        values: {
          previousAsKnown: null,
          consensus: {
            scaledInt: 100,
            sourceLabel: 'Survey',
            sourceUrl: 'https://www.reuters.com/',
            publishedAt: '2026-12-03T12:00:00Z',
            capturedAt: '2026-12-03T12:00:00Z',
            pollDefinition: 'Median poll',
            vintageAt: '2026-12-03T12:00:00Z',
            lockedAt: decNfpEffective,
          },
          firstActual: {
            scaledInt: -6,
            sourceLabel: 'BLS',
            sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
            publishedAt: decNfpEffective,
            capturedAt: decNfpEffective,
            verifiedAt: decNfpEffective,
          },
          revisions: [],
          corrections: [
            {
              revision: 1,
              previousRevision: 0,
              correctedAt: '2026-12-04T14:00:00Z',
              reason: 'Initial verification note',
              summary: 'Verified primary BLS payroll figure.',
            },
          ],
          secondaryContext: [],
        },
        activeWindowRevision: 1,
        frozenComparisonSet: null,
      },
    ],
    ...overrides,
  }

  return buildMacroArtifacts(TEST_CATALYSTS, eventsCatalog, windows, { targetNetwork: 'mainnet' })
}

function installMacroFetchMock(
  built: ReturnType<typeof makeBuiltFixtures>,
  liveWindowResolver?: () => MacroLiveWindowResponse | Response,
) {
  const mock = vi.fn(async (input: RequestInfo | URL) => {
    const u = typeof input === 'string' ? input : input instanceof URL ? input.toString() : input.url
    if (u === '/macro/current.json') {
      return new Response(built.files['macro/current.json'], {
        status: 200,
        headers: {
          'Content-Type': 'application/json',
          Date: new Date().toUTCString(),
        },
      })
    }
    if (u.startsWith('/macro/assets/')) {
      const key = u.slice(1)
      const content = built.files[key]
      if (content) {
        return new Response(content, { status: 200, headers: { 'Content-Type': 'application/json' } })
      }
      return new Response(JSON.stringify({ error: { code: 'not_found' } }), { status: 404 })
    }
    if (u.startsWith('/api/insights/v1/macro/events/')) {
      const res = liveWindowResolver?.()
      if (res instanceof Response) return res
      if (res) {
        return new Response(JSON.stringify(res), {
          status: 200,
          headers: { 'Content-Type': 'application/json' },
        })
      }
      return new Response(JSON.stringify({ error: { code: 'unavailable' } }), { status: 503 })
    }
    return new Response(null, { status: 404 })
  })
  vi.stubGlobal('fetch', mock)
  return mock
}

function renderWithQuery(ui: React.ReactNode, initialEntries = ['/macro']) {
  const qc = new QueryClient({
    defaultOptions: { queries: { retry: false } },
  })
  return render(
    <QueryClientProvider client={qc}>
      <MemoryRouter initialEntries={initialEntries}>{ui}</MemoryRouter>
    </QueryClientProvider>,
  )
}

beforeEach(() => {
  vi.useRealTimers()
})

afterEach(() => {
  vi.useRealTimers()
  vi.unstubAllGlobals()
  vi.clearAllMocks()
})

describe('Plether Macro UI & Integration workflows', () => {
  it('renders MacroHubPage with countdown, upcoming list, sparse replay fallback, and no wallet requirement', async () => {
    vi.setSystemTime(new Date('2026-12-23T12:00:00Z'))
    const built = makeBuiltFixtures()
    installMacroFetchMock(built)

    renderWithQuery(<MacroHubPage />)

    const replay = await screen.findByRole('button', { name: 'Replay 4 Dec NFP' })
    expect(screen.getByRole('link', { name: /Event playbook/ })).toHaveAttribute('href', '/macro/nfp-2027-01-08')
    expect(screen.getByLabelText(/Time until release/)).toBeInTheDocument()
    expect(screen.getByRole('img', { name: /PLXY percentage change/ })).toBeInTheDocument()
    fireEvent.click(replay)
    expect(await screen.findByRole('link', { name: /Full replay/ })).toHaveAttribute('href', '/macro/nfp-2026-12-04')
    expect(screen.getByRole('heading', { name: 'Replay checkpoints' })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Back to release history' }))
    expect(screen.getByRole('heading', { name: /Past releases/ })).toBeInTheDocument()
    expect(screen.queryByText(/What is PLXY\?/i)).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Trade on Plether/i })).toHaveAttribute(
      'href',
      'https://app.plether.com/?src=insights&macro=hub',
    )
    expect(screen.queryByText(/Connect wallet/i)).not.toBeInTheDocument()
  })

  it('links to latest replay without a timer when no upcoming event is scheduled', async () => {
    const built = makeBuiltFixtures({
      events: makeBuiltFixtures().manifest.events
        .filter((e) => e.slug === 'nfp-2026-12-04')
        .map(() => makeBuiltFixtures().eventSnapshots['nfp-2026-12-04'].event),
    })
    installMacroFetchMock(built)

    renderWithQuery(<MacroHubPage />)

    expect(await screen.findByRole('link', { name: /Full replay/ })).toHaveAttribute('href', '/macro/nfp-2026-12-04')
    expect(screen.queryByText(/T−/)).not.toBeInTheDocument()
  })

  it('transitions a single open Event tab across Upcoming -> Live waiting -> Live reaction -> Recap replay under a fake clock without reload', async () => {
    vi.useFakeTimers({ shouldAdvanceTime: false })
    // 1. Before T-15m -> Upcoming playbook
    vi.setSystemTime(new Date('2027-01-08T13:10:00Z'))
    const built = makeBuiltFixtures()

    let currentWindowCandles: MacroMinuteCandle[] = makeTestCandles('2027-01-08T13:30:00Z', -5)
    installMacroFetchMock(built, () => ({
      data: {
        slug: 'nfp-2027-01-08',
        effectiveAt: '2027-01-08T13:30:00Z',
        asOf: new Date().toISOString(),
        publicationId: 'macro-test-r1',
        seriesId: 'dxy-v1',
        configurationHash: 'sha256:test',
        displayPriceCap: '200000000',
        datasetGeneration: 11,
        coverageStart: 1794096000,
        coverageEnd: 1799420000,
        finalizedThrough: Math.floor(Date.now() / 1000),
        sourceType: 'published_candles',
        archived: false,
        finalizedMinutes: currentWindowCandles,
        currentMinute: null,
        missingOffsets: [],
      },
      meta: { chainId: 42161 },
    }))

    renderWithQuery(<MacroEventPage slug="nfp-2027-01-08" />, ['/macro/nfp-2027-01-08'])

    await act(async () => {
      await vi.advanceTimersByTimeAsync(50)
    })
    expect(screen.getByRole('region', { name: 'Historical outcomes' })).toBeInTheDocument()
    expect(screen.getByRole('img', { name: /pre-release close through \+15m for 1 release/ })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Replay 4 Dec 2026 NFP' })).toBeInTheDocument()

    // 2. Advance past T-15m -> Live waiting (raw PLXY, reference pending)
    await act(async () => {
      vi.setSystemTime(new Date('2027-01-08T13:20:00Z'))
      await vi.advanceTimersByTimeAsync(1_100)
    })
    expect(screen.getByText(/Live · Waiting for release/i)).toBeInTheDocument()
    // The boundary enables the live query. Flush its first price response.
    await act(async () => { await vi.advanceTimersByTimeAsync(50) })
    expect(screen.getByRole('img', { name: /pre-release absolute PLXY price chart/i })).toBeInTheDocument()
    expect(screen.getByText('Latest close · 13:25 UTC')).toBeInTheDocument()

    // 3. Advance past T (simulate suspended tab jump straight to T+20m!) -> Live reaction + awaiting official result
    currentWindowCandles = makeTestCandles('2027-01-08T13:30:00Z', 20)
    await act(async () => {
      vi.setSystemTime(new Date('2027-01-08T13:50:00Z'))
      await vi.advanceTimersByTimeAsync(5_500)
    })
    expect(screen.getByText(/Live · Reaction/i)).toBeInTheDocument()
    expect(screen.getAllByText(/Awaiting official result/i).length).toBeGreaterThanOrEqual(1)
    expect(screen.getByRole('img', { name: /release-relative PLXY/ })).toBeInTheDocument()
    expect(screen.getByText('Latest close · 13:50 UTC')).toBeInTheDocument()
    expect(screen.getAllByText('+0.250%').length).toBeGreaterThanOrEqual(1)

    // 4. Advance past T+60m -> Recap replay frozen view with takeaway & indicative leverage strip
    currentWindowCandles = makeTestCandles('2027-01-08T13:30:00Z', 60)
    await act(async () => {
      vi.setSystemTime(new Date('2027-01-08T14:35:00Z'))
      await vi.advanceTimersByTimeAsync(6_000)
    })
    expect(screen.getByRole('heading', { name: 'PLXY replay' })).toBeInTheDocument()
    expect(screen.getByTestId('macro-takeaway')).toHaveTextContent(/PLXY rose 0\.25% by \+15m/i)
    expect(screen.getByText(/Indicative gross sensitivity \(raw-notional leverage/i)).toBeInTheDocument()
  })

  it('keeps historical paths interactive and offers retry when the live price request fails', async () => {
    vi.useFakeTimers({ shouldAdvanceTime: false })
    vi.setSystemTime(new Date('2027-01-08T13:35:00Z'))
    const unavailable = vi.fn(() => new Response(null, { status: 503 }))
    installMacroFetchMock(makeBuiltFixtures(), unavailable)
    renderWithQuery(<MacroEventPage slug="nfp-2027-01-08" />)
    await act(async () => { await vi.advanceTimersByTimeAsync(100) })
    expect(screen.getByText(/Live price stream temporarily unavailable/)).toBeInTheDocument()
    expect(screen.getByRole('img', { name: /through \+15m for 1 release/ })).toBeVisible()
    expect(screen.queryByLabelText('PLXY checkpoints')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Refresh prices' }))
    await act(async () => { await vi.advanceTimersByTimeAsync(100) })
    expect(unavailable).toHaveBeenCalledTimes(2)
    fireEvent.click(screen.getByRole('button', { name: 'Share' }))
    expect(screen.getByRole('button', { name: 'Copy link' })).toBeVisible()
    expect(screen.queryByRole('button', { name: 'Download PNG' })).not.toBeInTheDocument()
  })

  it('shows Price delayed when newest bucket is >120s behind clock and disables card export while stale', async () => {
    vi.useFakeTimers({ shouldAdvanceTime: false })
    vi.setSystemTime(new Date('2027-01-08T13:35:00Z'))
    const built = makeBuiltFixtures()
    // Newest bucket is at 13:31 (240s behind 13:35 -> stale!)
    const staleCandles = makeTestCandles('2027-01-08T13:30:00Z', 2)
    installMacroFetchMock(built, () => ({
      data: {
        slug: 'nfp-2027-01-08',
        effectiveAt: '2027-01-08T13:30:00Z',
        asOf: '2027-01-08T13:35:00Z',
        publicationId: 'macro-test-r1',
        seriesId: 'dxy-v1',
        configurationHash: 'sha256:test',
        displayPriceCap: '200000000',
        datasetGeneration: 11,
        coverageStart: 1794096000,
        coverageEnd: 1799420000,
        finalizedThrough: Math.floor(Date.parse('2027-01-08T13:32:00Z') / 1000),
        sourceType: 'published_candles',
        archived: false,
        finalizedMinutes: staleCandles,
        currentMinute: null,
        missingOffsets: [],
      },
    }))

    renderWithQuery(<MacroEventPage slug="nfp-2027-01-08" />, ['/macro/nfp-2027-01-08'])

    await act(async () => {
      await vi.advanceTimersByTimeAsync(100)
    })

    expect(screen.getByText(/Price delayed\./i)).toBeInTheDocument()
    expect(screen.getByRole('region', { name: 'Historical outcomes' })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Replay 4 Dec 2026 NFP' })).toBeInTheDocument()

    // Open share modal while stale -> PNG export disabled, canonical link offered instead
    fireEvent.click(screen.getByRole('button', { name: 'Share' }))
    expect(screen.getByText(/Image export temporarily disabled/i)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Copy link' })).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Download PNG' })).not.toBeInTheDocument()
  })

  it('supports table row chart isolation, scenario filtering, ShareCardModal on archived replay, and MacroMethodologyPage', async () => {
    const built = makeBuiltFixtures()
    installMacroFetchMock(built)

    const { unmount } = renderWithQuery(<MacroSeriesPage catalystKey="nfp" />, ['/macro/nfp'])
    await waitFor(() => {
      expect(screen.getByRole('heading', { name: 'US Nonfarm Payrolls (NFP)' })).toBeInTheDocument()
    })
    const isolateBtn = screen.getAllByRole('button', { name: 'Isolate' })[0]
    fireEvent.click(isolateBtn)
    expect(screen.getByText(/Isolating release:/i)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Show all paths' }))
    expect(screen.queryByText(/Isolating release:/i)).not.toBeInTheDocument()
    unmount()

    // Archived replay shows correction note & working ShareCardModal with Macro recap card
    const { unmount: unmountEvent } = renderWithQuery(
      <MacroEventPage slug="nfp-2026-12-04" />,
      ['/macro/nfp-2026-12-04'],
    )
    await waitFor(() => {
      expect(screen.getByText(/Correction \(rev 1\)/i)).toBeInTheDocument()
    })
    fireEvent.click(screen.getByRole('button', { name: 'Share' }))
    expect(screen.getByRole('dialog', { name: 'Share event' })).toBeVisible()
    expect(screen.getByRole('button', { name: 'Download PNG' })).toBeInTheDocument()
    unmountEvent()

    // Methodology page renders worked timeline & formulas
    renderWithQuery(<MacroMethodologyPage />, ['/macro/methodology'])
    expect(screen.getByRole('heading', { name: /How PLXY macro reactions are measured/i })).toBeInTheDocument()
    expect(screen.getByText(/\[13:29, 13:30\)/)).toBeInTheDocument()
  })

  it('renders FOMC 90m Event Recap with Statement-vs-Presser Reversal, +30m presser marker, and +90m share card, plus Series 12m/24m/36m tabs, Hike/Hold/Cut, and Exclude overlaps filters', async () => {
    const fomcCatalog: MacroCatalystsCatalog = {
      schemaVersion: 1,
      reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
      catalysts: [
        {
          key: 'fomc',
          title: 'FOMC Rate Decision & Press Conference',
          shortTitle: 'FOMC Rate Decision',
          currency: 'USD',
          category: 'central_bank',
          importance: 'tier1',
          valueDisplayMode: 'rate_pct_from_bps',
          windowPostMinutes: 90,
          secondaryHorizon: '90m',
          defaultCohortMonths: 24,
          expectationMethod: 'cme_fedwatch',
          supportsStatementPresserReversal: true,
          reporter: 'Federal Reserve',
          seriesDefinition: 'FOMC target federal funds upper-bound rate in basis points.',
          reportingUnit: 'basis points (displayed as %)',
          unitShort: '%',
          decimalScale: 2,
          comparisonRuleVersion: 'macro-compare-v1',
          officialScheduleUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
          archiveUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
          surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
          consensusPolicy: 'Requires dated pre-release CME FedWatch modal target rate before T.',
        },
      ],
    }

    function make90mCandles(
      effectiveAt: string,
      shape: { r15: number; r30: number; r90: number },
    ): MacroMinuteCandle[] {
      const tSec = Math.floor(Date.parse(effectiveAt) / 1000)
      const cap = 200_000_000n
      const out: MacroMinuteCandle[] = []
      for (let off = -15; off <= 90; off += 1) {
        const ts = tSec + (off - 1) * 60
        let pct: number
        if (off <= 0) pct = 0
        else if (off <= 15) pct = (shape.r15 * off) / 15
        else if (off <= 30) pct = shape.r15 + ((shape.r30 - shape.r15) * (off - 15)) / 15
        else pct = shape.r30 + ((shape.r90 - shape.r30) * (off - 30)) / 60
        const dClose = BigInt(Math.round(1e8 * (1 + pct / 100)))
        const raw = (cap - dClose).toString()
        out.push({
          timestamp: ts,
          offsetMinutes: off,
          rawOpenPrice: raw,
          rawHighPrice: (cap - dClose + 30_000n).toString(),
          rawLowPrice: (cap - dClose - 30_000n).toString(),
          rawClosePrice: raw,
          sampleCount: 15,
          quality: 'observed',
          revision: 15,
          priceComplete: true,
          volumeComplete: true,
          tradeCount: 0,
        })
      }
      return out
    }

    const specs = [
      { slug: 'fomc-2026-12-16', period: '2026-12', at: '2026-12-16T19:00:00Z', prev: 450, cons: 425, act: 425, overlaps: [], shape: { r15: 0.3, r30: 0.28, r90: -0.22 } },
      { slug: 'fomc-2026-11-05', period: '2026-11', at: '2026-11-05T19:00:00Z', prev: 450, cons: 450, act: 450, overlaps: ['US Retail Sales'], shape: { r15: -0.24, r30: -0.2, r90: 0.14 } },
      { slug: 'fomc-2026-09-17', period: '2026-09', at: '2026-09-17T18:00:00Z', prev: 475, cons: 450, act: 450, overlaps: [], shape: { r15: 0.22, r30: 0.2, r90: 0.08 } },
      { slug: 'fomc-2026-06-18', period: '2026-06', at: '2026-06-18T18:00:00Z', prev: 475, cons: 475, act: 475, overlaps: [], shape: { r15: 0.18, r30: 0.2, r90: 0.34 } },
      { slug: 'fomc-2025-10-29', period: '2025-10', at: '2025-10-29T18:00:00Z', prev: 500, cons: 475, act: 475, overlaps: [], shape: { r15: -0.28, r30: -0.25, r90: 0.16 } },
      { slug: 'fomc-2025-07-30', period: '2025-07', at: '2025-07-30T18:00:00Z', prev: 500, cons: 500, act: 500, overlaps: [], shape: { r15: 0.25, r30: 0.24, r90: -0.1 } },
    ]

    const fomcWindows = new Map(
      specs.map((s) => {
        const tSec = Math.floor(Date.parse(s.at) / 1000)
        return [
          `${s.slug}/1`,
          {
            slug: s.slug,
            revision: 1,
            effectiveAt: s.at,
            windowStart: tSec - 960,
            windowEnd: tSec + 5400,
            intervalSeconds: 60 as const,
            chainId: 42161,
            seriesId: 'dxy-v1',
            configurationHash: 'sha256:test',
            displayPriceCap: '200000000',
            sourceType: 'published_candles' as const,
            datasetGeneration: 10,
            coverageStart: tSec - 86400,
            coverageEnd: tSec + 86400,
            finalizedThrough: tSec + 7200,
            collectedAt: '2026-12-23T11:00:00Z',
            inputCursors: [],
            inputDigest: `sha256:${'c'.repeat(64)}`,
            calculationVersion: 'macro-calc-v1',
            candles: make90mCandles(s.at, s.shape),
            missingOffsets: [],
          },
        ]
      }),
    )

    const fomcEvents: MacroEventsCatalog = {
      schemaVersion: 1,
      publicationId: 'macro-fomc-test-r1',
      asOf: '2026-12-23T12:00:00Z',
      network: 'mainnet',
      features: { enabled: true, liveEnabled: true, exportsEnabled: true },
      expectedBasket: {
        seriesId: 'dxy-v1',
        configurationHash: 'sha256:test',
        displayPriceCap: '200000000',
      },
      events: specs.map((s) => {
        const preIso = new Date(Date.parse(s.at) - 24 * 3600_000).toISOString().replace('.000Z', 'Z')
        const presserIso = new Date(Date.parse(s.at) + 30 * 60_000).toISOString().replace('.000Z', 'Z')
        return {
          slug: s.slug,
          catalyst: 'fomc' as const,
          referencePeriod: s.period,
          originalScheduledAt: s.at,
          effectiveAt: s.at,
          timingPrecision: 'confirmed_minute' as const,
          markers: [
            { offsetMinutes: 30, atIso: presserIso, kind: 'press_conference' as const, label: 'Presser (+30m)' },
          ],
          schedulingStatus: 'released' as const,
          scheduleNotice: null,
          scheduleHistory: [],
          scheduleSource: { label: 'Federal Reserve', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
          checkedAt: '2026-12-23T11:00:00Z',
          contentRevision: 1,
          supersededRevision: null,
          published: true,
          network: 'all' as const,
          liveEnabled: false,
          overlappingReleases: s.overlaps,
          values: {
            previousAsKnown: {
              scaledInt: s.prev,
              sourceLabel: 'Federal Reserve',
              sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
              publishedAt: preIso,
              capturedAt: preIso,
            },
            consensus: {
              scaledInt: s.cons,
              sourceLabel: 'CME FedWatch',
              sourceUrl: 'https://www.cmegroup.com/markets/interest-rates/cme-fedwatch-tool.html',
              publishedAt: preIso,
              capturedAt: preIso,
              pollDefinition: 'CME FedWatch modal target rate',
              vintageAt: preIso,
              lockedAt: s.at,
              expectationMethod: 'cme_fedwatch' as const,
            },
            firstActual: {
              scaledInt: s.act,
              sourceLabel: 'Federal Reserve',
              sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
              publishedAt: s.at,
              capturedAt: s.at,
              verifiedAt: s.at,
            },
            revisions: [],
            corrections: [],
            secondaryContext: [],
          },
          activeWindowRevision: 1,
          frozenComparisonSet: null,
        }
      }),
    }

    const builtFomc = buildMacroArtifacts(fomcCatalog, fomcEvents, fomcWindows, { targetNetwork: 'mainnet' })
    installMacroFetchMock(builtFomc)

    // 1. FOMC 90m Event Recap Page
    const { container, unmount: unmountEvent } = renderWithQuery(
      <MacroEventPage slug="fomc-2026-12-16" />,
      ['/macro/fomc-2026-12-16'],
    )
    await waitFor(() => {
      expect(screen.getByRole('img', { name: /from minus 15m to plus 90m/i })).toBeInTheDocument()
    })
    expect(screen.getByLabelText('PLXY checkpoints')).toHaveTextContent('+90m PLXY return')
    expect(container.querySelector('[data-marker-kind="press_conference"]')).not.toBeNull()
    const reversalBox = screen.getByTestId('statement-presser-recap')
    expect(reversalBox).toHaveTextContent(/Full reversal/i)
    expect(reversalBox).toHaveTextContent(/\+0\.30%/)
    expect(reversalBox).toHaveTextContent(/0\.05% \(5 bps\)/)

    // Share modal exposes +90m Recap option
    fireEvent.click(screen.getByRole('button', { name: 'Share' }))
    expect(screen.getByRole('tab', { name: '+90m Recap' })).toBeInTheDocument()
    unmountEvent()

    // 2. FOMC Series Page with 12m/24m/36m tabs, Statement-vs-Presser stats, Cut filter & Exclude overlaps
    renderWithQuery(<MacroSeriesPage catalystKey="fomc" />, ['/macro/fomc'])
    await waitFor(() => {
      expect(screen.getByRole('heading', { name: 'FOMC Rate Decision & Press Conference' })).toBeInTheDocument()
    })
    const tabs = screen.getByTestId('horizon-cohort-tabs')
    const tab12 = tabs.querySelector('[data-horizon-tab="12m"]') as HTMLButtonElement
    const tab24 = tabs.querySelector('[data-horizon-tab="24m"]') as HTMLButtonElement
    const tab36 = tabs.querySelector('[data-horizon-tab="36m"]') as HTMLButtonElement
    expect(tab24.getAttribute('aria-pressed')).toBe('true')
    expect(tab12.disabled).toBe(false)
    expect(tab36.disabled).toBe(true)

    const statsPanel = screen.getByTestId('statement-presser-series-stats')
    expect(statsPanel).toHaveTextContent(/Full Reversal Rate/i)
    expect(statsPanel).toHaveTextContent(/n = 6 complete 90m/i)

    // Switch to 12m -> drops the two 2025 meetings (4 releases remain)
    fireEvent.click(tab12)
    expect(screen.getByTestId('statement-presser-series-stats')).toHaveTextContent(/n = 4 complete 90m/i)

    // Switch back to 24m, then toggle Exclude overlaps (1) -> drops 2026-11-05
    fireEvent.click(tab24)
    const overlapToggle = screen.getByTestId('toggle-exclude-overlaps')
    expect(overlapToggle).toHaveTextContent(/Exclude overlaps \(1\)/)
    fireEvent.click(overlapToggle)
    expect(screen.getByTestId('statement-presser-series-stats')).toHaveTextContent(/n = 5 complete 90m/i)

    // Filter strictly to Cut decisions -> 3 meetings (2026-12, 2026-09, 2025-10)
    const cutBtn = document.querySelector('[data-policy-filter="cut"]') as HTMLButtonElement
    fireEvent.click(cutBtn)
    expect(screen.getByTestId('statement-presser-series-stats')).toHaveTextContent(/n = 3 complete 90m/i)
  })

  it('keeps the complete calendar, BoJ dual-window replay and methodology accessible without an invented release minute', async () => {
    vi.setSystemTime(new Date('2026-12-23T12:00:00Z'))

    const globalCatalysts: MacroCatalystsCatalog = {
      schemaVersion: 1,
      reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
      catalysts: [
        {
          key: 'ppi',
          title: 'US Producer Price Index (PPI)',
          shortTitle: 'US PPI',
          currency: 'USD',
          category: 'data_release',
          importance: 'tier2',
          valueDisplayMode: 'signed_change',
          windowPostMinutes: 60,
          secondaryHorizon: '60m',
          defaultCohortMonths: 12,
          expectationMethod: 'economist_survey',
          supportsStatementPresserReversal: false,
          reporter: 'BLS',
          seriesDefinition: 'First reported SA monthly change in Final Demand PPI.',
          reportingUnit: 'tenths of a percentage point',
          unitShort: '%',
          decimalScale: 1,
          comparisonRuleVersion: 'macro-compare-v1',
          officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
          archiveUrl: 'https://www.bls.gov/ppi/',
          surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
          consensusPolicy: 'Requires dated pre-release survey estimate.',
          eventBrief: {
            whatItMeasures: 'Monthly wholesale inflation across US producers.',
            whyItMovesUsd: 'Hotter wholesale prices lift US yields and typically support PLXY.',
            whipsawDrivers: 'Core PPI and revisions print simultaneously.',
            companionReleases: ['Core PPI'],
          },
        },
        {
          key: 'ecb',
          title: 'ECB Deposit Rate & Press Conference',
          shortTitle: 'ECB Rate Decision',
          currency: 'EUR',
          category: 'central_bank',
          importance: 'tier1',
          valueDisplayMode: 'rate_pct_from_bps',
          windowPostMinutes: 90,
          secondaryHorizon: '90m',
          defaultCohortMonths: 24,
          expectationMethod: 'ois_modal',
          supportsStatementPresserReversal: true,
          reporter: 'ECB',
          seriesDefinition: 'ECB Governing Council deposit facility rate in bps.',
          reportingUnit: 'basis points',
          unitShort: '%',
          decimalScale: 2,
          comparisonRuleVersion: 'macro-compare-v1',
          officialScheduleUrl: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html',
          archiveUrl: 'https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html',
          surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
          consensusPolicy: 'Requires dated pre-release OIS modal rate.',
          eventBrief: {
            whatItMeasures: 'Eurozone deposit facility policy rate at 13:15 UTC with presser at +30m.',
            whyItMovesUsd: 'EUR is 57.6% of PLXY — hawkish ECB surprises lift EUR and pull PLXY lower.',
            whipsawDrivers: 'US 13:30 UTC releases overlap directly with the ECB statement.',
            companionReleases: ['ECB Press Conference (+30m)'],
          },
        },
        {
          key: 'boj',
          title: 'Bank of Japan Policy Decision',
          shortTitle: 'BoJ Rate Decision',
          currency: 'JPY',
          category: 'central_bank',
          importance: 'tier1',
          valueDisplayMode: 'rate_pct_from_bps',
          windowPostMinutes: 60,
          secondaryHorizon: '60m',
          defaultCohortMonths: 24,
          expectationMethod: 'ois_modal',
          supportsStatementPresserReversal: false,
          reporter: 'BoJ',
          seriesDefinition: 'BoJ uncollateralized overnight call rate target in bps.',
          reportingUnit: 'basis points',
          unitShort: '%',
          decimalScale: 2,
          comparisonRuleVersion: 'macro-compare-v1',
          officialScheduleUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
          archiveUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
          surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
          consensusPolicy: 'Requires dated 02:00 UTC OIS modal rate.',
          eventBrief: {
            whatItMeasures: 'BoJ overnight policy rate released during Tokyo hours (02:30–04:30 UTC).',
            whyItMovesUsd: 'JPY is 13.6% of PLXY — hawkish BoJ shifts strengthen JPY and weigh on PLXY.',
            whipsawDrivers: 'Announcement time varies across Tokyo session; presser starts at 06:30 UTC.',
            companionReleases: ['BoJ Governor Press Conference (06:30 UTC)'],
          },
        },
      ],
    }

    // Build BoJ 120-min Tokyo session raw_plxy window + 76-min 06:30 UTC press conference window
    const bojSessionStart = Math.floor(Date.parse('2026-12-18T02:30:00Z') / 1000)
    const bojSessionEnd = Math.floor(Date.parse('2026-12-18T04:30:00Z') / 1000)
    const bojPresserIso = '2026-12-18T06:30:00Z'
    const bojPresserSec = Math.floor(Date.parse(bojPresserIso) / 1000)
    const cap = 200_000_000n

    const bojSessionCandles: MacroMinuteCandle[] = Array.from({ length: 120 }, (_, i) => {
      const dClose = BigInt(Math.round(1.04e8 * (1 - 0.0015 * (i / 120))))
      const raw = (cap - dClose).toString()
      return {
        timestamp: bojSessionStart + i * 60,
        offsetMinutes: i,
        rawOpenPrice: raw,
        rawHighPrice: (cap - dClose + 20_000n).toString(),
        rawLowPrice: (cap - dClose - 20_000n).toString(),
        rawClosePrice: raw,
        sampleCount: 14,
        quality: 'observed',
        revision: 14,
        priceComplete: true,
        volumeComplete: true,
        tradeCount: 0,
      }
    })

    const windows = new Map([
      [
        'boj-2026-12-18/1',
        {
          slug: 'boj-2026-12-18',
          revision: 1,
          windowPart: 'decision' as const,
          effectiveAt: null,
          windowStart: bojSessionStart,
          windowEnd: bojSessionEnd,
          intervalSeconds: 60 as const,
          chainId: 42161,
          seriesId: 'dxy-v1',
          configurationHash: 'sha256:test',
          displayPriceCap: '200000000',
          sourceType: 'published_candles' as const,
          datasetGeneration: 10,
          coverageStart: bojSessionStart - 3600,
          coverageEnd: bojSessionEnd + 3600,
          finalizedThrough: bojSessionEnd,
          collectedAt: '2026-12-23T11:00:00Z',
          inputCursors: [],
          inputDigest: `sha256:${'e'.repeat(64)}`,
          calculationVersion: 'macro-calc-v1',
          candles: bojSessionCandles,
          missingOffsets: [],
        },
      ],
      [
        'boj-2026-12-18/presser-1',
        {
          slug: 'boj-2026-12-18',
          revision: 1,
          windowPart: 'press_conference' as const,
          effectiveAt: bojPresserIso,
          windowStart: bojPresserSec - 960,
          windowEnd: bojPresserSec + 3600,
          intervalSeconds: 60 as const,
          chainId: 42161,
          seriesId: 'dxy-v1',
          configurationHash: 'sha256:test',
          displayPriceCap: '200000000',
          sourceType: 'published_candles' as const,
          datasetGeneration: 10,
          coverageStart: bojPresserSec - 3600,
          coverageEnd: bojPresserSec + 7200,
          finalizedThrough: bojPresserSec + 3600,
          collectedAt: '2026-12-23T11:00:00Z',
          inputCursors: [],
          inputDigest: `sha256:${'f'.repeat(64)}`,
          calculationVersion: 'macro-calc-v1',
          candles: makeTestCandles(bojPresserIso, 60),
          missingOffsets: [],
        },
      ],
    ])

    const globalEvents: MacroEventsCatalog = {
      schemaVersion: 1,
      publicationId: 'macro-global-p24-r1',
      asOf: '2026-12-23T12:00:00Z',
      network: 'mainnet',
      features: { enabled: true, liveEnabled: true, exportsEnabled: true },
      expectedBasket: {
        seriesId: 'dxy-v1',
        configurationHash: 'sha256:test',
        displayPriceCap: '200000000',
      },
      events: [
        // Upcoming Jan 2027 BoJ day_only Tokyo session
        {
          slug: 'boj-2027-01-22',
          catalyst: 'boj',
          referencePeriod: '2027-01',
          originalScheduledAt: '2027-01-22T03:00:00Z',
          effectiveAt: null,
          timingPrecision: 'day_only',
          sessionWindow: {
            startAt: '2027-01-22T02:30:00Z',
            endAt: '2027-01-22T04:30:00Z',
            label: 'Tokyo session (02:30–04:30 UTC)',
          },
          pressConferenceWindow: {
            scheduledAt: '2027-01-22T06:30:00Z',
            startAt: '2027-01-22T06:14:00Z',
            endAt: '2027-01-22T07:30:00Z',
            label: 'BoJ Press Conference (06:30 UTC)',
          },
          schedulingStatus: 'scheduled',
          scheduleNotice: null,
          scheduleHistory: [],
          scheduleSource: { label: 'BoJ Calendar', url: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm' },
          checkedAt: '2026-12-23T11:00:00Z',
          contentRevision: 1,
          supersededRevision: null,
          published: true,
          network: 'all',
          liveEnabled: true,
          overlappingReleases: [],
          values: { previousAsKnown: null, consensus: null, firstActual: null, revisions: [], corrections: [], secondaryContext: [] },
          activeWindowRevision: null,
          frozenComparisonSet: null,
        },
        // Overlapping Feb 2027 ECB (13:15 UTC) + US PPI (13:30 UTC) — auto-detected overlap!
        {
          slug: 'ecb-2027-02-04',
          catalyst: 'ecb',
          referencePeriod: '2027-02',
          originalScheduledAt: '2027-02-04T13:15:00Z',
          effectiveAt: '2027-02-04T13:15:00Z',
          timingPrecision: 'confirmed_minute',
          markers: [
            { offsetMinutes: 30, atIso: '2027-02-04T13:45:00Z', kind: 'press_conference', label: 'Presser (+30m)' },
          ],
          schedulingStatus: 'scheduled',
          scheduleNotice: null,
          scheduleHistory: [],
          scheduleSource: { label: 'ECB Calendar', url: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html' },
          checkedAt: '2026-12-23T11:00:00Z',
          contentRevision: 1,
          supersededRevision: null,
          published: true,
          network: 'all',
          liveEnabled: true,
          overlappingReleases: [],
          values: { previousAsKnown: null, consensus: null, firstActual: null, revisions: [], corrections: [], secondaryContext: [] },
          activeWindowRevision: null,
          frozenComparisonSet: null,
        },
        {
          slug: 'ppi-2027-02-04',
          catalyst: 'ppi',
          referencePeriod: '2027-01',
          originalScheduledAt: '2027-02-04T13:30:00Z',
          effectiveAt: '2027-02-04T13:30:00Z',
          timingPrecision: 'confirmed_minute',
          schedulingStatus: 'scheduled',
          scheduleNotice: null,
          scheduleHistory: [],
          scheduleSource: { label: 'BLS Schedule', url: 'https://www.bls.gov/schedule/2027/01_sched.htm' },
          checkedAt: '2026-12-23T11:00:00Z',
          contentRevision: 1,
          supersededRevision: null,
          published: true,
          network: 'all',
          liveEnabled: true,
          overlappingReleases: [],
          values: { previousAsKnown: null, consensus: null, firstActual: null, revisions: [], corrections: [], secondaryContext: [] },
          activeWindowRevision: null,
          frozenComparisonSet: null,
        },
        // Archived Dec 2026 BoJ Dual-Window event (Tokyo raw_plxy decision + 06:30 UTC press conference)
        {
          slug: 'boj-2026-12-18',
          catalyst: 'boj',
          referencePeriod: '2026-12',
          originalScheduledAt: '2026-12-18T03:00:00Z',
          effectiveAt: null,
          timingPrecision: 'day_only',
          sessionWindow: {
            startAt: '2026-12-18T02:30:00Z',
            endAt: '2026-12-18T04:30:00Z',
            label: 'Tokyo session (02:30–04:30 UTC)',
          },
          pressConferenceWindow: {
            scheduledAt: bojPresserIso,
            startAt: '2026-12-18T06:14:00Z',
            endAt: '2026-12-18T07:30:00Z',
            label: 'BoJ Press Conference (06:30 UTC)',
          },
          activePressConferenceWindowRevision: 1,
          schedulingStatus: 'released',
          scheduleNotice: null,
          scheduleHistory: [],
          scheduleSource: { label: 'BoJ Calendar', url: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm' },
          checkedAt: '2026-12-23T11:00:00Z',
          contentRevision: 1,
          supersededRevision: null,
          published: true,
          network: 'all',
          liveEnabled: false,
          overlappingReleases: [],
          values: {
            previousAsKnown: {
              scaledInt: 50,
              sourceLabel: 'BoJ',
              sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
              publishedAt: '2026-10-30T03:00:00Z',
              capturedAt: '2026-12-17T11:00:00Z',
            },
            consensus: null,
            firstActual: {
              scaledInt: 75,
              sourceLabel: 'BoJ',
              sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
              publishedAt: '2026-12-18T03:15:00Z',
              capturedAt: '2026-12-18T03:20:00Z',
              verifiedAt: '2026-12-18T03:20:00Z',
            },
            revisions: [],
            corrections: [],
            secondaryContext: [],
          },
          activeWindowRevision: 1,
          frozenComparisonSet: null,
        },
      ],
    }

    const builtGlobal = buildMacroArtifacts(globalCatalysts, globalEvents, windows, { targetNetwork: 'mainnet' })
    installMacroFetchMock(builtGlobal)

    const { unmount: unmountHub } = renderWithQuery(<MacroHubPage />, ['/macro'])
    expect(await screen.findByRole('heading', { name: /Tokyo session/ })).toBeInTheDocument()
    expect(screen.getByText(/Press conference ·/)).toHaveTextContent('06:30 UTC')
    expect(screen.getByRole('link', { name: /18 Dec 2026.*Replay/ })).toHaveAttribute('href', '/macro/boj-2026-12-18')
    expect(screen.queryByText(/T−/)).not.toBeInTheDocument()
    expect(screen.queryByRole('img', { name: /PLXY percentage change/ })).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Full calendar' }))
    const calendar = screen.getByRole('dialog', { name: /Release calendar/ })
    expect(calendar).toHaveTextContent(/January 2027/)
    expect(calendar).toHaveTextContent(/February 2027/)
    expect(calendar).toHaveTextContent(/Tokyo window/)
    expect(calendar).toHaveTextContent(/Overlap/)
    const sort = screen.getByRole('button', { name: 'Sort by median 15m move' })
    fireEvent.click(sort)
    expect(sort).toHaveAttribute('aria-pressed', 'true')
    fireEvent.click(screen.getByRole('button', { name: 'Close' }))
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    unmountHub()

    // 2. BoJ Dual-Window Event Page (Decision Tokyo Session raw_plxy -> Press Conference minute-aligned)
    const { container, unmount: unmountBoj } = renderWithQuery(
      <MacroEventPage slug="boj-2026-12-18" />,
      ['/macro/boj-2026-12-18'],
    )
    await waitFor(() => {
      expect(screen.getByRole('img', { name: /absolute PLXY session chart/i })).toBeInTheDocument()
    })
    // No T (0m) anchor marker on unscheduled Tokyo session chart
    expect(container.querySelector('[data-marker-kind="statement"]')).toBeNull()

    // Switch to Press conference tab -> minute-aligned replay with T (0m) marker & +15m return
    fireEvent.click(screen.getByRole('button', { name: /Press conference \(06:30 UTC\)/i }))
    expect(screen.getByRole('heading', { name: 'PLXY · Press conference' })).toBeInTheDocument()
    expect(screen.getByRole('img', { name: /from minus 15m to plus 60m/i })).toBeInTheDocument()
    expect(container.querySelector('[data-marker-kind="statement"]')).not.toBeNull()
    expect(screen.getByLabelText('PLXY checkpoints')).toHaveTextContent('+15m PLXY return')
    unmountBoj()

    // 3. Phase 2 Methodology page documents 90m reversal, CME FedWatch/OIS, and BoJ dual windows
    renderWithQuery(<MacroMethodologyPage />, ['/macro/methodology'])
    expect(screen.getByText(/Statement vs\. Press Conference Reversal \(FOMC & ECB\)/i)).toBeInTheDocument()
    expect(screen.getByText(/CME FedWatch/i)).toBeInTheDocument()
    expect(screen.getByText(/02:30–04:30 UTC/i)).toBeInTheDocument()
  })

  it('shows a collapsible series brief, filters playbook charts, and disables redundant FOMC horizons', async () => {
    vi.setSystemTime(new Date('2026-12-23T12:00:00Z'))

    const baseBuilt = makeBuiltFixtures()
    installMacroFetchMock(baseBuilt)
    const { unmount: unmountHub } = renderWithQuery(<MacroHubPage />, ['/macro'])
    expect(await screen.findByRole('heading', { name: /Past releases/ })).toBeInTheDocument()
    const briefToggle = screen.getByText('About US Payrolls (NFP)')
    expect(briefToggle.closest('details')).not.toHaveAttribute('open')
    fireEvent.click(briefToggle)
    expect(briefToggle.closest('details')).toHaveAttribute('open')
    expect(screen.getByText(/First reported SA monthly change in nonfarm payrolls/i)).toBeInTheDocument()
    unmountHub()

    // 2. Upcoming playbook filters mini charts when Below consensus is selected & shows Awaiting consensus when consensus is null
    const noConsensusCatalog = makeBuiltFixtures()
    const baseEvents = [
      {
        ...noConsensusCatalog.eventSnapshots['nfp-2027-01-08'].event,
        values: {
          ...noConsensusCatalog.eventSnapshots['nfp-2027-01-08'].event.values,
          consensus: null,
        },
      },
      noConsensusCatalog.eventSnapshots['nfp-2026-12-04'].event,
      {
        ...noConsensusCatalog.eventSnapshots['nfp-2026-12-04'].event,
        slug: 'nfp-2026-11-06',
        referencePeriod: '2026-10',
        originalScheduledAt: '2026-11-06T13:30:00Z',
        effectiveAt: '2026-11-06T13:30:00Z',
        values: {
          ...noConsensusCatalog.eventSnapshots['nfp-2026-12-04'].event.values,
          consensus: {
            scaledInt: 120,
            sourceLabel: 'Survey',
            sourceUrl: 'https://www.reuters.com/',
            publishedAt: '2026-11-05T12:00:00Z',
            capturedAt: '2026-11-05T12:00:00Z',
            pollDefinition: 'Median poll',
            vintageAt: '2026-11-05T12:00:00Z',
            lockedAt: '2026-11-06T13:30:00Z',
          },
          firstActual: {
            scaledInt: 180,
            sourceLabel: 'BLS',
            sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
            publishedAt: '2026-11-06T13:30:00Z',
            capturedAt: '2026-11-06T13:30:00Z',
            verifiedAt: '2026-11-06T13:30:00Z',
          },
        },
      },
    ]
    const novSec = Math.floor(Date.parse('2026-11-06T13:30:00Z') / 1000)
    const decSec = Math.floor(Date.parse('2026-12-04T13:30:00Z') / 1000)
    const twoPeerWindows = new Map([
      [
        'nfp-2026-12-04/1',
        noConsensusCatalog.eventSnapshots['nfp-2026-12-04'].archivedWindow!,
      ],
      [
        'nfp-2026-11-06/1',
        {
          ...noConsensusCatalog.eventSnapshots['nfp-2026-12-04'].archivedWindow!,
          slug: 'nfp-2026-11-06',
          effectiveAt: '2026-11-06T13:30:00Z',
          windowStart: novSec - 960,
          windowEnd: novSec + 3600,
          coverageStart: novSec - 86400,
          coverageEnd: decSec + 86400,
          finalizedThrough: novSec + 7200,
          candles: makeTestCandles('2026-11-06T13:30:00Z', 60),
        },
      ],
    ])
    const builtPlaybook = buildMacroArtifacts(
      TEST_CATALYSTS,
      {
        schemaVersion: 1,
        publicationId: 'macro-test-filter-r1',
        asOf: '2026-12-23T12:00:00Z',
        network: 'mainnet',
        features: { enabled: true, liveEnabled: true, exportsEnabled: true },
        expectedBasket: {
          seriesId: 'dxy-v1',
          configurationHash: 'sha256:test',
          displayPriceCap: '200000000',
        },
        events: baseEvents,
      },
      twoPeerWindows,
      { targetNetwork: 'mainnet' },
    )
    installMacroFetchMock(builtPlaybook)

    const { unmount: unmountEvent } = renderWithQuery(
      <MacroEventPage slug="nfp-2027-01-08" />,
      ['/macro/nfp-2027-01-08'],
    )
    const history = await screen.findByRole('region', { name: 'Past releases' })
    expect(screen.getByText('Forecast', { selector: 'dt' }).nextElementSibling).toHaveTextContent('Pending')
    expect(within(history).getAllByRole('link')).toHaveLength(2)
    expect(screen.getByRole('img')).toHaveAccessibleName(/for 2 releases/)

    // The scenario selection controls the overlay, the risk panel and the replay links.
    const below = screen.getByRole('button', { name: /^Below forecast/ })
    fireEvent.click(below)
    expect(below).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByRole('img')).toHaveAccessibleName(/for 1 release$/)
    expect(within(history).getAllByRole('link')).toHaveLength(1)
    expect(within(history).getByRole('link')).toHaveAttribute('href', '/macro/nfp-2026-12-04')
    expect(screen.getByRole('region', { name: 'First five minutes' })).toHaveTextContent('1 release ·')
    fireEvent.click(below)
    expect(within(history).getAllByRole('link')).toHaveLength(2)
    unmountEvent()

    // 3. FOMC Series with only 12m releases disables 24m (no duplicate identical cohorts)
    const fomcOnly12mCatalog: MacroCatalystsCatalog = {
      schemaVersion: 1,
      reservedSlugs: ['fomc', 'methodology'],
      catalysts: [
        {
          key: 'fomc',
          title: 'FOMC Rate Decision & Press Conference',
          shortTitle: 'FOMC Rate Decision',
          currency: 'USD',
          category: 'central_bank',
          importance: 'tier1',
          valueDisplayMode: 'rate_pct_from_bps',
          windowPostMinutes: 90,
          secondaryHorizon: '90m',
          defaultCohortMonths: 24,
          expectationMethod: 'cme_fedwatch',
          supportsStatementPresserReversal: true,
          reporter: 'Federal Reserve',
          seriesDefinition: 'FOMC target rate.',
          reportingUnit: 'bps',
          unitShort: '%',
          decimalScale: 2,
          comparisonRuleVersion: 'macro-compare-v1',
          officialScheduleUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
          archiveUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
          surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
          consensusPolicy: 'CME FedWatch modal target rate.',
        },
      ],
    }
    const builtFomc12m = buildMacroArtifacts(
      fomcOnly12mCatalog,
      {
        schemaVersion: 1,
        publicationId: 'macro-fomc-12m-r1',
        asOf: '2026-12-23T12:00:00Z',
        network: 'mainnet',
        features: { enabled: true, liveEnabled: true, exportsEnabled: true },
        expectedBasket: {
          seriesId: 'dxy-v1',
          configurationHash: 'sha256:test',
          displayPriceCap: '200000000',
        },
        events: [
          {
            slug: 'fomc-2026-12-09',
            catalyst: 'fomc',
            referencePeriod: '2026-12',
            originalScheduledAt: '2026-12-09T19:00:00Z',
            effectiveAt: '2026-12-09T19:00:00Z',
            timingPrecision: 'confirmed_minute',
            schedulingStatus: 'released',
            scheduleNotice: null,
            scheduleHistory: [],
            scheduleSource: { label: 'Federal Reserve', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
            checkedAt: '2026-12-23T11:00:00Z',
            contentRevision: 1,
            supersededRevision: null,
            published: true,
            network: 'all',
            liveEnabled: false,
            overlappingReleases: [],
            values: { previousAsKnown: null, consensus: null, firstActual: null, revisions: [], corrections: [], secondaryContext: [] },
            activeWindowRevision: null,
            frozenComparisonSet: null,
          },
        ],
      },
      new Map(),
      { targetNetwork: 'mainnet' },
    )
    installMacroFetchMock(builtFomc12m)
    renderWithQuery(<MacroSeriesPage catalystKey="fomc" />, ['/macro/fomc'])
    await waitFor(() => {
      expect(screen.getByTestId('horizon-cohort-tabs')).toBeInTheDocument()
    })
    const tabs = screen.getByTestId('horizon-cohort-tabs')
    const tab12 = tabs.querySelector('[data-horizon-tab="12m"]') as HTMLButtonElement
    const tab24 = tabs.querySelector('[data-horizon-tab="24m"]') as HTMLButtonElement
    expect(tab12.disabled).toBe(false)
    expect(tab12.getAttribute('aria-pressed')).toBe('true')
    expect(tab24.disabled).toBe(true)
  })
})
