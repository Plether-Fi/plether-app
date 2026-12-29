import { beforeEach, describe, expect, it } from 'vitest'
import {
  captureEntryAttribution,
  captureInsightsAttributionOnce,
  getEntryAttributionSource,
  getInsightsAttribution,
  parseAllowedAttributionSource,
  parseInsightsAttributionSearch,
  resetEntryAttributionForTests,
  resetInsightsAttributionForTests,
  sanitizeAnalyticsCurrentUrl,
  sanitizeAnalyticsPathname,
  sanitizeAnalyticsReferrer,
  sanitizeAnalyticsReferringDomain,
} from './attribution'

describe('Insights & Macro coarse arrival attribution', () => {
  beforeEach(() => {
    localStorage.clear()
    sessionStorage.clear()
    resetInsightsAttributionForTests()
    window.history.replaceState({}, '', '/')
  })

  it.each(['hub', 'nfp', 'cpi', 'ppi', 'pce', 'gdp', 'fomc', 'ecb', 'boj'] as const)(
    'accepts src=insights with allowlisted macro=%s',
    (macro) => {
      expect(parseInsightsAttributionSearch(`?src=insights&macro=${macro}`)).toEqual({
        arrival_source: 'insights',
        macro_surface: macro,
      })
    },
  )

  it('retains src=insights alone when macro is absent or unrecognized', () => {
    expect(parseInsightsAttributionSearch('?src=insights')).toEqual({
      arrival_source: 'insights',
    })
    expect(
      parseInsightsAttributionSearch(
        '?src=insights&macro=nfp-2027-01-08&utm_source=x&wallet=0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B&amount=500',
      ),
    ).toEqual({
      arrival_source: 'insights',
    })
    expect(parseInsightsAttributionSearch('?src=insights&macro=fomc-2027-01-27')).toEqual({
      arrival_source: 'insights',
    })
  })

  it('rejects macro parameter when src=insights is absent or duplicated', () => {
    expect(parseInsightsAttributionSearch('?macro=nfp')).toBeNull()
    expect(parseInsightsAttributionSearch('?src=other&macro=cpi')).toBeNull()
    expect(parseInsightsAttributionSearch('?src=insights&src=insights&macro=hub')).toBeNull()
    expect(parseInsightsAttributionSearch('?src=insights&macro=nfp&macro=cpi')).toEqual({
      arrival_source: 'insights',
    })
  })

  it('captures once on entry strictly in memory without touching web storage', () => {
    window.history.replaceState({}, '', '/?src=insights&macro=cpi&utm_campaign=launch')
    const first = captureInsightsAttributionOnce()
    expect(first).toEqual({ arrival_source: 'insights', arrival_destination: 'trade', macro_surface: 'cpi' })

    // Mutating URL later in the same session does not overwrite captured entry attribution
    window.history.replaceState({}, '', '/vaults?src=insights&macro=nfp')
    expect(getInsightsAttribution()).toEqual(first)

    // Storage remains completely untouched
    expect(localStorage.length).toBe(0)
    expect(sessionStorage.length).toBe(0)
  })

  it.each(['/vaults', '/vaults/senior', '/vaults/junior/'])('retains the original vault destination for %s', path => {
    window.history.replaceState({}, '', path + '?src=insights')
    captureInsightsAttributionOnce()
    window.history.replaceState({}, '', '/')
    expect(getInsightsAttribution()).toEqual({ arrival_source: 'insights', arrival_destination: 'vaults' })
  })

  it('does not forward arbitrary paths or allow ambiguous source tags', () => {
    window.history.replaceState({}, '', '/vaults/private-path?src=insights')
    expect(getInsightsAttribution()).toEqual({ arrival_source: 'insights' })
    expect(captureEntryAttribution('?src=insights&src=x_brand')).toBeUndefined()
  })
})

describe('analytics attribution helpers', () => {
  beforeEach(() => {
    localStorage.clear()
    sessionStorage.clear()
    resetEntryAttributionForTests()
    window.history.replaceState({}, '', '/')
  })

  it.each([
    ['x_brand', 'x_brand'],
    [' X_FOUNDER ', 'x_founder'],
    ['insights', 'insights'],
  ])('allows coarse source tag %s -> %s', (raw, expected) => {
    expect(parseAllowedAttributionSource(raw)).toBe(expected)
  })

  it.each([
    '',
    '   ',
    'x_other',
    'utm_x',
    '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
    'user@example.com',
    'x_brand&extra=1',
    null,
    undefined,
  ])('rejects unallowlisted source tag: %s', (raw) => {
    expect(parseAllowedAttributionSource(raw)).toBeUndefined()
  })

  it('captures allowlisted entry ?src= in memory without touching storage and survives SPA route changes', () => {
    window.history.replaceState({}, '', '/?src=x_brand&wallet=0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B&foo=bar')

    expect(captureEntryAttribution()).toBe('x_brand')
    expect(localStorage.length).toBe(0)
    expect(sessionStorage.length).toBe(0)

    window.history.replaceState({}, '', '/vaults')
    expect(getEntryAttributionSource()).toBe('x_brand')
  })

  it('ignores non-allowlisted ?src= values on entry', () => {
    window.history.replaceState({}, '', '/?src=arbitrary_campaign&utm_source=twitter')
    expect(captureEntryAttribution()).toBeUndefined()
    expect(getEntryAttributionSource()).toBeUndefined()
  })

  it('strips raw query strings and hashes from current URLs and pathnames', () => {
    expect(sanitizeAnalyticsCurrentUrl('https://app.plether.com/vaults?src=insights&token=secret#frag')).toBe(
      'https://app.plether.com/vaults'
    )
    expect(sanitizeAnalyticsCurrentUrl('javascript:alert(1)')).toBeUndefined()
    expect(sanitizeAnalyticsPathname('/vaults?token=secret#frag')).toBe('/vaults')
  })

  it('reduces referrers to origin-only or $direct and extracts safe referring domains', () => {
    expect(sanitizeAnalyticsReferrer('https://plether.com/manifesto?secret=1#hash')).toBe('https://plether.com/')
    expect(sanitizeAnalyticsReferringDomain('plether.com', 'https://plether.com/')).toBe('plether.com')
    expect(sanitizeAnalyticsReferrer('')).toBe('$direct')
    expect(sanitizeAnalyticsReferrer('$direct')).toBe('$direct')
    expect(sanitizeAnalyticsReferringDomain('$direct', '$direct')).toBe('$direct')
    expect(sanitizeAnalyticsReferrer('javascript:alert(1)')).toBeUndefined()
  })
})
