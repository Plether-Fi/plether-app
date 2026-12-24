import { beforeEach, describe, expect, it } from 'vitest'
import {
  captureInsightsAttributionOnce,
  getInsightsAttribution,
  parseInsightsAttributionSearch,
  resetInsightsAttributionForTests,
} from './attribution'

describe('Insights & Macro coarse arrival attribution', () => {
  beforeEach(() => {
    localStorage.clear()
    sessionStorage.clear()
    resetInsightsAttributionForTests()
    window.history.replaceState({}, '', '/')
  })

  it.each(['hub', 'nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj'] as const)(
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
    expect(first).toEqual({ arrival_source: 'insights', macro_surface: 'cpi' })

    // Mutating URL later in the same session does not overwrite captured entry attribution
    window.history.replaceState({}, '', '/?src=insights&macro=nfp')
    expect(getInsightsAttribution()).toEqual({ arrival_source: 'insights', macro_surface: 'cpi' })

    // Storage remains completely untouched
    expect(localStorage.length).toBe(0)
    expect(sessionStorage.length).toBe(0)
  })
})
