import { beforeEach, describe, expect, it } from 'vitest'
import {
  captureEntryAttribution,
  getEntryAttributionSource,
  parseAllowedAttributionSource,
  resetEntryAttributionForTests,
  sanitizeAnalyticsCurrentUrl,
  sanitizeAnalyticsPathname,
  sanitizeAnalyticsReferrer,
  sanitizeAnalyticsReferringDomain,
} from './attribution'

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
