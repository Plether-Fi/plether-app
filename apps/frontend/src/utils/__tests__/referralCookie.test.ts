import { afterEach, describe, expect, it } from 'vitest'
import {
  clearReferralCookie,
  normalizeReferralCode,
  readReferralCookie,
  resolveReferralCookieSpec,
  writeReferralCookie,
} from '../referralCookie'

describe('referralCookie', () => {
  afterEach(() => {
    clearReferralCookie()
  })

  it('normalizes self-service and partner slugs and rejects invalid or reserved codes', () => {
    expect(normalizeReferralCode('  K7M4P9X2 ')).toBe('k7m4p9x2')
    expect(normalizeReferralCode('Partner_Alpha-1')).toBe('partner_alpha-1')
    expect(normalizeReferralCode('ab')).toBeNull()
    expect(normalizeReferralCode('-bad')).toBeNull()
    expect(normalizeReferralCode('referrals')).toBeNull()
    expect(normalizeReferralCode('discord')).toBeNull()
    expect(normalizeReferralCode('')).toBeNull()
  })

  it('isolates mainnet and Sepolia cookie domains under *.plether.com', () => {
    expect(resolveReferralCookieSpec('plether.com', 'https:')).toEqual({
      name: 'plether_ref',
      domain: 'plether.com',
      secure: true,
    })
    expect(resolveReferralCookieSpec('app.plether.com', 'https:')).toEqual({
      name: 'plether_ref',
      domain: 'plether.com',
      secure: true,
    })
    expect(resolveReferralCookieSpec('insights.plether.com', 'https:')).toEqual({
      name: 'plether_ref',
      domain: 'plether.com',
      secure: true,
    })
    expect(resolveReferralCookieSpec('app.sepolia.plether.com', 'https:')).toEqual({
      name: 'plether_ref_sepolia',
      domain: 'sepolia.plether.com',
      secure: true,
    })
    expect(resolveReferralCookieSpec('insights.sepolia.plether.com', 'https:')).toEqual({
      name: 'plether_ref_sepolia',
      domain: 'sepolia.plether.com',
      secure: true,
    })
    expect(resolveReferralCookieSpec('localhost', 'http:')).toEqual({
      name: 'plether_ref',
      domain: null,
      secure: false,
    })
  })

  it('reads and clears referral cookies cleanly', () => {
    expect(readReferralCookie('foo=1; plether_ref=K7M4P9X2; bar=2', 'app.plether.com', 'https:')).toBe('k7m4p9x2')
    expect(readReferralCookie('plether_ref=k7m4p9x2', 'app.sepolia.plether.com', 'https:')).toBeNull()
    expect(readReferralCookie('plether_ref_sepolia=partner_1', 'app.sepolia.plether.com', 'https:')).toBe('partner_1')

    expect(writeReferralCookie('K7M4P9X2', 'localhost', 'http:')).toBe('k7m4p9x2')
    expect(readReferralCookie(document.cookie, 'localhost', 'http:')).toBe('k7m4p9x2')
    clearReferralCookie('localhost', 'http:')
    expect(readReferralCookie(document.cookie, 'localhost', 'http:')).toBeNull()
  })
})
