import { describe, expect, it } from 'vitest'
import { externalLinkRel, isFirstPartyPletherUrl } from './firstPartyLink'

describe('first-party Plether link policy', () => {
  it.each([
    'https://plether.com',
    'https://plether.com/exit',
    'https://app.plether.com',
    'https://app.plether.com/?src=x_brand',
    'https://app.sepolia.plether.com',
    'https://insights.plether.com/divisions',
    'https://insights.sepolia.plether.com/tx/0xabc',
    'https://docs.plether.com/get-started/liquidity-provider-quickstart',
    'https://blog.plether.com/',
    '/terms',
    '/privacy',
    '/risk',
  ])('drops noreferrer while keeping noopener for first-party link: %s', (href) => {
    expect(isFirstPartyPletherUrl(href)).toBe(true)
    expect(externalLinkRel(href)).toBe('noopener')
  })

  it.each([
    'https://plether.com/discord',
    'https://plether.com/discord/',
    'https://x.com/plether_fi',
    'https://github.com/Plether-Fi/plether-core/tree/master/audits',
    'https://arbiscan.io/tx/0xabc',
    'https://sepolia.arbiscan.io/tx/0xabc',
    'https://www.alchemy.com/faucets/arbitrum-sepolia',
    'https://evilplether.com',
    '//evil.example/path',
    'javascript:alert(1)',
    '',
  ])('retains noopener noreferrer for third-party or redirect link: %s', (href) => {
    expect(isFirstPartyPletherUrl(href)).toBe(false)
    expect(externalLinkRel(href)).toBe('noopener noreferrer')
  })
})
