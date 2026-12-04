import { describe, expect, it } from 'vitest'
import { safeXAuthorizationUrl } from './registration'

const STATE = 'a'.repeat(43)
const CHALLENGE = 'b'.repeat(43)
const SCOPES = 'follows.read tweet.read users.email users.read'

function makeXUrl(redirectUri: string): string {
  const params = new URLSearchParams({
    response_type: 'code',
    client_id: 'plether-x-client',
    redirect_uri: redirectUri,
    scope: SCOPES,
    state: STATE,
    code_challenge: CHALLENGE,
    code_challenge_method: 'S256',
  })
  return `https://x.com/i/oauth2/authorize?${params.toString()}`
}

describe('safeXAuthorizationUrl', () => {
  it('accepts canonical mainnet and Sepolia Insights X OAuth callback origins', () => {
    const mainnetUrl = makeXUrl(
      'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback',
    )
    const sepoliaUrl = makeXUrl(
      'https://insights.sepolia.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback',
    )
    expect(safeXAuthorizationUrl(mainnetUrl)).toBe(mainnetUrl)
    expect(safeXAuthorizationUrl(sepoliaUrl)).toBe(sepoliaUrl)
  })

  it('rejects untrusted callback origins', () => {
    const spoofed = makeXUrl(
      'https://evil.example/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback',
    )
    expect(() => safeXAuthorizationUrl(spoofed)).toThrow('invalid authorization address')
  })
})
