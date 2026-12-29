import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { privateKeyToAccount } from 'viem/accounts'
import {
  buildTermsAcceptanceMessage,
  CURRENT_TERMS_VERSION,
  fetchReferralCodePreview,
  fetchTermsAcceptance,
  submitTermsAcceptance,
} from './termsAcceptance'

const TEST_ACCOUNT = privateKeyToAccount(
  '0x0000000000000000000000000000000000000000000000000000000000000001',
)
const SAMPLE_SIGNED_AT = 1_796_214_000
const EXPECTED_SIGNATURE =
  '0x5df4d86375aa1f67297e78ff1a567904eb869512a6d6e275f2dc2333392aa623458e758880f6f073a8f9af3f700f8271fa9ccc2985cca981116c84f09a9b67901b'

describe('termsAcceptance', () => {
  const fetchMock = vi.fn<typeof fetch>()

  beforeEach(() => {
    fetchMock.mockReset()
    vi.stubGlobal('fetch', fetchMock)
  })

  afterEach(() => {
    vi.unstubAllGlobals()
  })

  it('builds the exact canonical message matching the Haskell verifier golden vector', async () => {
    const message = buildTermsAcceptanceMessage(TEST_ACCOUNT.address, SAMPLE_SIGNED_AT, CURRENT_TERMS_VERSION)
    expect(message).toContain('Wallet: 0x7e5f4552091a69125d5dfcb7b8c2659029395bdf')
    expect(message).toContain(`Terms Version: ${CURRENT_TERMS_VERSION}`)
    expect(message).toContain('Signed At: 2026-12-02T12:20:00Z')
    const signature = await TEST_ACCOUNT.signMessage({ message })
    expect(signature.toLowerCase()).toBe(EXPECTED_SIGNATURE)
  })

  it('fetches acceptance status and validates matching wallet and version', async () => {
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: TEST_ACCOUNT.address.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: false,
      }),
    )

    const result = await fetchTermsAcceptance(TEST_ACCOUNT.address)
    expect(result.accepted).toBe(false)
    expect(fetchMock).toHaveBeenCalledWith(
      expect.stringContaining(
        `/legal/terms-acceptance?walletAddress=${TEST_ACCOUNT.address.toLowerCase()}&termsVersion=${CURRENT_TERMS_VERSION}`,
      ),
      expect.objectContaining({ method: 'GET', cache: 'no-store' }),
    )
  })

  it('submits lowercase signature payload and rejects mismatched responses', async () => {
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: TEST_ACCOUNT.address.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: true,
        signedAt: '2026-12-02T12:20:00Z',
        acceptedAt: '2026-12-02T12:20:01Z',
      }),
    )

    const saved = await submitTermsAcceptance({
      walletAddress: TEST_ACCOUNT.address,
      signedAt: SAMPLE_SIGNED_AT,
      signature: EXPECTED_SIGNATURE.toUpperCase(),
    })
    expect(saved.accepted).toBe(true)
    const [, init] = fetchMock.mock.calls[0]
    expect(JSON.parse(String(init?.body))).toEqual({
      walletAddress: TEST_ACCOUNT.address.toLowerCase(),
      termsVersion: CURRENT_TERMS_VERSION,
      signedAt: SAMPLE_SIGNED_AT,
      signature: EXPECTED_SIGNATURE,
    })

    fetchMock.mockResolvedValueOnce(
      Response.json({ error: 'Signature does not match the connected wallet address.' }, { status: 400 }),
    )
    await expect(
      submitTermsAcceptance({
        walletAddress: TEST_ACCOUNT.address,
        signedAt: SAMPLE_SIGNED_AT,
        signature: EXPECTED_SIGNATURE,
      }),
    ).rejects.toThrow('Signature does not match the connected wallet address.')
  })

  it('builds a chain-bound referral Terms message with public-visibility disclosure and submits chainId + referralCode', async () => {
    const message = buildTermsAcceptanceMessage(
      TEST_ACCOUNT.address,
      SAMPLE_SIGNED_AT,
      CURRENT_TERMS_VERSION,
      { chainId: 42161, code: 'K7M4P9X2' },
    )
    expect(message).toContain('Chain ID: 42161')
    expect(message).toContain('Referral Code: k7m4p9x2')
    expect(message).toContain(
      "Referral Disclosure: Attributing this wallet to referral code k7m4p9x2 is permanent once verified and publicly displays my Trading Account's referral connection on Plether Insights.",
    )

    fetchMock.mockResolvedValueOnce(
      Response.json({
        data: {
          code: 'k7m4p9x2',
          source: 'self_service',
          partnerLabel: null,
          referrerTradingAccount: '0x1111111111111111111111111111111111111111',
          referrerDiscordUsername: 'alice',
          referrerTier: 'Silver',
        },
      }),
    )
    const preview = await fetchReferralCodePreview('K7M4P9X2')
    expect(preview).toEqual({
      status: 'ready',
      preview: {
        code: 'k7m4p9x2',
        source: 'self_service',
        partnerLabel: null,
        referrerTradingAccount: '0x1111111111111111111111111111111111111111',
        referrerDiscordUsername: 'alice',
        referrerTier: 'Silver',
      },
    })

    fetchMock.mockResolvedValueOnce(new Response('not found', { status: 404 }))
    expect(await fetchReferralCodePreview('missing99')).toEqual({ status: 'invalid' })

    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: TEST_ACCOUNT.address.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: true,
        signedAt: '2026-12-02T12:20:00Z',
        acceptedAt: '2026-12-02T12:20:01Z',
        referral: { status: 'assigned', code: 'k7m4p9x2' },
      }),
    )
    const saved = await submitTermsAcceptance({
      walletAddress: TEST_ACCOUNT.address,
      signedAt: SAMPLE_SIGNED_AT,
      signature: EXPECTED_SIGNATURE,
      chainId: 42161,
      referralCode: 'K7M4P9X2',
    })
    expect(saved.referral?.status).toBe('assigned')
    const [, init] = fetchMock.mock.calls[2]
    expect(JSON.parse(String(init?.body))).toEqual({
      walletAddress: TEST_ACCOUNT.address.toLowerCase(),
      termsVersion: CURRENT_TERMS_VERSION,
      signedAt: SAMPLE_SIGNED_AT,
      signature: EXPECTED_SIGNATURE,
      chainId: 42161,
      referralCode: 'k7m4p9x2',
    })
  })
})
