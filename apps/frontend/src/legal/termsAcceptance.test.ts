import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { privateKeyToAccount } from 'viem/accounts'
import {
  buildTermsAcceptanceMessage,
  CURRENT_TERMS_VERSION,
  fetchTermsAcceptance,
  submitTermsAcceptance,
} from './termsAcceptance'

const TEST_ACCOUNT = privateKeyToAccount(
  '0x0000000000000000000000000000000000000000000000000000000000000001',
)
const SAMPLE_SIGNED_AT = 1_796_214_000
const EXPECTED_SIGNATURE =
  '0x8eb8533c3848049938f45c1e470c9ab860ed95be4719fc2bcd16aa555c5c87206da0c4982e49714effa764457f44fa2c91700a10273e2633973942dd125835131b'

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
})
