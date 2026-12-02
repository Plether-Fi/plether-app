import { getScopedApiBaseUrl } from '../api/client'
import { CURRENT_LEGAL_VERSION } from '../stores/settingsStore'

export const CURRENT_TERMS_VERSION = CURRENT_LEGAL_VERSION

export interface TermsAcceptanceStatus {
  walletAddress: string
  termsVersion: string
  currentTermsVersion: string
  accepted: boolean
  signedAt?: string
  acceptedAt?: string
}

export interface SubmitTermsAcceptanceInput {
  walletAddress: string
  termsVersion?: string
  signedAt: number
  signature: string
}

const REQUEST_TIMEOUT_MS = 10_000

export function normalizeTermsWalletAddress(walletAddress: string): string {
  return walletAddress.trim().toLowerCase()
}

export function formatIsoUtcSeconds(epochSeconds: number): string {
  return new Date(epochSeconds * 1000).toISOString().replace('.000Z', 'Z')
}

/**
 * Produces the exact canonical EIP-191 personal_sign message reconstructed and
 * verified server-side by Plether.Legal.TermsAcceptance.renderTermsAcceptanceMessage.
 */
export function buildTermsAcceptanceMessage(
  walletAddress: string,
  signedAtEpochSeconds: number,
  termsVersion: string = CURRENT_TERMS_VERSION,
): string {
  const wallet = normalizeTermsWalletAddress(walletAddress)
  return [
    'Plether Terms of Service Acceptance',
    '',
    `Wallet: ${wallet}`,
    `Terms Version: ${termsVersion}`,
    'Terms of Service: https://app.plether.com/terms',
    'Privacy Policy: https://app.plether.com/privacy',
    'Risk Disclosure: https://app.plether.com/risk',
    'Statement: I acknowledge that I have read, understood, and agreed to the Plether Terms of Service (including binding BVI IAC individual arbitration and class-action waiver), Privacy Policy, and Risk Disclosure, confirm I am not in a restricted jurisdiction or using a VPN/proxy, and acknowledge essential browser storage.',
    `Signed At: ${formatIsoUtcSeconds(signedAtEpochSeconds)}`,
    '',
    'This signature is offchain and does not trigger a blockchain transaction or cost gas.',
  ].join('\n')
}

function parseErrorMessage(payload: unknown, fallback: string): string {
  if (payload && typeof payload === 'object' && 'error' in payload) {
    const errorValue = payload.error
    if (typeof errorValue === 'string' && errorValue.trim().length > 0) {
      return errorValue
    }
    if (
      errorValue &&
      typeof errorValue === 'object' &&
      'message' in errorValue &&
      typeof errorValue.message === 'string'
    ) {
      return errorValue.message
    }
  }
  return fallback
}

function parseTermsAcceptanceResponse(
  data: unknown,
  expectedWallet: string,
  expectedVersion: string,
): TermsAcceptanceStatus {
  if (!data || typeof data !== 'object') {
    throw new Error('Could not verify Terms acceptance response.')
  }
  const record = data as Record<string, unknown>
  if (
    typeof record.walletAddress !== 'string' ||
    record.walletAddress.toLowerCase() !== expectedWallet ||
    typeof record.termsVersion !== 'string' ||
    record.termsVersion !== expectedVersion ||
    typeof record.accepted !== 'boolean'
  ) {
    throw new Error('Terms acceptance response did not match the connected wallet.')
  }

  return {
    walletAddress: record.walletAddress.toLowerCase(),
    termsVersion: record.termsVersion,
    currentTermsVersion:
      typeof record.currentTermsVersion === 'string'
        ? record.currentTermsVersion
        : expectedVersion,
    accepted: record.accepted,
    signedAt: typeof record.signedAt === 'string' ? record.signedAt : undefined,
    acceptedAt: typeof record.acceptedAt === 'string' ? record.acceptedAt : undefined,
  }
}

function createSignal(signal?: AbortSignal): AbortSignal {
  const timeoutSignal = AbortSignal.timeout(REQUEST_TIMEOUT_MS)
  return signal ? AbortSignal.any([signal, timeoutSignal]) : timeoutSignal
}

export async function fetchTermsAcceptance(
  walletAddress: string,
  termsVersion: string = CURRENT_TERMS_VERSION,
  signal?: AbortSignal,
): Promise<TermsAcceptanceStatus> {
  const wallet = normalizeTermsWalletAddress(walletAddress)
  const query = new URLSearchParams({
    walletAddress: wallet,
    termsVersion,
  })
  const response = await fetch(
    `${getScopedApiBaseUrl('perps')}/legal/terms-acceptance?${query.toString()}`,
    {
      method: 'GET',
      credentials: 'omit',
      cache: 'no-store',
      signal: createSignal(signal),
    },
  )
  const payload: unknown = await response.json().catch(() => null)
  if (!response.ok) {
    throw new Error(
      parseErrorMessage(payload, 'Unable to check Terms acceptance status right now. Try again.'),
    )
  }
  return parseTermsAcceptanceResponse(payload, wallet, termsVersion)
}

export async function submitTermsAcceptance(
  input: SubmitTermsAcceptanceInput,
  signal?: AbortSignal,
): Promise<TermsAcceptanceStatus> {
  const wallet = normalizeTermsWalletAddress(input.walletAddress)
  const termsVersion = input.termsVersion ?? CURRENT_TERMS_VERSION
  const response = await fetch(
    `${getScopedApiBaseUrl('perps')}/legal/terms-acceptance`,
    {
      method: 'POST',
      credentials: 'omit',
      cache: 'no-store',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({
        walletAddress: wallet,
        termsVersion,
        signedAt: input.signedAt,
        signature: input.signature.trim().toLowerCase(),
      }),
      signal: createSignal(signal),
    },
  )
  const payload: unknown = await response.json().catch(() => null)
  if (!response.ok) {
    throw new Error(
      parseErrorMessage(payload, 'Could not save your signed Terms confirmation. Try again.'),
    )
  }
  const parsed = parseTermsAcceptanceResponse(payload, wallet, termsVersion)
  if (!parsed.accepted) {
    throw new Error('Terms acceptance was not confirmed by the server.')
  }
  return parsed
}
