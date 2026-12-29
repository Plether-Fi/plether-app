import { getScopedApiBaseUrl } from '../api/client'
import { CURRENT_LEGAL_VERSION } from '../stores/settingsStore'
import { normalizeReferralCode } from '../utils/referralCookie'

export const CURRENT_TERMS_VERSION = CURRENT_LEGAL_VERSION

export interface TermsReferralBinding {
  chainId: number
  code: string
}

export interface ReferralCodePreview {
  code: string
  source: 'self_service' | 'partner'
  partnerLabel: string | null
  referrerTradingAccount: string
  referrerDiscordUsername: string | null
  referrerTier: string | null
}

export interface TermsReferralResult {
  status: string
  code?: string
  referrerTradingAccount?: string
  referrerDiscordUsername?: string
  referrerPartnerLabel?: string
  reason?: string
}

export interface TermsAcceptanceStatus {
  walletAddress: string
  termsVersion: string
  currentTermsVersion: string
  accepted: boolean
  signedAt?: string
  acceptedAt?: string
  referral?: TermsReferralResult
}

export interface SubmitTermsAcceptanceInput {
  walletAddress: string
  termsVersion?: string
  signedAt: number
  signature: string
  chainId?: number
  referralCode?: string
}

export type ReferralPreviewFetchResult =
  | { status: 'ready'; preview: ReferralCodePreview }
  | { status: 'invalid' }
  | { status: 'unavailable' }

const REQUEST_TIMEOUT_MS = 10_000
const REFERRAL_PREVIEW_TIMEOUT_MS = 2_500

export function normalizeTermsWalletAddress(walletAddress: string): string {
  return walletAddress.trim().toLowerCase()
}

export function formatIsoUtcSeconds(epochSeconds: number): string {
  return new Date(epochSeconds * 1000).toISOString().replace('.000Z', 'Z')
}

/**
 * Produces the exact canonical EIP-191 personal_sign message reconstructed and
 * verified server-side by Plether.Legal.TermsAcceptance.renderTermsAcceptanceMessageWithReferral.
 * Direct (non-referred) users get the exact unchanged december-2026 message.
 * Referral-bearing messages bind Chain ID, Referral Code, and explicit Insights public visibility.
 */
export function buildTermsAcceptanceMessage(
  walletAddress: string,
  signedAtEpochSeconds: number,
  termsVersion: string = CURRENT_TERMS_VERSION,
  referral?: TermsReferralBinding | null,
): string {
  const wallet = normalizeTermsWalletAddress(walletAddress)
  const normalizedCode = referral ? normalizeReferralCode(referral.code) : null

  if (!referral || !normalizedCode) {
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

  return [
    'Plether Terms of Service Acceptance',
    '',
    `Wallet: ${wallet}`,
    `Terms Version: ${termsVersion}`,
    `Chain ID: ${String(referral.chainId)}`,
    `Referral Code: ${normalizedCode}`,
    'Terms of Service: https://app.plether.com/terms',
    'Privacy Policy: https://app.plether.com/privacy',
    'Risk Disclosure: https://app.plether.com/risk',
    'Statement: I acknowledge that I have read, understood, and agreed to the Plether Terms of Service (including binding BVI IAC individual arbitration and class-action waiver), Privacy Policy, and Risk Disclosure, confirm I am not in a restricted jurisdiction or using a VPN/proxy, and acknowledge essential browser storage.',
    `Referral Disclosure: Attributing this wallet to referral code ${normalizedCode} is permanent once verified and publicly displays my Trading Account's referral connection on Plether Insights.`,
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

function parseReferralResult(raw: unknown): TermsReferralResult | undefined {
  if (!raw || typeof raw !== 'object') return undefined
  const record = raw as Record<string, unknown>
  if (typeof record.status !== 'string') return undefined
  return {
    status: record.status,
    code: typeof record.code === 'string' ? record.code : undefined,
    referrerTradingAccount:
      typeof record.referrerTradingAccount === 'string'
        ? record.referrerTradingAccount
        : undefined,
    referrerDiscordUsername:
      typeof record.referrerDiscordUsername === 'string'
        ? record.referrerDiscordUsername
        : undefined,
    referrerPartnerLabel:
      typeof record.referrerPartnerLabel === 'string'
        ? record.referrerPartnerLabel
        : undefined,
    reason: typeof record.reason === 'string' ? record.reason : undefined,
  }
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
    referral: parseReferralResult(record.referral),
  }
}

function createSignal(timeoutMs: number, signal?: AbortSignal): AbortSignal {
  const timeoutSignal = AbortSignal.timeout(timeoutMs)
  return signal ? AbortSignal.any([signal, timeoutSignal]) : timeoutSignal
}

export async function fetchReferralCodePreview(
  rawCode: string,
  signal?: AbortSignal,
): Promise<ReferralPreviewFetchResult> {
  const code = normalizeReferralCode(rawCode)
  if (!code) return { status: 'invalid' }

  try {
    const response = await fetch(
      `${getScopedApiBaseUrl('perps')}/referrals/codes/${encodeURIComponent(code)}`,
      {
        method: 'GET',
        credentials: 'omit',
        cache: 'no-store',
        signal: createSignal(REFERRAL_PREVIEW_TIMEOUT_MS, signal),
      },
    )
    if (response.status === 404 || response.status === 400) {
      return { status: 'invalid' }
    }
    if (!response.ok) {
      return { status: 'unavailable' }
    }
    const payload: unknown = await response.json().catch(() => null)
    const data =
      payload && typeof payload === 'object' && 'data' in payload
        ? payload.data
        : payload
    if (!data || typeof data !== 'object') {
      return { status: 'unavailable' }
    }
    const record = data as Record<string, unknown>
    if (
      typeof record.code !== 'string' ||
      typeof record.referrerTradingAccount !== 'string'
    ) {
      return { status: 'unavailable' }
    }
    return {
      status: 'ready',
      preview: {
        code: record.code,
        source: record.source === 'partner' ? 'partner' : 'self_service',
        partnerLabel: typeof record.partnerLabel === 'string' ? record.partnerLabel : null,
        referrerTradingAccount: record.referrerTradingAccount,
        referrerDiscordUsername:
          typeof record.referrerDiscordUsername === 'string'
            ? record.referrerDiscordUsername
            : null,
        referrerTier: typeof record.referrerTier === 'string' ? record.referrerTier : null,
      },
    }
  } catch {
    return { status: 'unavailable' }
  }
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
      signal: createSignal(REQUEST_TIMEOUT_MS, signal),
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
  const normalizedCode = input.referralCode ? normalizeReferralCode(input.referralCode) : null
  const body: Record<string, unknown> = {
    walletAddress: wallet,
    termsVersion,
    signedAt: input.signedAt,
    signature: input.signature.trim().toLowerCase(),
  }
  if (normalizedCode && typeof input.chainId === 'number' && input.chainId > 0) {
    body.chainId = input.chainId
    body.referralCode = normalizedCode
  }
  const response = await fetch(
    `${getScopedApiBaseUrl('perps')}/legal/terms-acceptance`,
    {
      method: 'POST',
      credentials: 'omit',
      cache: 'no-store',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(body),
      signal: createSignal(REQUEST_TIMEOUT_MS, signal),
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
