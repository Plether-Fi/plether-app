import { useQuery } from '@tanstack/react-query'
import { InsightsApiError } from './client'
import type { Tier } from '../divisions/rules'
import { resolvePerpsChain } from '../utils/chain'

const API_ROOT = '/api/insights/v1'
const REQUEST_TIMEOUT_MS = 20_000

export interface ReferralCodeSummary {
  code: string
  source: 'self_service' | 'partner'
  active: boolean
  partnerLabel: string | null
  eligibleTier: Tier | null
  eligibleWeekStart: number | null
  createdAt: string
}

export interface ReferralEligibilityPayload {
  ownerAddress: string
  tradingAccount: string | null
  currentTier: Tier | null
  eligible: boolean
  requiredTier: Tier
  divisionsDiscontinued: boolean
  codes: ReferralCodeSummary[]
}

export interface CreateReferralCodeResponse {
  code: string
  source: 'self_service' | 'partner'
  tradingAccount: string
  eligibleTier: Tier | null
  eligibleWeekStart: number | null
  createdAt: string
  codes: ReferralCodeSummary[]
}

export interface WalletReferredBySummary {
  tradingAccount: string
  discordUsername: string | null
  partnerLabel: string | null
  currentTier: Tier | null
  code: string
  assignedAt: string
}

export interface WalletReferralItemSummary {
  tradingAccount: string
  discordUsername: string | null
  currentTier: Tier | null
  hasTraded: boolean
  code: string
  assignedAt: string
}

export interface WalletReferralsPayload {
  account: string
  divisionsDiscontinued: boolean
  referredBy: WalletReferredBySummary | null
  affiliate: {
    eligible: boolean
    requiredTier: Tier
    currentTier: Tier | null
    codes: ReferralCodeSummary[]
    totalReferred: number
    activeReferred: number
    rankedReferred: number
  }
  referrals: {
    items: WalletReferralItemSummary[]
    total: number
    limit: number
    offset: number
  }
}

export interface ReferralOverviewPayload {
  divisionsDiscontinued: boolean
  totalReferrers: number
  totalReferredWallets: number
  activeReferredTraders: number
  rankedReferredTraders: number
  silverEligibleWallets: number
}

export interface ReferralLeaderboardEntry {
  rank: number
  tradingAccount: string
  discordUsername: string | null
  partnerLabel: string | null
  currentTier: Tier | null
  codes: string[]
  hasPartnerCode: boolean
  referredCount: number
  activeReferredCount: number
  rankedReferredCount: number
  latestReferralAt: string | null
}

export interface ReferralLeaderboardPayload {
  divisionsDiscontinued: boolean
  rankingMetric: string
  items: ReferralLeaderboardEntry[]
  total: number
  limit: number
  offset: number
}

export interface RecentReferralEntry {
  refereeTradingAccount: string
  refereeDiscordUsername: string | null
  refereeTier: Tier | null
  refereeHasTraded: boolean
  referrerTradingAccount: string
  referrerDiscordUsername: string | null
  referrerPartnerLabel: string | null
  referrerTier: Tier | null
  code: string
  assignedAt: string
}

export interface RecentReferralsPayload {
  divisionsDiscontinued: boolean
  items: RecentReferralEntry[]
  total: number
  limit: number
  offset: number
}

export interface AffiliateLinkTarget {
  id: 'landing' | 'app' | 'insights' | 'short'
  label: string
  description: string
  url: string
}

export function formatIsoUtcSeconds(epochSeconds: number): string {
  return new Date(epochSeconds * 1000).toISOString().replace('.000Z', 'Z')
}

/**
 * Produces the exact canonical EIP-191 personal_sign message verified by
 * Plether.Referrals.renderReferralCodeMessage.
 */
export function buildReferralCodeGenerationMessage(
  chainId: number,
  ownerAddress: string,
  signedAtEpochSeconds: number,
): string {
  const wallet = ownerAddress.trim().toLowerCase()
  return [
    'Plether Referral Program Code Generation',
    '',
    `Wallet: ${wallet}`,
    `Chain ID: ${String(chainId)}`,
    'Action: Generate permanent affiliate referral code',
    `Signed At: ${formatIsoUtcSeconds(signedAtEpochSeconds)}`,
    '',
    'This signature is offchain and does not trigger a blockchain transaction or cost gas.',
  ].join('\n')
}

export function buildAffiliateLinks(code: string, chainId?: number | null): AffiliateLinkTarget[] {
  const chain = resolvePerpsChain(chainId)
  const encoded = encodeURIComponent(code)
  const insightsOrigin = chain.isTestnet
    ? 'https://insights.sepolia.plether.com'
    : 'https://insights.plether.com'

  if (chain.isTestnet) {
    return [
      {
        id: 'app',
        label: 'Trading App (Sepolia)',
        description: 'Direct link to Arbitrum Sepolia trading app',
        url: `${chain.tradeAppUrl}/?ref=${encoded}`,
      },
      {
        id: 'insights',
        label: 'Insights (Sepolia)',
        description: 'Direct link to Sepolia Insights portal',
        url: `${insightsOrigin}/?ref=${encoded}`,
      },
    ]
  }

  return [
    {
      id: 'landing',
      label: 'Main Page',
      description: 'plether.com landing page (cookie persists to App & Insights)',
      url: `https://plether.com/?ref=${encoded}`,
    },
    {
      id: 'short',
      label: 'Short Link',
      description: 'Compact shareable link on plether.com',
      url: `https://plether.com/r/${encoded}`,
    },
    {
      id: 'app',
      label: 'Trading App',
      description: 'Direct link to app.plether.com',
      url: `${chain.tradeAppUrl}/?ref=${encoded}`,
    },
    {
      id: 'insights',
      label: 'Insights',
      description: 'Direct link to insights.plether.com',
      url: `${insightsOrigin}/?ref=${encoded}`,
    },
  ]
}

async function requestInsightsEnvelope<T>(
  path: string,
  init: RequestInit = {},
): Promise<T> {
  const controller = new AbortController()
  const timer = globalThis.setTimeout(() => { controller.abort() }, REQUEST_TIMEOUT_MS)
  try {
    const headers = new Headers(init.headers)
    if (!headers.has('Accept')) {
      headers.set('Accept', 'application/json')
    }
    const response = await fetch(`${API_ROOT}${path}`, {
      ...init,
      signal: controller.signal,
      headers,
    })
    const payload = (await response.json().catch(() => null)) as
      | { data?: T; error?: { code?: string; message?: string; details?: Record<string, unknown> } }
      | null
    if (!response.ok) {
      throw new InsightsApiError(
        payload?.error?.message ?? 'Referral data is temporarily unavailable.',
        response.status,
        payload?.error?.code ?? 'REFERRALS_REQUEST_FAILED',
      )
    }
    if (payload?.data === undefined) {
      throw new InsightsApiError('Malformed referral response.', 502, 'INVALID_RESPONSE')
    }
    return payload.data
  } finally {
    globalThis.clearTimeout(timer)
  }
}

export async function generateReferralCode(input: {
  ownerAddress: string
  chainId: number
  signedAt: number
  signature: string
}): Promise<CreateReferralCodeResponse> {
  return requestInsightsEnvelope<CreateReferralCodeResponse>('/referrals/codes', {
    method: 'POST',
    cache: 'no-store',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({
      ownerAddress: input.ownerAddress.trim().toLowerCase(),
      chainId: input.chainId,
      signedAt: input.signedAt,
      signature: input.signature.trim().toLowerCase(),
    }),
  })
}

export function useReferralEligibility(ownerAddress: string | null | undefined) {
  const normalized = ownerAddress?.trim().toLowerCase() ?? ''
  return useQuery({
    queryKey: ['insights', 'referrals', 'eligibility', normalized],
    enabled: /^0x[0-9a-f]{40}$/.test(normalized),
    queryFn: () =>
      requestInsightsEnvelope<ReferralEligibilityPayload>(
        `/referrals/eligibility?ownerAddress=${encodeURIComponent(normalized)}`,
        { cache: 'no-store' },
      ),
    staleTime: 15_000,
  })
}

export function useWalletReferrals(
  address: string | null | undefined,
  options: { limit?: number; offset?: number } = {},
) {
  const normalized = address?.trim().toLowerCase() ?? ''
  const limit = options.limit ?? 25
  const offset = options.offset ?? 0
  return useQuery({
    queryKey: ['insights', 'referrals', 'wallet', normalized, limit, offset],
    enabled: /^0x[0-9a-f]{40}$/.test(normalized),
    queryFn: () =>
      requestInsightsEnvelope<WalletReferralsPayload>(
        `/wallets/${normalized}/referrals?limit=${String(limit)}&offset=${String(offset)}`,
      ),
    staleTime: 15_000,
  })
}

export function useReferralsOverview() {
  return useQuery({
    queryKey: ['insights', 'referrals', 'overview'],
    queryFn: () => requestInsightsEnvelope<ReferralOverviewPayload>('/referrals/overview'),
    staleTime: 15_000,
  })
}

export function useReferralsLeaderboard(options: {
  limit?: number
  offset?: number
  q?: string
} = {}) {
  const limit = options.limit ?? 25
  const offset = options.offset ?? 0
  const q = options.q?.trim() ?? ''
  const params = new URLSearchParams({
    limit: String(limit),
    offset: String(offset),
  })
  if (q) params.set('q', q)
  return useQuery({
    queryKey: ['insights', 'referrals', 'leaderboard', limit, offset, q],
    queryFn: () =>
      requestInsightsEnvelope<ReferralLeaderboardPayload>(
        `/referrals/leaderboard?${params.toString()}`,
      ),
    staleTime: 15_000,
  })
}

export function useRecentReferrals(options: { limit?: number; offset?: number } = {}) {
  const limit = options.limit ?? 25
  const offset = options.offset ?? 0
  return useQuery({
    queryKey: ['insights', 'referrals', 'recent', limit, offset],
    queryFn: () =>
      requestInsightsEnvelope<RecentReferralsPayload>(
        `/referrals/recent?limit=${String(limit)}&offset=${String(offset)}`,
      ),
    staleTime: 15_000,
  })
}
