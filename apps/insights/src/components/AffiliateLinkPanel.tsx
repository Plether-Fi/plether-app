import { useCallback, useLayoutEffect, useRef, useState } from 'react'
import { useQueryClient } from '@tanstack/react-query'
import { Link } from 'react-router-dom'
import {
  buildAffiliateLinks,
  buildReferralCodeGenerationMessage,
  generateReferralCode,
  useReferralEligibility,
  type AffiliateLinkTarget,
  type ReferralCodeSummary,
} from '../api/referrals'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'
import { CopyButton } from './ActionButtons'
import { SlidingGroup } from './SlidingGroup'
import { StatusPill } from './StatusPill'
import { ErrorState, LoadingState, Panel } from './ui'

interface AffiliateLinkPanelProps {
  chainId?: number | null
}

function CodeLinkRow({ code, chainId }: { code: ReferralCodeSummary; chainId?: number | null }) {
  const links = buildAffiliateLinks(code.code, chainId)
  const [selectedTarget, setSelectedTarget] = useState<AffiliateLinkTarget['id']>(
    links[0]?.id ?? 'app',
  )
  const activeIndex = Math.max(
    0,
    links.findIndex((l) => l.id === selectedTarget),
  )
  const activeLink = links[activeIndex] ?? links[0]
  const linkPreview = usePanelSlide(activeIndex)

  return (
    <div className="space-y-3 border border-brand-border/25 bg-app-bg/70 p-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div className="flex flex-wrap items-center gap-2">
          <span className="font-mono text-base font-semibold text-brand-peach">{code.code}</span>
          <CopyButton value={code.code} />
          {code.source === 'partner' ? (
            <StatusPill
              tone="live"
              label={code.partnerLabel ? `Partner · ${code.partnerLabel}` : 'Partner code'}
            />
          ) : null}
          {!code.active ? <StatusPill tone="blocked" label="Paused" /> : null}
        </div>
        {code.eligibleTier ? (
          <span className="font-mono text-xs text-content-tertiary">
            Earned at {code.eligibleTier}
          </span>
        ) : null}
      </div>

      {code.active ? (
        <div className="space-y-2.5">
          <SlidingGroup
            className="flex flex-wrap items-center gap-1.5"
            role="group"
            aria-label="Affiliate link destination"
          >
            {links.map((target) => {
              const isSelected = target.id === activeLink.id
              return (
                <button
                  key={target.id}
                  type="button"
                  aria-pressed={isSelected}
                  onClick={() => { setSelectedTarget(target.id) }}
                  className={`min-h-control min-w-touch cursor-pointer border px-3 py-1.5 text-xs font-semibold transition-colors max-lg:min-h-touch ${
                    isSelected
                      ? 'border-transparent text-brand-peach'
                      : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                  }`}
                >
                  {target.label}
                </button>
              )
            })}
          </SlidingGroup>

          <div ref={linkPreview} className="space-y-2">
            <div className="flex flex-wrap items-center justify-between gap-2 border border-brand-border/25 bg-surface-panel px-3 py-2">
              <code className="min-w-0 break-all font-mono text-xs text-content-primary sm:text-sm">
                {activeLink.url}
              </code>
              <CopyButton value={activeLink.url} />
            </div>
            <p className="text-xs text-content-tertiary">{activeLink.description}</p>
          </div>
        </div>
      ) : null}
    </div>
  )
}

export function AffiliateLinkPanel({ chainId }: AffiliateLinkPanelProps) {
  const queryClient = useQueryClient()
  const chain = resolvePerpsChain(chainId)
  const wallet = useRegistrationWallet()
  const address = wallet.connectedAddress
  const isConnected = Boolean(wallet.isConnected && address)

  const normalizedOwner = isConnected && address ? address.toLowerCase() : null
  const eligibilityQuery = useReferralEligibility(normalizedOwner)

  const [generating, setGenerating] = useState(false)
  const [actionError, setActionError] = useState<string | null>(null)
  const activeOwnerRef = useRef<string | null>(normalizedOwner)
  useLayoutEffect(() => {
    activeOwnerRef.current = normalizedOwner
  }, [normalizedOwner])

  const handleGenerate = useCallback(async () => {
    if (!address || !normalizedOwner || !wallet.signMessage || generating) return
    setActionError(null)
    setGenerating(true)
    try {
      const signedAt = Math.floor(Date.now() / 1000)
      const message = buildReferralCodeGenerationMessage(chain.chainId, normalizedOwner, signedAt)
      const signature = await wallet.signMessage(message)
      if (activeOwnerRef.current !== normalizedOwner) return
      await generateReferralCode({
        ownerAddress: normalizedOwner,
        chainId: chain.chainId,
        signedAt,
        signature,
      })
      if (activeOwnerRef.current !== normalizedOwner) return
      await Promise.all([
        queryClient.invalidateQueries({ queryKey: ['insights', 'referrals', 'eligibility', normalizedOwner] }),
        queryClient.invalidateQueries({ queryKey: ['insights', 'referrals', 'overview'] }),
        queryClient.invalidateQueries({ queryKey: ['insights', 'referrals', 'leaderboard'] }),
      ])
    } catch (error: unknown) {
      if (activeOwnerRef.current !== normalizedOwner) return
      setActionError(
        error instanceof Error
          ? error.message
          : 'Could not generate your affiliate code. Try again.',
      )
    } finally {
      if (activeOwnerRef.current === normalizedOwner) {
        setGenerating(false)
      }
    }
  }, [address, chain.chainId, generating, normalizedOwner, queryClient, wallet])

  const eligibility = eligibilityQuery.data
  const codes = eligibility?.codes ?? []
  const hasSelfServiceCode = codes.some((c) => c.source === 'self_service')
  const canGenerateSelfService = Boolean(eligibility?.eligible && !hasSelfServiceCode)

  return (
    <Panel className="space-y-5 p-5 sm:p-6">
      <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-start">
        <div>
          <p className="text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
            Your Affiliate Link
          </p>
          <h2 className="mt-1 text-xl font-semibold text-content-primary">
            Generate &amp; share across plether.com
          </h2>
          <p className="mt-1 max-w-2xl text-sm text-content-secondary">
            Traders who earn <strong className="text-content-primary">Silver</strong> division or
            higher can generate a permanent affiliate code. Once generated, your code stays active
            forever and tracks signups across the Main Page, Trading App, and Insights.
          </p>
        </div>

        {isConnected && normalizedOwner ? (
          <div className="flex flex-wrap items-center gap-2">
            {wallet.wallets.length > 1 ? (
              <select
                aria-label="Select connected owner wallet"
                value={normalizedOwner}
                onChange={(e) => { wallet.selectWallet(e.target.value) }}
                className="border border-brand-border/35 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-primary"
              >
                {wallet.wallets.map((w) => (
                  <option key={w.address} value={w.address.toLowerCase()}>
                    {w.label} ({shortAddress(w.address)})
                  </option>
                ))}
              </select>
            ) : (
              <span className="border border-brand-border/25 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-secondary">
                Owner: {shortAddress(normalizedOwner)}
              </span>
            )}
          </div>
        ) : null}
      </div>

      {!isConnected || !normalizedOwner ? (
        <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/60 p-4">
          <div className="space-y-1">
            <p className="text-sm font-semibold text-content-primary">
              Connect your owner wallet to check Silver eligibility or view your affiliate links
            </p>
            <p className="text-xs text-content-secondary">
              Uses the same wallet or Privy login (Email, Google, Passkey) as {chain.tradeAppUrl.replace(/^https?:\/\//, '')}.
            </p>
          </div>
          {wallet.configured ? (
            <button
              type="button"
              disabled={!wallet.ready || wallet.isSelecting}
              onClick={() => { wallet.connect() }}
              className="border primary-action px-4 py-2 text-sm font-semibold transition-colors disabled:opacity-50"
            >
              {wallet.isSelecting ? 'Connecting…' : 'Connect wallet'}
            </button>
          ) : (
            <span className="font-mono text-xs text-content-tertiary">
              Wallet login not configured in this preview
            </span>
          )}
        </div>
      ) : eligibilityQuery.isLoading ? (
        <LoadingState rows={3} />
      ) : eligibilityQuery.isError ? (
        <ErrorState
          title="Eligibility unavailable"
          message={
            eligibilityQuery.error instanceof Error
              ? eligibilityQuery.error.message
              : 'Could not load your referral eligibility right now.'
          }
          onRetry={() => { void eligibilityQuery.refetch() }}
        />
      ) : eligibility ? (
        <div className="space-y-4">
          <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/60 p-4">
            <div className="space-y-1">
              <p className="text-xs text-content-tertiary">Resolved Kernel Trading Account</p>
              {eligibility.tradingAccount ? (
                <div className="flex flex-wrap items-center gap-2">
                  <Link
                    to={`/wallets/${eligibility.tradingAccount}?tab=referrals`}
                    className="font-mono text-sm font-semibold text-brand-peach hover:underline"
                  >
                    {eligibility.tradingAccount}
                  </Link>
                  <CopyButton value={eligibility.tradingAccount} />
                </div>
              ) : (
                <p className="text-xs text-content-secondary">
                  No Kernel Trading Account resolved yet.
                </p>
              )}
            </div>

            <div className="space-y-1 sm:text-right">
              <p className="text-xs text-content-tertiary">Current published badge</p>
              <CurrentBadge
                tier={eligibility.currentTier ?? undefined}
                loading={false}
                unavailable={false}
              />
            </div>
          </div>

          {codes.length > 0 ? (
            <div className="space-y-3">
              {codes.map((code) => (
                <CodeLinkRow key={code.code} code={code} chainId={chain.chainId} />
              ))}
              {eligibility.tradingAccount ? (
                <div className="flex flex-wrap items-center justify-between gap-2 pt-1 text-xs">
                  <span className="text-content-secondary">
                    New users who connect a wallet and sign Terms after visiting any of your links
                    are permanently assigned to your Trading Account once verified.
                  </span>
                  <Link
                    to={`/wallets/${eligibility.tradingAccount}?tab=referrals`}
                    className="font-semibold text-brand-peach hover:underline"
                  >
                    Inspect your referrals →
                  </Link>
                </div>
              ) : null}
            </div>
          ) : null}

          {canGenerateSelfService ? (
            <div className="flex flex-wrap items-center justify-between gap-4 border border-positive/35 bg-positive/5 p-4">
              <div className="space-y-1">
                <p className="text-sm font-semibold text-content-primary">
                  Silver+ Division unlocked — ready to generate your permanent code
                </p>
                <p className="text-xs text-content-secondary">
                  Requires one free offchain EIP-191 signature from your owner wallet (no gas).
                  Once created, your code stays active forever even if your tier changes later.
                </p>
              </div>
              <button
                type="button"
                disabled={generating}
                onClick={() => { void handleGenerate() }}
                className="border primary-action px-4 py-2 text-sm font-semibold transition-colors disabled:opacity-50"
              >
                {generating ? 'Signing & generating…' : 'Generate affiliate link'}
              </button>
            </div>
          ) : !hasSelfServiceCode && codes.length === 0 ? (
            <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/40 p-4">
              <div className="space-y-1">
                <p className="text-sm font-semibold text-content-primary">
                  Reach Silver division to unlock self-service affiliate links
                </p>
                <p className="text-xs text-content-secondary">
                  Finish a qualifying week in the top 50% of profitable traders after Monday
                  publication to unlock permanent code generation.
                </p>
              </div>
              <div className="flex flex-wrap items-center gap-3 text-xs font-semibold">
                <Link
                  to="/divisions"
                  className="border border-brand-border/40 px-3 py-2 text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach"
                >
                  View Divisions
                </Link>
                <a
                  href={chain.tradeAppUrl}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="inline-flex items-center border primary-action px-3 py-2 transition-colors"
                >
                  Trade on Plether ↗
                </a>
              </div>
            </div>
          ) : null}

          {actionError ? (
            <div role="alert" className="border border-brand-orange/50 bg-brand-orange/10 px-4 py-2.5 text-xs text-content-primary">
              {actionError}
            </div>
          ) : null}
        </div>
      ) : null}

      {wallet.error ? (
        <div role="alert" className="border border-brand-orange/50 bg-brand-orange/10 px-4 py-2.5 text-xs text-content-primary">
          {wallet.error}
        </div>
      ) : null}
    </Panel>
  )
}
