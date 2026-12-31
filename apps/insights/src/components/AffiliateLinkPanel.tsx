import { useState } from 'react'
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
import { useCatalog } from '../i18n'
import { codeFailure, useMessages } from '../i18n/referrals'
import results from '../i18n/results/en.json'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { useSigningGuard } from '../wallet/useSigningGuard'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'
import { CopyButton } from './ActionButtons'
import { SlidingGroup } from './SlidingGroup'
import { StatusPill } from './StatusPill'
import { ErrorState, LoadingState, Panel } from './ui'

interface AffiliateLinkPanelProps {
  chainId?: number | null
}

function CodeLinkRow({ code, chainId }: { code: ReferralCodeSummary; chainId?: number | null }) {
  const { t } = useMessages()
  const { t: result } = useCatalog(results)
  const { isTestnet } = resolvePerpsChain(chainId)
  const destination = ({ id }: AffiliateLinkTarget) =>
    isTestnet && id === 'app' ? 'appSepolia' : isTestnet && id === 'insights' ? 'insightsSepolia' : id
  const links = buildAffiliateLinks(code.code, chainId)
  const [selectedTarget, setSelectedTarget] = useState<AffiliateLinkTarget['id']>(links[0]?.id ?? 'app')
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
          <span dir="ltr" className="font-mono text-base font-semibold text-brand-peach">
            {code.code}
          </span>
          <CopyButton value={code.code} />
          {code.source === 'partner' ? (
            <StatusPill
              tone="live"
              label={
                code.partnerLabel
                  ? t('referrals.link.partner', { partner: code.partnerLabel })
                  : t('referrals.link.partnerCode')
              }
            />
          ) : null}
          {!code.active ? <StatusPill tone="blocked" label={t('referrals.link.paused')} /> : null}
        </div>
        {code.eligibleTier ? (
          <span className="font-mono text-xs text-content-tertiary">
            {t('referrals.link.tier', { tier: result('results.tier', { tier: code.eligibleTier }) })}
          </span>
        ) : null}
      </div>

      {code.active ? (
        <div className="space-y-2.5">
          <SlidingGroup
            className="flex flex-wrap items-center gap-1.5"
            role="group"
            aria-label={t('referrals.link.destination')}
          >
            {links.map((target) => {
              const isSelected = target.id === activeLink.id
              return (
                <button
                  key={target.id}
                  type="button"
                  aria-pressed={isSelected}
                  onClick={() => {
                    setSelectedTarget(target.id)
                  }}
                  className={`min-h-control min-w-touch cursor-pointer border px-3 py-1.5 text-xs font-semibold transition-colors max-lg:min-h-touch ${
                    isSelected
                      ? 'border-transparent text-brand-peach'
                      : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                  }`}
                >
                  {t(`referrals.link.${destination(target)}`)}
                </button>
              )
            })}
          </SlidingGroup>

          <div ref={linkPreview} className="space-y-2">
            <div className="flex flex-wrap items-center justify-between gap-2 border border-brand-border/25 bg-surface-panel px-3 py-2">
              <code dir="ltr" className="min-w-0 break-all font-mono text-xs text-content-primary sm:text-sm">
                {activeLink.url}
              </code>
              <CopyButton value={activeLink.url} />
            </div>
            <p className="text-xs text-content-tertiary">{t(`referrals.description.${destination(activeLink)}`)}</p>
          </div>
        </div>
      ) : null}
    </div>
  )
}

export function AffiliateLinkPanel({ chainId }: AffiliateLinkPanelProps) {
  const chain = resolvePerpsChain(chainId)
  const wallet = useRegistrationWallet()
  const address = wallet.connectedAddress
  const isConnected = Boolean(wallet.isConnected && address)

  const normalizedOwner = isConnected && address ? address.toLowerCase() : null
  // Scope pending signatures and selected links to the owner and chain, never the language.
  return (
    <OwnerLinks
      key={`${String(chain.chainId)}:${normalizedOwner ?? ''}`}
      wallet={wallet}
      chain={chain}
      normalizedOwner={normalizedOwner}
    />
  )
}

function OwnerLinks({
  wallet,
  chain,
  normalizedOwner,
}: {
  wallet: ReturnType<typeof useRegistrationWallet>
  chain: ReturnType<typeof resolvePerpsChain>
  normalizedOwner: string | null
}) {
  const { t, rich, fmt, error } = useMessages()
  const { t: result } = useCatalog(results)
  const queryClient = useQueryClient()
  const eligibilityQuery = useReferralEligibility(normalizedOwner)

  const [generating, setGenerating] = useState(false)
  const [actionError, setActionError] = useState<ReturnType<typeof codeFailure> | null>(null)
  const startAttempt = useSigningGuard(normalizedOwner ?? undefined, chain.chainId, wallet.ready && !wallet.isSelecting)

  async function handleGenerate() {
    if (!normalizedOwner || !wallet.signMessage || generating || wallet.isSelecting || !wallet.ready) return
    setActionError(null)
    setGenerating(true)
    try {
      const assertCurrentWallet = startAttempt()
      const signedAt = Math.floor(Date.now() / 1000)
      const message = buildReferralCodeGenerationMessage(chain.chainId, normalizedOwner, signedAt)
      const signature = await wallet.signMessage(message)
      assertCurrentWallet()
      await generateReferralCode({
        ownerAddress: normalizedOwner,
        chainId: chain.chainId,
        signedAt,
        signature,
      })
      await Promise.all([
        queryClient.invalidateQueries({ queryKey: ['insights', 'referrals', 'eligibility', normalizedOwner] }),
        queryClient.invalidateQueries({ queryKey: ['insights', 'referrals', 'overview'] }),
        queryClient.invalidateQueries({ queryKey: ['insights', 'referrals', 'leaderboard'] }),
      ])
    } catch (error: unknown) {
      setActionError(codeFailure(error))
    } finally {
      setGenerating(false)
    }
  }

  const eligibility = eligibilityQuery.data
  const codes = eligibility?.codes ?? []
  const hasSelfServiceCode = codes.some((c) => c.source === 'self_service')
  const canGenerateSelfService = Boolean(eligibility?.eligible && !hasSelfServiceCode)

  return (
    <Panel className="space-y-5 wrap-anywhere p-5 sm:p-6">
      <div className="flex flex-col justify-between gap-3 lg:flex-row lg:items-start">
        <div>
          <p className="text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
            {t('referrals.generate.label')}
          </p>
          <h2 className="mt-1 text-xl font-semibold text-content-primary">{t('referrals.generate.title')}</h2>
          <p className="mt-1 max-w-2xl text-sm text-content-secondary">
            {rich('referrals.generate.explain', {
              silver: <strong className="text-content-primary">{result('results.tier', { tier: 'Silver' })}</strong>,
            })}
          </p>
        </div>

        {normalizedOwner ? (
          <div className="flex flex-wrap items-center gap-2">
            {wallet.wallets.length > 1 ? (
              <select
                aria-label={t('referrals.owner.select')}
                value={normalizedOwner}
                onChange={(e) => {
                  wallet.selectWallet(e.target.value)
                }}
                className="min-h-control min-w-0 max-w-full border border-brand-border/35 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-primary max-lg:min-h-touch"
              >
                {wallet.wallets.map((w) => (
                  <option key={w.address} value={w.address.toLowerCase()}>
                    {w.label} ({shortAddress(w.address)})
                  </option>
                ))}
              </select>
            ) : (
              <span className="border border-brand-border/25 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-secondary">
                {rich('referrals.owner.active', { address: <bdi dir="ltr">{shortAddress(normalizedOwner)}</bdi> })}
              </span>
            )}
          </div>
        ) : null}
      </div>

      {!normalizedOwner ? (
        <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/60 p-4">
          <div className="space-y-1">
            <p className="text-sm font-semibold text-content-primary">{t('referrals.owner.explain')}</p>
            <p className="text-xs text-content-secondary">
              {rich('referrals.owner.login', {
                host: <bdi dir="ltr">{chain.tradeAppUrl.replace(/^https?:\/\//, '')}</bdi>,
              })}
            </p>
          </div>
          {wallet.configured ? (
            <button
              type="button"
              disabled={!wallet.ready || wallet.isSelecting}
              onClick={() => {
                wallet.connect()
              }}
              className="min-h-control border primary-action px-4 py-2 text-sm font-semibold transition-colors disabled:opacity-50 max-lg:min-h-touch"
            >
              {wallet.isSelecting ? t('referrals.owner.connecting') : t('referrals.owner.connect')}
            </button>
          ) : (
            <span className="font-mono text-xs text-content-tertiary">{t('referrals.owner.unconfigured')}</span>
          )}
        </div>
      ) : eligibilityQuery.isLoading ? (
        <LoadingState rows={3} />
      ) : eligibilityQuery.isError ? (
        <ErrorState
          title={t('referrals.owner.unavailable')}
          message={error(eligibilityQuery.error, t('referrals.owner.error'))}
          onRetry={() => {
            void eligibilityQuery.refetch()
          }}
        />
      ) : eligibility ? (
        <div className="space-y-4">
          <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/60 p-4">
            <div className="space-y-1">
              <p className="text-xs text-content-tertiary">{t('referrals.owner.account')}</p>
              {eligibility.tradingAccount ? (
                <div className="flex flex-wrap items-center gap-2">
                  <Link
                    to={`/wallets/${eligibility.tradingAccount}?tab=referrals`}
                    dir="ltr"
                    className="min-w-0 font-mono text-sm font-semibold text-brand-peach hover:underline"
                  >
                    {eligibility.tradingAccount}
                  </Link>
                  <CopyButton value={eligibility.tradingAccount} />
                </div>
              ) : (
                <p className="text-xs text-content-secondary">{t('referrals.owner.unresolved')}</p>
              )}
            </div>

            <div className="space-y-1 sm:text-end">
              <p className="text-xs text-content-tertiary">{t('referrals.owner.badge')}</p>
              <CurrentBadge tier={eligibility.currentTier ?? undefined} loading={false} unavailable={false} />
            </div>
          </div>

          {codes.length > 0 ? (
            <div className="space-y-3">
              {codes.map((code) => (
                <CodeLinkRow key={code.code} code={code} chainId={chain.chainId} />
              ))}
              {eligibility.tradingAccount ? (
                <div className="flex flex-wrap items-center justify-between gap-2 pt-1 text-xs">
                  <span className="text-content-secondary">{t('referrals.owner.assigned')}</span>
                  <Link
                    to={`/wallets/${eligibility.tradingAccount}?tab=referrals`}
                    className="inline-flex items-center font-semibold text-brand-peach hover:underline max-lg:min-h-touch"
                  >
                    {t('referrals.owner.inspect')}
                  </Link>
                </div>
              ) : null}
            </div>
          ) : null}

          {canGenerateSelfService ? (
            <div className="flex flex-wrap items-center justify-between gap-4 border border-positive/35 bg-positive/5 p-4">
              <div className="space-y-1">
                <p className="text-sm font-semibold text-content-primary">{t('referrals.generate.ready')}</p>
                <p className="text-xs text-content-secondary">{t('referrals.generate.signature')}</p>
              </div>
              <button
                type="button"
                disabled={generating || !wallet.ready || wallet.isSelecting || !wallet.signMessage}
                onClick={() => {
                  void handleGenerate()
                }}
                className="min-h-control border primary-action px-4 py-2 text-sm font-semibold transition-colors disabled:opacity-50 max-lg:min-h-touch"
              >
                {generating ? t('referrals.generate.pending') : t('referrals.generate.action')}
              </button>
            </div>
          ) : !hasSelfServiceCode && codes.length === 0 ? (
            <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/40 p-4">
              <div className="space-y-1">
                <p className="text-sm font-semibold text-content-primary">{t('referrals.generate.locked')}</p>
                <p className="text-xs text-content-secondary">
                  {t('referrals.generate.qualify', { percent: fmt.percent(50, 0) })}
                </p>
              </div>
              <div className="flex flex-wrap items-center gap-3 text-xs font-semibold">
                <Link
                  to="/divisions"
                  className="inline-flex min-h-control items-center border border-brand-border/40 px-3 py-2 text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach max-lg:min-h-touch"
                >
                  {t('referrals.generate.divisions')}
                </Link>
                <a
                  href={chain.tradeAppUrl}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="inline-flex min-h-control items-center border primary-action px-3 py-2 transition-colors max-lg:min-h-touch"
                >
                  {t('referrals.generate.trade')}
                </a>
              </div>
            </div>
          ) : null}

          {actionError ? (
            <div
              role="alert"
              className="border border-brand-orange/50 bg-brand-orange/10 px-4 py-2.5 text-xs text-content-primary"
            >
              {t(actionError.id, { seconds: actionError.seconds })}
            </div>
          ) : null}
        </div>
      ) : null}

      {wallet.error ? (
        <div
          role="alert"
          className="border border-brand-orange/50 bg-brand-orange/10 px-4 py-2.5 text-xs text-content-primary"
        >
          {wallet.error}
        </div>
      ) : null}
    </Panel>
  )
}
