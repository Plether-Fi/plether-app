import { QueryClientContext } from '@tanstack/react-query'
import { useContext, useEffect, useId, useMemo, useState, type KeyboardEvent } from 'react'
import { Link, useInRouterContext } from 'react-router-dom'
import { trackInteraction } from '../analytics/client'
import { useReferralEligibility, type ReferralCodeSummary } from '../api/referrals'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { macroCardText } from '../macro/macroCardSvg.js'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'
import {
  appendReferralToShareUrl,
  buildShareCardSvg,
  buildShareTweetUrl,
  normalizeShareCardReferralCode,
  renderShareCardPng,
  shareCardFilename,
  svgToDataUrl,
  type ShareCardData,
} from '../utils/shareCard'
import { Modal } from './Modal'
import type { ShareCardOption } from './ShareCardModal'
import { SlidingGroup } from './SlidingGroup'

interface ShareCardDialogProps {
  cards: ShareCardOption[]
  initialCardId?: string
  shareUrl?: string
  disabledReason?: string | null
  referralCodes?: ReferralCodeSummary[]
  defaultIncludeReferral?: boolean
  isOpen: boolean
  onClose: () => void
}

interface ConnectedReferralState {
  isConnected: boolean
  eligible: boolean
  codes: ReferralCodeSummary[]
}

const EMPTY_CONNECTED_REFERRAL_STATE: ConnectedReferralState = {
  isConnected: false,
  eligible: false,
  codes: [],
}

function isMacroShareCard(data: ShareCardData): data is Extract<ShareCardData, { kind: 'macro_matrix' | 'macro_recap' }> {
  return data.kind === 'macro_matrix' || data.kind === 'macro_recap'
}

function navigateCards(event: KeyboardEvent<HTMLButtonElement>, index: number, count: number) {
  let next: number
  switch (event.key) {
    case 'ArrowLeft': next = (index + count - 1) % count; break
    case 'ArrowRight': next = (index + 1) % count; break
    case 'Home': next = 0; break
    case 'End': next = count - 1; break
    default: return
  }
  event.preventDefault()
  const tab = event.currentTarget.parentElement?.querySelectorAll('button')[next]
  tab?.focus()
  tab?.click()
}

function ReferralsGuideLink({
  label,
  onNavigate,
}: {
  label: string
  onNavigate: () => void
}) {
  const inRouter = useInRouterContext()
  const className = 'font-semibold text-brand-peach hover:underline'
  if (inRouter) {
    return (
      <Link to="/referrals" onClick={onNavigate} className={className}>
        {label}
      </Link>
    )
  }
  return (
    <a href="/referrals" className={className}>
      {label}
    </a>
  )
}

function ConnectedReferralCodesSync({
  ownerAddress,
  onStateChange,
}: {
  ownerAddress: string | null
  onStateChange: (state: ConnectedReferralState) => void
}) {
  const eligibilityQuery = useReferralEligibility(ownerAddress)

  const activeCodes = useMemo(
    () => (eligibilityQuery.data?.codes ?? []).filter((c) => c.active),
    [eligibilityQuery.data],
  )
  const eligible = Boolean(eligibilityQuery.data?.eligible)

  useEffect(() => {
    onStateChange({
      isConnected: Boolean(ownerAddress),
      eligible,
      codes: activeCodes,
    })
  }, [activeCodes, eligible, onStateChange, ownerAddress])

  return null
}

function ShareCardPreview({
  data,
  referralCode,
  alt,
}: {
  data: ShareCardData
  referralCode: string | null
  alt: string
}) {
  const previewSrc = useMemo(
    () => svgToDataUrl(buildShareCardSvg(data, { referralCode })),
    [data, referralCode],
  )
  return (
    <img
      src={previewSrc}
      alt={alt}
      width={1200}
      height={630}
      className="block aspect-[1200/630] w-full"
    />
  )
}

export function ShareCardDialog({
  cards: displayCards,
  initialCardId,
  shareUrl,
  disabledReason,
  referralCodes,
  defaultIncludeReferral = false,
  isOpen,
  onClose,
}: ShareCardDialogProps) {
  const panelId = useId()
  const hasQueryClient = useContext(QueryClientContext) !== undefined
  const registrationWallet = useRegistrationWallet()

  const connectedOwner =
    registrationWallet.isConnected && registrationWallet.connectedAddress
      ? registrationWallet.connectedAddress.toLowerCase()
      : null

  const activePropCodes = useMemo(
    () => (referralCodes ?? []).filter((c) => c.active),
    [referralCodes],
  )
  const [connectedState, setConnectedState] = useState<ConnectedReferralState>(
    EMPTY_CONNECTED_REFERRAL_STATE,
  )
  const connectedCodes = useMemo(
    () => (connectedOwner ? connectedState.codes : []),
    [connectedOwner, connectedState.codes],
  )

  const availableCodes = useMemo(() => {
    const seen = new Set<string>()
    const merged: ReferralCodeSummary[] = []
    for (const item of [...connectedCodes, ...activePropCodes]) {
      const key = item.code.toLowerCase()
      if (!seen.has(key)) {
        seen.add(key)
        merged.push(item)
      }
    }
    return merged
  }, [connectedCodes, activePropCodes])

  const [selectedId, setSelectedId] = useState<string>()
  const [manualIncludeReferral, setManualIncludeReferral] = useState<boolean | null>(
    defaultIncludeReferral && activePropCodes.length > 0 ? true : null,
  )
  const [manualReferralInput, setManualReferralInput] = useState<string | null>(
    defaultIncludeReferral && activePropCodes.length > 0 ? activePropCodes[0].code : null,
  )
  const [busy, setBusy] = useState<'download' | 'copy' | 'link' | null>(null)
  const [feedback, setFeedback] = useState<{ message: string; error?: boolean } | null>(null)

  function close() {
    setSelectedId(undefined)
    setFeedback(null)
    onClose()
  }

  const activeCard =
    displayCards.find((card) => card.id === (selectedId ?? initialCardId)) ?? displayCards.at(0)

  const isMacro = activeCard ? isMacroShareCard(activeCard.data) : Boolean(disabledReason)
  const includeReferral = !isMacro && (manualIncludeReferral ?? connectedCodes.length > 0)
  const referralInput = manualReferralInput ?? (connectedCodes[0]?.code ?? '')
  const trimmedReferralInput = referralInput.trim()
  const activeReferralCode = includeReferral
    ? normalizeShareCardReferralCode(trimmedReferralInput)
    : null
  const referralInputInvalid =
    includeReferral && trimmedReferralInput.length > 0 && activeReferralCode === null

  const preview = usePanelSlide(isOpen && activeCard ? displayCards.indexOf(activeCard) : -1)
  const pageOrigin =
    typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com'

  const canonicalCardUrl = (() => {
    if (!activeCard) {
      return shareUrl ?? pageOrigin
    }
    if (activeCard.data.kind === 'macro_matrix' || activeCard.data.kind === 'macro_recap') {
      return activeCard.data.canonicalUrl || `${pageOrigin}/macro/${activeCard.data.slug}`
    }
    if (activeCard.data.kind === 'liquidity_efficiency') {
      return `${pageOrigin}/liquidity`
    }
    if (activeCard.data.kind === 'oracle_price') {
      return activeCard.data.updateId
        ? `${pageOrigin}/oracle/updates/${encodeURIComponent(activeCard.data.updateId)}`
        : `${pageOrigin}/oracle`
    }
    if (activeCard.data.kind === 'protocol_timelock') {
      if (activeCard.data.phase === 'executed' && activeCard.data.txHash) {
        return `${pageOrigin}/tx/${encodeURIComponent(activeCard.data.txHash.toLowerCase())}`
      }
      if (activeCard.data.contractId) {
        return `${pageOrigin}/protocol/contracts/${encodeURIComponent(activeCard.data.contractId)}`
      }
      return `${pageOrigin}/protocol`
    }
    if (activeCard.data.kind === 'trading_summary') {
      return `${pageOrigin}/execution`
    }
    if (activeCard.data.kind === 'partnership_lockup') {
      return activeCard.data.shareUrl && /^https?:\/\//i.test(activeCard.data.shareUrl)
        ? activeCard.data.shareUrl
        : pageOrigin
    }
    if (activeCard.data.kind === 'open_trade' && activeCard.data.txHash) {
      return `${pageOrigin}/tx/${encodeURIComponent(activeCard.data.txHash.toLowerCase())}`
    }
    const account = activeCard.data.account.toLowerCase()
    if (activeCard.data.kind === 'position_lifecycle' && activeCard.data.positionId) {
      return `${pageOrigin}/wallets/${account}/positions/${encodeURIComponent(activeCard.data.positionId)}`
    }
    if (activeCard.data.kind === 'trade' && activeCard.id.startsWith('trade-')) {
      const tradeId = activeCard.id.slice('trade-'.length)
      return `${pageOrigin}/wallets/${account}?trade=${encodeURIComponent(tradeId)}`
    }
    if (activeCard.data.kind === 'position') {
      return `${pageOrigin}/wallets/${account}?card=position`
    }
    if (activeCard.data.kind === 'division') {
      return `${pageOrigin}/divisions/wallets/${account}`
    }
    return `${pageOrigin}/wallets/${account}`
  })()

  const baseShareUrl = isMacro && !disabledReason ? canonicalCardUrl : shareUrl ?? canonicalCardUrl
  const resolvedShareUrl = isMacro
    ? baseShareUrl
    : appendReferralToShareUrl(baseShareUrl, activeReferralCode)
  const tweetUrl = activeCard ? buildShareTweetUrl(activeCard.data, resolvedShareUrl) : null
  const hasPicker = displayCards.length > 1

  function handleToggleReferral(nextChecked: boolean) {
    setManualIncludeReferral(nextChecked)
    setFeedback(null)
    if (nextChecked && !referralInput.trim() && availableCodes.length > 0) {
      setManualReferralInput(availableCodes[0].code)
    }
  }

  function handleSelectCodeChip(code: string) {
    setManualIncludeReferral(true)
    setManualReferralInput(code)
    setFeedback(null)
  }

  async function handleCopyCanonicalLink() {
    setBusy('link')
    setFeedback(null)
    try {
      if ('clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
        await navigator.clipboard.writeText(resolvedShareUrl)
        setFeedback({
          message: activeReferralCode
            ? `Copied share link with referral code ${activeReferralCode}`
            : 'Link copied',
        })
      } else {
        setFeedback({ message: resolvedShareUrl })
      }
    } catch {
      setFeedback({ message: 'Copy link manually · ' + resolvedShareUrl, error: true })
    } finally {
      setBusy(null)
    }
  }

  async function handleDownloadPng() {
    if (!activeCard || disabledReason) return
    setBusy('download')
    setFeedback(null)
    try {
      const svg = buildShareCardSvg(activeCard.data, { referralCode: activeReferralCode })
      const blob = await renderShareCardPng(svg)
      const url = URL.createObjectURL(blob)
      const link = document.createElement('a')
      link.href = url
      link.download = shareCardFilename(activeCard.data)
      document.body.appendChild(link)
      link.click()
      link.remove()
      URL.revokeObjectURL(url)
      setFeedback({ message: 'Downloaded high-res PNG (2400×1260)' })
    } catch {
      setFeedback({ message: 'Could not export PNG in this browser', error: true })
    } finally {
      setBusy(null)
    }
  }

  async function handleCopyImage() {
    if (!activeCard || disabledReason) return
    if (typeof ClipboardItem === 'undefined' || !('clipboard' in navigator) || typeof navigator.clipboard.write !== 'function') {
      return handleDownloadPng()
    }
    setBusy('copy')
    setFeedback(null)
    try {
      const svg = buildShareCardSvg(activeCard.data, { referralCode: activeReferralCode })
      // Safari needs the write to start during the tap, before the canvas resolves.
      await navigator.clipboard.write([new ClipboardItem({ 'image/png': renderShareCardPng(svg) })])
      setFeedback({ message: 'Copied PNG image to clipboard' })
    } catch {
      setFeedback({ message: 'Clipboard image copy blocked. Use Download PNG.', error: true })
    } finally {
      setBusy(null)
    }
  }

  return (
    <>
      {isOpen && connectedOwner && hasQueryClient ? (
        <ConnectedReferralCodesSync
          ownerAddress={connectedOwner}
          onStateChange={setConnectedState}
        />
      ) : null}

      <Modal
        isOpen={isOpen}
        onClose={close}
        title={isMacro ? 'Share event' : 'Shareable social card'}
        headerActions={isMacro && (
          <button type="button" aria-label="Close" disabled={busy !== null}
            className="-my-2 inline-flex size-touch items-center justify-center text-content-secondary hover:text-content-primary"
            onClick={close}>
            <svg width="16" height="16" viewBox="0 0 16 16" stroke="currentColor" strokeWidth="1.5" aria-hidden="true">
              <path d="M2 2l12 12M14 2 2 14" />
            </svg>
          </button>
        )}
        subtitle={
          isMacro
            ? undefined
            : 'Export a verified 2400×1260 retina PNG for X, Discord, or Farcaster'
        }
        size="2xl"
        busy={busy !== null}
        footer={
          <div className="space-y-3">
            {activeCard?.imageOnly && !disabledReason && (
              <p className="text-sm text-content-secondary" role="status">
                Copy or download this live image. Links show the event until prices are archived.
              </p>
            )}
            {feedback ? (
              <p role="status" className={`break-all text-xs font-medium ${feedback.error ? 'text-warning' : 'text-positive'}`}>
                {feedback.message}
              </p>
            ) : null}
            <div className="flex flex-col-reverse gap-2.5 sm:flex-row sm:items-center sm:justify-between sm:gap-3">
              <div className={isMacro
                ? 'flex gap-2 text-sm max-sm:[&>*]:whitespace-nowrap max-sm:[&>*]:px-1 max-sm:[&>*]:text-xs'
                : 'flex flex-wrap items-center gap-2.5'}>
                {!disabledReason && activeCard ? (
                  <button
                    type="button"
                    disabled={busy !== null}
                    onClick={() => {
                      trackInteraction('share', 'copy_image')
                      void handleCopyImage()
                    }}
                    className="inline-flex min-h-touch flex-1 items-center justify-center border border-brand-border/40 bg-app-bg px-4 py-2 text-base font-medium text-content-primary transition-all duration-200 enabled:hover:border-brand-peach enabled:hover:bg-surface-panel disabled:cursor-not-allowed disabled:opacity-50 sm:flex-none"
                  >
                    <span className="insights-label">{busy === 'copy' ? 'Copying…' : 'Copy image'}</span>
                  </button>
                ) : null}
                {isMacro ? (
                  <button
                    type="button"
                    disabled={busy !== null}
                    onClick={() => {
                      trackInteraction('share', 'copy_link')
                      void handleCopyCanonicalLink()
                    }}
                    className="inline-flex min-h-touch flex-1 items-center justify-center border border-brand-border/40 bg-app-bg px-4 py-2 text-base font-medium text-content-primary transition-all duration-200 enabled:hover:border-brand-peach enabled:hover:bg-surface-panel disabled:cursor-not-allowed disabled:opacity-50 sm:flex-none"
                  >
                    <span className="insights-label">{busy === 'link' ? 'Copying…' : 'Copy link'}</span>
                  </button>
                ) : null}
                {tweetUrl && !disabledReason ? (
                  <a
                    href={tweetUrl}
                    onClick={() => { trackInteraction('share', 'post_on_x') }}
                    target="_blank"
                    rel="noreferrer"
                    className="inline-flex min-h-touch flex-1 items-center justify-center border border-brand-border/40 bg-app-bg px-4 py-2 text-base font-medium text-content-primary transition-all duration-200 hover:border-brand-peach hover:bg-surface-panel sm:flex-none"
                  >
                    <span className="insights-label mr-1">Post on X</span> ↗
                  </a>
                ) : null}
              </div>
              {!disabledReason && activeCard ? (
                <button
                  type="button"
                  disabled={busy !== null}
                  onClick={() => {
                    trackInteraction('share', 'download_image')
                    void handleDownloadPng()
                  }}
                  className="inline-flex min-h-touch w-full items-center justify-center border primary-action px-4 py-2 text-base font-medium transition-colors disabled:cursor-not-allowed disabled:opacity-50 sm:w-auto"
                >
                  <span className="insights-label">{busy === 'download' ? 'Exporting PNG…' : 'Download PNG'}</span>
                </button>
              ) : null}
            </div>
          </div>
        }
      >
        <div className="space-y-4 sm:space-y-5">
          {disabledReason ? (
            <div
              role="status"
              className="border border-brand-yellow/45 bg-brand-yellow/10 p-4 text-sm text-brand-yellow"
            >
              <p className="font-semibold">Image export temporarily disabled</p>
              <p className="mt-1 text-xs leading-5 text-content-secondary">{disabledReason}</p>
              <p className="mt-2 font-mono text-xs text-content-primary break-all">
                Canonical URL: {resolvedShareUrl}
              </p>
            </div>
          ) : (
            <>
              {hasPicker ? (
                <div className={isMacro ? 'macro-desk' : undefined}>
                  <SlidingGroup
                    indicatorClassName={isMacro ? undefined : 'bg-brand-peach'}
                    role="tablist"
                    aria-label="Choose share card type"
                    className={isMacro ? 'md-segments md-card-choices w-full flex-wrap' : 'flex flex-wrap gap-1.5'}
                    data-count={isMacro ? displayCards.length : undefined}
                  >
                    {displayCards.map((card, index) => {
                      const selected = card.id === activeCard?.id
                      return (
                        <button
                          key={card.id}
                          id={panelId + '-' + card.id}
                          type="button"
                          role="tab"
                          data-insights-tab="share_card_type"
                          aria-controls={panelId}
                          aria-label={card.label}
                          aria-selected={selected}
                          tabIndex={selected ? 0 : -1}
                          disabled={busy !== null}
                          onKeyDown={(event) => { navigateCards(event, index, displayCards.length) }}
                          onClick={() => {
                            setSelectedId(card.id)
                            setFeedback(null)
                          }}
                          className={isMacro ? undefined : `border px-3 py-1.5 text-xs font-semibold transition-colors ${
                            selected
                              ? 'border-transparent text-on-accent'
                              : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
                          }`}
                        >
                          {card.label}
                        </button>
                      )
                    })}
                  </SlidingGroup>
                </div>
              ) : null}

              {!isMacro && activeCard ? (
                <div className="space-y-2.5 border border-brand-border/25 bg-app-bg/60 px-4 py-3">
                  <div className="flex flex-wrap items-center justify-between gap-2.5">
                    <label className="inline-flex cursor-pointer items-center gap-2 text-xs font-semibold text-content-primary">
                      <input
                        type="checkbox"
                        checked={includeReferral}
                        onChange={(event) => {
                          handleToggleReferral(event.target.checked)
                        }}
                        className="size-4 accent-brand-orange"
                      />
                      <span>Include referral link</span>
                    </label>

                    {includeReferral ? (
                      <div className="flex flex-wrap items-center gap-1.5">
                        {availableCodes.length > 0 ? (
                          <SlidingGroup
                            className="flex flex-wrap items-center gap-1.5"
                            role="group"
                            aria-label="Saved referral codes"
                          >
                            {availableCodes.map((item) => {
                              const selected =
                                trimmedReferralInput.toLowerCase() === item.code.toLowerCase()
                              return (
                                <button
                                  key={item.code}
                                  type="button"
                                  aria-pressed={selected}
                                  onClick={() => {
                                    handleSelectCodeChip(item.code)
                                  }}
                                  className={`cursor-pointer border px-2.5 py-1 font-mono text-xs font-semibold transition-colors ${
                                    selected
                                      ? 'border-transparent text-brand-peach'
                                      : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                                  }`}
                                >
                                  {item.code}
                                </button>
                              )
                            })}
                          </SlidingGroup>
                        ) : null}
                        <input
                          type="text"
                          value={referralInput}
                          onChange={(event) => {
                            setManualIncludeReferral(true)
                            setManualReferralInput(event.target.value)
                            setFeedback(null)
                          }}
                          placeholder="Enter referral code"
                          aria-label="Referral code"
                          spellCheck={false}
                          autoComplete="off"
                          className="w-40 border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-primary placeholder:font-sans placeholder:text-content-tertiary focus:border-brand-peach/70 focus:outline-none"
                        />
                      </div>
                    ) : availableCodes.length > 0 ? (
                      <button
                        type="button"
                        onClick={() => {
                          handleSelectCodeChip(availableCodes[0].code)
                        }}
                        className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                      >
                        Use {availableCodes[0].code} →
                      </button>
                    ) : null}
                  </div>

                  {includeReferral ? (
                    referralInputInvalid ? (
                      <p className="text-xs text-brand-orange">
                        Use 3–32 letters, numbers, hyphens, or underscores (e.g. K7M3P9Q2).
                      </p>
                    ) : activeReferralCode ? (
                      <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2 text-xs">
                        <span className="min-w-0 truncate font-mono text-content-secondary">
                          {resolvedShareUrl}
                        </span>
                        <button
                          type="button"
                          onClick={() => {
                            void handleCopyCanonicalLink()
                          }}
                          className="shrink-0 font-semibold text-brand-peach hover:underline"
                        >
                          Copy link
                        </button>
                      </div>
                    ) : null
                  ) : null}

                  {connectedCodes.length === 0 && !activeReferralCode ? (
                    <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2 text-xs text-content-tertiary">
                      {connectedOwner ? (
                        connectedState.eligible ? (
                          <span>
                            Silver+ unlocked — generate your permanent affiliate code on{' '}
                            <ReferralsGuideLink
                              label="Referrals →"
                              onNavigate={close}
                            />
                          </span>
                        ) : (
                          <span>
                            Reach <span className="text-content-secondary">Silver division</span> (top
                            50% of profitable weekly traders) to unlock your own referral link.{' '}
                            <ReferralsGuideLink
                              label="How to unlock →"
                              onNavigate={close}
                            />
                          </span>
                        )
                      ) : (
                        <>
                          <span>
                            Reach <span className="text-content-secondary">Silver division</span> to
                            unlock your own permanent referral link.{' '}
                            <ReferralsGuideLink
                              label="How to unlock →"
                              onNavigate={close}
                            />
                          </span>
                          {registrationWallet.configured ? (
                            <button
                              type="button"
                              disabled={!registrationWallet.ready || registrationWallet.isSelecting}
                              onClick={() => { registrationWallet.connect() }}
                              className="shrink-0 border border-brand-border/35 bg-surface-panel px-2 py-0.5 font-semibold text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach disabled:opacity-50"
                            >
                              {registrationWallet.isSelecting ? 'Connecting…' : 'Connect wallet'}
                            </button>
                          ) : null}
                        </>
                      )}
                    </div>
                  ) : null}
                </div>
              ) : null}

              {isOpen && activeCard ? (
                <div ref={preview} id={panelId} role={hasPicker ? 'tabpanel' : undefined}
                  aria-labelledby={hasPicker ? panelId + '-' + activeCard.id : undefined}
                  className="overflow-hidden border border-brand-border/20 bg-app-bg-deep">
                  <ShareCardPreview
                    data={activeCard.data}
                    referralCode={activeReferralCode}
                    alt={isMacroShareCard(activeCard.data) ? macroCardText(activeCard.data) : `Preview of ${activeCard.label} share card`}
                  />
                </div>
              ) : null}
            </>
          )}
        </div>
      </Modal>
    </>
  )
}
