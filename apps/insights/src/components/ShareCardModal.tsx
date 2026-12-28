import { useMemo, useState } from 'react'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { macroCardText } from '../macro/macroCardSvg.js'
import {
  buildShareCardSvg,
  buildShareTweetUrl,
  renderShareCardPng,
  shareCardFilename,
  svgToDataUrl,
  type ShareCardData,
} from '../utils/shareCard'
import { Modal } from './Modal'
import { SlidingGroup } from './SlidingGroup'

export interface ShareCardOption {
  id: string
  label: string
  data: ShareCardData
}

interface ShareCardModalProps {
  cards: ShareCardOption[]
  initialCardId?: string
  triggerLabel?: string
  triggerVariant?: 'primary' | 'secondary'
  shareUrl?: string
  disabledReason?: string | null
}

function isMacroShareCard(data: ShareCardData): data is Extract<ShareCardData, { kind: 'macro_matrix' | 'macro_recap' }> {
  return data.kind === 'macro_matrix' || data.kind === 'macro_recap'
}

export function ShareCardModal({
  cards,
  initialCardId,
  triggerLabel = 'Share card',
  triggerVariant = 'primary',
  shareUrl,
  disabledReason = null,
}: ShareCardModalProps) {
  const [isOpen, setIsOpen] = useState(false)
  const [frozenCards, setFrozenCards] = useState<ShareCardOption[]>(cards)
  const [selectedId, setSelectedId] = useState<string>(initialCardId ?? cards.at(0)?.id ?? '')
  const [busy, setBusy] = useState<'download' | 'copy' | 'link' | null>(null)
  const [feedback, setFeedback] = useState<string | null>(null)

  const displayCards = isOpen ? frozenCards : cards
  const activeCard =
    displayCards.find((card) => card.id === selectedId) ?? displayCards.at(0)

  const svg = useMemo(
    () => (isOpen && activeCard && !disabledReason ? buildShareCardSvg(activeCard.data) : ''),
    [isOpen, activeCard, disabledReason],
  )
  const previewSrc = useMemo(() => (svg ? svgToDataUrl(svg) : ''), [svg])

  const preview = usePanelSlide(isOpen && activeCard ? displayCards.indexOf(activeCard) : -1)
  const pageOrigin =
    typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com'

  if (!activeCard && !disabledReason) return null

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

  const resolvedShareUrl = shareUrl ?? canonicalCardUrl
  const tweetUrl = activeCard ? buildShareTweetUrl(activeCard.data, resolvedShareUrl) : null
  const isMacro = activeCard ? isMacroShareCard(activeCard.data) : Boolean(disabledReason)
  const recapSlug = activeCard?.data.kind === 'macro_recap' ? activeCard.data.slug : null
  const horizons = recapSlug != null && displayCards.every(({ data }) =>
    data.kind === 'macro_recap' && data.slug === recapSlug)

  function openModal() {
    // Freeze the selected snapshot so live 5s updates do not mutate cards during export.
    setFrozenCards(cards.map((c) => ({ ...c, data: structuredClone(c.data) })))
    setSelectedId(initialCardId ?? cards.at(0)?.id ?? '')
    setFeedback(null)
    setIsOpen(true)
  }

  async function handleCopyCanonicalLink() {
    setBusy('link')
    setFeedback(null)
    try {
      if ('clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
        await navigator.clipboard.writeText(resolvedShareUrl)
        setFeedback('Link copied')
      } else {
        setFeedback(resolvedShareUrl)
      }
    } catch {
      setFeedback('Could not copy link — copy it directly from the address bar')
    } finally {
      setBusy(null)
    }
  }

  async function handleDownloadPng() {
    if (!svg || !activeCard || disabledReason) return
    setBusy('download')
    setFeedback(null)
    try {
      const blob = await renderShareCardPng(svg)
      const url = URL.createObjectURL(blob)
      const link = document.createElement('a')
      link.href = url
      link.download = shareCardFilename(activeCard.data)
      document.body.appendChild(link)
      link.click()
      link.remove()
      URL.revokeObjectURL(url)
      setFeedback('Downloaded high-res PNG (2400×1260)')
    } catch {
      setFeedback('Could not export PNG in this browser')
    } finally {
      setBusy(null)
    }
  }

  async function handleCopyImage() {
    if (!svg || !activeCard || disabledReason) return
    setBusy('copy')
    setFeedback(null)
    try {
      const blob = await renderShareCardPng(svg)
      if (typeof ClipboardItem !== 'undefined' && 'clipboard' in navigator) {
        await navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })])
        setFeedback('Copied PNG image to clipboard')
      } else {
        await handleDownloadPng()
      }
    } catch {
      setFeedback('Clipboard image copy blocked — use Download PNG instead')
    } finally {
      setBusy(null)
    }
  }

  return (
    <>
      <button
        type="button"
        aria-haspopup="dialog"
        onClick={openModal}
        className={
          triggerVariant === 'secondary'
            ? 'action-target cursor-pointer items-center gap-2 whitespace-nowrap border border-brand-border/35 bg-app-bg/70 px-4 py-2 font-sans text-sm font-semibold leading-5 text-content-primary transition-colors hover:border-interactive hover:text-interactive focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-interactive'
            : 'inline-flex cursor-pointer items-center gap-2 whitespace-nowrap border primary-action px-4 py-2 font-sans text-sm font-semibold leading-5 transition-colors focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-interactive'
        }
      >
        <svg
          aria-hidden="true"
          viewBox="0 0 12 12"
          className="size-4 shrink-0"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.5"
          strokeLinecap="round"
          strokeLinejoin="round"
        >
          <circle cx="9.25" cy="2.75" r="1.45" />
          <circle cx="2.75" cy="6" r="1.45" />
          <circle cx="9.25" cy="9.25" r="1.45" />
          <path d="M4.05 5.35L7.95 3.4M4.05 6.65L7.95 8.6" />
        </svg>
        <span className="insights-label">{triggerLabel}</span>
      </button>

      <Modal
        isOpen={isOpen}
        onClose={() => {
          setIsOpen(false)
        }}
        title={isMacro ? 'Share event' : 'Shareable social card'}
        headerActions={isMacro && (
          <button type="button" aria-label="Close" disabled={busy !== null}
            className="-my-2 inline-flex size-touch items-center justify-center text-content-secondary hover:text-content-primary"
            onClick={() => { setIsOpen(false); }}>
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
            {feedback ? (
              <p role="status" className="text-xs font-medium text-positive">
                {feedback}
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
              {displayCards.length > 1 ? (
                <div className={horizons ? 'macro-desk flex items-center justify-between gap-2' : undefined}>
                  {horizons && <span className="md-label">PLXY return</span>}
                  <SlidingGroup
                    indicatorClassName={horizons ? 'md-selection' : 'bg-brand-peach'}
                    role="tablist"
                    aria-label="Choose share card type"
                    className={horizons ? 'md-segments' : 'flex flex-wrap gap-1.5'}
                  >
                    {displayCards.map((card) => {
                      const selected = card.id === activeCard?.id
                      return (
                        <button
                          key={card.id}
                          type="button"
                          role="tab"
                          aria-label={card.label}
                          aria-selected={selected}
                          onClick={() => {
                            setSelectedId(card.id)
                            setFeedback(null)
                          }}
                          className={horizons ? undefined : `border px-3 py-1.5 text-xs font-semibold transition-colors ${
                            selected
                              ? 'border-transparent text-on-accent'
                              : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
                          }`}
                        >
                          {horizons && card.data.kind === 'macro_recap' ? '+' + card.data.horizon : card.label}
                        </button>
                      )
                    })}
                  </SlidingGroup>
                </div>
              ) : null}

              {activeCard ? (
                <div ref={preview} className="overflow-hidden border border-brand-border/20 bg-app-bg-deep">
                  <img
                    src={previewSrc}
                    alt={isMacroShareCard(activeCard.data) ? macroCardText(activeCard.data) : `Preview of ${activeCard.label} share card`}
                    width={1200}
                    height={630}
                    className="block aspect-[1200/630] w-full"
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
