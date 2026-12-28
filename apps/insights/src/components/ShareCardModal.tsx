import { useId, useMemo, useState, type KeyboardEvent } from 'react'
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
  imageOnly?: boolean
}

type ShareCardModalProps = (
  | { cards: ShareCardOption[]; loadMacroCards?: never }
  | { cards?: never; loadMacroCards: () => Promise<ShareCardOption[]> }
) & {
  initialCardId?: string
  triggerLabel?: string
  triggerVariant?: 'primary' | 'secondary'
  shareUrl?: string
  disabledReason?: string | null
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

export function ShareCardModal({
  cards = [],
  loadMacroCards,
  initialCardId,
  triggerLabel = 'Share card',
  triggerVariant = 'primary',
  shareUrl,
  disabledReason: disabledByPage = null,
}: ShareCardModalProps) {
  const panelId = useId()
  const [isOpen, setIsOpen] = useState(false)
  const [frozenCards, setFrozenCards] = useState<ShareCardOption[]>(cards)
  const [selectedId, setSelectedId] = useState<string>(initialCardId ?? cards.at(0)?.id ?? '')
  const [busy, setBusy] = useState<'load' | 'download' | 'copy' | 'link' | null>(null)
  const [feedback, setFeedback] = useState<{ message: string; error?: boolean } | null>(null)

  const displayCards = isOpen ? frozenCards : cards
  const disabledReason = disabledByPage ?? (isOpen && loadMacroCards && !displayCards.length
    ? 'Could not load this release. Close and try again or copy the event link.'
    : null)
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

  if (!activeCard && !disabledReason && !loadMacroCards) return null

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

  const isMacro = activeCard ? isMacroShareCard(activeCard.data) : Boolean(loadMacroCards ?? disabledReason)
  const resolvedShareUrl = isMacro && !disabledReason ? canonicalCardUrl : shareUrl ?? canonicalCardUrl
  const tweetUrl = activeCard ? buildShareTweetUrl(activeCard.data, resolvedShareUrl) : null
  const hasPicker = displayCards.length > 1

  async function openModal() {
    // The Events desk already has a series. Fetch the full release only on demand.
    let options = cards
    if (loadMacroCards && !disabledByPage) {
      setBusy('load')
      try {
        options = await loadMacroCards()
      } catch {
        options = []
      } finally {
        setBusy(null)
      }
    }
    // Freeze the selected snapshot so live 5s updates do not mutate cards during export.
    setFrozenCards(options.map((c) => ({ ...c, data: structuredClone(c.data) })))
    setSelectedId(options.find(card => card.id === initialCardId)?.id ?? options.at(0)?.id ?? '')
    setFeedback(null)
    setIsOpen(true)
  }

  async function handleCopyCanonicalLink() {
    setBusy('link')
    setFeedback(null)
    try {
      if ('clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
        await navigator.clipboard.writeText(resolvedShareUrl)
        setFeedback({ message: 'Link copied' })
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
      setFeedback({ message: 'Downloaded high-res PNG (2400×1260)' })
    } catch {
      setFeedback({ message: 'Could not export PNG in this browser', error: true })
    } finally {
      setBusy(null)
    }
  }

  async function handleCopyImage() {
    if (!svg || !activeCard || disabledReason) return
    if (typeof ClipboardItem === 'undefined' || !('clipboard' in navigator) || typeof navigator.clipboard.write !== 'function') {
      return handleDownloadPng()
    }
    setBusy('copy')
    setFeedback(null)
    try {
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
      <button
        type="button"
        aria-haspopup="dialog"
        aria-busy={busy === 'load' || undefined}
        disabled={busy === 'load'}
        onClick={() => { void openModal() }}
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

              {activeCard ? (
                <div ref={preview} id={panelId} role={hasPicker ? 'tabpanel' : undefined}
                  aria-labelledby={hasPicker ? panelId + '-' + activeCard.id : undefined}
                  className="overflow-hidden border border-brand-border/20 bg-app-bg-deep">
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
