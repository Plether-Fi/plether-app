import { useMemo, useState } from 'react'
import { usePanelSlide } from '../hooks/usePanelSlide'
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
  shareUrl?: string
}

export function ShareCardModal({
  cards,
  initialCardId,
  triggerLabel = 'Share card',
  shareUrl,
}: ShareCardModalProps) {
  const [isOpen, setIsOpen] = useState(false)
  const [selectedId, setSelectedId] = useState<string>(initialCardId ?? cards.at(0)?.id ?? '')
  const [busy, setBusy] = useState<'download' | 'copy' | null>(null)
  const [feedback, setFeedback] = useState<string | null>(null)

  const activeCard =
    cards.find((card) => card.id === selectedId) ?? cards.at(0)

  const svg = useMemo(
    () => (isOpen && activeCard ? buildShareCardSvg(activeCard.data) : ''),
    [isOpen, activeCard],
  )
  const previewSrc = useMemo(() => (svg ? svgToDataUrl(svg) : ''), [svg])

  const preview = usePanelSlide(isOpen && activeCard ? cards.indexOf(activeCard) : -1)

  if (!activeCard) return null

  const pageOrigin =
    typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com'
  const canonicalCardUrl = (() => {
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

  const resolvedShareUrl = shareUrl ?? canonicalCardUrl
  const tweetUrl = buildShareTweetUrl(activeCard.data, resolvedShareUrl)

  function openModal() {
    setSelectedId(initialCardId ?? cards.at(0)?.id ?? '')
    setFeedback(null)
    setIsOpen(true)
  }

  async function handleDownloadPng() {
    if (!svg || !activeCard) return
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
    if (!svg || !activeCard) return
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
        className="inline-flex cursor-pointer items-center gap-2 whitespace-nowrap border primary-action px-3.5 py-2 font-sans text-sm font-semibold leading-5 transition-colors focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-brand-peach"
      >
        <svg
          aria-hidden="true"
          viewBox="0 0 12 12"
          className="h-3.5 w-3.5 shrink-0"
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
        onClose={() => { setIsOpen(false) }}
        title="Shareable social card"
        subtitle="Export a verified 2400×1260 retina PNG for X, Discord, or Farcaster"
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
              <div className="flex flex-wrap items-center gap-2.5">
                <button
                  type="button"
                  disabled={busy !== null}
                  onClick={() => {
                    void handleCopyImage()
                  }}
                  className="inline-flex min-h-11 flex-1 items-center justify-center border border-brand-border/40 bg-app-bg px-4 py-2 text-base font-medium text-content-primary transition-all duration-200 enabled:hover:border-brand-peach enabled:hover:bg-surface-panel disabled:cursor-not-allowed disabled:opacity-50 sm:flex-none"
                >
                  <span className="insights-label">{busy === 'copy' ? 'Copying…' : 'Copy image'}</span>
                </button>
                <a
                  href={tweetUrl}
                  target="_blank"
                  rel="noreferrer"
                  className="inline-flex min-h-11 flex-1 items-center justify-center border border-brand-border/40 bg-app-bg px-4 py-2 text-base font-medium text-content-primary transition-all duration-200 hover:border-brand-peach hover:bg-surface-panel sm:flex-none"
                >
                  <span className="insights-label">Post on X</span> ↗
                </a>
              </div>
              <button
                type="button"
                disabled={busy !== null}
                onClick={() => {
                  void handleDownloadPng()
                }}
                className="inline-flex min-h-11 w-full items-center justify-center border primary-action px-4 py-2 text-base font-medium transition-colors disabled:cursor-not-allowed disabled:opacity-50 sm:w-auto"
              >
                <span className="insights-label">{busy === 'download' ? 'Exporting PNG…' : 'Download PNG'}</span>
              </button>
            </div>
          </div>
        }
      >
        <div className="space-y-4 sm:space-y-5">
          {cards.length > 1 ? (
            <SlidingGroup
              indicatorClassName="bg-brand-peach"
              role="tablist"
              aria-label="Choose share card type"
              className="flex flex-wrap gap-1.5"
            >
              {cards.map((card) => {
                const selected = card.id === activeCard.id
                return (
                  <button
                    key={card.id}
                    type="button"
                    role="tab"
                    aria-selected={selected}
                    onClick={() => {
                      setSelectedId(card.id)
                      setFeedback(null)
                    }}
                    className={`border px-3 py-1.5 text-xs font-semibold transition-colors ${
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
          ) : null}

          <div ref={preview} className="overflow-hidden border border-brand-border/20 bg-app-bg-deep">
            <img
              src={previewSrc}
              alt={`Preview of ${activeCard.label} share card`}
              width={1200}
              height={630}
              className="block aspect-[1200/630] w-full"
            />
          </div>
        </div>
      </Modal>
    </>
  )
}
