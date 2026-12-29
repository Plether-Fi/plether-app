import { QueryClientContext } from '@tanstack/react-query'
import { useContext, useEffect, useId, useMemo, useState, type KeyboardEvent } from 'react'
import { trackInteraction } from '../analytics/client'
import { useReferralEligibility } from '../api/referrals'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useShareReferral, type ShareReferralOptions } from '../hooks/useShareReferral'
import { CARD_STYLES, type ShareCardStyle } from '../share/style'
import { amount } from '../share/format'
import { formatUtc } from '../utils/format'
import './share-card.css'
import {
  appendReferralToShareUrl,
  buildShareCardSvg,
  buildShareTweetUrl,
  cardText,
  shareCardUrl,
  renderShareCardPng,
  shareCardFilename,
  svgToDataUrl,
  type ShareCardData,
} from '../utils/shareCard'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'
import { Modal } from './Modal'
import { ShareCardReferral } from './ShareCardReferral'
import type { ShareCardOption } from './ShareCardModal'
import { SlidingGroup } from './SlidingGroup'

interface ShareCardDialogProps extends ShareReferralOptions {
  cards: ShareCardOption[]
  initialCardId?: string
  initialStyle: ShareCardStyle
  shareUrl?: string
  shareOrigin?: string
  disabledReason?: string | null
  isOpen: boolean
  onClose: () => void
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

export function ShareCardDialog(props: ShareCardDialogProps) {
  // Standalone previews can supply codes without a wallet or a query provider.
  const client = useContext(QueryClientContext)
  return client ? <ConnectedShareCardDialog {...props} /> : <CardDialog {...props} />
}

function ConnectedShareCardDialog(props: ShareCardDialogProps) {
  const wallet = useRegistrationWallet()
  const canRefer = props.isOpen && !props.disabledReason && props.cards.some(({ data }) =>
    data.kind !== 'return_only' && !isMacroShareCard(data))
  const { data } = useReferralEligibility(canRefer && wallet.isConnected ? wallet.connectedAddress : null)
  return <CardDialog {...props} eligibility={data} />
}

function CardDialog({
  cards: displayCards, initialCardId, initialStyle, shareUrl, shareOrigin, disabledReason, isOpen, onClose, ...referralOptions
}: ShareCardDialogProps) {
  const panelId = useId()
  const referral = useShareReferral(referralOptions)
  const [selectedStyle, setSelectedStyle] = useState<ShareCardStyle>()
  const style = selectedStyle ?? initialStyle
  const [selectedId, setSelectedId] = useState<string>()
  const [closeId, setCloseId] = useState<string>()
  const [busy, setBusy] = useState<'download' | 'copy' | 'link' | 'share' | null>(null)
  const [feedback, setFeedback] = useState<{ message: string; error?: boolean } | null>(null)

  function close() {
    referral.reset()
    setSelectedStyle(undefined)
    setSelectedId(undefined)
    setCloseId(undefined)
    setFeedback(null)
    onClose()
  }

  const activeCard =
    displayCards.find((card) => card.id === (selectedId ?? initialCardId)) ?? displayCards.at(0)

  const isMacro = activeCard ? isMacroShareCard(activeCard.data) : Boolean(disabledReason)
  const canRefer = activeCard && !isMacro && !disabledReason && activeCard.data.kind !== 'return_only'
  const referralCode = canRefer ? referral.code : null
  const svg = useMemo(
    () => isOpen && activeCard && !disabledReason ? buildShareCardSvg(activeCard.data, { style, referralCode }) : '',
    [isOpen, activeCard, disabledReason, style, referralCode],
  )
  const previewSrc = useMemo(() => (svg ? svgToDataUrl(svg) : ''), [svg])

  const closes = displayCards.filter(card => card.data.kind === 'trade')
  const chosenFill = closes.find(card => card.id === (closeId ?? initialCardId)) ?? closes[0]
  const tabs = displayCards.filter(card => card.data.kind !== 'trade' || card === chosenFill)
  const parameters = displayCards.length > 1 && displayCards.every(card => card.data.kind === 'protocol_timelock')
  const hasPicker = tabs.length > 1 && !parameters
  const preview = usePanelSlide(isOpen && activeCard ? displayCards.indexOf(activeCard) : -1)
  const pageOrigin =
    shareOrigin ??
    (typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com')

  const cardUrl = disabledReason || !activeCard ? shareUrl : shareCardUrl(activeCard.data, pageOrigin, style)
  const resolvedShareUrl = cardUrl && appendReferralToShareUrl(cardUrl, referralCode)
  const tweetUrl = activeCard && resolvedShareUrl ? buildShareTweetUrl(activeCard.data, resolvedShareUrl) : null
  const caption = activeCard ? cardText(activeCard.data) : ''
  const notice = activeCard && linkNotice(activeCard, Boolean(resolvedShareUrl))

  function choose(id: string) {
    setSelectedId(id)
    if (closes.some(card => card.id === id)) setCloseId(id)
    setFeedback(null)
  }

  async function handleCopyCanonicalLink() {
    if (!resolvedShareUrl) return
    setBusy('link')
    setFeedback(null)
    try {
      if ('clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
        await navigator.clipboard.writeText(resolvedShareUrl)
        setFeedback({ message: referralCode ? 'Copied share link with referral code ' + referralCode : 'Link copied' })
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
      link.download = shareCardFilename(activeCard.data, style)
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
    <Modal isOpen={isOpen} onClose={close} title={isMacro ? 'Share event' : 'Share card'} size="xl"
      busy={busy !== null} bodyClassName="p-4 sm:p-6"
      headerActions={
        <button type="button" aria-label="Close" disabled={busy !== null} onClick={close}
          className="-my-2 inline-flex min-h-touch items-center justify-center gap-2 text-sm text-content-secondary hover:text-content-primary">
          Close
          <svg width="16" height="16" viewBox="0 0 16 16" stroke="currentColor" strokeWidth="1.5" aria-hidden="true">
            <path d="M2 2l12 12M14 2 2 14" />
          </svg>
        </button>
      }
    >
      <div className="share-card">
        {!disabledReason && (hasPicker || parameters || closes.length > 1) && (
          <div className="share-card-choices min-w-0 space-y-2">
            {hasPicker && (
              <SlidingGroup role="tablist" aria-label="Choose share card type" data-count={tabs.length}
                className="flex flex-wrap border border-brand-border/30 bg-app-bg p-0.5">
                {tabs.map((card, index) => {
                  const selected = card.id === activeCard?.id
                  return (
                    <button
                      key={card.data.kind === 'trade' ? 'close-receipt' : card.id}
                      id={panelId + '-' + card.id} type="button" role="tab"
                      data-insights-tab="share_card_type"
                      aria-controls={panelId} aria-selected={selected} tabIndex={selected ? 0 : -1}
                      disabled={busy !== null}
                      onKeyDown={event => { navigateCards(event, index, tabs.length) }}
                      onClick={() => { choose(card.id) }}
                      className="min-h-touch flex-1 cursor-pointer px-2 py-1 text-center text-sm font-semibold text-balance text-content-secondary hover:text-content-primary aria-selected:text-interactive focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-interactive"
                    >
                      {card.label}
                    </button>
                  )
                })}
              </SlidingGroup>
            )}
            {(parameters || (activeCard?.data.kind === 'trade' && closes.length > 1)) && (
              <label className="block min-w-0 text-sm font-semibold text-content-secondary">
                {parameters ? 'Parameter' : 'Close receipt'}
                <select value={activeCard?.id} onChange={event => { choose(event.target.value) }} disabled={busy !== null}
                  className="mt-1 block min-h-touch w-full min-w-0 truncate border border-brand-border/40 bg-app-bg px-2 py-2 text-base font-medium text-content-primary">
                  {(parameters ? displayCards : closes).map(card =>
                    <option key={card.id} value={card.id}>{choiceLabel(card)}</option>)}
                </select>
              </label>
            )}
          </div>
        )}
        {disabledReason ? (
          <div role="status" className="space-y-2 border border-warning/40 p-4 text-sm">
            <p className="font-semibold text-warning">Image export temporarily disabled</p>
            <p className="text-content-secondary">{disabledReason}</p>
            <p className="break-all font-mono text-xs text-content-primary">{resolvedShareUrl}</p>
          </div>
        ) : activeCard && (
          <div ref={preview} id={panelId} role={hasPicker ? 'tabpanel' : undefined}
            aria-labelledby={hasPicker ? panelId + '-' + activeCard.id : undefined}
            className="share-card-preview w-full overflow-hidden border border-brand-border/20 bg-app-bg-deep">
            <img src={previewSrc} alt={referralCode ? caption + ' · Referral code ' + referralCode : caption} width={1200} height={630} className="block aspect-[1200/630] w-full" />
          </div>
        )}

        <div className="share-card-actions min-w-0 space-y-3">
          {!disabledReason && activeCard && (
            <>
              <SlidingGroup role="group" aria-label="Card style"
                className="share-card-styles grid grid-cols-2 border border-brand-border/30 bg-app-bg p-0.5 sm:w-fit">
                {CARD_STYLES.map((option, index) => (
                  <button type="button" key={option} aria-pressed={option === style} disabled={busy !== null}
                    onKeyDown={event => { navigateCards(event, index, CARD_STYLES.length) }}
                    onClick={() => { setSelectedStyle(option); setFeedback(null) }}
                    className="flex min-h-touch cursor-pointer items-center justify-center gap-2 px-2 text-sm font-semibold text-content-secondary hover:text-content-primary aria-pressed:text-interactive focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-interactive sm:px-4">
                    <span aria-hidden="true" className={'size-4 shrink-0 border border-content-secondary ' +
                      (option === 'orange' ? 'bg-share-orange' : 'bg-share-plum')} />
                    {option === 'orange' ? 'Orange' : 'Plum'}
                  </button>
                ))}
              </SlidingGroup>
              {tweetUrl && <p className="break-words text-sm leading-5 text-content-primary">{caption}</p>}
              {notice && <p role="status" className="text-sm leading-5 text-content-secondary">{notice}</p>}
              {canRefer && (
                <ShareCardReferral referral={referral} url={resolvedShareUrl} busy={busy !== null}
                  onChange={() => { setFeedback(null) }} onClose={close} />
              )}
            </>
          )}
          <div className="share-card-buttons grid grid-cols-2 gap-2 sm:flex sm:flex-wrap">
            {!disabledReason && activeCard && (
              <>
                <button type="button" disabled={busy !== null}
                  onClick={() => {
                    trackInteraction('share', 'download_image')
                    void handleDownloadPng()
                  }}
                  className={actionStyle + ' primary-action'}>
                  {busy === 'download' ? 'Exporting…' : 'Download PNG'}
                </button>
                <button type="button" disabled={busy !== null}
                  onClick={() => {
                    trackInteraction('share', 'copy_image')
                    void handleCopyImage()
                  }}
                  className={secondaryStyle}>
                  {busy === 'copy' ? 'Copying…' : 'Copy image'}
                </button>
                <ShareImage svg={svg} filename={shareCardFilename(activeCard.data, style)} disabled={busy !== null}
                  onBegin={() => { setBusy('share'); setFeedback(null) }}
                  onEnd={failed => {
                    setBusy(null)
                    if (failed) setFeedback({ message: 'Image sharing unavailable. Use Download PNG.', error: true })
                  }} />
              </>
            )}
            {resolvedShareUrl && (
              <button type="button" disabled={busy !== null}
                onClick={() => {
                  trackInteraction('share', 'copy_link')
                  void handleCopyCanonicalLink()
                }}
                className={secondaryStyle}>
                {busy === 'link' ? 'Copying…' : 'Copy link'}
              </button>
            )}
            {tweetUrl && !disabledReason && (
              <a href={tweetUrl} target="_blank" rel="noreferrer" className={secondaryStyle}
                onClick={() => { trackInteraction('share', 'post_on_x') }}>
                Post link on X ↗
              </a>
            )}
          </div>
          {feedback && (
            <p role="status" className={`break-all text-sm font-medium ${feedback.error ? 'text-warning' : 'text-positive'}`}>
              {feedback.message}
            </p>
          )}
        </div>
      </div>
    </Modal>
  )
}

const actionStyle = 'inline-flex min-h-touch flex-1 items-center justify-center whitespace-nowrap border px-2 py-2 text-sm font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50'
const secondaryStyle = actionStyle + ' border-brand-border/40 bg-app-bg text-content-primary hover:border-interactive hover:text-interactive'

function choiceLabel({ label, data }: ShareCardOption) {
  if (data.kind === 'protocol_timelock') return label + ' · ' + data.contractName
  if (data.kind !== 'trade') return label
  return [formatUtc(data.occurredAt), data.action + ' ' + (data.side ?? ''), amount(data.realizedPnlAssets, data.assetSymbol, true),
    data.txHash?.slice(0, 8), data.logIndex != null && 'Log ' + data.logIndex].filter(Boolean).join(' · ')
}

function linkNotice({ data, imageOnly }: ShareCardOption, hasLink: boolean) {
  if (data.kind === 'return_only') return 'Image only. This card omits the wallet, balance and transaction link.'
  if (imageOnly) return 'Copy or download this live image. Links show the event until prices are archived.'
  if (!hasLink) return 'Image only. There is no verified link for this selection.'
  if (data.kind === 'protocol_timelock') return 'The preview expires when the verified block changes. Save the image to keep these values.'
  if (data.kind === 'account' || data.kind === 'position' || data.kind === 'trading_summary' ||
    data.kind === 'liquidity_efficiency' || (data.kind === 'division' && data.provisional) ||
    (data.kind === 'position_lifecycle' && data.status === 'open') || (data.kind === 'oracle_price' && data.view !== 'update')) {
    return 'Links follow live data. Save the image to keep this snapshot.'
  }
  return null
}

// Prepare the file ahead of the tap so navigator.share runs with user activation.
// Some browsers support text sharing only. Test the actual PNG before showing the button.
function ShareImage({ svg, filename, disabled, onBegin, onEnd }: {
  svg: string
  filename: string
  disabled: boolean
  onBegin: () => void
  onEnd: (failed: boolean) => void
}) {
  const [ready, setReady] = useState<{ svg: string; file: File }>()
  useEffect(() => {
    if (!svg || typeof navigator.share !== 'function' || typeof navigator.canShare !== 'function') return
    let cancelled = false
    void renderShareCardPng(svg).then(blob => {
      if (cancelled) return
      const file = new File([blob], filename, { type: 'image/png' })
      if (navigator.canShare({ files: [file] })) setReady({ svg, file })
    }).catch(() => { /* Copy and download remain available. */ })
    return () => { cancelled = true }
  }, [svg, filename])

  if (ready?.svg !== svg || ready.file.name !== filename) return null
  async function shareFile(file: File) {
    onBegin()
    try {
      await navigator.share({ files: [file] })
      onEnd(false)
    } catch (error) {
      onEnd(!(error instanceof Error && error.name === 'AbortError'))
    }
  }

  return (
    <button type="button" disabled={disabled} className={secondaryStyle} onClick={() => { void shareFile(ready.file) }}>
      Share image
    </button>
  )
}
