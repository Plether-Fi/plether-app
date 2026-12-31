import type { Messages as MacroMessages } from '../i18n/macro'
import { type Messages, useMessages } from '../i18n/sharing'
import { QueryClientContext } from '@tanstack/react-query'
import { useContext, useEffect, useId, useMemo, useState, type KeyboardEvent } from 'react'
import { trackInteraction } from '../analytics/client'
import { useReferralEligibility } from '../api/referrals'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useShareReferral, type ShareReferralOptions } from '../hooks/useShareReferral'
import { CARD_STYLES, type ShareCardStyle } from '../share/style'
import { amount } from '../share/format'
import { isTranslation } from '../i18n/locales'
import { cardLabel } from '../i18n/sharing/presentation'
import { useRegistry } from '../i18n/registry'
import './share-card.css'
import {
  appendReferralToShareUrl,
  buildShareCardSvg,
  buildShareTweetUrl,
  shareCardCopy,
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
  macroMessages?: MacroMessages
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
  cards: displayCards,
  macroMessages,
  initialCardId,
  initialStyle,
  shareUrl,
  shareOrigin,
  disabledReason,
  isOpen,
  onClose,
  ...referralOptions
}: ShareCardDialogProps) {
  const panelId = useId()
  const referral = useShareReferral(referralOptions)
  const [selectedStyle, setSelectedStyle] = useState<ShareCardStyle>()
  const style = selectedStyle ?? initialStyle
  const [selectedId, setSelectedId] = useState<string>()
  const [closeId, setCloseId] = useState<string>()
  const [busy, setBusy] = useState<'download' | 'copy' | 'link' | 'share' | null>(null)
  const [feedback, setFeedback] = useState<{
    id?: Parameters<Messages['t']>[0]
    value?: string
    error?: boolean
  } | null>(null)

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
  const i18n = useMessages(activeCard && 'assetSymbol' in activeCard.data ? activeCard.data.assetSymbol : undefined)

  const isMacro = activeCard ? isMacroShareCard(activeCard.data) : Boolean(disabledReason)
  const canRefer = activeCard && !isMacro && !disabledReason && activeCard.data.kind !== 'return_only'
  const referralCode = canRefer ? referral.code : null
  // Only the presentation changes. URLs, filenames and referral eligibility
  // always use the original frozen card. Pseudolocales are for UI review only.
  const language = useMemo(() => {
    if (!isTranslation(i18n.locale)) return undefined
    return macroMessages ? { ...i18n, macro: macroMessages } : i18n
  }, [i18n, macroMessages])
  const registry = useRegistry(i18n.assetSymbol)
  const artwork = useMemo(() => {
    const data = activeCard?.data
    if (!language || data?.kind !== 'protocol_timelock' || !data.parameterKey) return data
    return { ...data, parameterName: registry.name({ key: data.parameterKey, label: data.parameterName }) }
  }, [activeCard, language, registry])
  const svg = useMemo(
    () => isOpen && artwork && !disabledReason ? buildShareCardSvg(artwork, { style, referralCode, i18n: language }) : '',
    [isOpen, artwork, disabledReason, style, referralCode, language],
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
  const { description, caption } = useMemo(() => artwork && isOpen
    ? shareCardCopy(artwork, language)
    : { description: '', caption: '' }, [artwork, isOpen, language])
  const tweetUrl = activeCard && resolvedShareUrl ? buildShareTweetUrl(activeCard.data, resolvedShareUrl, caption) : null
  const notice = activeCard && linkNotice(i18n, activeCard, Boolean(resolvedShareUrl))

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
        setFeedback(
          referralCode
            ? { id: 'sharing.copiedShareLinkWithReferralCode', value: referralCode }
            : { id: 'sharing.linkCopied' },
        )
      } else {
        setFeedback({ value: resolvedShareUrl })
      }
    } catch {
      setFeedback({ id: 'sharing.copyLinkManually', value: resolvedShareUrl, error: true })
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
      setFeedback({ id: 'sharing.downloadedHighResPng24001260' })
    } catch {
      setFeedback({ id: 'sharing.couldNotExportPngInThis', error: true })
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
      setFeedback({ id: 'sharing.copiedPngImageToClipboard' })
    } catch {
      setFeedback({ id: 'sharing.clipboardImageCopyBlockedUseDownload', error: true })
    } finally {
      setBusy(null)
    }
  }

  return (
    <Modal
      isOpen={isOpen}
      onClose={close}
      title={isMacro ? i18n.t('sharing.shareEvent') : i18n.t('sharing.shareCard')}
      size="xl"
      busy={busy !== null}
      bodyClassName="p-4 sm:p-6"
      headerActions={
        <button
          type="button"
          aria-label={i18n.t('analytics.close')}
          disabled={busy !== null}
          onClick={close}
          className="-my-2 inline-flex min-h-touch items-center justify-center gap-2 text-sm text-content-secondary hover:text-content-primary"
        >
          {i18n.t('analytics.close')}
          <svg
            width="16"
            height="16"
            viewBox="0 0 16 16"
            stroke="currentColor"
            strokeWidth="1.5"
            aria-hidden="true"
          >
            <path d="M2 2l12 12M14 2 2 14" />
          </svg>
        </button>
      }
    >
      <div className="share-card">
        {!disabledReason && (hasPicker || parameters || closes.length > 1) && (
          <div className="share-card-choices min-w-0 space-y-2">
            {hasPicker && (
              <SlidingGroup
                role="tablist"
                aria-label={i18n.t('sharing.chooseShareCardType')}
                data-count={tabs.length}
                className="flex flex-wrap border border-brand-border/30 bg-app-bg p-0.5"
              >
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
                      {cardLabel(i18n, card)}
                    </button>
                  )
                })}
              </SlidingGroup>
            )}
            {(parameters || (activeCard?.data.kind === 'trade' && closes.length > 1)) && (
              <label className="block min-w-0 text-sm font-semibold text-content-secondary">
                {parameters ? i18n.t('analytics.parameter') : i18n.t('sharing.closeReceipt')}
                <select
                  value={activeCard?.id}
                  onChange={(event) => {
                    choose(event.target.value)
                  }}
                  disabled={busy !== null}
                  className="mt-1 block min-h-touch w-full min-w-0 truncate border border-brand-border/40 bg-app-bg px-2 py-2 text-base font-medium text-content-primary"
                >
                  {(parameters ? displayCards : closes).map((card) => (
                    <option key={card.id} value={card.id}>
                      {choiceLabel(i18n, card, registry)}
                    </option>
                  ))}
                </select>
              </label>
            )}
          </div>
        )}
        {disabledReason ? (
          <div role="status" className="space-y-2 border border-warning/40 p-4 text-sm">
            <p className="font-semibold text-warning">{i18n.t('sharing.imageExportTemporarilyDisabled')}</p>
            <p className="text-content-secondary">{disabledReason}</p>
            <p className="break-all font-mono text-xs text-content-primary">{resolvedShareUrl}</p>
          </div>
        ) : (
          activeCard && (
            <div
              ref={preview}
              id={panelId}
              role={hasPicker ? 'tabpanel' : undefined}
              aria-labelledby={hasPicker ? panelId + '-' + activeCard.id : undefined}
              className="share-card-preview w-full overflow-hidden border border-brand-border/20 bg-app-bg-deep"
            >
              <img
                src={previewSrc}
                lang={language?.locale ?? 'en'}
                dir="ltr"
                alt={referralCode ? description + i18n.t('sharing.referralCode') + referralCode : description}
                width={1200}
                height={630}
                className="block aspect-[1200/630] w-full"
              />
            </div>
          )
        )}

        <div className="share-card-actions min-w-0 space-y-3">
          {!disabledReason && activeCard && (
            <>
              <SlidingGroup
                role="group"
                aria-label={i18n.t('sharing.cardStyle')}
                className="share-card-styles grid grid-cols-2 border border-brand-border/30 bg-app-bg p-0.5 sm:w-fit"
              >
                {CARD_STYLES.map((option, index) => (
                  <button
                    type="button"
                    key={option}
                    aria-pressed={option === style}
                    disabled={busy !== null}
                    onKeyDown={(event) => {
                      navigateCards(event, index, CARD_STYLES.length)
                    }}
                    onClick={() => {
                      setSelectedStyle(option)
                      setFeedback(null)
                    }}
                    className="flex min-h-touch cursor-pointer items-center justify-center gap-2 px-2 text-sm font-semibold text-content-secondary hover:text-content-primary aria-pressed:text-interactive focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-interactive sm:px-4"
                  >
                    <span
                      aria-hidden="true"
                      className={
                        'size-4 shrink-0 border border-content-secondary ' +
                        (option === 'orange' ? 'bg-share-orange' : 'bg-share-plum')
                      }
                    />
                    {option === 'orange' ? i18n.t('sharing.orange') : i18n.t('sharing.plum')}
                  </button>
                ))}
              </SlidingGroup>
              {tweetUrl && (
                <p className="break-words text-sm leading-5 text-content-primary"
                  lang={language?.locale ?? 'en'} dir="ltr">
                  {caption}
                </p>
              )}
              {language && resolvedShareUrl && (
                <p className="text-sm leading-5 text-content-secondary">{i18n.t('sharing.card.linkPreview')}</p>
              )}
              {notice && (
                <p role="status" className="text-sm leading-5 text-content-secondary">
                  {notice}
                </p>
              )}
              {canRefer && (
                <ShareCardReferral
                  referral={referral}
                  url={resolvedShareUrl}
                  busy={busy !== null}
                  onChange={() => {
                    setFeedback(null)
                  }}
                  onClose={close}
                />
              )}
            </>
          )}
          <div className="share-card-buttons grid grid-cols-2 gap-2 sm:flex sm:flex-wrap">
            {!disabledReason && activeCard && (
              <>
                <button
                  type="button"
                  disabled={busy !== null}
                  onClick={() => {
                    trackInteraction('share', 'download_image')
                    void handleDownloadPng()
                  }}
                  className={actionStyle + ' primary-action'}
                >
                  {busy === 'download' ? i18n.t('sharing.exporting') : i18n.t('sharing.downloadPng')}
                </button>
                <button
                  type="button"
                  disabled={busy !== null}
                  onClick={() => {
                    trackInteraction('share', 'copy_image')
                    void handleCopyImage()
                  }}
                  className={secondaryStyle}
                >
                  {busy === 'copy' ? i18n.t('sharing.copying') : i18n.t('sharing.copyImage')}
                </button>
                <ShareImage
                  svg={svg}
                  filename={shareCardFilename(activeCard.data, style)}
                  disabled={busy !== null}
                  onBegin={() => {
                    setBusy('share')
                    setFeedback(null)
                  }}
                  onEnd={(failed) => {
                    setBusy(null)
                    if (failed) setFeedback({ id: 'sharing.imageSharingUnavailableUseDownloadPng', error: true })
                  }}
                />
              </>
            )}
            {resolvedShareUrl && (
              <button
                type="button"
                disabled={busy !== null}
                onClick={() => {
                  trackInteraction('share', 'copy_link')
                  void handleCopyCanonicalLink()
                }}
                className={secondaryStyle}
              >
                {busy === 'link' ? i18n.t('sharing.copying') : i18n.t('sharing.copyLink')}
              </button>
            )}
            {tweetUrl && !disabledReason && (
              <a
                href={tweetUrl}
                target="_blank"
                rel="noreferrer"
                className={secondaryStyle}
                onClick={() => {
                  trackInteraction('share', 'post_on_x')
                }}
              >
                {i18n.t('sharing.postLinkOnX')}
              </a>
            )}
          </div>
          {feedback && (
            <p
              role="status"
              className={`break-all text-sm font-medium ${feedback.error ? 'text-warning' : 'text-positive'}`}
            >
              {feedback.id && i18n.t(feedback.id)}
              {feedback.value && <bdi dir="ltr">{feedback.value}</bdi>}
            </p>
          )}
        </div>
      </div>
    </Modal>
  )
}

const actionStyle =
  'inline-flex min-h-touch flex-1 items-center justify-center border px-2 py-1 text-center text-sm leading-4 font-semibold text-balance transition-colors disabled:cursor-not-allowed disabled:opacity-50'
const secondaryStyle =
  actionStyle +
  ' border-brand-border/40 bg-app-bg text-content-primary hover:border-interactive hover:text-interactive'

function choiceLabel(i18n: Messages, { label, data }: ShareCardOption, registry: ReturnType<typeof useRegistry>) {
  if (data.kind === 'protocol_timelock') {
    const name = data.parameterKey ? registry.name({ key: data.parameterKey, label: data.parameterName }) : label
    return name + ' · ' + data.contractName
  }
  if (data.kind !== 'trade') return label
  return [
    i18n.fmt.formatUtc(data.occurredAt),
    (data.action === 'Close fill' ? i18n.t('sharing.closeFill') : i18n.code(data.action)) + ' ' + i18n.code(data.side ?? ''),
    i18n.locale === 'en'
      ? amount(data.realizedPnlAssets, data.assetSymbol, true)
      : i18n.fmt.formatSignedAssets(data.realizedPnlAssets, data.assetSymbol),
    data.txHash?.slice(0, 8),
    data.logIndex != null && i18n.t('sharing.log') + data.logIndex,
  ]
    .filter(Boolean)
    .join(' · ')
}

function linkNotice(i18n: Messages, { data, imageOnly }: ShareCardOption, hasLink: boolean) {
  if (data.kind === 'return_only') return i18n.t('sharing.imageOnlyThisCardOmitsThe')
  if (imageOnly) return i18n.t('sharing.copyOrDownloadThisLiveImage')
  if (!hasLink) return i18n.t('sharing.imageOnlyThereIsNoVerified')
  if (data.kind === 'protocol_timelock') return i18n.t('sharing.thePreviewExpiresWhenTheVerified')
  if (
    data.kind === 'account' ||
    data.kind === 'position' ||
    data.kind === 'trading_summary' ||
    data.kind === 'liquidity_efficiency' ||
    (data.kind === 'division' && data.provisional) ||
    (data.kind === 'position_lifecycle' && data.status === 'open') ||
    (data.kind === 'oracle_price' && data.view !== 'update')
  ) {
    return i18n.t('sharing.linksFollowLiveDataSaveThe')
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
  const i18n = useMessages()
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
    <button
      type="button"
      disabled={disabled}
      className={secondaryStyle}
      onClick={() => {
        void shareFile(ready.file)
      }}
    >
      {i18n.t('sharing.shareImage')}
    </button>
  )
}
