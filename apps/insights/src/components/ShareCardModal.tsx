import type { Messages as MacroMessages } from '../i18n/macro'
import { useMessages } from '../i18n/sharing'
import { useEffect, useState } from 'react'
import { trackInteraction } from '../analytics/client'
import type { ReferralCodeSummary } from '../api/referrals'
import { readCardStyle, type ShareCardStyle } from '../share/style'
import type { ShareCardOption } from '../share/types'
import type { ShareCardDialog } from './ShareCardDialog'

export type { ShareCardOption } from '../share/types'

type ShareCardModalProps = (
  | { cards: ShareCardOption[]; loadMacroCards?: never }
  | { cards?: never; loadMacroCards: () => Promise<ShareCardOption[]> }
) & {
  macroMessages?: MacroMessages
  initialCardId?: string
  triggerLabel?: string
  triggerVariant?: 'primary' | 'secondary'
  shareUrl?: string
  shareOrigin?: string
  disabledReason?: string | null
  referralCodes?: ReferralCodeSummary[]
  defaultIncludeReferral?: boolean
  defaultOpen?: boolean
}

interface ShareCardTriggerProps {
  triggerLabel?: string
  triggerVariant?: 'primary' | 'secondary'
  loading?: boolean
  onClick: () => void
}

function ShareCardTrigger({
  triggerLabel: customTriggerLabel,
  triggerVariant = 'primary',
  loading = false,
  onClick,
}: ShareCardTriggerProps) {
  const i18n = useMessages()
  const triggerLabel = customTriggerLabel ?? i18n.t('sharing.shareCard')
  return (
    <button
      type="button"
      aria-haspopup="dialog"
      aria-busy={loading || undefined}
      aria-disabled={loading || undefined}
      onClick={loading ? undefined : onClick}
      className={
        triggerVariant === 'secondary'
          ? 'action-target cursor-pointer items-center gap-2 whitespace-nowrap border border-brand-border/35 bg-app-bg/70 px-4 py-2 font-sans text-sm font-semibold leading-5 text-content-primary transition-colors hover:border-interactive hover:text-interactive focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-interactive'
          : 'action-target cursor-pointer items-center gap-2 whitespace-nowrap border primary-action px-4 py-2 font-sans text-sm font-semibold leading-5 transition-colors focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-interactive'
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
  )
}

interface Snapshot {
  Dialog: typeof ShareCardDialog
  cards: ShareCardOption[]
  initialCardId?: string
  initialStyle: ShareCardStyle
  open: boolean
}

export function ShareCardModal({
  cards = [],
  loadMacroCards,
  macroMessages,
  initialCardId,
  triggerLabel,
  triggerVariant,
  shareUrl,
  shareOrigin,
  disabledReason,
  referralCodes,
  defaultIncludeReferral = false,
  defaultOpen = false,
}: ShareCardModalProps) {
  const i18n = useMessages()
  const [snapshot, setSnapshot] = useState<Snapshot>()
  const [status, setStatus] = useState<'idle' | 'loading' | 'error'>('idle')

  useEffect(() => {
    if (!defaultOpen) return
    let cancelled = false
    const initialStyle = readCardStyle(new URLSearchParams(window.location.search))
    void Promise.all([
      import('./ShareCardDialog'),
      loadMacroCards ? loadMacroCards().catch(() => []) : Promise.resolve(structuredClone(cards)),
    ]).then(([{ ShareCardDialog }, frozenCards]) => {
      if (cancelled) return
      setSnapshot({ Dialog: ShareCardDialog, cards: frozenCards, initialCardId, initialStyle, open: true })
    }).catch(() => {
      if (!cancelled) setStatus('error')
    })
    return () => { cancelled = true }
    // Only auto-open once on mount when defaultOpen is requested (e.g. Storybook previews).
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [defaultOpen])

  if (!cards.length && !loadMacroCards && !disabledReason && !snapshot?.open) return null

  async function open() {
    setStatus('loading')
    try {
      // Snapshot live data at the click, before the renderer and embedded fonts arrive.
      const initialStyle = readCardStyle(new URLSearchParams(window.location.search))
      const [{ ShareCardDialog }, frozenCards] = await Promise.all([
        import('./ShareCardDialog'),
        loadMacroCards ? loadMacroCards().catch(() => []) : structuredClone(cards),
      ])
      setSnapshot({ Dialog: ShareCardDialog, cards: frozenCards, initialCardId, initialStyle, open: true })
      trackInteraction('dialog', 'share_card')
      setStatus('idle')
    } catch {
      setStatus('error')
    }
  }

  if (status === 'error' && loadMacroCards && shareUrl) {
    return (
      <a className="md-btn" href={shareUrl} aria-label={i18n.t('sharing.shareFromTheReleasePage')}>
        {i18n.t('sharing.share')}
      </a>
    )
  }

  return (
    <>
      <ShareCardTrigger
        triggerLabel={status === 'error' ? i18n.t('sharing.retryShare') : triggerLabel}
        triggerVariant={triggerVariant}
        loading={status === 'loading'}
        onClick={() => { void open() }}
      />
      {snapshot && (
        <snapshot.Dialog
          cards={snapshot.cards}
          macroMessages={macroMessages}
          initialCardId={snapshot.initialCardId}
          initialStyle={snapshot.initialStyle}
          shareUrl={shareUrl}
          shareOrigin={shareOrigin}
          disabledReason={
            disabledReason ??
            (loadMacroCards && !snapshot.cards.length ? i18n.t('sharing.couldNotLoadThisReleaseClose') : null)
          }
          referralCodes={referralCodes}
          defaultIncludeReferral={defaultIncludeReferral}
          isOpen={snapshot.open}
          onClose={() => {
            setSnapshot({ ...snapshot, open: false })
          }}
        />
      )}
    </>
  )
}
