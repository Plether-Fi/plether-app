import { useContext, useEffect, useId, useRef, useState, type SyntheticEvent } from 'react'
import { QueryClientContext } from '@tanstack/react-query'
import { useNavigate } from 'react-router-dom'
import { trackInteraction } from '../analytics/client'
import type { ProtocolManifestResponse } from '../api'
import { useI18n } from '../i18n'
import { isTxHash, isWalletAddress } from '../utils/format'

/**
 * Compact header search bar that routes known protocol contract addresses to
 * /protocol/contracts/:key, other 0x addresses to /wallets/:address, 66-char
 * tx hashes to /tx/:txHash, and Discord handles or partial queries to /divisions?q=...
 *
 * Focusable from anywhere via `/` or `Cmd/Ctrl + K`.
 */
export function GlobalSearch({ className = '' }: { className?: string }) {
  const { t } = useI18n()
  const navigate = useNavigate()
  const queryClient = useContext(QueryClientContext)
  const inputId = useId()
  const inputRef = useRef<HTMLInputElement>(null)
  const [value, setValue] = useState('')

  useEffect(() => {
    function onKeyDown(event: KeyboardEvent) {
      const target = event.target as HTMLElement | null
      const inEditable =
        target != null &&
        (target.tagName === 'INPUT' ||
          target.tagName === 'TEXTAREA' ||
          target.tagName === 'SELECT' ||
          target.isContentEditable)

      if ((event.metaKey || event.ctrlKey) && event.key.toLowerCase() === 'k') {
        event.preventDefault()
        inputRef.current?.focus()
        inputRef.current?.select()
        return
      }

      if (event.key === '/' && !event.metaKey && !event.ctrlKey && !event.altKey && !inEditable) {
        event.preventDefault()
        inputRef.current?.focus()
      }
    }

    document.addEventListener('keydown', onKeyDown)
    return () => {
      document.removeEventListener('keydown', onKeyDown)
    }
  }, [])

  function handleSubmit(event: SyntheticEvent<HTMLFormElement>) {
    event.preventDefault()
    const trimmed = value.trim()
    if (!trimmed) return

    if (isWalletAddress(trimmed)) {
      const normalized = trimmed.toLowerCase()
      const cachedManifest = queryClient?.getQueryData<ProtocolManifestResponse>([
        'insights',
        'protocol',
        'manifest',
      ])
      const matchedContract = cachedManifest?.contracts.find(
        (c) => c.address.toLowerCase() === normalized,
      )
      setValue('')
      inputRef.current?.blur()
      if (matchedContract) {
        trackInteraction('search', 'global_contract')
        void navigate(`/protocol/contracts/${matchedContract.key}`)
      } else {
        trackInteraction('search', 'global_wallet')
        void navigate(`/wallets/${trimmed}`)
      }
      return
    }
    if (isTxHash(trimmed)) {
      trackInteraction('search', 'global_transaction')
      setValue('')
      inputRef.current?.blur()
      void navigate(`/tx/${trimmed.toLowerCase()}`)
      return
    }

    const query = trimmed.replace(/^@+/, '')
    trackInteraction('search', 'global_divisions')
    setValue('')
    inputRef.current?.blur()
    void navigate(`/divisions?q=${encodeURIComponent(query)}`)
  }

  return (
    <form
      onSubmit={handleSubmit}
      role="search"
      aria-label={t('shell.search.name')}
      className={`relative flex items-center ${className}`}
    >
      <label htmlFor={inputId} className="sr-only">
        {t('shell.search.input')}
      </label>
      <input
        ref={inputRef}
        id={inputId}
        type="search"
        value={value}
        onChange={(event) => {
          setValue(event.target.value)
        }}
        onKeyDown={(event) => {
          if (event.key === 'Escape') {
            setValue('')
            inputRef.current?.blur()
          }
        }}
        placeholder={t('shell.search.placeholder', { examples: '0x, @, tx' })}
        className="w-full min-w-0 border border-brand-border/35 bg-app-bg h-header-action px-2 xs:px-3 font-mono text-base leading-5 text-content-primary transition-colors placeholder:font-sans placeholder:text-sm placeholder:text-content-tertiary focus:border-brand-peach/70 focus:outline-none sm:pe-8 sm:text-sm lg:pe-3 xl:pe-8"
      />
      <kbd
        aria-hidden="true"
        className="pointer-events-none absolute end-2.5 hidden border border-brand-border/30 bg-surface-panel px-1.5 py-0.5 font-mono text-xs leading-none text-content-tertiary sm:inline-block lg:hidden xl:inline-block"
      >
        /
      </kbd>
    </form>
  )
}
