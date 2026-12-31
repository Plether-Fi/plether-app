import { useI18n } from '../i18n'
import { useId, useState, type SyntheticEvent } from 'react'
import { useNavigate } from 'react-router-dom'
import { trackInteraction } from '../analytics/client'
import { isTxHash, isWalletAddress } from '../utils/format'

export function WalletSearch({ compact = false, className = '' }: { compact?: boolean; className?: string }) {
  const { t } = useI18n()
  const navigate = useNavigate()
  const inputId = useId()
  const errorId = useId()
  const [value, setValue] = useState('')
  const [error, setError] = useState(false)

  function handleSubmit(event: SyntheticEvent<HTMLFormElement>) {
    event.preventDefault()
    const trimmed = value.trim()
    if (isWalletAddress(trimmed)) {
      trackInteraction('search', 'wallet_address')
      setError(false)
      setValue('')
      void navigate(`/wallets/${trimmed}`)
      return
    }
    if (isTxHash(trimmed)) {
      trackInteraction('search', 'wallet_transaction')
      setError(false)
      setValue('')
      void navigate(`/tx/${trimmed.toLowerCase()}`)
      return
    }
    setError(true)
  }

  return (
    <form onSubmit={handleSubmit} role="search" aria-label={t('shell.inspect.label')} className={className} noValidate>
      <label htmlFor={inputId} className="sr-only">
        {t('shell.inspect.input')}
      </label>
      <div className="flex min-w-0 items-stretch max-lg:min-h-touch">
        <input
          id={inputId}
          type="search"
          dir="auto"
          value={value}
          onChange={(event) => {
            setValue(event.target.value)
            if (error) setError(false)
          }}
          placeholder={compact ? t('shell.inspect.compact') : t('shell.inspect.hint')}
          aria-invalid={error}
          aria-describedby={error ? errorId : undefined}
          className={`w-full min-w-0 flex-1 border border-brand-border/35 bg-app-bg font-mono text-content-primary placeholder:font-sans placeholder:text-xs placeholder:text-content-tertiary sm:placeholder:text-sm ${
            compact ? 'px-3 py-1.5 text-base sm:text-xs' : 'px-3 py-2 text-base sm:px-4 sm:py-2.5 sm:text-sm'
          }`}
        />
        <button
          type="submit"
          className={`shrink-0 border border-s-0 border-brand-border/35 bg-surface-raised font-semibold text-brand-peach transition-colors hover:border-interactive hover:bg-brand-peach/90 hover:text-on-accent ${
            compact ? 'px-3 py-1.5 text-xs' : 'px-4 py-2 text-sm sm:py-2.5'
          }`}
        >
          {t('shell.inspect.submit')}
        </button>
      </div>
      {error ? (
        <p id={errorId} role="alert" className="mt-1.5 text-xs text-negative">
          {t('shell.inspect.error')}
        </p>
      ) : null}
    </form>
  )
}
