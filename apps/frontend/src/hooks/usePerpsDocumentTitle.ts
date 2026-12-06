import { useEffect } from 'react'

export const DEFAULT_DOCUMENT_TITLE = 'Plether.com - Trade & hedge dollar index perpetuals. Onchain.'

export function formatPerpsDocumentTitle(indexPrice: string | undefined): string {
  const normalizedPrice = indexPrice?.trim()
  if (!normalizedPrice || normalizedPrice === '--' || normalizedPrice === '...') {
    return DEFAULT_DOCUMENT_TITLE
  }

  return `${normalizedPrice} | PLXY | ${DEFAULT_DOCUMENT_TITLE}`
}

export function usePerpsDocumentTitle(indexPrice: string | undefined): void {
  useEffect(() => {
    document.title = formatPerpsDocumentTitle(indexPrice)
  }, [indexPrice])

  useEffect(() => {
    return () => {
      document.title = DEFAULT_DOCUMENT_TITLE
    }
  }, [])
}
