import { readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { renderHook } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import {
  DEFAULT_DOCUMENT_TITLE,
  formatPerpsDocumentTitle,
  usePerpsDocumentTitle,
} from '../usePerpsDocumentTitle'

describe('formatPerpsDocumentTitle', () => {
  it('matches the default title declared in index.html', () => {
    const html = readFileSync(resolve(process.cwd(), 'index.html'), 'utf8')
    const titleMatch = /<title>([^<]+)<\/title>/.exec(html)
    const decodedTitle = titleMatch?.[1]?.replaceAll('&amp;', '&')
    expect(decodedTitle).toBe(DEFAULT_DOCUMENT_TITLE)
  })

  it('formats a valid index price ahead of the instrument and default title', () => {
    expect(formatPerpsDocumentTitle('1.0091')).toBe(`1.0091 | PLXY | ${DEFAULT_DOCUMENT_TITLE}`)
    expect(formatPerpsDocumentTitle(' 1.0170 ')).toBe(`1.0170 | PLXY | ${DEFAULT_DOCUMENT_TITLE}`)
  })

  it.each([undefined, '', '   ', '--', '...'])('falls back to the default title for %j', (value) => {
    expect(formatPerpsDocumentTitle(value)).toBe(DEFAULT_DOCUMENT_TITLE)
  })
})

describe('usePerpsDocumentTitle', () => {
  beforeEach(() => {
    document.title = DEFAULT_DOCUMENT_TITLE
  })

  afterEach(() => {
    document.title = DEFAULT_DOCUMENT_TITLE
    vi.restoreAllMocks()
  })

  it('updates document.title with the live index price and restores the default title on unmount', () => {
    const { rerender, unmount } = renderHook(
      ({ price }: { price?: string }) => {
        usePerpsDocumentTitle(price)
      },
      { initialProps: { price: undefined as string | undefined } }
    )

    expect(document.title).toBe(DEFAULT_DOCUMENT_TITLE)

    rerender({ price: '1.0091' })
    expect(document.title).toBe(`1.0091 | PLXY | ${DEFAULT_DOCUMENT_TITLE}`)

    const titleSetter = vi.spyOn(document, 'title', 'set')
    rerender({ price: '1.0125' })
    expect(document.title).toBe(`1.0125 | PLXY | ${DEFAULT_DOCUMENT_TITLE}`)
    expect(titleSetter).toHaveBeenCalledTimes(1)
    expect(titleSetter).toHaveBeenCalledWith(`1.0125 | PLXY | ${DEFAULT_DOCUMENT_TITLE}`)

    rerender({ price: undefined })
    expect(document.title).toBe(DEFAULT_DOCUMENT_TITLE)

    rerender({ price: '1.0130' })
    expect(document.title).toBe(`1.0130 | PLXY | ${DEFAULT_DOCUMENT_TITLE}`)

    unmount()
    expect(document.title).toBe(DEFAULT_DOCUMENT_TITLE)
  })
})
