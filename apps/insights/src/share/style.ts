export const CARD_STYLES = ['orange', 'plum'] as const
export type ShareCardStyle = typeof CARD_STYLES[number]
export const DEFAULT_CARD_STYLE = CARD_STYLES[0]

// Keep the ordinary share URL short. Only the optional palette needs a query.
export function readCardStyle(params: URLSearchParams): ShareCardStyle {
  return params.get('style') === 'plum' ? 'plum' : DEFAULT_CARD_STYLE
}

export function withCardStyle(url: string, style: ShareCardStyle): string {
  if (style === DEFAULT_CARD_STYLE && !url.includes('style=')) return url
  const target = new URL(url)
  if (style === DEFAULT_CARD_STYLE) target.searchParams.delete('style')
  else target.searchParams.set('style', style)
  return target.href
}

export function defaultOgPath(style: ShareCardStyle) {
  return style === 'plum' ? '/og/default-plum.png' : '/og/default.png'
}
