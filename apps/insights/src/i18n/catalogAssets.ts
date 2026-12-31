// URL imports let optional JSON fail independently of Vite's JS preload/reload handler.
export const urls = import.meta.glob<string>('./*/*-*.json', {
  import: 'default', query: '?url&no-inline', eager: true,
})
