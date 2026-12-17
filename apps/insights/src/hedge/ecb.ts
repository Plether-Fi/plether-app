import { currencies, readReferenceDays } from './reference.ts'

// The official XML history is newest first. Stop the transfer after a little
// over one trading year. Never load the full multi-decade document at the edge.
export const historyUrl = 'https://www.ecb.europa.eu/stats/eurofxref/eurofxref-hist.xml'
const observations = 270
const maxBytes = 640 * 1024

export async function collectReferenceDays(stream: ReadableStream<Uint8Array>) {
  const reader = stream.getReader()
  const decoder = new TextDecoder()
  const days: Record<string, string>[] = []
  let pending = ''
  let bytes = 0
  try {
    while (days.length < observations) {
      const { value, done } = await reader.read()
      if (done) break
      bytes += value.byteLength
      if (bytes > maxBytes) throw new Error('ECB response exceeded read limit')
      pending += decoder.decode(value, { stream: true })
      const parts = pending.split('</Cube>')
      pending = parts.pop() ?? ''
      for (const part of parts) {
        const date = /<Cube\s+time=["']([\d-]+)["']\s*>/.exec(part)?.[1]
        if (!date) throw new Error('Missing ECB publication date')
        const row: Record<string, string> = { date }
        for (const match of part.matchAll(/<Cube\s+currency=["']([A-Z]{3})["']\s+rate=["']([\d.]+)["']\s*\/>/g)) {
          const [, name, rate] = match
          if (!currencies.some(code => code === name)) continue
          if (row[name]) throw new Error('Duplicate ECB quote')
          row[name] = rate
        }
        days.push(row)
        if (days.length === observations) break
      }
    }
  } finally {
    await reader.cancel()
  }
  if (days.length !== observations) throw new Error('Truncated ECB archive')
  return readReferenceDays(days.reverse())
}
