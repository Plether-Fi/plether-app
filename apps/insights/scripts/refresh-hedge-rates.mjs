// Regenerate the offline fallback from the ECB archive or a local copy of it.
import { createReadStream } from 'node:fs'
import { mkdir, writeFile } from 'node:fs/promises'
import { Readable } from 'node:stream'
import { collectReferenceDays, historyUrl } from '../src/hedge/ecb.ts'

const stream = process.argv[2]
  ? Readable.toWeb(createReadStream(process.argv[2]))
  : (await fetch(historyUrl, { signal: AbortSignal.timeout(20_000) })).body
const days = await collectReferenceDays(stream)
const output = new URL('../public/hedge-data/', import.meta.url)
await mkdir(output, { recursive: true })
await writeFile(new URL('ecb.json', output), '[\n' + days.map(row => JSON.stringify(row)).join(',\n') + '\n]\n')
console.log('ECB reference data', days[0].date, 'to', days.at(-1).date)
