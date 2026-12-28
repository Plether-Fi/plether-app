// Optional, offline enrichment. Never run this during a build or from a browser.
// Save only weighted changes, never the individual FX quotes or API credential.
import { existsSync, readFileSync, renameSync, writeFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { setTimeout as delay } from 'node:timers/promises'
import { fileURLToPath } from 'node:url'
import { cap, componentValue8 } from '../src/hedge/basket.ts'
import { indexCurrencies } from '../src/hedge/reference.ts'
import { loadMacroInputs, MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs'

// Plether.Pyth.Basket, dxy-v1. Keep each price and contribution in integer
// protocol units until the chart converts the deltas to basis points.
const configuration = 'sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c'
const direct = code => code === 'EUR' || code === 'GBP'

export function weighted(code, quote) {
  const ticks = Math.round(quote * 1e8)
  if (typeof quote !== 'number' || !Number.isSafeInteger(ticks) || ticks <= 0 || ticks / 1e8 !== quote) {
    throw new Error('Invalid FX precision for ' + code)
  }
  const price = BigInt(ticks)
  const spot = direct(code) ? price : (10n ** 34n + price / 2n) / price / (10n ** 18n)
  return Number(componentValue8(code, spot))
}

async function history(code, win) {
  const channel = code === 'EUR' || code === 'JPY' ? 'real_time' : 'fixed_rate@200ms'
  const url = new URL('https://pyth.dourolabs.app/v1/' + channel + '/history')
  url.search = new URLSearchParams({
    symbol: 'FX.' + (direct(code) ? code + '/USD' : 'USD/' + code),
    resolution: '1', from: String(win.windowStart), to: String(win.windowEnd - 1),
  })
  const response = await fetch(url, {
    redirect: 'error', signal: AbortSignal.timeout(30000),
    headers: { Authorization: 'Bearer ' + process.env.PYTH_API_KEY },
  })
  if (!response.ok) throw new Error('Pyth history HTTP ' + response.status + ' for ' + code)
  const { s, t, c } = await response.json()
  if (s !== 'ok' || !Array.isArray(t) || !Array.isArray(c) || t.length !== c.length ||
      t.length !== (win.windowEnd - win.windowStart) / 60 ||
      t.some((timestamp, i) => timestamp !== win.windowStart + i * 60)) {
    throw new Error('Incomplete minute history for ' + code)
  }
  return c.map(price => weighted(code, price))
}

export function decomposeWindow(win, legs) {
  const count = (win.windowEnd - win.windowStart) / 60
  const toRecord = fn => Object.fromEntries(indexCurrencies.map(code => [code, fn(code)]))
  const display = i => Number(cap) - indexCurrencies.reduce((sum, code) => sum + legs[code][i], 0)
  const from = win.effectiveAt ? (Date.parse(win.effectiveAt) / 1000 - win.windowStart) / 60 - 1 : 0
  if (win.seriesId !== 'dxy-v1' || win.configurationHash !== configuration || win.displayPriceCap !== String(cap)
      || !Number.isInteger(from) || from < 0 || from >= count || win.candles.length !== count
      || indexCurrencies.some(code => legs[code]?.length !== count)) throw new Error('Unsupported or incomplete window')
  for (const [i, candle] of win.candles.entries()) {
    const value = display(i)
    if (candle.timestamp !== win.windowStart + i * 60 || !candle.priceComplete || !Number.isSafeInteger(value)
        || value <= 0 || value >= Number(cap)) throw new Error('Invalid minute at ' + i)
    if (win.sourceType === 'pyth_reconstructed' && value !== Number(cap) - Number(candle.rawClosePrice)) {
      throw new Error('Reconstructed basket differs at minute ' + i)
    }
  }
  const changes = {}
  for (const offset of win.effectiveAt ? [1, 15, 60, 90] : [count - 1]) {
    const to = from + offset
    if (to >= count) continue
    // PLXY = cap − basket. A falling leg contributes positively to the dollar.
    changes[offset] = toRecord(code => legs[code][from] - legs[code][to])
  }
  return { inputDigest: win.inputDigest, start: display(from), changes }
}

async function collect() {
  const { flags } = parseCliArgs(process.argv.slice(2))
  if (!process.env.PYTH_API_KEY) throw new Error('Set PYTH_API_KEY for the offline Pyth history read')
  const target = resolve(flags.get('out') ?? resolve(MACRO_DATA_DIR, 'currency-moves.json'))
  const output = existsSync(target) ? JSON.parse(readFileSync(target, 'utf8')) : {}
  const { windowsByKey } = loadMacroInputs()
  for (const [key, win] of windowsByKey) {
    if (flags.has('slug') && flags.get('slug') !== win.slug) continue
    if (output[key]?.inputDigest === win.inputDigest) continue
    const legs = {}
    for (const code of indexCurrencies) {
      // The public IP quota is shared with the trading application.
      legs[code] = await history(code, win)
      await delay(1100)
    }
    output[key] = decomposeWindow(win, legs)
    const lines = Object.keys(output).sort().map(k => '  ' + JSON.stringify(k) + ': ' + JSON.stringify(output[k]))
    writeFileSync(target + '.tmp', '{\n' + lines.join(',\n') + '\n}\n')
    renameSync(target + '.tmp', target)
    console.log(key, win.sourceType, 'checked', win.candles.length, 'minutes')
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  await collect()
}
