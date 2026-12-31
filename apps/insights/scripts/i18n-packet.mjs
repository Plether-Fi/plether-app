// An offline review copy. Only fixture captures from the same translation
// revision are eligible. Never link live API captures or contact a service.
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs'
import { basename } from 'node:path'
import { parseArgs } from 'node:util'
import translations from '../src/i18n/translations.json' with { type: 'json' }
import { readMessages } from './i18n.mjs'
import routes from './i18n-routes.json' with { type: 'json' }
import release from '../src/i18n/release.json' with { type: 'json' }

const output = 'test-results/design'
const { values: { locale } } = parseArgs({ options: { locale: { type: 'string', default: 'de-DE' } } })
const { english, translation, digest } = readMessages(locale)
const { alias, name } = translations[locale]
const language = new Intl.DisplayNames('en', { type: 'language' }).of(locale === 'pt-BR' ? locale : locale === 'zh-CN' ? 'zh-Hans' : alias)
const messages = Object.keys(english).sort().map(id => [id, english[id], translation[id]])
const contexts = {
  shell: 'Every route, including the header, drawer, footer and titles',
  shared: 'Common controls and recovery messages throughout Insights',
  formats: 'Numbers, units, times and missing values throughout Insights',
  analytics: 'Shared analytics views, including Execution, wallets and transaction details',
  sharing: 'Share dialogs, card artwork, accessible descriptions and social posts',
  registry: 'Protocol, contract details and wallet event labels',
  liquidation: 'Liquidation receipts on /tx/:txHash',
}
for (const [id] of messages) {
  const domain = id.split('.')[0]
  if (!contexts[domain]) {
    const patterns = routes.filter(route => route.domain === domain).map(route => route.pattern)
    if (!patterns.length) throw new Error('Missing review context for ' + domain)
    contexts[domain] = [...new Set(patterns)].join(' · ')
  }
}

// Prefer a release capture when several fixture runs cover the same view.
const shots = new Map()
const pilot = locale === 'de-DE' ? 'pilot' : 'pilot-' + locale
for (const set of ['release-' + locale, 'fixtures-' + locale, pilot]) {
  const folder = output + '/' + set
  if (!existsSync(folder + '/report.json')) continue
  for (const shot of JSON.parse(readFileSync(folder + '/report.json', 'utf8'))) {
    if (shot.digest !== digest || shot.issues?.length || !['en', locale].includes(shot.locale)) continue
    const name = basename(shot.file)
    if (shot.file !== folder + '/' + name || !name.endsWith('.png') || !existsSync(shot.file)) continue
    const label = [shot.path, shot.state?.replaceAll('-', ' '), shot.locale].filter(Boolean).join(' · ')
    const key = [label, shot.width, shot.theme].join('|')
    if (!shots.has(key)) shots.set(key, { label, file: set + '/' + name, width: shot.width, theme: shot.theme })
  }
}
const captures = [...shots.values()]
const data = { locale, name, language, digest, enabled: release[locale].enabled, messages, contexts, captures }
const template = readFileSync(new URL('./i18n-review.html', import.meta.url), 'utf8')
const file = output + '/' + locale + '-review.html'
mkdirSync(output, { recursive: true })
writeFileSync(file, template.replace('/* REVIEW_DATA */', () => JSON.stringify(data).replaceAll('<', '\\u003c')))
console.log(`${file} · ${messages.length} messages · ${captures.length} screenshots\nCatalog SHA-256 ${digest}`)
if (!captures.length) console.log('Run npm run design:review -- --locale ' + locale + ' to include current fixture screenshots.')
