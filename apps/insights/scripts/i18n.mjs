import { createHash } from 'node:crypto'
import { existsSync, readFileSync, readdirSync, writeFileSync } from 'node:fs'
import { dirname, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import { parse, TYPE } from '@formatjs/icu-messageformat-parser'
import ts from 'typescript'
import { matchRoutes } from 'react-router-dom'
import cases from './i18n-routes.json' with { type: 'json' }
import translations from '../src/i18n/translations.json' with { type: 'json' }
import release from '../src/i18n/release.json' with { type: 'json' }

const root = resolve(import.meta.dirname, '../src')
const domains = readdirSync(resolve(root, 'i18n'), { withFileTypes: true })
  .filter(entry => entry.isDirectory()).map(entry => entry.name).sort()

// Follow local imports, including lazy pages, instead of maintaining a second
// hand-written list of components. Keep the standalone story controls covered.
function browserComponents() {
  const visited = new Set()
  const components = new Set([
    'components/RegistrationWalletStep.tsx', 'components/RegistrationReviewStep.tsx',
    'components/Sparkline.tsx', 'components/WalletSearch.tsx',
  ])
  function walk(file) {
    if (visited.has(file)) return
    visited.add(file)
    const source = readFileSync(file, 'utf8')
    if (file.endsWith('.tsx')) components.add(relative(root, file))
    for (const { fileName } of ts.preProcessFile(source, true, true).importedFiles) {
      if (!fileName.startsWith('.')) continue
      const path = resolve(dirname(file), fileName)
      const candidates = /\.tsx?$/.test(path) ? [path] : ['.ts', '.tsx', '/index.ts', '/index.tsx'].map(ext => path + ext)
      const module = candidates.find(existsSync)
      if (module) walk(module)
    }
  }
  walk(resolve(root, 'main.tsx'))
  return components
}

export function routeIssues(source, samples) {
  const app = ts.createSourceFile('App.tsx', source, ts.ScriptTarget.Latest, true)
  const routes = []
  const pages = new Set()
  const issues = []
  function visit(node) {
    if ((ts.isJsxSelfClosingElement(node) || ts.isJsxOpeningElement(node)) && node.tagName.getText() === 'Route') {
      const attr = node.attributes.properties.find(prop => ts.isJsxAttribute(prop) && prop.name.getText() === 'path')
      const path = attr?.initializer
      if (path && ts.isStringLiteral(path)) routes.push({ path: path.text })
      else issues.push('Expected an explicit <Route path> for locale coverage')
    }
    if (ts.isCallExpression(node) && node.expression.kind === ts.SyntaxKind.ImportKeyword) {
      const name = node.arguments[0]?.text
      if (name?.startsWith('./pages/')) pages.add(name.slice('./pages/'.length))
    }
    ts.forEachChild(node, visit)
  }
  visit(app)
  for (const { path } of routes) {
    if (!samples.some(sample => sample.pattern === path)) issues.push('Missing locale review route ' + path)
  }
  for (const page of pages) {
    if (!samples.some(sample => sample.page === page)) issues.push('Missing locale review page ' + page)
  }
  const concrete = url => /^\/(?!\/)/.test(url) && !/\/:[^/?#]+/.test(url)
  for (const { pattern, url = pattern, page, domain, redirect } of samples) {
    if (!concrete(url)) issues.push('Expected a concrete locale review URL for ' + pattern)
    const matched = matchRoutes(routes, url)?.at(-1)?.route.path
    if (matched !== pattern) issues.push('Wrong locale review route for ' + url + ' (expected ' + pattern + ')')
    if (page && !pages.has(page)) issues.push('Unknown locale review page ' + page)
    if (!domains.includes(domain)) issues.push('Unknown locale review domain ' + domain)
    if (redirect && (!concrete(redirect) || !matchRoutes(routes, redirect)?.some(match => match.route.path !== '*'))) {
      issues.push('Unknown locale review redirect ' + redirect)
    }
  }
  return issues
}

export function readCatalog(source, domain, file) {
  const catalog = JSON.parse(source)
  if (!catalog || typeof catalog !== 'object' || Array.isArray(catalog) || !Object.keys(catalog).length) {
    throw new Error(`${file} must be a non-empty object`)
  }
  // JSON.parse alone quietly discards earlier entries with the same decoded key.
  const properties = ts.parseJsonText(file, source).statements[0].expression.properties
  const seen = new Set()
  for (const { name: { text: id } } of properties) {
    if (seen.has(id)) throw new Error(`${file} duplicate ID ${id}`)
    seen.add(id)
    if (!id.startsWith(domain + '.') || id === domain + '.') throw new Error(`${file} expected ${domain}.* ID, got ${id}`)
    if (typeof catalog[id] !== 'string' || !catalog[id].trim()) throw new Error(`${file} empty or invalid message ${id}`)
  }
  return catalog
}

// Allow translators to reorder and repeat arguments and use their own plural
// categories. Named select values and explicit numeric cases are data.
function signature(message) {
  const parts = new Set()
  function collect(elements) {
    for (const node of elements) {
      if (node.type === TYPE.literal || node.type === TYPE.pound) continue
      let kind = TYPE[node.type]
      if (node.options) {
        const keys = Object.keys(node.options).sort()
        if (node.type === TYPE.plural) {
          // A number in abbreviated English ("3d") can require plural
          // agreement when spelled out in another language ("3 Tagen").
          const exact = keys.filter(key => key.startsWith('='))
          kind = node.pluralType === 'cardinal' && !node.offset && !exact.length
            ? 'number'
            : `plural:${node.pluralType}:${node.offset}:${exact.join(',')}`
        } else kind += ':' + keys.join(',')
        for (const { value } of Object.values(node.options)) collect(value)
      }
      if (node.children) collect(node.children)
      parts.add(`${node.value}:${kind}`)
    }
  }
  collect(parse(message, { requiresOtherClause: true }))
  return [...parts].sort().join(' ')
}

export function validatePair(english, translation, locale) {
  const issues = []
  for (const id of new Set([...Object.keys(english), ...Object.keys(translation)])) {
    if (!Object.hasOwn(english, id)) issues.push(`${id} missing English source`)
    else if (!Object.hasOwn(translation, id)) issues.push(`${id} missing ${locale} translation`)
    else {
      try {
        const expected = signature(english[id])
        const actual = signature(translation[id])
        if (expected !== actual) issues.push(`${id} incompatible ICU placeholders (en [${expected}], ${locale} [${actual}])`)
      } catch (error) {
        issues.push(`${id} invalid ICU message (${locale}: ${error.message})`)
      }
    }
  }
  return issues
}

const visibleProps = new Set([
  'alt', 'title', 'placeholder', 'data-label', 'label', 'message',
  'aria-label', 'aria-valuetext', 'aria-description', 'aria-roledescription', 'aria-placeholder',
])
const invariant = new Set(['Plether Macro', 'Plether', 'Insights', 'Plether Insights', 'Plether Labs Limited', 'PLXY', 'USD', 'USDG', 'USDC', 'UTC'])

// Literal protocol symbols and ABI terms must also survive pseudolocalization.
const technical = new Set([
  'CfdEngine', 'CfdEngine.marketClosures[]', 'CfdEngineLens', 'CfdEngineProtocolLens', 'ECDSAValidator',
  'ETH', 'EmergencyPauseCoordinator', 'EntryPoint', 'HousePool', 'HousePool.paused()',
  'JuniorVault', 'KernelFactory', 'MarginClearinghouse', 'MarketCalendarLib', 'OrderFinalized',
  'PLXY-PERP', 'PerpsPublicLens.getProtocolStatus()', 'PletherOracle', 'PletherOracle.getOrderPolicy(close)', 'PletherOracle.getOrderPolicy(open)',
  'SeniorVault', 'SettlementMonitorLens', 'SettlementMonitorLens.getSettlementHealth()', 'TerminalNavBookV2', '.balanceOf',
  'cast', 'cast send', 'convertToAssets', 'debug_traceTransaction', 'eth_call',
  'eth_estimateGas', 'eth_getCode', 'eth_getLogs', 'eth_supportedEntryPoints', 'fallback()',
  'from', 'getAccountLedgerSnapshot', 'keccak256', 'pure', 'topic0',
  'view',
])

export function rawCopy(file, source) {
  const tree = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, true)
  const issues = []
  function check(node) {
    const text = node.text.replace(/&(?:nbsp|amp|lt|gt|quot);/g, ' ').trim()
    const words = text.match(/\p{L}+/gu)
    if (/^\/api\/insights\/v1\/[\w/:.-]+$/.test(text.trim()) || technical.has(text.trim())) return
    if (!words || invariant.has(words.join(' '))) return
    const line = tree.getLineAndCharacterOfPosition(node.getStart(tree)).line + 1
    issues.push(`${file}:${line} move visible copy to a catalog: ${text}`)
  }
  function visibleValue(node) {
    if (!node) return
    if (ts.isStringLiteralLike(node)) check(node)
    else if (ts.isParenthesizedExpression(node)) visibleValue(node.expression)
    else if (ts.isBinaryExpression(node)) {
      if ([ts.SyntaxKind.QuestionQuestionToken, ts.SyntaxKind.BarBarToken].includes(node.operatorToken.kind)) {
        visibleValue(node.left)
        visibleValue(node.right)
      } else if (node.operatorToken.kind === ts.SyntaxKind.AmpersandAmpersandToken) visibleValue(node.right)
    } else if (ts.isConditionalExpression(node)) {
      visibleValue(node.whenTrue)
      visibleValue(node.whenFalse)
    } else if (ts.isTemplateExpression(node)) {
      check(node.head)
      for (const span of node.templateSpans) check(span.literal)
    }
  }
  function visit(node) {
    if (ts.isJsxText(node)) check(node)
    if (ts.isJsxExpression(node) && !ts.isJsxAttribute(node.parent)) visibleValue(node.expression)
    if (ts.isJsxAttribute(node) && visibleProps.has(node.name.getText())) {
      visibleValue(node.initializer?.expression ?? node.initializer)
    }
    ts.forEachChild(node, visit)
  }
  visit(tree)
  return issues
}

// English catalogs are the source. Extraction can add or retire IDs, but
// accepting an English edit requires naming its ID after checking the translation.
export function inventory(english, previous, reviewed = []) {
  const hashes = {}
  const changes = []
  const stale = []
  for (const id of Object.keys(english).sort()) {
    const hash = createHash('sha256').update(english[id]).digest('hex').slice(0, 16)
    if (!Object.hasOwn(previous, id)) changes.push(`+ ${id}`)
    else if (previous[id] !== hash) {
      changes.push(`~ ${id}`)
      if (!reviewed.includes(id)) stale.push(id)
    }
    hashes[id] = hash
  }
  for (const id of Object.keys(previous)) {
    if (!Object.hasOwn(english, id)) changes.push(`- ${id}`)
  }
  return { hashes, changes, stale }
}

// Individual English hashes track translation freshness. The release digest
// binds both languages to the exact copy reviewed by language and domain owners.
export function catalogDigest(english, translation) {
  const rows = Object.keys(english).sort().map(id => [id, english[id], translation[id]])
  return createHash('sha256').update(JSON.stringify(rows)).digest('hex')
}

export const translatedLocales = Object.keys(translations)

export function releaseIssues(config, digests) {
  if (!config || Object.keys(config).length !== translatedLocales.length ||
      translatedLocales.some(tag => typeof config[tag]?.enabled !== 'boolean')) {
    return ['Invalid public language configuration. Expected one release setting for each of ' + translatedLocales.join(', ') + '.']
  }
  const issues = []
  for (const tag of translatedLocales) {
    if (config[tag].enabled && (!digests[tag] || config[tag].reviewedCatalog !== digests[tag])) {
      issues.push(`The ${tag} release lacks review of this catalog. Keep it disabled until fluent and domain review are complete.`)
    }
  }
  return issues
}

export function readMessages(locale) {
  if (!translatedLocales.includes(locale)) throw new Error('Unsupported translation: ' + locale)
  const english = {}
  const translation = {}
  const issues = []
  for (const domain of domains) {
    const catalog = tag => {
      const file = `i18n/${domain}/${tag}.json`
      return readCatalog(readFileSync(resolve(root, file), 'utf8'), domain, file)
    }
    const source = catalog('en')
    const target = catalog(locale)
    issues.push(...validatePair(source, target, locale))
    Object.assign(english, source)
    Object.assign(translation, target)
  }
  if (issues.length) throw new Error(issues.join('\n'))
  return { english, translation, digest: catalogDigest(english, translation) }
}

export function readTranslations() {
  const messages = {}
  const digests = {}
  for (const tag of translatedLocales) {
    const { english, translation, digest } = readMessages(tag)
    messages.en = english
    messages[tag] = translation
    digests[tag] = digest
  }
  return { messages, digests }
}

function run(command, ids) {
  if (!['extract', 'check', 'review'].includes(command) || (command === 'review') !== Boolean(ids.length)) {
    throw new Error('Usage: node scripts/i18n.mjs extract | check | review <id> ...')
  }
  const { messages: { en: english }, digests } = readTranslations()
  const issues = []
  const file = resolve(root, 'i18n/source-hashes.json')
  const previous = existsSync(file) ? JSON.parse(readFileSync(file, 'utf8')) : {}
  const { hashes, changes, stale } = inventory(english, previous, ids)
  if (changes.length) console.log(changes.join('\n'))
  for (const id of ids) {
    if (!Object.hasOwn(english, id)) issues.push(`Unknown review ID ${id}`)
  }
  if (stale.length) issues.push(`Review all translations against changed English, then run node scripts/i18n.mjs review ${stale.join(' ')}`)
  if (command === 'check') {
    if (changes.length) issues.push('Source inventory out of date. Run npm run i18n:extract for additions or removals.')
    const components = browserComponents()
    issues.push(...routeIssues(readFileSync(resolve(root, 'App.tsx'), 'utf8'), cases))
    issues.push(...releaseIssues(release, digests))
    for (const path of components) {
      issues.push(...rawCopy(path, readFileSync(resolve(root, path), 'utf8')))
    }
  }
  if (issues.length) throw new Error(issues.join('\n'))
  if (command === 'check') {
    const count = key => new Set(cases.map(sample => sample[key]).filter(Boolean)).size
    console.log(`Covered ${count('pattern')} routes and ${count('page')} lazy pages.`)
    for (const tag of translatedLocales) console.log(tag, release[tag].enabled ? 'released' : 'disabled')
  }
  if (command !== 'check') writeFileSync(file, JSON.stringify(hashes, null, 2) + '\n')
  console.log(`Validated ${Object.keys(hashes).length} Insights messages (en, ${translatedLocales.join(', ')}).`)
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  try {
    run(process.argv[2], process.argv.slice(3))
  } catch (error) {
    console.error(error.message)
    process.exitCode = 1
  }
}
