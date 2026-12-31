import assert from 'node:assert/strict'
import { test } from 'node:test'
import { catalogDigest, inventory, translatedLocales, rawCopy, readCatalog, releaseIssues, routeIssues, validatePair } from './i18n.mjs'

test('flat, namespaced, nonempty messages and duplicate decoded IDs', () => {
  const read = text => readCatalog(text, 'shared', 'shared/en.json')
  assert.deepEqual(read('{"shared.ok":"OK"}'), { 'shared.ok': 'OK' })
  assert.throws(() => read('{"shared.ok":"OK","shared.o\\u006b":"Proceed"}'), /duplicate ID shared.ok/)
  assert.throws(() => read('{"other.ok":"OK"}'), /expected shared/)
  assert.throws(() => read('{"shared.ok":"  "}'), /empty/)
  assert.throws(() => read('{"shared.ok":{"message":"OK"}}'), /invalid message/)
})

test('catalog parity rejects missing and extra translations in the same pass', () => {
  const issues = validatePair({ a: 'A', b: 'B' }, { a: 'A', c: 'C' }, 'de-DE')
  assert.deepEqual(issues, ['b missing de-DE translation', 'c missing English source'])
})

test('ICU validation accepts reordering and checks nested slots, tags and plural rules', () => {
  const en = { example: '{count, plural, one {<link>{name}</link>} other {# entries}} · {time, time}' }
  const de = { example: '{time, time} · {count, plural, one {<link>{name}</link>} other {# Einträge}}' }
  assert.deepEqual(validatePair(en, de, 'de-DE'), [])
  assert.deepEqual(validatePair({ age: '{count, number}d ago' },
    { age: 'vor {count, plural, one {# Tag} other {# Tagen}}' }, 'de-DE'), [])
  for (const [needle, replacement] of [['{name}', '{alias}'], ['time, time', 'time, number'],
    ['<link>{name}</link>', '<b>{name}</b>'], ['one', '=0'], ['plural', 'selectordinal']]) {
    const [error] = validatePair(en, { example: de.example.replace(needle, replacement) }, 'de-DE')
    assert.match(error, /example incompatible ICU/)
  }
  assert.match(validatePair(en, { example: '{n, plural, one {entry}}' }, 'es-ES')[0], /MISSING_OTHER_CLAUSE/)
  assert.match(validatePair({ example: '<b>broken' }, de, 'de-DE')[0], /example invalid ICU/)
  assert.match(validatePair({ example: '{side, select, buy {Buy} other {Sell}}' },
    { example: '{side, select, sell {Verkauf} other {Kauf}}' }, 'de-DE')[0], /incompatible ICU/)
})

test('source edits require explicit review, unaffected hashes are stable', () => {
  const { hashes } = inventory({ a: 'A', b: 'B', c: 'C' }, {})
  const next = { d: 'D', b: 'B', a: 'Changed' }
  const diff = inventory(next, hashes)
  assert.deepEqual(diff.changes, ['~ a', '+ d', '- c'])
  assert.deepEqual(diff.stale, ['a'])
  assert.equal(diff.hashes.b, hashes.b)
  assert.deepEqual(inventory(next, hashes, ['a']).stale, [])
  assert.deepEqual(inventory(next, diff.hashes).changes, [])
})

test('browser components reject literal JSX copy while allowing identifiers and translated slots', () => {
  const check = jsx => rawCopy('src/Example.tsx', jsx)
  assert.deepEqual(check('<a href="/register" aria-label={t("shell.register")}>PLXY · {name}</a>'), [])
  assert.deepEqual(check('<button title={t("shared.action")}>{active ? t("shared.ok") : null}</button>'), [])
  assert.equal(check('<p aria-description={tip ?? "Learn more"}>{ready && ("Ready")}</p>').length, 2)
  assert.equal(check('<div aria-label="Status" title={ok ? "Done" : "Error"}>Try again</div>').length, 4)
  assert.equal(check('<input placeholder={`Look up ${term}`} />').length, 1)
  assert.equal(check('<td data-label="Profit">{"Close"}</td>').length, 2)
})

test('public release requires review of both sides of the actual catalog, with a reversible switch', () => {
  const en = { a: 'Confirm', b: 'Close' }
  const de = { a: 'Bestätigen', b: 'Schließen' }
  const digest = catalogDigest(en, de)
  const off = Object.fromEntries(translatedLocales.map(tag => [tag, { enabled: false, reviewedCatalog: null }]))
  const digests = { 'de-DE': digest, 'es-ES': catalogDigest(en, { a: 'Confirmar', b: 'Cerrar' }),
    'fr-FR': catalogDigest(en, { a: 'Confirmer', b: 'Fermer' }) }
  const check = (enabled, reviewedCatalog) =>
    releaseIssues({ ...off, 'de-DE': { enabled, reviewedCatalog } }, digests)
  assert.deepEqual(check(false, null), [])
  assert.deepEqual(check(false, 'old'), [])
  assert.deepEqual(check(true, catalogDigest({ b: en.b, a: en.a }, de)), [])
  assert.match(check(true, null)[0], /lacks review/)
  assert.match(check(true, catalogDigest({ ...en, b: 'Sell' }, de))[0], /lacks review/)
  assert.match(check(true, catalogDigest(en, { ...de, b: 'Verkaufen' }))[0], /lacks review/)
  assert.match(check('false', digest)[0], /Invalid/)
  assert.match(releaseIssues(null, digests)[0], /Invalid/)
  assert.match(releaseIssues({ ...off, 'ar-XB': { enabled: true } }, digests)[0], /Invalid/)
  assert.match(releaseIssues({ 'de-DE': off['de-DE'] }, digests)[0], /Invalid/)
  const spanish = { ...off, 'es-ES': { enabled: true, reviewedCatalog: digests['es-ES'] } }
  assert.deepEqual(releaseIssues(spanish, digests), [])
  assert.match(releaseIssues({ ...spanish, 'fr-FR': spanish['es-ES'] }, digests)[0], /fr-FR .*lacks review/)
  assert.deepEqual(releaseIssues({ ...spanish, 'fr-FR': { enabled: true, reviewedCatalog: digests['fr-FR'] } }, digests), [])
  assert.match(releaseIssues(spanish, {})[0], /es-ES .*lacks review/)
})

test('locale review inventory covers lazy page branches, specific routes, redirects and 404', () => {
  const app = `
    const Example = lazy(() => import('./pages/Example'))
    const routes = <Routes>
      <Route path="/wallets/:address" element={<Example />} />
      <Route path="/legacy" element={<Navigate to="/wallets/0xabc" />} />
      <Route path="*" element={<NotFound />} />
    </Routes>`
  const samples = [
    { pattern: '/wallets/:address', url: '/wallets/0xabc?tab=events#item', domain: 'wallet', page: 'Example' },
    { pattern: '/legacy', domain: 'wallet', redirect: '/wallets/0xabc' },
    { pattern: '*', url: '/oops', domain: 'shell' },
  ]
  assert.deepEqual(routeIssues(app, samples), [])
  assert.match(routeIssues(app, [...samples, { ...samples[0], url: undefined }])[0], /concrete/)
  assert.match(routeIssues(app, samples.slice(1)).join(' '), /Missing locale review page Example/)
  assert.match(routeIssues(app, samples.slice(0, -1)).join(' '), /Missing locale review route \*/)
  assert.match(routeIssues(app, [...samples, { ...samples[2], url: '/legacy' }])[0], /Wrong locale review route/)
  assert.match(routeIssues(app, [...samples, { ...samples[1], redirect: '/retired' }])[0], /redirect/)
  assert.match(routeIssues(app, [...samples, { ...samples[0], domain: 'missing' }])[0], /domain/)
})
