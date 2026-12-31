import { describe, expect, it } from 'vitest'
import cases from '../../scripts/i18n-routes.json'
import { loadCatalog, routeCatalog } from './catalog'
import { createPresentation } from '.'
import { enabledLocales, isTranslation } from './locales'
import { resolveRouteTitle } from '../navigation/routes'

describe.each(enabledLocales.filter(isTranslation))('translation coverage for %s', locale => {
  it.each(cases)('loads the catalog for $pattern ($domain)', async sample => {
    const target = new URL(sample.redirect ?? sample.url ?? sample.pattern, 'https://insights.example')
    const group = routeCatalog(target.pathname)
    const messages = await loadCatalog(locale, group)
    const presentation = createPresentation(locale, messages)
    const domains = new Set(Object.keys(messages).map(key => key.split('.')[0]))
    for (const domain of ['shell', 'formats', 'shared', sample.domain]) expect(domains).toContain(domain)
    expect(routeCatalog(target.pathname + '/')).toBe(group)
    // Titles such as “Position” can be identical. Assert that the resolver
    // actually reads each key from this translation, including nested page names.
    const keys: string[] = []
    const title = resolveRouteTitle(target.pathname, (id, values) => {
      keys.push(id)
      expect(messages).toHaveProperty([id])
      return presentation.t(id, values)
    }, presentation.fmt)
    expect(keys.length).toBeGreaterThan(0)
    expect(keys.includes('shell.title.notFound')).toBe(sample.pattern === '*')
    expect(title).not.toMatch(/shell\.|undefined|Invalid Date/)
    expect(title).toContain('Plether Insights')
  })

  it('exercises every translated domain through a reviewed route', async () => {
    const expected = Object.keys(import.meta.glob('./*/en.json')).map(file => file.split('/')[1])
    const used = new Set<string>()
    for (const sample of cases) {
      const group = routeCatalog(new URL(sample.redirect ?? sample.url ?? sample.pattern, 'https://insights.example').pathname)
      const messages = await loadCatalog(locale, group)
      for (const key of Object.keys(messages)) used.add(key.split('.')[0])
    }
    expect([...used].sort()).toEqual(expected.sort())
  })
})
