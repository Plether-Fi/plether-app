// Publication only. Construct a closed set of facts from the original release.
// Price candles, polls, later transcripts, minutes and later revisions never
// enter a model prompt. A revision *announced in this release* belongs to it.
import { createHash } from 'node:crypto'
import { estimateNames, monthlyMeasures, quarterlyMeasures } from './bea.ts'
import { formatReferencePeriod } from './math.ts'
import { netRevision } from './report.ts'
import { forecastRate, policyRate } from './desk/policyFormat.ts'
import type { MacroEventSnapshot } from './types.ts'

type Release = Pick<MacroEventSnapshot, 'event' | 'fomcPrior' | 'ecbPrior' | 'bojPrior'>
const date = new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'short', year: 'numeric', timeZone: 'UTC' })
const month = new Intl.DateTimeFormat('en-US', { month: 'long', year: 'numeric', timeZone: 'UTC' })
const count = (n: number) => Math.abs(n).toLocaleString('en-US')
const jobs = (n: number) => n === 0 ? 'were unchanged' : (n > 0 ? 'rose by ' : 'fell by ') + count(n)
const rate = (n: number) => n === 0 ? 'were unchanged' : (n > 0 ? 'rose ' : 'fell ') + forecastRate(Math.abs(n))
const effect = (n: number) => n === 0 ? 'had no net effect' :
  (n > 0 ? 'added ' : 'subtracted ') + (Math.abs(n) / 1000).toFixed(3) + ' percentage points'

function contribution(hundredths: number) {
  if (!hundredths) return 'had no net effect'
  return (hundredths > 0 ? 'added ' : 'subtracted ') + (Math.abs(hundredths) / 100).toFixed(2) + ' percentage points'
}

function policy(current: number, previous: number, level: string) {
  const change = current - previous
  return change === 0 ? 'held at ' + level :
    (change > 0 ? 'rose ' : 'fell ') + String(Math.abs(change)) + ' basis points to ' + level
}

export function summaryFacts({ event, fomcPrior, ecbPrior, bojPrior }: Release) {
  const r = event.values.report
  if (!event.published || event.schedulingStatus !== 'released' || r?.kind !== event.catalyst ||
      r.headline !== event.values.firstActual?.scaledInt || r.referencePeriod !== event.referencePeriod) return null

  const values: Record<string, string> = {}
  const sources = [r.sourceUrl]
  const bank = r.kind === 'boj' || r.kind === 'ecb' || r.kind === 'fomc'
  values.date = bank ? date.format(new Date(r.publishedAt)) : r.kind === 'gdp'
    ? formatReferencePeriod(r.referencePeriod) + ' ' + estimateNames[r.estimate].toLowerCase() + ' estimate'
    : month.format(new Date(r.referencePeriod + '-01'))
  let notes: unknown
  if (r.kind === 'nfp') {
    values.headline = jobs(r.headline * 1000)
    values.private = jobs(r.private)
    values.goods = jobs(r.goods)
    values.services = jobs(r.services)
    for (const [id, value] of Object.entries(r.industries)) values[id] = jobs(value)
    const revision = netRevision(r)
    values.revision = !revision ? 'were unchanged on net' :
      (revision > 0 ? 'were revised up by ' : 'were revised down by ') + count(revision) + ' in total'
    values.unemployment = forecastRate(r.households.unemployment)
    values.participation = forecastRate(r.households.participation)
    values.annualPay = forecastRate(r.pay.annual)
    values.diffusion = (r.privateDiffusion / 10).toFixed(1)
  } else if (r.kind === 'cpi') {
    values.headline = rate(r.headline)
    for (const [key, component] of Object.entries(r.components)) {
      if (typeof component.monthly === 'number') values[key] = rate(component.monthly)
      values[key + 'Effect'] = effect(component.effect)
    }
    if (typeof r.annual === 'number') values.annual = forecastRate(r.annual)
    if (typeof r.coreAnnual === 'number') values.coreAnnual = forecastRate(r.coreAnnual)
  } else if (r.kind === 'ppi') {
    values.headline = rate(r.headline)
    values.annual = forecastRate(r.annual)
    for (const [key, sector] of Object.entries(r.finalDemand)) values[key] = rate(sector.monthly)
    // Products can switch adjustment status. Keep only the seasonally
    // adjusted observations alongside the adjusted headline.
    for (const id of ['gasoline', 'diesel', 'fuelMargins'] as const) {
      if (r.products[id].adjustment === 'SA') values[id] = rate(r.products[id].monthly)
    }
    const previous = r.revisions.at(0)
    if (previous && previous.before !== 'first_published' && previous.period === r.previousRelease.referencePeriod) {
      sources.push(r.previousRelease.sourceUrl)
      values.priorMonth = month.format(new Date(previous.period + '-01'))
      values.priorFirst = forecastRate(previous.before.headline)
      values.priorRevised = forecastRate(previous.after.headline)
    }
    notes = r.drivers
  } else if (r.kind === 'pce') {
    for (const id of Object.keys(monthlyMeasures) as (keyof typeof monthlyMeasures)[]) values[id] = forecastRate(r[id])
    values.annual = forecastRate(r.annual)
    values.coreAnnual = forecastRate(r.coreAnnual)
    for (const [id, c] of Object.entries(r.components)) {
      values[id] = contribution(c.effect)
      values[id + 'Prices'] = rate(c.price)
      values[id + 'Spending'] = forecastRate(c.real)
    }
    const previous = r.revisions[0]
    sources.push(r.previousRelease.sourceUrl)
    values.priorMonth = formatReferencePeriod(previous.period)
    values.priorFirst = forecastRate(previous.before.headline)
    values.priorRevised = forecastRate(previous.after.headline)
    values.priorSpending = forecastRate(previous.before.realSpending)
    values.revisedSpending = forecastRate(previous.after.realSpending)
  } else if (r.kind === 'gdp') {
    for (const id of Object.keys(quarterlyMeasures) as (keyof typeof quarterlyMeasures)[]) values[id] = forecastRate(r[id])
    values.priorQuarter = forecastRate(r.priorQuarter)
    for (const [id, effect] of Object.entries(r.contributions)) values[id] = contribution(effect)
    if (r.previousEstimate) {
      sources.push(r.previousEstimate.sourceUrl)
      values.priorFirst = forecastRate(r.previousEstimate.headline)
      values.priorDemand = forecastRate(r.previousEstimate.demand)
      values.priorTrade = contribution(r.previousEstimate.contributions.trade)
    }
  } else {
    notes = r.topics
    if (r.kind === 'fomc') {
      values.level = policyRate(r.lower).slice(0, -1) + '–' + policyRate(r.headline)
      values.headline = policy(r.headline, r.previousUpper, values.level)
      values.vote = String(r.vote.inFavor) + '–' + String(r.vote.dissenters.length)
      const rateVotes = r.vote.dissenters.filter(d => d.reason === 'rate')
      const changes = new Set(rateVotes.map(d => d.preferredChangeBp))
      if (changes.size === 1) {
        const change = rateVotes[0].preferredChangeBp
        values.alternative = policyRate(r.previousLower + change).slice(0, -1) + '–' + policyRate(r.previousUpper + change)
      }
      notes = { topics: r.topics, dissents: r.vote.dissenters }
    } else {
      values.level = policyRate(r.headline)
      values.headline = policy(r.headline, r.previous.headline, values.level)
      if (r.kind === 'boj') {
        values.deposit = policyRate(r.deposit)
        values.lending = policyRate(r.lending)
        values.vote = String(r.vote.for.length) + '–' + String(r.vote.against.length)
        const alternatives = new Set(r.vote.against.map(d => d.preferred))
        if (alternatives.size === 1) values.alternative = policyRate(r.vote.against[0].preferred)
        notes = { topics: r.topics, vote: r.vote }
      } else {
        values.refinancing = policyRate(r.refinancing)
        values.lending = policyRate(r.lending)
      }
    }

    // Only the same forecast year and measure are comparable. Japanese
    // fiscal years stay distinct, and realized values are never forecasts.
    if (r.projections) {
      sources.push(r.projections.sourceUrl)
      const add = (name: string, value: number, prior?: number) => {
        values[name] = forecastRate(value)
        if (prior != null) values['prior_' + name] = forecastRate(prior)
      }
      for (const year of Object.keys(r.projections.horizons)) {
        if (!/^\d{4}$/.test(year)) continue
        values['year' + year] = (r.kind === 'boj' ? 'FY' : '') + year
        if (r.kind === 'fomc') {
          const prior = fomcPrior?.projections?.horizons[year]
          for (const id of ['funds', 'pce', 'gdp'] as const) {
            add(id + year, r.projections.horizons[year][id][0], prior?.[id][0])
          }
        } else if (r.kind === 'ecb') {
          const row = r.projections.horizons[year]
          if (!row) continue
          const prior = ecbPrior?.projections?.horizons[year]
          for (const id of ['hicp', 'gdp', 'core'] as const) {
            add(id + year, row[id], prior?.[id])
          }
        } else {
          const row = r.projections.horizons[year]
          if (!row) continue
          const prior = bojPrior?.projections?.horizons[year]
          for (const id of ['cpi', 'gdp', 'exEnergy'] as const) {
            const current = row[id]
            const before = prior?.[id]
            if ('median' in current) add(id + year, current.median, before && 'median' in before ? before.median : undefined)
          }
        }
      }
      const prior = r.kind === 'fomc' ? fomcPrior : r.kind === 'ecb' ? ecbPrior : bojPrior
      if (prior?.projections) sources.push(prior.projections.sourceUrl)
    }
  }

  const facts = {
    slug: event.slug, catalyst: r.kind, revision: event.contentRevision, publishedAt: r.publishedAt,
    sources, values, notes,
  }
  const digest = createHash('sha256').update(JSON.stringify(facts)).digest('hex')
  return { ...facts, digest }
}

export type SummaryFacts = NonNullable<ReturnType<typeof summaryFacts>>
