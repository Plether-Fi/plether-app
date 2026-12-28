#!/usr/bin/env node
import { fileURLToPath } from 'node:url'
import { parseArgs } from 'node:util'

const DAY = 86_400_000
const MILLION = 1_000_000
const MODEL = 'Estimates assume the usage rate between readings continues until reset.'
const HELP = `Offline Alchemy budget forecast with synthetic examples

node scripts/alchemy-budget.mjs --cycle-start 2032-04-01 --cycle-end 2032-05-01 \\
  --sample 2032-04-17=30M --sample 2032-04-24=44M --quota 80M \\
  [--tiers 40M,0.75,0.50] [--daily-target 2M] [--json]

Enter two cumulative account CU totals from the same cycle, oldest first.
Use UTC dates or timestamps such as 2032-04-29T12:00:00Z. Cycle end is exclusive.
Use whole CUs or millions with an M suffix. Supply your cycle quota in CUs.
Optional --tiers takes a CU breakpoint, then dollars per million CUs below and
above it. Omit it for CU-only reporting. Recheck account terms each cycle.
Optional --daily-target warns at or above the target average for two readings
exactly seven days apart. For recovery checks, use fresh readings 15 minutes apart.
Warnings cover 50%, 75% and 90% of CU quota and exhaustion before reset.
Runway starts at the latest sample.
${MODEL}
Exit 0 for no warning, 1 for a warning, 2 for invalid input.`

function utc(value) {
  const match = /^(\d{4}-\d{2}-\d{2})(?:T(\d{2}:\d{2})(?::(\d{2}))?Z)?$/.exec(value)
  if (match) {
    const iso = `${match[1]}T${match[2] ?? '00:00'}:${match[3] ?? '00'}.000Z`
    const time = Date.parse(iso)
    if (Number.isFinite(time) && new Date(time).toISOString() === iso) return time
  }
  throw new Error('Provide valid UTC cycle and sample dates or timestamps.')
}

function units(value) {
  const m = /^(\d+)(?:\.(\d{1,6}))?M$/i.exec(value)
  const digits = m ? m[1] + (m[2] ?? '').padEnd(6, '0') : value
  if (!/^\d+$/.test(digits) || !Number.isSafeInteger(Number(digits))) {
    throw new Error('Use whole nonnegative CUs or millions with an M suffix.')
  }
  return Number(digits)
}

function pricing(tiers) {
  const [cutoff, ...rates] = tiers.split(',')
  if (rates.length !== 2 || !rates.every(rate => /^\d+(?:\.\d{1,6})?$/.test(rate))) {
    throw new Error('Use --tiers breakpointCU,firstUSDPerMillion,nextUSDPerMillion.')
  }
  const breakpoint = units(cutoff)
  // Use integer microdollars per million CUs until rounding to cents.
  const [low, high] = rates.map(rate => Math.round(Number(rate) * MILLION))
  if (!breakpoint || !Number.isSafeInteger(low) || !Number.isSafeInteger(high)) {
    throw new Error('Provide a positive CU breakpoint and valid tier prices.')
  }
  return cu => {
    const first = Math.min(cu, breakpoint)
    return Math.round((low * first + high * (cu - first)) / (MILLION * 10_000)) / 100
  }
}

export function forecast({ 'cycle-start': start, 'cycle-end': end, sample, quota, tiers, 'daily-target': target }) {
  const cycleStart = utc(start)
  const cycleEnd = utc(end)
  if (quota === undefined) throw new Error('Supply --quota in CUs.')
  const quotaCu = units(quota)
  if (!quotaCu) throw new Error('Quota must be positive.')
  const spend = tiers === undefined ? null : pricing(tiers)
  const dailyTargetCu = target === undefined ? null : units(target)
  if (dailyTargetCu === 0) throw new Error('Daily target must be positive.')
  if (sample?.length !== 2) throw new Error('Supply exactly two --sample readings.')
  const [previous, latest] = sample.map(reading => {
    const [time, cu, extra] = reading.split('=')
    if (extra !== undefined || !cu) throw new Error('Use --sample UTC=CU.')
    return { time: utc(time), cu: units(cu) }
  })
  if (!(cycleStart <= previous.time && previous.time < latest.time && latest.time < cycleEnd)) {
    throw new Error('Readings must be in increasing time order within one billing cycle.')
  }
  const delta = latest.cu - previous.cu
  if (delta < 0) throw new Error('Cumulative usage fell. Check for a quota reset or reversed readings.')

  const window = latest.time - previous.time
  const timeLeft = cycleEnd - latest.time
  const remainingCu = Math.max(0, quotaCu - latest.cu)
  const demand = latest.cu + delta * timeLeft / window
  const exhausted = remainingCu === 0
  const forecastWarning = !exhausted && demand > quotaCu
  const runway = exhausted ? 0 : forecastWarning ? remainingCu * window / delta : timeLeft
  const reached = [50, 75, 90].filter(percent => latest.cu * 100 >= quotaCu * percent)
  const warnings = []
  if (reached.length) warnings.push(`Reached ${reached.join('%, ')}% of the CU quota.`)
  if (exhausted) warnings.push('Quota already exhausted by the latest reading.')
  if (forecastWarning) warnings.push('Projected quota exhaustion before reset.')
  if (dailyTargetCu !== null && window === 7 * DAY && delta >= 7 * dailyTargetCu) {
    warnings.push(`Seven-day average reached the target of ${target} CUs/day.`)
  }

  return {
    model: MODEL, cycleStart: start, cycleEnd: end, samples: sample, quotaCu,
    usedCu: latest.cu, usedPct: latest.cu * 100 / quotaCu, remainingCu, dailyTargetCu,
    cuPerDay: Math.round(delta * DAY / window),
    sustainableCuPerDay: Math.floor(remainingCu * DAY / timeLeft),
    projectedUncappedCu: Math.round(demand),
    ...(spend ? { estimatedSpendUsd: spend(latest.cu), estimatedUncappedSpendUsd: spend(demand) } : {}),
    hoursToReset: timeLeft / 3_600_000, runwayHours: runway / 3_600_000,
    projectedExhaustionUtc: forecastWarning ? new Date(latest.time + runway).toISOString() : null,
    thresholdsReachedPct: reached, exhausted, forecastWarning, warnings,
  }
}

function report(result) {
  const n = value => value.toLocaleString('en-US')
  return [
    `Cycle ${result.cycleStart} to ${result.cycleEnd} UTC. Readings ${result.samples.join(' and ')}.`,
    `Used ${n(result.usedCu)} of ${n(result.quotaCu)} CUs (${result.usedPct.toFixed(2)}%).`,
    `Remaining ${n(result.remainingCu)} CUs. Pace ${n(result.cuPerDay)} CUs/day against ${n(result.sustainableCuPerDay)} CUs/day available.`,
    `Runway ${result.runwayHours.toFixed(2)} of ${result.hoursToReset.toFixed(2)} hours until reset.`,
    `Estimated uncapped demand ${n(result.projectedUncappedCu)} CUs.`,
    ...(result.estimatedSpendUsd === undefined ? [] : [
      `Estimated spend $${result.estimatedSpendUsd.toFixed(2)} so far, $${result.estimatedUncappedSpendUsd.toFixed(2)} uncapped at supplied rates.`,
    ]),
    ...(result.projectedExhaustionUtc ? [`Estimated exhaustion at ${result.projectedExhaustionUtc}.`] : []),
    ...result.warnings.map(message => `WARNING  ${message}`),
    MODEL,
  ].join('\n')
}

if (fileURLToPath(import.meta.url) === process.argv[1]) {
  try {
    const { values } = parseArgs({ options: {
      'cycle-start': { type: 'string' }, 'cycle-end': { type: 'string' },
      sample: { type: 'string', multiple: true }, quota: { type: 'string' },
      tiers: { type: 'string' }, 'daily-target': { type: 'string' },
      json: { type: 'boolean' }, help: { type: 'boolean', short: 'h' },
    } })
    if (values.help) console.log(HELP)
    else {
      const result = forecast(values)
      console.log(values.json ? JSON.stringify(result, null, 2) : report(result))
      if (result.warnings.length) process.exitCode = 1
    }
  } catch (error) {
    console.error(error.code ? 'Invalid option. See --help.' : error.message)
    process.exitCode = 2
  }
}
