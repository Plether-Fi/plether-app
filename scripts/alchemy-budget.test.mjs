import assert from 'node:assert/strict'
import { spawnSync } from 'node:child_process'
import test from 'node:test'
import { fileURLToPath } from 'node:url'
import { forecast } from './alchemy-budget.mjs'

// Synthetic readings and rates only.
const cycle = { 'cycle-start': '2032-04-01', 'cycle-end': '2032-05-01' }
const check = (sample, options = {}) => forecast({ ...cycle, sample, quota: '80M', ...options })
const cli = (...args) => spawnSync(process.execPath, [
  fileURLToPath(new URL('./alchemy-budget.mjs', import.meta.url)),
  '--cycle-start', cycle['cycle-start'], '--cycle-end', cycle['cycle-end'], ...args,
], { encoding: 'utf8' })

test('uses supplied marginal pricing and optional seven-day average target', () => {
  const sample = ['2032-04-17=30M', '2032-04-24=44M']
  const result = check(sample, { tiers: '40M,0.75,0.50', 'daily-target': '2M' })
  assert.equal(result.quotaCu, 80_000_000)
  assert.equal(result.cuPerDay, 2_000_000)
  assert.equal(result.projectedUncappedCu, 58_000_000)
  assert.equal(result.estimatedSpendUsd, 32)
  assert.equal(result.estimatedUncappedSpendUsd, 39)
  assert.equal(result.runwayHours, 168)
  assert.equal(result.projectedExhaustionUtc, null)
  assert.equal(result.forecastWarning, false)
  assert.deepEqual(result.thresholdsReachedPct, [50])
  assert.match(result.warnings.join(' '), /Seven-day average/)
  assert.doesNotMatch(check(sample).warnings.join(' '), /Seven-day average/)
})

test('15-minute recovery scenario warns before reset with no assumed prices', () => {
  const result = check(['2032-04-29T11:45Z=55.75M', '2032-04-29T12:00:00Z=56000000'], { 'daily-target': '2M' })
  assert.equal(result.estimatedSpendUsd, undefined)
  assert.equal(result.estimatedUncappedSpendUsd, undefined)
  assert.equal(result.remainingCu, 24_000_000)
  assert.equal(result.cuPerDay, 24_000_000)
  assert.equal(result.sustainableCuPerDay, 16_000_000)
  assert.equal(result.hoursToReset, 36)
  assert.equal(result.runwayHours, 24)
  assert.equal(result.projectedExhaustionUtc, '2032-04-30T12:00:00.000Z')
  assert.equal(result.forecastWarning, true)
  assert.doesNotMatch(result.warnings.join(' '), /Seven-day average/)
})

test('zero pace, custom limits, inclusive thresholds and already exhausted quota', () => {
  for (const [cu, thresholds] of [[49, []], [50, [50]], [75, [50, 75]], [90, [50, 75, 90]]]) {
    const result = check([`2032-04-29=${cu}`, `2032-04-30=${cu}`], { quota: '100' })
    assert.deepEqual(result.thresholdsReachedPct, thresholds)
    assert.equal(result.projectedExhaustionUtc, null)
    assert.equal(result.runwayHours, 24)
  }
  for (const cu of ['80M', '81M']) {
    const result = check([`2032-04-29=${cu}`, `2032-04-30=${cu}`])
    assert.equal(result.exhausted, true)
    assert.equal(result.remainingCu, 0)
    assert.equal(result.runwayHours, 0)
    assert.match(result.warnings.join(' '), /already exhausted/)
  }
})

test('reaching quota exactly at reset is distinct from exhausting it early', () => {
  const result = check(['2032-04-28=0', '2032-04-29=5M'], { quota: '15M', tiers: '15M,1.25,1' })
  assert.equal(result.estimatedSpendUsd, 6.25)
  assert.equal(result.estimatedUncappedSpendUsd, 18.75)
  assert.deepEqual(result.warnings, [])
})

test('rejects invalid or ambiguous dates, reversed samples, resets, invalid units and bad quotas', () => {
  for (const sample of [
    [], ['2032-04-01=1'], ['2032-04-01=0', '2032-04-01=1'],
    ['2032-04-02=1', '2032-04-01=2'], ['2032-04-01=2', '2032-04-02=1'],
    ['2032-03-31=0', '2032-04-02=1'], ['2032-04-01=0', '2032-05-01=1'],
    ['2032-04-01=0', '2032-04-31=1'], ['2032-04-01T10:00=0', '2032-04-02=1'],
  ]) assert.throws(() => check(sample))
  for (const cu of ['-1', '1e6', '1.23', 'NaN', '0.0000001M', '9007199254740992', '1=2']) {
    assert.throws(() => check(['2032-04-01=0', `2032-04-02=${cu}`]))
  }
  const sample = ['2032-04-01=0', '2032-04-02=1']
  assert.throws(() => forecast({ ...cycle, sample }), /--quota/)
  assert.throws(() => check(sample, { quota: '0' }))
  assert.throws(() => check(sample, { 'daily-target': '0' }))
  for (const tiers of ['', '1M,1', '10M,,2', '0,1,2', '5M,1,NaN', '1M,1,-1', '2M,1,2,3']) {
    assert.throws(() => check(sample, { tiers }))
  }
})

test('CLI separates healthy, forecast-only, threshold-only, weekly and invalid exits', () => {
  const args = ['--sample', '2032-04-01=0', '--sample', '2032-04-02=1M']
  const ok = cli(...args, '--quota', '80M')
  assert.equal(ok.status, 0)
  assert.doesNotMatch(ok.stdout, /\$|spend/i)
  const priced = cli(...args, '--quota', '80M', '--tiers', '40M,0.75,0.50')
  assert.equal(priced.status, 0)
  assert.match(priced.stdout, /Estimated spend \$0\.75/)
  const early = cli(...args, '--quota', '20M', '--json')
  assert.equal(early.status, 1)
  assert.equal(JSON.parse(early.stdout).forecastWarning, true)
  const threshold = cli('--sample', '2032-04-29=50', '--sample', '2032-04-30=50', '--quota', '100')
  assert.equal(threshold.status, 1)
  assert.match(threshold.stdout, /50%/)
  const weekly = cli('--sample', '2032-04-01=0', '--sample', '2032-04-08=7M', '--quota', '80M', '--daily-target', '1M')
  assert.equal(weekly.status, 1)
  assert.match(weekly.stdout, /Seven-day average/)
  assert.equal(cli(...args).status, 2)
  assert.equal(cli(...args, '--quota', '80M', '--tiers', 'bad').status, 2)
})
