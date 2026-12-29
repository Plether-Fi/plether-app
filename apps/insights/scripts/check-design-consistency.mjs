import { startVitest } from 'vitest/node'

// Keep this in DESIGN.md order. Shared suites run once, even when they exercise
// multiple rules. A renamed, skipped or uncollected suite cannot silently pass.
const checks = [
  ['Position returns', 'PositionLifecyclePage', 'positionAttribution', 'TransactionPage', 'shareCard'],
  ['Charges and rebates', 'VpiImpact', 'AccountPage', 'ExecutionPage', 'PositionLifecyclePage', 'TransactionPage'],
  ['Selected trade direction', 'WalletBalanceChart'],
  ['Touch targets and timelines', 'ShareCardModal', 'IntervalTimeline', 'ExecutionVisuals', 'OraclePage', 'PoolSolvencySection', 'Desk', 'SeriesStudy'],
  ['Observation source and time', 'Layout', 'OverviewPage', 'seriesContext', 'shareStories', 'report', 'summary', 'bea', 'fomc', 'ecb', 'boj', 'Desk', 'SeriesStudy'],
  ['Status and navigation', 'KeepersPage', 'KeeperDetailPage', 'AccountPage', 'Layout', 'App', 'AnalyticsConsent', 'Analytics', 'interactions', 'transport'],
  ['Volume contrast and key', 'LiquidityOpsPage', 'SeriesStudy'],
  ['Chart modes and input', 'PositionLifecyclePage', 'WalletBalanceChart', 'LiquidityOpsPage', 'OracleFeedDetailPage', 'Desk', 'MacroPages', 'SeriesStudy'],
  ['Dashboard hierarchy', 'DashboardHeading'],
  ['Numeric column alignment', 'KeepersPage', 'KeeperDetailPage', 'SeriesStudy'],
]
const suites = new Set(checks.flatMap(([, ...names]) => names))
const filters = [...suites].map(name => '/' + name + '.test.')
const run = await startVitest(filters, { run: true, watch: false, maxWorkers: 3 })
try {
  const passed = new Set()
  for (const file of run.state.getTestModules()) {
    const tests = [...file.children.allTests()]
    if (file.state() === 'passed' && tests.length && tests.every(t => t.result().state === 'passed'))
      passed.add(file.moduleId.split('/').pop().split('.test.')[0])
  }
  for (const [index, [label, ...names]] of checks.entries()) {
    const missing = names.filter(name => !passed.has(name))
    if (missing.length) {
      console.error(`FAIL ${index + 1}. ${label} — inspect missing, skipped or failing tests in ${missing.join(', ')}`)
      process.exitCode = 1
    } else console.log(`PASS ${index + 1}. ${label}`)
  }
} finally {
  await run.close()
}
