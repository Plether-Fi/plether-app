import assert from 'node:assert/strict'
import { test } from 'node:test'
import { readFileSync, writeFileSync, mkdtempSync, rmSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { spawnSync } from 'node:child_process'

for (const [container,event,reason,severity = 17,expectedSeverity = 17,level = 'ERROR'] of [
  ['plether-keeper','keeper_transaction_failed','KEEPER_INSUFFICIENT_FUNDS'],
  ['plether-keeper','keeper_order_finalized_failed','KEEPER_EXECUTION_FAILED'],
  ['plether-keeper','keeper_order_reliability_snapshot','READY',9,9,'INFO'],
  ['plether-keeper','keeper_order_deferral_summary','KEEPER_ENGINE_FAILURE'],
  ['plether-funding-monitor','worker_funding_observation','WORKER_INSUFFICIENT_FUNDS'],
  ['plether-api','aa_execution_diagnosed','USER_OPERATION_OUT_OF_GAS'],
  ['plether-api','aa_receipt_recovery','RECOVERY_EVIDENCE_UNAVAILABLE'],
  ['plether-api','aa_request_failed','ACCOUNT_DEPLOYMENT_PENDING'],
  ['plether-api','aa_request_failed','RATE_LIMITED','17'],
  ['plether-api','aa_request_failed','RATE_LIMITED','absent'],
  ['plether-api','aa_preparation_timing','READY',9,9,'INFO'],
  ['plether-api','aa_request_failed','RATE_LIMITED',null,9,'INFO'],
]) test(`real Fluent Bit preserves CloudWatch and redacts PostHog for ${container} (${reason}, severity ${severity})`, { skip: !process.env.AA_LOG_ROUTER_TEST_IMAGE }, () => {
  const directory = mkdtempSync(join(tmpdir(), 'plether-log-routing-'))
  try {
    const input = { container_name: container, log: JSON.stringify({
      event, message: 'private provider payload', level,
      terminal_reason_code: 2, window_seconds: 3600, expired_orders: 3,
      affected_accounts: 2, repeat_affected_accounts: 1,
      SeverityText: level, ...(severity === 'absent' ? {} : { SeverityNumber: severity }),
      error: 'private exception', order_ids: [8], signer_balance_wei: '1234',
      attempt_id: '12345678-1234-4123-8123-123456789abc', reason_code: reason,
    }) }
    const filters = readFileSync(new URL('otel-enrichment.conf', import.meta.url), 'utf8').split('[OUTPUT]')[0]
      .replace('/fluent-bit/etc/posthog-projection.lua', '/fixtures/posthog-projection.lua')
      .replace('/fluent-bit/etc/severity.lua', '/fixtures/severity.lua')
    writeFileSync(join(directory, 'test.conf'), `[SERVICE]
    Flush 1
    Grace 1
    Parsers_File /fixtures/plether-parsers.conf
[INPUT]
    Name dummy
    Tag ${container}-firelens-fixture
    Samples 1
    Dummy ${JSON.stringify(input)}
${filters}
[FILTER]
    Name modify
    Match cloudwatch.*
    Add test_sink cloudwatch
[FILTER]
    Name modify
    Match plether-*
    Add test_sink posthog
[OUTPUT]
    Name stdout
    Match *
    Format json_lines
`)
    for (const name of ['posthog-projection.lua', 'plether-parsers.conf', 'severity.lua']) {
      writeFileSync(join(directory, name), readFileSync(new URL(name, import.meta.url)))
    }
    const result = spawnSync('docker', ['run', '--rm', '--network=none',
      '--mount', `type=bind,src=${directory},dst=/fixtures,readonly`,
      '--env', 'SERVICE_VERSION=fixture', '--env', 'DEPLOYMENT_ENVIRONMENT=sepolia',
      '--env', 'AWS_REGION=ap-southeast-1', '--env', 'ECS_CLUSTER_NAME=fixture',
      '--entrypoint', '/usr/bin/timeout', process.env.AA_LOG_ROUTER_TEST_IMAGE,
      '5s', '/fluent-bit/bin/fluent-bit', '-c', '/fixtures/test.conf'], { encoding: 'utf8', timeout: 20_000 })
    assert.equal(result.status, 124, result.stderr)
    assert.doesNotMatch(result.stderr, /failed to convert|src type is not str|lua.*error/i)
    const records = result.stdout.split('\n').filter(line => line.startsWith('{')).map(line => JSON.parse(line))
    const cloudwatch = records.find(record => record.test_sink === 'cloudwatch')
    const posthog = records.find(record => record.test_sink === 'posthog')
    assert.ok(cloudwatch, result.stdout + result.stderr)
    assert.ok(posthog, result.stdout + result.stderr)
    assert.equal(cloudwatch.error, 'private exception')
    assert.deepEqual(cloudwatch.order_ids, [8])
    assert.equal(cloudwatch.signer_balance_wei, '1234')
    assert.equal(cloudwatch.event, event)
    assert.equal(cloudwatch.SeverityNumber, expectedSeverity)
    assert.equal(posthog.SeverityNumber, expectedSeverity)
    assert.equal(posthog.message, event)
    assert.equal(posthog.attempt_id, input.log && JSON.parse(input.log).attempt_id)
    assert.equal(posthog.reason_code, reason)
    assert.equal(posthog.terminal_reason, event === 'keeper_order_finalized_failed' ? 'EXPIRED' : undefined)
    for (const [key, value] of Object.entries({window_seconds: 3600, expired_orders: 3, affected_accounts: 2, repeat_affected_accounts: 1})) {
      assert.equal(posthog[key], event === 'keeper_order_reliability_snapshot' ? value : undefined)
    }
    for (const key of ['error', 'order_ids', 'signer_balance_wei', 'log', 'container_name']) assert.equal(posthog[key], undefined)
    assert.equal(records.length, 2, 'Cloning must not recurse or duplicate exports')
  } finally { rmSync(directory, { recursive: true, force: true }) }
})

for (const [container, payload, expectedPostHog] of [
  ['plether-api', { event: 'api_foreground_request_completed', level: 'INFO', SeverityText: 'INFO', SeverityNumber: 9, duration_ms: 42, request_class: 'foreground' }, false],
  ['plether-alto', { level: 'info', msg: 'eth_supportedEntryPoints completed' }, false],
  ['plether-api', { event: 'unmapped_api_warning', level: 'WARN', SeverityText: 'WARN', SeverityNumber: 13, error: 'private details' }, true],
]) test(`real Fluent Bit ${expectedPostHog ? 'keeps' : 'drops'} unclassified ${payload.level} log for ${container} in PostHog while preserving CloudWatch`, { skip: !process.env.AA_LOG_ROUTER_TEST_IMAGE }, () => {
  const directory = mkdtempSync(join(tmpdir(), 'plether-log-routing-drop-'))
  try {
    const input = { container_name: container, log: JSON.stringify(payload) }
    const filters = readFileSync(new URL('otel-enrichment.conf', import.meta.url), 'utf8').split('[OUTPUT]')[0]
      .replace('/fluent-bit/etc/posthog-projection.lua', '/fixtures/posthog-projection.lua')
      .replace('/fluent-bit/etc/severity.lua', '/fixtures/severity.lua')
    writeFileSync(join(directory, 'test.conf'), `[SERVICE]
    Flush 1
    Grace 1
    Parsers_File /fixtures/plether-parsers.conf
[INPUT]
    Name dummy
    Tag ${container}-firelens-fixture
    Samples 1
    Dummy ${JSON.stringify(input)}
${filters}
[FILTER]
    Name modify
    Match cloudwatch.*
    Add test_sink cloudwatch
[FILTER]
    Name modify
    Match plether-*
    Add test_sink posthog
[OUTPUT]
    Name stdout
    Match *
    Format json_lines
`)
    for (const name of ['posthog-projection.lua', 'plether-parsers.conf', 'severity.lua']) {
      writeFileSync(join(directory, name), readFileSync(new URL(name, import.meta.url)))
    }
    const result = spawnSync('docker', ['run', '--rm', '--network=none',
      '--mount', `type=bind,src=${directory},dst=/fixtures,readonly`,
      '--env', 'SERVICE_VERSION=fixture', '--env', 'DEPLOYMENT_ENVIRONMENT=sepolia',
      '--env', 'AWS_REGION=ap-southeast-1', '--env', 'ECS_CLUSTER_NAME=fixture',
      '--entrypoint', '/usr/bin/timeout', process.env.AA_LOG_ROUTER_TEST_IMAGE,
      '5s', '/fluent-bit/bin/fluent-bit', '-c', '/fixtures/test.conf'], { encoding: 'utf8', timeout: 20_000 })
    assert.equal(result.status, 124, result.stderr)
    assert.doesNotMatch(result.stderr, /failed to convert|src type is not str|lua.*error/i)
    const records = result.stdout.split('\n').filter(line => line.startsWith('{')).map(line => JSON.parse(line))
    const cloudwatch = records.find(record => record.test_sink === 'cloudwatch')
    const posthog = records.find(record => record.test_sink === 'posthog')
    assert.ok(cloudwatch, result.stdout + result.stderr)
    if (payload.duration_ms !== undefined) assert.equal(cloudwatch.duration_ms, payload.duration_ms)
    if (expectedPostHog) {
      assert.ok(posthog, result.stdout + result.stderr)
      assert.equal(posthog.message, 'unclassified_service_log')
      assert.equal(posthog.error, undefined)
      assert.equal(records.length, 2)
    } else {
      assert.equal(posthog, undefined, 'Low-severity unclassified log must be dropped from PostHog')
      assert.equal(records.length, 1)
    }
  } finally { rmSync(directory, { recursive: true, force: true }) }
})
