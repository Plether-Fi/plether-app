import test from 'node:test'
import assert from 'node:assert/strict'
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { spawnSync } from 'node:child_process'
import { createHash } from 'node:crypto'
import { gunzipSync } from 'node:zlib'
import { tmpdir } from 'node:os'
import { join } from 'node:path'

const workflow = readFileSync(new URL('../.github/workflows/candle-admin.yml', import.meta.url), 'utf8')
const apiStep = workflow.split('- name: Resolve deployed task and network')[1]
const workerSource = readFileSync(new URL('../apps/backend/app/BasketWorker.hs', import.meta.url), 'utf8')

const guard = apiStep.match(/if \[ "\$ACTION" = "recover-live-price-gap" \]; then[\s\S]*?\n          fi/)?.[0]

test('live recovery checks the source revision of the pinned API digest before registering a task', () => {
  assert.ok(guard)
  assert.ok(apiStep.indexOf('pinned_image=') < apiStep.indexOf(guard))
  assert.ok(apiStep.indexOf(guard) < apiStep.indexOf('aws ecs register-task-definition'))
  assert.match(guard, /\^\[0-9a-f\]\{40\}\$/)
  assert.match(guard, /BasketWorker\.hs\?ref=\$deployed_commit/)
  const markers = [...guard.matchAll(/grep -Fxq '([^']+)'/g)].map((match) => match[1])
  assert.equal(markers.length, 2, 'guard checks both general and mainnet live-recovery capability markers')
  for (const marker of markers) {
    assert.ok(workerSource.split('\n').includes(marker), `capability marker matches the compiled worker source: ${marker}`)
  }
  assert.match(guard, /exit 1/)
  assert.match(apiStep, /GH_TOKEN: \$\{\{ github.token \}\}/)
})

test('live recovery accepts a commit tag or the unique immutable commit for the running digest', (t) => {
  const directory = mkdtempSync(join(tmpdir(), 'candle-release-'))
  t.after(() => rmSync(directory, { recursive: true, force: true }))
  const sepoliaTaskDefinitionPath = join(directory, 'task-sepolia.json')
  const mainnetTaskDefinitionPath = join(directory, 'task-mainnet.json')
  writeFileSync(sepoliaTaskDefinitionPath, JSON.stringify(taskDefinition('sepolia')))
  writeFileSync(mainnetTaskDefinitionPath, JSON.stringify(taskDefinition('mainnet')))
  const commit = 'a'.repeat(40)
  const digest = `sha256:${'b'.repeat(64)}`
  const sepoliaRepository = '932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api-sepolia'
  const mainnetRepository = '932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api'
  const sepoliaPinned = `${sepoliaRepository}@${digest}`
  const mainnetPinned = `${mainnetRepository}@${digest}`
  const markers = [...guard.matchAll(/grep -Fxq '([^']+)'/g)].map((match) => match[1])
  const [liveMarker, mainnetMarker] = markers
  const allMarkers = `${liveMarker}\n${mainnetMarker}`
  const script = `set -euo pipefail
    aws() {
      case "$2" in
        describe-repositories) [[ " $* " == *" --repository-names $EXPECTED_REPOSITORY_NAME "* ]] && printf '%s\\n' "$REPOSITORY_RESPONSE" ;;
        describe-images) [[ " $* " == *" --repository-name $EXPECTED_REPOSITORY_NAME "* && " $* " == *" imageDigest=$image_digest "* ]] && printf '%s\\n' "$IMAGE_RESPONSE" ;;
        *) return 1 ;;
      esac
    }
    gh() {
      [[ "$2" == "repos/Plether-Fi/plether-app/contents/apps/backend/app/BasketWorker.hs?ref=$EXPECTED_COMMIT" ]]
      printf '%s\\n' "$WORKER_MARKER"
    }
    base64() { cat; }
    ${guard}
  `
  const cases = [
    ['sepolia legacy commit reference', true, { source_image: `${sepoliaRepository}:${commit}`, IMAGE_RESPONSE: '' }],
    ['sepolia immutable digest reference', true, {}],
    ['sepolia legacy worker marker only', true, { WORKER_MARKER: liveMarker }],
    ['mainnet immutable digest reference', true, {
      TARGET_ENV: 'mainnet', task_definition_file: mainnetTaskDefinitionPath,
      EXPECTED_REPOSITORY_NAME: 'plether-api',
      image_repository: mainnetRepository, source_image: mainnetPinned, pinned_image: mainnetPinned,
      WORKER_MARKER: allMarkers,
    }],
    ['mainnet rejects suffixed repository name', false, {
      TARGET_ENV: 'mainnet', task_definition_file: mainnetTaskDefinitionPath,
      EXPECTED_REPOSITORY_NAME: 'plether-api',
      image_repository: '932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api-mainnet',
      source_image: `932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api-mainnet@${digest}`,
      pinned_image: `932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api-mainnet@${digest}`,
      WORKER_MARKER: allMarkers,
    }],
    ['mainnet rejects sepolia-only worker revision', false, {
      TARGET_ENV: 'mainnet', task_definition_file: mainnetTaskDefinitionPath,
      EXPECTED_REPOSITORY_NAME: 'plether-api',
      image_repository: mainnetRepository, source_image: mainnetPinned, pinned_image: mainnetPinned,
      WORKER_MARKER: liveMarker,
    }],
    ['mutable release repository', false, { mutability: 'MUTABLE' }],
    ['unmapped digest', false, { tags: ['latest'] }],
    ['ambiguous digest', false, { tags: [commit, 'c'.repeat(40)] }],
    ['different digest in ECR', false, { resultDigest: `sha256:${'c'.repeat(64)}` }],
    ['different running digest', false, { pinned_image: `${sepoliaRepository}@sha256:${'c'.repeat(64)}` }],
    ['unsupported worker revision', false, { WORKER_MARKER: '' }],
  ]
  for (const [name, expected, overrides] of cases) {
    const { mutability = 'IMMUTABLE', tags = [commit], resultDigest = digest, ...env } = overrides
    const result = spawnSync('bash', ['-c', script], { encoding: 'utf8', env: {
      ...process.env, ACTION: 'recover-live-price-gap', TARGET_ENV: 'sepolia', AWS_REGION: 'ap-southeast-1',
      GITHUB_REPOSITORY: 'Plether-Fi/plether-app', RUNNER_TEMP: directory, task_definition_file: sepoliaTaskDefinitionPath,
      EXPECTED_REPOSITORY_NAME: 'plether-api-sepolia',
      image_repository: sepoliaRepository, image_digest: digest, source_image: sepoliaPinned, pinned_image: sepoliaPinned,
      EXPECTED_COMMIT: commit, WORKER_MARKER: allMarkers,
      REPOSITORY_RESPONSE: JSON.stringify({ repositories: [{ imageTagMutability: mutability }] }),
      IMAGE_RESPONSE: JSON.stringify({ imageDetails: [{ imageDigest: resultDigest, imageTags: tags }] }),
      ...env,
    } })
    assert.ifError(result.error)
    assert.equal(result.status === 0, expected, `${name}: ${result.stdout}${result.stderr}`)
  }
})

test('live recovery uses the bounded worker command and protected audit identity', () => {
  assert.match(workflow, /\$action == "recover-closed-price-gap" or \$action == "recover-live-price-gap"/)
  assert.match(workflow, /\("--" \+ \$action\)/)
  assert.match(workflow, /--expected-coverage-end/)
  assert.match(workflow, /--recover-before/)
  assert.match(workflow, /--requested-by/)
  assert.match(workflow, /--request-reference/)
  assert.match(workflow, /\[ "\$TARGET_ENV" != "sepolia" \] && \[ "\$TARGET_ENV" != "mainnet" \]/)
  assert.match(workflow, /\[ "\$CONFIRMATION" != "RUN \$\{ACTION\^\^\} ON \$\{TARGET_ENV\^\^\}" \]/)
})
const reopenedAction = 'recover-reopened-price-gap'
const reopenedEnv = {
  ACTION: reopenedAction, TARGET_ENV: 'mainnet', SCOPE: 'none', ECS_CONTAINER: 'plether-api',
  CONFIRMATION: 'RUN RECOVER-REOPENED-PRICE-GAP ON MAINNET',
  FROM_TIMESTAMP: '1798200000', TO_TIMESTAMP: '1798400000', HISTORY_START_TIMESTAMP: '',
  BOUNDARY: '', FROM_BLOCK: '', TO_BLOCK: '', CHUNK_SECONDS: '86400',
  STATEMENT_TIMEOUT_MS: '1800000', LOCK_TIMEOUT_MS: '', THROTTLE_MS: '250',
  EXPECTED_DATABASE_HOST: '', GITHUB_SHA: 'a'.repeat(40), GITHUB_REPOSITORY: 'Plether-Fi/plether-app',
  HISTORY_REQUESTED_BY: 'operator', HISTORY_REQUEST_REFERENCE: 'github:Plether-Fi/plether-app:run:12345678901',
}
function step(name) {
  return workflow.split('- name: ' + name + '\n')[1].split('\n      - name: ')[0]
}
const buildCommand = step('Build allowlisted command override').split('run: |\n')[1]
const sourcePin = buildCommand.match(/"\$script_sha256" != "([^"]+)"/)[1]
const sha256 = value => createHash('sha256').update(value).digest('hex')

test('reopened recovery requires a confirmed mainnet minute anchor, deadline and stable writers', () => {
  assert.ok(workflow.includes('          - ' + reopenedAction + '\n'))
  assert.match(step('Require stable dual-write workers'), /if: .*inputs.action == 'recover-reopened-price-gap'/)
  assert.match(step('Record immutable execution evidence'), /PROTECTED_REQUESTED_BY: .*'recover-reopened-price-gap'.*github.actor/)
  assert.match(step('Record immutable execution evidence'), /PROTECTED_REQUEST_REFERENCE: .*'recover-reopened-price-gap'.*github.run_id/)
  assert.match(step('Wait for terminal status'), /recover-reopened-price-gap" \]; then\s+deadline=.*\+ 900/)
  const validation = step('Validate operation').split('run: |\n')[1]
  for (const [accepted, overrides] of [
    [true, {}],
    [false, { TARGET_ENV: 'sepolia', CONFIRMATION: 'RUN RECOVER-REOPENED-PRICE-GAP ON SEPOLIA' }],
    [false, { CONFIRMATION: 'RUN RECOVER-LIVE-PRICE-GAP ON MAINNET' }],
    [false, { SCOPE: 'price' }], [false, { FROM_TIMESTAMP: '' }], [false, { TO_TIMESTAMP: '' }],
    [false, { FROM_TIMESTAMP: '1798200001' }], [false, { TO_TIMESTAMP: '1798200000' }],
    [false, { TO_TIMESTAMP: 'not-an-integer' }], [false, { FROM_BLOCK: '1' }],
  ]) {
    const env = { ...reopenedEnv, ...overrides }
    // macOS ships Bash 3, which lacks Bash 4's uppercase expansion.
    const script = process.platform === 'darwin'
      ? validation.replace(/\$\{(ACTION|TARGET_ENV)\^\^\}/g, (_, key) => env[key].toUpperCase())
      : validation
    const result = spawnSync('bash', ['-c', script], { env, encoding: 'utf8' })
    assert.ifError(result.error)
    assert.equal(result.status === 0, accepted, JSON.stringify([overrides, result.stdout, result.stderr]))
  }
})

function buildOverride(t, source, pin = sourcePin, overrides = {}) {
  const dir = mkdtempSync(join(tmpdir(), 'candle-override-'))
  t.after(() => rmSync(dir, { recursive: true, force: true }))
  const script = `
    gh() {
      [[ "$#" == 4 && "$1" == api &&
         "$2" == "repos/Plether-Fi/plether-app/contents/apps/backend/scripts/recover-reopened-price-gap.mjs?ref=${reopenedEnv.GITHUB_SHA}" &&
         "$3" == --header && "$4" == 'Accept: application/vnd.github.raw+json' ]] || return 1
      printf '%s' "$SOURCE"
    }
    ${buildCommand.replace(sourcePin, pin)}
  `
  const result = spawnSync('bash', ['-c', script], {
    encoding: 'utf8',
    env: { PATH: process.env.PATH, ...reopenedEnv, RUNNER_TEMP: dir, GITHUB_OUTPUT: join(dir, 'output'), SOURCE: source, ...overrides },
  })
  assert.ifError(result.error)
  if (result.status !== 0) return { error: result.stdout + result.stderr }
  const raw = readFileSync(join(dir, 'candle-admin-overrides.json'), 'utf8')
  return { raw, command: JSON.parse(raw), evidence: readFileSync(join(dir, 'output'), 'utf8') }
}

test('reopened recovery preserves module arguments and rejects modified or oversized overrides', t => {
  const source = 'import { createRequire } from "node:module"\nconst literal = "$(exit 1)"\nawait Promise.resolve()\nconsole.log(JSON.stringify(process.argv.slice(1)))\n'
  const pin = sha256(source)
  const result = buildOverride(t, source, pin)
  assert.equal(result.error, undefined)
  const command = result.command.containerOverrides[0].command
  const args = [reopenedEnv.FROM_TIMESTAMP, reopenedEnv.TO_TIMESTAMP,
    reopenedEnv.HISTORY_REQUESTED_BY, reopenedEnv.HISTORY_REQUEST_REFERENCE]
  assert.deepEqual(result.command, { containerOverrides: [{
    name: 'plether-api',
    command: ['node', '--input-type=module', '-e', command[3], command[4], pin, ...args],
  }] })
  const run = cmd => spawnSync(process.execPath, cmd.slice(1), { encoding: 'utf8', env: {} })
  const ok = run(command)
  assert.equal(ok.status, 0, ok.stderr)
  assert.deepEqual(JSON.parse(ok.stdout), args)
  const tampered = [...command]
  tampered[5] = sha256(source + ' ')
  const refused = run(tampered)
  assert.notEqual(refused.status, 0)
  assert.equal(refused.stdout, '')
  assert.match(refused.stderr, /Recovery digest mismatch/)
  assert.ok(result.evidence.includes('reopened_script_sha256=' + pin))
  assert.match(buildOverride(t, source + ' ', pin).error, /reviewed SHA-256/)
  for (const invalid of [{ GITHUB_SHA: 'master' }, { HISTORY_REQUESTED_BY: '' }, { HISTORY_REQUEST_REFERENCE: '' },
    { TARGET_ENV: 'sepolia' }, { ECS_CONTAINER: 'plether-perps-indexer' }]) {
    assert.match(buildOverride(t, source, pin, invalid).error, /target or audit identity/)
  }
  const oversized = Array.from({ length: 170 }, (_, i) => sha256(String(i))).join('')
  assert.match(buildOverride(t, oversized, sha256(oversized)).error, /6144-byte/)
  const longReference = 'x'.repeat(8200)
  assert.match(buildOverride(t, '', sourcePin, {
    ACTION: 'recover-live-price-gap', HISTORY_REQUEST_REFERENCE: longReference,
  }).error, /8192-byte/)
})

test('the checked-in reopened recovery matches the pinned digest and fits the deployed ECS command', t => {
  const source = readFileSync(new URL('../apps/backend/scripts/recover-reopened-price-gap.mjs', import.meta.url), 'utf8')
  assert.equal(sourcePin, sha256(source))
  const result = buildOverride(t, source, sourcePin, { HISTORY_REQUESTED_BY: 'a'.repeat(39) })
  assert.equal(result.error, undefined)
  assert.ok(Buffer.byteLength(result.raw) <= 6144)
  const command = result.command.containerOverrides[0].command
  assert.equal(command[5], sourcePin)
  assert.equal(gunzipSync(Buffer.from(command[4], 'base64')).toString(), source)
})

test('existing price-gap recoveries continue using the deployed worker without fetching a script', t => {
  for (const action of ['recover-closed-price-gap', 'recover-live-price-gap']) {
    const result = buildOverride(t, '', sourcePin, { ACTION: action })
    assert.equal(result.error, undefined)
    assert.deepEqual(result.command.containerOverrides[0].command, [
      'plether-basket-worker', '--' + action,
      '--expected-coverage-end', reopenedEnv.FROM_TIMESTAMP, '--recover-before', reopenedEnv.TO_TIMESTAMP,
      '--requested-by', reopenedEnv.HISTORY_REQUESTED_BY, '--request-reference', reopenedEnv.HISTORY_REQUEST_REFERENCE,
    ])
    assert.doesNotMatch(result.evidence, /reopened_script_sha256/)
  }
})

const filter = apiStep?.match(/'\(\[\.containerDefinitions\[\][\s\S]*?' \\\n\s+"\$task_definition_file"/)?.[0].split("' \\\n")[0].slice(1)
assert.ok(filter, 'extract the actual API task identity check from the workflow')

function taskDefinition(environment = 'sepolia', roleKind = 'api') {
  const prefix = `arn:aws:iam::932542905614:role/plether-${environment}-${roleKind}`
  return {
    taskRoleArn: `${prefix}-task`,
    executionRoleArn: `${prefix}-execution`,
    containerDefinitions: [{
      name: 'plether-api',
      image: `932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api-${environment}:${'a'.repeat(40)}`,
    }],
  }
}

function accepts(definition, environment = 'sepolia') {
  const result = spawnSync('jq', ['--exit-status', '--arg', 'container', 'plether-api',
    '--arg', 'environment', environment, filter], {
    input: JSON.stringify(definition), encoding: 'utf8',
  })
  assert.ifError(result.error)
  assert.ok([0, 1, 5].includes(result.status), result.stderr)
  return result.status === 0
}

for (const environment of ['sepolia', 'mainnet']) {
  for (const roleKind of ['api', 'ecs']) {
    test(`accepts ${environment} ${roleKind} role pair with a commit-pinned image`, () => {
      assert.equal(accepts(taskDefinition(environment, roleKind), environment), true)
    })
  }
}

test('accepts a deployed digest and required sidecar', () => {
  const definition = taskDefinition()
  definition.containerDefinitions[0].image = `example.com/api@sha256:${'b'.repeat(64)}`
  definition.containerDefinitions.push({ name: 'otel-log-router', image: 'example.com/logs:latest' })
  assert.equal(accepts(definition), true)
})

for (const [name, mutate] of [
  ['legacy task role with API execution role', d => { d.taskRoleArn = d.taskRoleArn.replace('-api-task', '-ecs-task') }],
  ['API task role with legacy execution role', d => { d.executionRoleArn = d.executionRoleArn.replace('-api-execution', '-ecs-execution') }],
  ['other environment', d => { d.taskRoleArn = d.taskRoleArn.replace('sepolia', 'mainnet'); d.executionRoleArn = d.executionRoleArn.replace('sepolia', 'mainnet') }],
  ['execution role from another account', d => { d.executionRoleArn = d.executionRoleArn.replace('932542905614', '111111111111') }],
  ['unrelated role pair', d => { d.taskRoleArn = d.taskRoleArn.replace('-api-task', '-admin-task'); d.executionRoleArn = d.executionRoleArn.replace('-api-execution', '-admin-execution') }],
  ['missing role', d => { delete d.taskRoleArn }],
  ['missing execution role', d => { delete d.executionRoleArn }],
  ['duplicate API containers', d => { d.containerDefinitions.push(d.containerDefinitions[0]) }],
  ['missing API container', d => { d.containerDefinitions = [] }],
  ...['latest', 'master', 'abc1234', 'a'.repeat(39)].map(tag => [
    `mutable or invalid image tag ${tag}`, d => { d.containerDefinitions[0].image = `example.com/api:${tag}` },
  ]),
]) {
  test(`rejects ${name}`, () => {
    const definition = taskDefinition()
    mutate(definition)
    assert.equal(accepts(definition), false)
  })
}
