import test from 'node:test'
import assert from 'node:assert/strict'
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { spawnSync } from 'node:child_process'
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
