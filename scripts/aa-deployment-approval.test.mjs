import test from 'node:test'
import assert from 'node:assert/strict'
import { readFileSync, mkdtempSync, rmSync } from 'node:fs'
import { spawnSync } from 'node:child_process'
import { createHash } from 'node:crypto'
import { tmpdir } from 'node:os'
import { join } from 'node:path'

const root = new URL('../', import.meta.url)
const workflows = ['deploy-backend', 'deploy-alto']

test('Alto recovery only accepts an unavailable single completed deployment', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const section = source.split('--arg recover "$RECOVER_UNAVAILABLE"')[1]
  const filter = section?.match(/'([\s\S]*?)' \\\n\s+"\$service_file"/)?.[1]
  assert.ok(filter, 'execute the actual ECS preflight')
  assert.match(source, /recoverUnavailable:\$recover_unavailable/)
  const fixture = () => ({
    status: 'ACTIVE', serviceName: 'plether-alto', clusterArn: 'arn:aws:ecs:ap-southeast-1:932542905614:cluster/plether-sepolia',
    platformVersion: '1.4.0', desiredCount: 1, runningCount: 0, pendingCount: 0,
    deploymentConfiguration: {minimumHealthyPercent: 0, maximumPercent: 100, deploymentCircuitBreaker: {enable: true, rollback: true}},
    networkConfiguration: {awsvpcConfiguration: {subnets: ['subnet-test'], securityGroups: ['sg-test'], assignPublicIp: 'ENABLED'}},
    deployments: [{status: 'PRIMARY', rolloutState: 'COMPLETED'}],
  })
  const cases = [
    ['explicit unavailable recovery', () => {}, true],
    ['normal deployment rejects outage', (_, a) => {a.recover = 'false'}, false],
    ['normal deployment accepts healthy service', (v, a) => {a.recover = 'false'; v.runningCount = 1}, true],
    ['normal deployment accepts stopped service', (v, a) => {a.recover = 'false'; v.desiredCount = 0}, true],
    ['recovery rejects healthy service', v => {v.runningCount = 1}, false],
    ['recovery rejects stopped service', v => {v.desiredCount = 0}, false],
    ['pending task', v => {v.pendingCount = 1}, false],
    ['in-progress rollout', v => {v.deployments[0].rolloutState = 'IN_PROGRESS'}, false],
    ['missing rollout state', v => {delete v.deployments[0].rolloutState}, false],
    ['other active deployment', v => {v.deployments.push({status: 'ACTIVE'})}, false],
    ['overlapping replicas', v => {v.deploymentConfiguration.maximumPercent = 200}, false],
    ['circuit breaker disabled', v => {v.deploymentConfiguration.deploymentCircuitBreaker.enable = false}, false],
    ['rollback disabled', v => {v.deploymentConfiguration.deploymentCircuitBreaker.rollback = false}, false],
    ['bootstrap recovery', (_, a) => {a.action = 'bootstrap-simulations'}, false],
    ['rollback recovery', (_, a) => {a.action = 'rollback'}, false],
    ['unknown recovery option', (_, a) => {a.recover = ''}, false],
  ]
  for (const [label, mutate, expected] of cases) {
    const value = fixture(), args = {cluster: 'plether-sepolia', service: 'plether-alto', action: 'deploy', recover: 'true'}
    mutate(value, args)
    const result = spawnSync('jq', ['-e', ...Object.entries(args).flatMap(([key, value]) => ['--arg', key, value]), filter], {input: JSON.stringify(value), encoding: 'utf8'})
    assert.ifError(result.error)
    assert.equal(result.status === 0, expected, `${label}: ${result.stderr}`)
  }
})

test('Alto checks out the exact reviewed policy before invoking repository files', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const deploy = source.split('\n  deploy:\n')[1]
  const checkout = deploy.indexOf('- name: Check out reviewed deployment policy')
  const credentials = deploy.indexOf('- name: Configure AWS credentials')
  const validation = deploy.indexOf('jq -e -f .github/scripts/validate-aa-public-alto.jq')
  assert.ok(checkout > deploy.indexOf('- name: Revalidate protected environment before credentials'))
  assert.ok(credentials > checkout && validation > credentials)
  const step = deploy.slice(checkout, credentials)
  assert.match(step, /uses: actions\/checkout@[0-9a-f]{40}/)
  assert.match(step, /ref: \$\{\{ github.sha \}\}/)
  assert.match(step, /persist-credentials: false/)
  assert.match(step, /sparse-checkout: \.github\/scripts/)
})

test('Kernel Alto administers EntryPoint v0.9 and refuses v0.8 before credentials', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const selection = source.match(/^\s+case "\$ALTO_ENTRYPOINT_VERSION" in\n[\s\S]*?^\s+esac$/m)?.[0]
  const refusal = source.match(/^([ \t]+)if \[ "\$ALTO_ENTRYPOINT_VERSION" != "0.9" \]; then\n[\s\S]*?^\1fi$/m)?.[0]
  assert.ok(selection, 'execute the actual workflow profile selection')
  assert.ok(refusal, 'execute the actual early workflow refusal')
  assert.ok(source.indexOf(refusal) < source.indexOf('gh api'))
  assert.ok(source.indexOf(refusal) < source.indexOf('- name: Configure AWS credentials'))
  assert.doesNotMatch(source.split('      action:')[0], /^\s+- '0.8'$/m)
  const entrypointV9 = '0x433709009b8330fda32311df1c2afa402ed8d009'
  const kernelSelection = [entrypointV9, 'ALTO_ENTRYPOINT_SIMULATION_CONTRACT_V9', '/api/aa/kernel/rpc']
  const cases = [
    ['0.9', 'deploy', kernelSelection],
    ['0.9', 'bootstrap-simulations', kernelSelection],
    ['0.9', 'rollback', kernelSelection],
    ['0.8', 'deploy', null],
    ['0.8', 'bootstrap-simulations', null],
    ['0.8', 'rollback', null],
    ['0.7', 'deploy', null],
  ]
  for (const [version, action, expected] of cases) {
    const script = [refusal, selection, 'printf "%s\\n" "$expected_entrypoint" "$simulation_name" "$smoke_path"'].join('\n')
    const result = spawnSync('bash', ['-euc', script], {
      encoding: 'utf8',
      env: {...process.env, ALTO_ENTRYPOINT_VERSION: version, ALTO_ACTION: action, ALTO_ENTRYPOINT_V9: entrypointV9},
    })
    assert.ifError(result.error)
    assert.equal(result.status === 0, expected !== null, result.stderr + result.stdout)
    if (expected) assert.deepEqual(result.stdout.trim().split('\n'), expected)
  }
})

test('Alto smoke rejects ambiguous supported EntryPoint responses', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const smoke = source.split(/^\s+authenticated_status=\$\(curl/m)[1]?.split('gas_price_status=$(curl')[0]
  const filter = smoke?.match(/'([^']+)' \\\n\s+"\$authenticated_body"/)?.[1]
  assert.ok(filter, 'execute the actual workflow smoke filter')
  const ep = '0x433709009b8330fda32311df1c2afa402ed8d009'
  const other = '0x4337084d9e255ff0702461cf8895ce9e3b5ff108'
  const cases = [
    [{result: [ep.toUpperCase()]}, true],
    [{result: [other]}, false],
    [{result: [ep, other]}, false],
    [{result: [ep, ep]}, false],
    [{result: []}, false],
    [{result: ep}, false],
    [{result: {entrypoint: ep}}, false],
    [{result: [null]}, false],
    [{error: {code: -32602}, result: [ep]}, false],
  ]
  for (const [body, expected] of cases) {
    const result = spawnSync('jq', ['-e', '--arg', 'entrypoint', ep, filter], {input: JSON.stringify(body), encoding: 'utf8'})
    assert.ifError(result.error)
    assert.equal(result.status === 0, expected, result.stderr + JSON.stringify(body))
  }
})

test('Alto refuses the authenticated profile before loading any secrets', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const preflight = source.split('      - name: Validate infrastructure and Alto runtime configuration')[1]
  const refusal = preflight.match(/^([ \t]+)if jq -e --arg alto "\$ALTO_CONTAINER" '\n\s+any\(\.containerDefinitions[\s\S]*?^\1fi$/m)?.[0]
  assert.ok(refusal, 'execute the actual authenticated task refusal')
  assert.ok(preflight.indexOf(refusal) < preflight.indexOf('aws ssm get-parameter'))
  const directory = mkdtempSync(join(tmpdir(), 'plether-alto-auth-preflight-'))
  try {
    for (const useAuth of [false, true]) {
      const secrets = [{name: 'ALTO_RPC_URL', valueFrom: 'synthetic-primary'}]
      if (useAuth) secrets.push({name: 'PLETHER_ALTO_RPC_AUTH_TOKEN', valueFrom: 'synthetic-token-reference'})
      const task = {containerDefinitions: [{name: 'plether-alto', secrets}]}
      const script = ['task_definition_file="$RUNNER_TEMP/task.json"', 'cat > "$task_definition_file"', refusal].join('\n')
      const result = spawnSync('bash', ['-euc', script], {
        input: JSON.stringify(task),
        encoding: 'utf8',
        env: {...process.env, RUNNER_TEMP: directory, ALTO_CONTAINER: 'plether-alto'},
      })
      assert.ifError(result.error)
      assert.equal(result.status === 0, !useAuth, result.stdout + result.stderr)
      assert.doesNotMatch(result.stdout + result.stderr, /synthetic-token-reference/)
    }
  } finally {
    rmSync(directory, {recursive: true, force: true})
  }
})

test('public Kernel Alto policy validates EntryPoint v0.9 and ordinary validation settings', () => {
  const filter = readFileSync(new URL('.github/scripts/validate-aa-public-alto.jq', root), 'utf8')
  const base = () => ({
    family: 'plether-sepolia-alto',
    taskDefinitionArn: 'arn:aws:ecs:ap-southeast-1:932542905614:task-definition/plether-sepolia-alto:42',
    containerDefinitions: [{
      name: 'plether-alto',
      environment: [
        {name: 'ALTO_SAFE_MODE', value: 'false'},
        {name: 'ALTO_CHAIN_TYPE', value: 'arbitrum'},
        {name: 'ALTO_ENTRYPOINTS', value: '0x433709009B8330FDa32311DF1C2AFA402eD8D009'},
        {name: 'ALTO_DANGEROUS_SKIP_USER_OPERATION_VALIDATION', value: 'false'},
        {name: 'ALTO_ENABLE_DEBUG_ENDPOINTS', value: 'false'},
      ],
    }],
  })
  const cases = [
    ['sepolia kernel v0.9 managed RPC profile', () => {}, true],
    ['safe mode enabled', t => {t.containerDefinitions[0].environment[0].value = 'true'}, true],
    ['legacy v0.8 entrypoint rejected when safe mode false', t => {t.containerDefinitions[0].environment[2].value = '0x4337084d9e255ff0702461cf8895ce9e3b5ff108'}, false],
    ['skip validation rejected', t => {t.containerDefinitions[0].environment[3].value = 'true'}, false],
    ['debug endpoints rejected', t => {t.containerDefinitions[0].environment[4].value = 'true'}, false],
    ['mainnet kernel v0.9 managed RPC profile accepted for mainnet account', t => {
      t.family = 'plether-mainnet-alto'
      t.taskDefinitionArn = 'arn:aws:ecs:ap-southeast-1:366562432386:task-definition/plether-mainnet-alto:8'
    }, true],
    ['mainnet unsafe mode rejected for wrong account', t => {t.family = 'plether-mainnet-alto'}, false],
    ['unknown family rejected when safe mode false', t => {
      t.family = 'plether-staging-alto'
      t.taskDefinitionArn = 'arn:aws:ecs:ap-southeast-1:366562432386:task-definition/plether-staging-alto:1'
    }, false],
  ]
  for (const [label, mutate, expected] of cases) {
    const task = base()
    mutate(task)
    const result = spawnSync('jq', ['-e', filter], {input: JSON.stringify(task), encoding: 'utf8'})
    assert.ifError(result.error)
    assert.equal(result.status === 0, expected, `${label}: ${result.stderr}`)
  }
})

test('backend public Kernel AA gate loads policy without cleaning generated task files', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-backend.yml', root), 'utf8')
  const deploy = source.split('\n  deploy:\n')[1]
  const checkout = deploy.indexOf('- name: Check out reviewed public AA deployment policy')
  const gate = deploy.indexOf('- name: Require active Kernel v4 Alto service for public Kernel API')
  assert.ok(checkout > 0 && gate > checkout)
  const step = deploy.slice(checkout, gate)
  assert.match(step, /uses: actions\/checkout@[0-9a-f]{40}/)
  assert.match(step, /ref: \$\{\{ github.sha \}\}/)
  assert.match(step, /persist-credentials: false/)
  assert.match(step, /sparse-checkout: \|\n\s+\.github\/scripts\n\s+apps\/backend\/deployments/)
  assert.match(step, /path: deployment-policy/)
  assert.match(deploy.slice(gate), /AA_KERNEL_PUBLIC_ADMISSION/)
  assert.match(deploy.slice(gate), /jq -e -f deployment-policy\/\.github\/scripts\/validate-aa-public-alto\.jq public-alto-task\.json/)
})

test('backend consumer preflight requires the independent RPC reference for Kernel API tasks', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-backend.yml', root), 'utf8')
  const inspect = source.match(/^([ \t]+)inspect_consumer\(\) \{\n[\s\S]*?^\1\}$/m)?.[0]
  assert.ok(inspect, 'execute the actual workflow consumer inspection')
  const directory = mkdtempSync(join(tmpdir(), 'plether-kernel-rpc-consumer-'))
  try {
    const script = [
      'aws() { [ "$1 $2" = "ecs describe-task-definition" ] && printf "%s\\n" "$TASK_FIXTURE"; }',
      'parameter_refs=(); execution_roles=(); rpc_modes=()',
      inspect,
      'inspect_consumer plether-sepolia plether-api false',
    ].join('\n')
    for (const [profileSource, verification, accepted] of [
      [null, null, true],
      ['environment', 'AA_SECURITY_RPC_URL', true],
      ['environment', null, false],
      ['environment', 'AA_RECONCILER_SECONDARY_RPC_URL', false],
      ['secrets', 'AA_RECONCILER_SECONDARY_RPC_URL', false],
    ]) {
      const container = {
        name: 'plether-api',
        environment: [{name: 'PERPS_CHAIN_ID', value: '421614'}, {name: 'AA_RPC_MODE', value: 'dual-independent'}],
        secrets: [{name: 'PERPS_RPC_URL', valueFrom: 'synthetic-primary'}],
      }
      if (profileSource) container[profileSource].push({name: 'AA_KERNEL_PROFILE_JSON', value: '{}', valueFrom: 'synthetic-profile'})
      if (verification) container.secrets.push({name: verification, valueFrom: 'synthetic-independent'})
      const fixture = {family: 'plether-sepolia', status: 'ACTIVE', executionRoleArn: 'synthetic-role', containerDefinitions: [container]}
      const result = spawnSync('bash', ['-euc', script], {
        cwd: root,
        encoding: 'utf8',
        env: {...process.env, RUNNER_TEMP: directory, TASK_FIXTURE: JSON.stringify(fixture)},
      })
      assert.ifError(result.error)
      assert.equal(result.status === 0, accepted, JSON.stringify([profileSource, verification, result.stdout, result.stderr]))
    }

    for (const [family, chainId, accepted] of [
      ['plether-mainnet-aa-reconciler', '42161', true],
      ['plether-mainnet-aa-reconciler', '421614', false],
      ['plether-sepolia-aa-reconciler', '421614', true],
      ['plether-sepolia-aa-reconciler', '42161', false],
    ]) {
      const fixture = {
        family,
        status: 'ACTIVE',
        executionRoleArn: 'synthetic-role',
        containerDefinitions: [{
          name: 'plether-aa-reconciler',
          environment: [{name: 'PERPS_CHAIN_ID', value: chainId}, {name: 'AA_KERNEL_PROFILE_JSON', value: ''}],
          secrets: [
            {name: 'PERPS_RPC_URL', valueFrom: 'synthetic-primary'},
            {name: 'AA_SECURITY_RPC_URL', valueFrom: 'synthetic-independent'},
          ],
        }],
      }
      const mainnetScript = [
        'aws() { [ "$1 $2" = "ecs describe-task-definition" ] && printf "%s\\n" "$TASK_FIXTURE"; }',
        'parameter_refs=(); execution_roles=(); rpc_modes=()',
        inspect,
        `inspect_consumer ${family} plether-aa-reconciler true`,
      ].join('\n')
      const result = spawnSync('bash', ['-euc', mainnetScript], {
        cwd: root,
        encoding: 'utf8',
        env: {...process.env, RUNNER_TEMP: directory, TASK_FIXTURE: JSON.stringify(fixture)},
      })
      assert.ifError(result.error)
      assert.equal(result.status === 0, accepted, JSON.stringify([family, chainId, result.stdout, result.stderr]))
    }
  } finally {
    rmSync(directory, {recursive: true, force: true})
  }
})

test('backend reconciler topology enforces the attested Kernel profile and runtime limits', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-backend.yml', root), 'utf8')
  const policy = source.split('name: Validate AA reconciler task topology')[1]?.match(/^\s+(def container\(\$name\):[\s\S]*?)^\s+\.family == \$family$/m)?.[1]
  assert.ok(policy, 'execute the actual workflow topology functions')
  const {profile, safeHeadLagSeconds: {minimum, maximum}} = JSON.parse(
    readFileSync(new URL('apps/backend/test/fixtures/kernel-deployment.json', root), 'utf8'),
  )
  const {maxLogRangeBlocks} = JSON.parse(readFileSync(new URL('config/rpc-log-range-policy.json', root), 'utf8'))
  for (const [batch, lag, policyMax, profileOverrides, accepted, idleValues = []] of [
    ['2000', maximum, maxLogRangeBlocks, {}, true],
    ['2000', maximum, maxLogRangeBlocks, {}, true, ['2']],
    ['2000', maximum, maxLogRangeBlocks, {}, true, ['5']],
    ['2000', maximum, maxLogRangeBlocks, {}, true, ['10']],
    ['2000', maximum, maxLogRangeBlocks, {}, true, ['60']],
    ['2000', maximum, maxLogRangeBlocks, {}, false, ['1']],
    ['2000', maximum, maxLogRangeBlocks, {}, false, ['61']],
    ['2000', maximum, maxLogRangeBlocks, {}, false, ['010']],
    ['2000', maximum, maxLogRangeBlocks, {}, false, ['10\n']],
    ['2000', maximum, maxLogRangeBlocks, {}, false, ['']],
    ['2000', maximum, maxLogRangeBlocks, {}, false, [null]],
    ['2000', maximum, maxLogRangeBlocks, {}, false, ['10', '10']],
    ['2000', minimum, maxLogRangeBlocks, {}, true],
    ['2001', maximum, maxLogRangeBlocks, {}, false],
    ['1800', maximum, 1000, {}, false],
    ['2000', maximum + 1, maxLogRangeBlocks, {}, false],
    ['2000', minimum - 1, maxLogRangeBlocks, {}, false],
    ['2000', maximum, maxLogRangeBlocks, {factory: undefined}, false],
    ['2000', maximum, maxLogRangeBlocks, {staker: profile.factory}, false],
    ['2000', maximum, maxLogRangeBlocks, {staker: profile.factory, stakerCodeHash: profile.factoryCodeHash}, false],
    ['2000', maximum, maxLogRangeBlocks, {factoryCodeHash: '0x' + '0'.repeat(64)}, false],
  ]) {
    const fixture = {
      environment: Object.entries({
        HOME: '/tmp', TMPDIR: '/tmp', PERPS_CHAIN_ID: '421614',
        AA_KERNEL_PROFILE_JSON: JSON.stringify({...profile, ...profileOverrides}), AA_KERNEL_SPONSORSHIP_JSON: '',
        AA_KERNEL_MAX_SAFE_LAG_SECONDS: String(lag), AA_KERNEL_RECONCILER_POLL_SECONDS: '2',
        AA_KERNEL_RECONCILER_BATCH_BLOCKS: batch, AA_KERNEL_RECONCILER_FAILURE_PAUSE_SECONDS: '60',
      }).map(([name, value]) => ({name, value})),
      secrets: ['AA_SECURITY_RPC_URL', 'DATABASE_URL', 'PERPS_RPC_URL'].map(name => ({name})),
    }
    fixture.environment.push(...idleValues.map(value => ({name: 'AA_KERNEL_RECONCILER_IDLE_POLL_SECONDS', value})))
    const result = spawnSync('jq', ['-e', '--arg', 'desired_count', '0', '--arg', 'expected_chain_id', '421614', '--argjson', 'max_log_range', String(policyMax),
      policy + ' kernel_configuration(.; envmap(.))'], {input: JSON.stringify(fixture), encoding: 'utf8'})
    assert.ifError(result.error)
    assert.equal(result.status === 0, accepted, JSON.stringify([batch, lag, policyMax, profileOverrides, idleValues, result.stderr]))
  }
})

test('Alto image scans fail closed on critical findings and incomplete or mismatched evidence', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const section = source.split('scan_findings=$(aws ecr describe-image-scan-findings')[1]
  const filter = section?.match(/'([\s\S]*?)' <<< "\$scan_findings"/)?.[1]
  assert.ok(filter, 'execute the actual workflow scan policy')
  assert.doesNotMatch(section, /Approved Sepolia image exception/, 'expired Sepolia CVE exception must not be re-introduced')
  assert.match(source, /aws ecr wait image-scan-complete/)
  const args = {
    account: '932542905614', repository: 'plether-alto-sepolia',
    digest: 'sha256:9db94fbd439a26f01b0ece3cc5f76b3791c1e1660b990d74892274267096f12a',
  }
  const fixture = () => ({
    registryId: args.account, repositoryName: args.repository,
    imageId: {imageDigest: args.digest}, imageScanStatus: {status: 'COMPLETE'},
    imageScanFindings: {findingSeverityCounts: {}, findings: []},
  })
  const criticalFinding = {name: 'CVE-2024-5535', severity: 'CRITICAL',
    attributes: [{key: 'package_name', value: 'openssl'}, {key: 'package_version', value: '3.1.4-r5'}]}
  const cases = [
    ['clean completed scan', () => {}, true],
    ['noncritical finding', v => {v.imageScanFindings.findings.push({name: 'CVE-LOW', severity: 'LOW'})}, true],
    ['former exception is rejected', v => {v.imageScanFindings = {findingSeverityCounts: {CRITICAL: 1}, findings: [criticalFinding]}}, false],
    ['missing scan', v => {delete v.imageScanFindings}, false],
    ['missing status', v => {delete v.imageScanStatus}, false],
    ['in-progress scan', v => {v.imageScanStatus.status = 'IN_PROGRESS'}, false],
    ['failed scan', v => {v.imageScanStatus.status = 'FAILED'}, false],
    ['pagination incomplete', v => {v.nextToken = 'more'}, false],
    ['missing details', v => {delete v.imageScanFindings.findings}, false],
    ['missing counts', v => {delete v.imageScanFindings.findingSeverityCounts}, false],
    ['summary omits critical', v => {v.imageScanFindings.findings.push(criticalFinding)}, false],
    ['details omit critical', v => {v.imageScanFindings.findingSeverityCounts.CRITICAL = 1}, false],
    ['malformed critical count', v => {v.imageScanFindings.findingSeverityCounts.CRITICAL = '1'}, false],
    ['null critical count', v => {v.imageScanFindings.findingSeverityCounts.CRITICAL = null}, false],
    ['unknown severity', v => {v.imageScanFindings.findings.push({name: 'CVE-BAD', severity: 'critical'})}, false],
    ['wrong scan image', v => {v.imageId.imageDigest = 'sha256:' + 'a'.repeat(64)}, false],
    ['wrong scan account', v => {v.registryId = '111111111111'}, false],
    ['wrong scan repository', v => {v.repositoryName = 'other'}, false],
  ]
  for (const [label, mutate, passed] of cases) {
    const value = fixture()
    mutate(value)
    const result = spawnSync('jq', ['-e', ...Object.entries(args).flatMap(([key, value]) => ['--arg', key, value]), filter],
      {input: JSON.stringify(value), encoding: 'utf8'})
    assert.ifError(result.error)
    assert.equal(result.status === 0, passed, label + ': ' + result.stderr)
  }
})

test('Alto viem probe resolves dependencies from the packaged source workspace without reading signer private keys', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const probes = source.split(/runtime_code_hashes=\$\(/).slice(1, 2)
  assert.equal(probes.length, 1)
  const command = probes[0].split("--eval '")[0]
  assert.match(command, /--workdir \/app\/src \\\n/)
  assert.match(command, /--read-only/)
  assert.match(command, /--cap-drop ALL/)
  assert.match(command, /--security-opt no-new-privileges/)
  assert.doesNotMatch(source, /secret_value_base64 ALTO_EXECUTOR_PRIVATE_KEYS/)
  assert.doesNotMatch(source, /secret_value_base64 ALTO_UTILITY_PRIVATE_KEY/)
  assert.doesNotMatch(source, /get_secret_base64 "\$EXECUTOR_KEYS_PARAMETER_REF"/)
  assert.doesNotMatch(source, /get_secret_base64 "\$UTILITY_KEY_PARAMETER_REF"/)
  assert.match(source, /ALTO_EXECUTOR_ADDRESSES: \$\{\{ vars\.ALTO_EXECUTOR_ADDRESSES \}\}/)
  assert.match(source, /ALTO_UTILITY_ADDRESS: \$\{\{ vars\.ALTO_UTILITY_ADDRESS \}\}/)
  assert.match(source, /mainnet: "0x366bdda453c3f5701b236ddf48347220c1ea6404a7f01861d79a30d25bb6eb74"/)
  assert.match(source, /sepolia: "0x66104e61203e3b9cf29303ececd9367b6329f6caa2bb063361ea75b7b92a7678"/)
  assert.match(source, /--argjson expected "\$expected_verified_contracts" '\.verifiedRuntimeCodeHashes == \$expected'/)
})

test('Alto verifies raw registry bytes against the pinned root and child digests', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-alto.yml', root), 'utf8')
  const helper = source.match(/          fetch_verified_manifest\(\) \{[\s\S]*?\n          \}/)?.[0]
  assert.ok(helper, 'execute the actual workflow checksum gate')
  assert.match(source, /fetch_verified_manifest "\$ALTO_UPSTREAM_IMAGE" "\$source_root_manifest"/)
  assert.match(source, /fetch_verified_manifest "\$selected_source_image" "\$source_image_manifest"/)
  assert.doesNotMatch(source, /^\s+docker manifest inspect /m)
  const directory = mkdtempSync(join(tmpdir(), 'alto-manifest-test-'))
  try {
    const cases = [
      ['OCI image', '{"schemaVersion":2,"mediaType":"application/vnd.oci.image.manifest.v1+json"}', null, 0, true],
      ['OCI index', '{"schemaVersion":2,"mediaType":"application/vnd.oci.image.index.v1+json"}\n', null, 0, true],
      ['altered registry bytes', '{"schemaVersion":2}', 'sha256:' + '0'.repeat(64), 0, false],
      ['mutable tag without digest', '{}', 'v1.2.8', 0, false],
      ['malformed digest', '{}', 'sha256:bad', 0, false],
      ['registry command failed after output', '{}', null, 1, false],
    ]
    for (const [label, body, digest, exitCode, expected] of cases) {
      const pinned = digest ?? 'sha256:' + createHash('sha256').update(body).digest('hex')
      const reference = pinned === 'v1.2.8' ? 'ghcr.io/pimlicolabs/alto:v1.2.8' : 'ghcr.io/pimlicolabs/alto@' + pinned
      const result = spawnSync('bash', ['-c', `
        set -euo pipefail
        docker() {
          test "$1 $2 $3 $4" = "buildx imagetools inspect --raw" || return 42
          test "$5" = "$REFERENCE" || return 43
          printf '%s' "$MANIFEST_BODY"
          return "$REGISTRY_EXIT"
        }
        ${helper}
        fetch_verified_manifest "$REFERENCE" "$DESTINATION"
      `], {encoding: 'utf8', env: {...process.env, REFERENCE: reference, MANIFEST_BODY: body, REGISTRY_EXIT: String(exitCode), DESTINATION: join(directory, 'manifest.json')}})
      assert.ifError(result.error)
      assert.equal(result.status === 0, expected, `${label}: ${result.stdout} ${result.stderr}`)
      if (expected) assert.equal(readFileSync(join(directory, 'manifest.json'), 'utf8'), body)
    }
  } finally {
    rmSync(directory, {recursive: true, force: true})
  }
})

test('frontend health gate supports the exact legacy wrapper without accepting unhealthy bodies', () => {
  const source = readFileSync(new URL('.github/workflows/deploy-frontend.yml', root), 'utf8')
  const filter = source.match(/! jq --exit-status '([\s\S]*?)' "\$health_body"/)?.[1]
  assert.ok(filter, 'extract the actual frontend health gate')
  assert.match(source, /\[ "\$health_status" != "200" \]/)
  for (const [body, expected] of [
    [{ status: 'ok' }, true],
    [JSON.stringify({ status: 'ok' }), true],
    [{ status: 'failed' }, false],
    [JSON.stringify({ status: 'failed' }), false],
    [JSON.stringify(JSON.stringify({ status: 'ok' })), false],
    ['not json', false],
    ['ok', false],
    [null, false],
    [[], false],
    [true, false],
    [{}, false],
  ]) {
    const result = spawnSync('jq', ['--exit-status', filter], {
      input: JSON.stringify(body), encoding: 'utf8',
    })
    assert.ifError(result.error)
    assert.equal(result.status === 0, expected, result.stderr)
  }
  const malformed = spawnSync('jq', ['--exit-status', filter], { input: '{', encoding: 'utf8' })
  assert.notEqual(malformed.status, 0)
})

for (const workflow of workflows) {
  const source = readFileSync(new URL(`.github/workflows/${workflow}.yml`, root), 'utf8')
  // Execute the actual inline jq filters, both before and after human approval.
  const filters = [...source.matchAll(/'(\.name == \$name\n[\s\S]*?)'\s+\\/g)].map(match => match[1])
  test(`${workflow}: checks the environment before and after approval`, () => {
    assert.equal(filters.length, 2)
    assert.match(source, /GITHUB_REF.*refs\/heads\/master/)
  })
  for (const [index, filter] of filters.entries()) {
    const valid = () => ({
      name: 'test-admin-sepolia',
      can_admins_bypass: false,
      protection_rules: [{
        type: 'required_reviewers',
        prevent_self_review: false,
        reviewers: [{ type: 'User', reviewer: { id: 41941, login: 'Stanley' } }],
      }],
      deployment_branch_policy: { custom_branch_policies: true },
    })
    const cases = [
      ['sole maintainer explicitly approves', () => {}, true],
      ['administrator bypass', value => { value.can_admins_bypass = true }, false],
      ['no reviewers', value => { value.protection_rules[0].reviewers = [] }, false],
      ['no review rule', value => { value.protection_rules = [] }, false],
      ['duplicate review rules', value => { value.protection_rules.push(value.protection_rules[0]) }, false],
      ['wrong environment', value => { value.name = 'test-admin-mainnet' }, false],
      ['unrestricted branches', value => { value.deployment_branch_policy.custom_branch_policies = false }, false],
      ['missing self-review policy', value => { delete value.protection_rules[0].prevent_self_review }, false],
      ['incompatible independent-only policy', value => { value.protection_rules[0].prevent_self_review = true }, false],
    ]
    for (const [label, mutate, expected] of cases) {
      test(`${workflow} gate ${index + 1}: ${label}`, () => {
        const value = valid()
        mutate(value)
        const result = spawnSync('jq', ['--exit-status', '--arg', 'name', 'test-admin-sepolia', filter], {
          input: JSON.stringify(value), encoding: 'utf8',
        })
        assert.ifError(result.error)
        assert.ok([0, 1].includes(result.status), result.stderr)
        assert.equal(result.status === 0, expected, result.stderr)
      })
    }
  }
}
