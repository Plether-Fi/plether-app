// Operator-only. Dry run by default. Never skip a block, sign, set a heartbeat,
// settle an operation, or clear a pause caused by inconsistent chain evidence.
import { createRequire } from 'node:module'
import { existsSync } from 'node:fs'
import { pathToFileURL } from 'node:url'

const require = createRequire(existsSync('/app/protection/package.json')
  ? '/app/protection/package.json' : new URL('../protection-worker/package.json', import.meta.url))
const { Client } = require('pg')
const { keccak256 } = require('viem')
const outage = 'dual-provider reconciliation unavailable beyond configured threshold'
const word = /^0x[0-9a-f]{64}$/
const address = /^0x[0-9a-f]{40}$/
const zero = '0x' + '0'.repeat(64)
const quantity = n => '0x' + n.toString(16)
const scope = c => [c.deployment, c.chainId, c.entryPoint, c.paymaster]
const check = (condition, code) => { if (!condition) throw new Error(code) }
const selectScope = 'deployment=$1 AND chain_id=$2 AND entry_point=$3 AND paymaster=$4'

export async function inspectLedger(db, c) {
  const { rows } = await db.query(`
    SELECT r.xmin::text AS version, r.entry_point_code_hash, r.paymaster_code_hash, r.start_block,
      r.start_block_hash, r.safe_block, r.safe_block_hash, r.safe_timestamp, r.last_success_at, r.paused_reason,
      EXISTS (SELECT 1 FROM aa_kernel_sponsorships WHERE ${selectScope}
        AND status IN ('reserved','signed')) AS outstanding,
      EXISTS (SELECT 1 FROM aa_kernel_operations WHERE deployment=$1 AND chain_id=$2 AND entry_point=$3
        AND mode='sponsored' AND status='pending') AS pending
    FROM aa_kernel_reconciler_state r WHERE ${selectScope}`, scope(c))
  const [r] = rows
  check(rows.length === 1 && r.entry_point_code_hash === c.entryPointCodeHash &&
    r.paymaster_code_hash === c.paymasterCodeHash && Number(r.start_block) === c.deploymentBlock &&
    r.start_block_hash === c.deploymentBlockHash, 'SCOPE_MISMATCH')
  check(r.paused_reason === outage && r.last_success_at === null, 'NOT_OUTAGE_PAUSED')
  check(!r.outstanding && !r.pending, 'OUTSTANDING_LIABILITY')
  check(Number(r.safe_block) >= c.deploymentBlock && word.test(r.safe_block_hash) &&
    r.safe_block_hash !== zero && Number(r.safe_timestamp) > 0, 'INVALID_CURSOR')
  return r
}

export async function clearOutage(db, c, verified) {
  await db.query('BEGIN')
  try {
    await db.query("SET LOCAL lock_timeout='1s'; SET LOCAL statement_timeout='5s'")
    const lock = await db.query(`SELECT pg_try_advisory_xact_lock(hashtextextended(
      jsonb_build_array('plether-kernel','sponsor'::text,$1::text,$2::bigint,$3::text,$4::text)::text,0)) AS held`, scope(c))
    check(lock.rows[0].held, 'SPONSOR_LOCK_BUSY')
    const row = await inspectLedger(db, c)
    // xmin also fences another pause or publication at an unchanged height.
    check(['version','safe_block','safe_block_hash','safe_timestamp'].every(k => row[k] === verified[k]), 'CURSOR_CHANGED')
    const result = await db.query(`UPDATE aa_kernel_reconciler_state SET paused_reason=NULL
      WHERE ${selectScope} AND xmin::text=$5 AND safe_block=$6 AND safe_block_hash=$7 AND safe_timestamp=$8
      AND paused_reason=$9 AND last_success_at IS NULL
      AND extract(epoch FROM clock_timestamp()) - safe_timestamp BETWEEN -60 AND $10`,
    [...scope(c), row.version, row.safe_block, row.safe_block_hash, row.safe_timestamp, outage, c.maxSafeLagSeconds])
    check(result.rowCount === 1, 'STALE_OR_CHANGED')
    await db.query('COMMIT')
  } catch (error) {
    await db.query('ROLLBACK')
    throw error
  }
}

export function settings(env) {
  const p = JSON.parse(env.AA_KERNEL_PROFILE_JSON)
  const s = JSON.parse(env.AA_KERNEL_SPONSORSHIP_JSON, (key, value, ctx) =>
    key === 'minDepositWei' ? BigInt(ctx.source) : value)
  const c = { deployment: p.deployment, chainId: p.chainId, entryPoint: p.entryPoint.toLowerCase(),
    entryPointCodeHash: p.entryPointCodeHash, paymaster: s.paymaster.toLowerCase(),
    paymasterCodeHash: s.paymasterCodeHash, deploymentBlock: s.deploymentBlock,
    deploymentBlockHash: s.deploymentBlockHash, minDepositWei: s.minDepositWei,
    maxSafeLagSeconds: Number(env.AA_KERNEL_MAX_SAFE_LAG_SECONDS ?? '600') }
  check([42161, 421614].includes(c.chainId) && String(c.chainId) === env.PERPS_CHAIN_ID &&
    c.entryPoint === '0x433709009b8330fda32311df1c2afa402ed8d009' && address.test(c.paymaster) &&
    BigInt(c.paymaster) > 0n && /^[a-z0-9-]+$/.test(c.deployment) &&
    [c.entryPointCodeHash, c.paymasterCodeHash, c.deploymentBlockHash].every(h => word.test(h) && h !== zero) &&
    Number.isSafeInteger(c.deploymentBlock) && c.deploymentBlock > 0 && c.minDepositWei > 0n &&
    Number.isInteger(c.maxSafeLagSeconds) && c.maxSafeLagSeconds >= 60 && c.maxSafeLagSeconds <= 1800,
  'INVALID_PINS')
  return c
}

// Restrict authentication to the exact internal gateway for this deployment.
// Do not silently follow redirects or replace either verifier on errors.
export function providers(c, env) {
  const mainnet = c.chainId === 42161
  const allowed = mainnet ? ['rpc-internal.mainnet.plether.com', 'rpc.mainnet.plether.com']
    : ['rpc-internal.sepolia.plether.com']
  const primary = new URL(env.PERPS_RPC_URL)
  const secondary = new URL(env.AA_SECURITY_RPC_URL)
  check([primary, secondary].every(u => u.protocol === 'https:' && !u.port && !u.username && !u.password && !u.hash)
    && allowed.includes(primary.hostname) && env.PERPS_RPC_AUTH_TOKEN &&
    secondary.hostname === (mainnet ? 'arb-mainnet.g.alchemy.com' : 'arb-sepolia.g.alchemy.com'), 'UNAPPROVED_PROVIDER')
  let nextId = 0
  const rpc = (url, headers) => async (method, params) => {
    check(['eth_chainId', 'eth_getBlockByNumber', 'eth_getCode', 'eth_getLogs', 'eth_call'].includes(method), 'UNSAFE_METHOD')
    const id = ++nextId
    const response = await fetch(url, { method: 'POST', redirect: 'error', signal: AbortSignal.timeout(6000),
      headers: { 'Content-Type': 'application/json', ...headers },
      body: JSON.stringify({ jsonrpc: '2.0', id, method, params }) })
    check(response.ok, 'PROVIDER_UNAVAILABLE')
    const data = await response.json()
    check(data.jsonrpc === '2.0' && data.id === id, 'INVALID_RPC_RESPONSE')
    if (method === 'eth_call' && !Object.hasOwn(data, 'result') &&
        data.error?.code === -32000 && typeof data.error.message === 'string' &&
        /^historical state (?:0x)?[0-9a-f]{64} is not available/.test(data.error.message)) {
      throw new Error('HISTORY_PRUNED')
    }
    check(!Object.hasOwn(data, 'error') && data.result != null, 'INVALID_RPC_RESPONSE')
    return data.result
  }
  return [rpc(primary.origin + '/primary', { Authorization: 'Bearer ' + env.PERPS_RPC_AUTH_TOKEN }), rpc(secondary, {})]
}

function header(value) {
  const parse = n => {
    check(/^0x(?:0|[1-9a-f][0-9a-f]*)$/.test(n) && Number.isSafeInteger(Number(n)), 'BAD_QUANTITY')
    return Number(n)
  }
  check(word.test(value?.hash) && value.hash !== zero, 'BAD_HASH')
  return { number: parse(value.number), hash: value.hash, timestamp: parse(value.timestamp) }
}
function same(a, b) {
  check(a.number === b.number && a.hash === b.hash && a.timestamp === b.timestamp, 'HEADER_MISMATCH')
}

export function evidence(c, pair) {
  check(pair.length === 2 && pair[0] !== pair[1], 'TWO_PROVIDERS_REQUIRED')
  const both = (method, params) => Promise.all(pair.map(rpc => rpc(method, params)))
  const agreed = async (method, params) => {
    const [a, b] = await both(method, params)
    check(a === b, 'PROVIDER_DISAGREEMENT')
    return a
  }
  const block = async number => {
    const [a, b] = (await both('eth_getBlockByNumber', [quantity(number), false])).map(header)
    same(a, b)
    check(a.number === number, 'WRONG_HEIGHT')
    return a
  }
  const safe = async () => {
    const heads = (await both('eth_getBlockByNumber', ['safe', false])).map(header)
    const common = await block(Math.min(...heads.map(h => h.number)))
    for (const h of heads) if (h.number === common.number) same(common, h)
    const age = Math.floor(Date.now() / 1000) - common.timestamp
    check(age >= -60 && age <= c.maxSafeLagSeconds, 'STALE_SAFE')
    return common
  }
  const balanceCall = { to: c.entryPoint, data: '0x70a08231' + c.paymaster.slice(2).padStart(64, '0') }
  const pausedCall = { to: c.paymaster, data: '0x5c975abb' }
  const healthy = async height => {
    const [balance, paused] = await Promise.all([balanceCall, pausedCall].map(call =>
      agreed('eth_call', [call, quantity(height)])))
    check(word.test(balance) && BigInt(balance) >= c.minDepositWei &&
      paused === zero, 'UNHEALTHY_PAYMASTER')
  }
  const attest = async () => {
    check(await agreed('eth_chainId', []) === quantity(c.chainId), 'WRONG_CHAIN')
    const boundary = await safe()
    check(boundary.number >= c.deploymentBlock, 'BEFORE_DEPLOYMENT')
    const anchor = await block(c.deploymentBlock)
    check(anchor.hash === c.deploymentBlockHash, 'DEPLOYMENT_CHANGED')
    for (const [to, hash] of [[c.entryPoint,c.entryPointCodeHash], [c.paymaster,c.paymasterCodeHash]]) {
      const code = await agreed('eth_getCode', [to, quantity(boundary.number)])
      check(/^0x(?:[0-9a-f]{2})+$/.test(code) && keccak256(code) === hash, 'CODE_MISMATCH')
    }
    await healthy(boundary.number)
    return { boundary, anchor }
  }
  const confirm = async ({ boundary, anchor }) => {
    const after = await safe()
    check(after.number >= boundary.number, 'SAFE_REGRESSION')
    if (after.number === boundary.number) same(boundary, after)
    same(boundary, await block(boundary.number))
    same(anchor, await block(anchor.number))
    return after
  }
  return { block, both, safe, healthy, attest, confirm, balanceCall, pausedCall }
}

export async function verifyReady(c, pair, row) {
  const proofs = evidence(c, pair)
  const { boundary, anchor } = await proofs.attest()
  const cursor = { number: Number(row.safe_block), hash: row.safe_block_hash, timestamp: Number(row.safe_timestamp) }
  same(cursor, boundary)
  const after = await proofs.confirm({ boundary, anchor })
  same(cursor, after)
}

// A row version change proves activity only. Another failed scan can also
// rewrite this row. Require operator review of the production caught-up log
// and recheck the complete safe boundary before clearing the outage reason.
export function checkApproval(args, target, height, now) {
  check(args.length === 4 && args[0] === '--resume' && args[1] === target &&
    args[2] === '--caught-up', 'EXPECTED_SCOPE_AND_CURSOR_REQUIRED')
  const [block, timestamp, ...extra] = args[3].split('@')
  check(!extra.length && block === String(height) && /^[0-9]{10}$/.test(timestamp) &&
    now >= Number(timestamp) && now - Number(timestamp) <= 120, 'STALE_OR_DIFFERENT_HEARTBEAT')
}

export async function recover(db, c, pair, args) {
  const first = await inspectLedger(db, c)
  let row = first
  for (let i = 0; i < 24 && row.version === first.version; i++) {
    await new Promise(resolve => setTimeout(resolve, 350))
    row = await inspectLedger(db, c)
  }
  check(first.version !== row.version && Number(row.safe_block) >= Number(first.safe_block), 'NO_LEDGER_ACTIVITY')
  await verifyReady(c, pair, row)
  const target = [c.chainId, c.deployment, c.paymaster, row.safe_block, row.safe_block_hash].join(':')
  if (args.length === 0) return { verified: target, changed: false }
  checkApproval(args, target, row.safe_block, Math.floor(Date.now() / 1000))
  await clearOutage(db, c, row)
  return { verified: target, changed: true, requiresFreshReconciliation: true }
}

async function main() {
  const env = process.env
  const c = settings(env)
  const pair = providers(c, env)
  const db = new Client({ connectionString: env.DATABASE_URL, connectionTimeoutMillis: 5000,
    statement_timeout: 5000, application_name: 'kernel-outage-review' })
  try {
    await db.connect()
    console.log('AA_CHECK', JSON.stringify(await recover(db, c, pair, process.argv.slice(2))))
  } finally { await db.end() }
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  main().catch(error => {
    console.error('AA_CHECK', /^[A-Z_]{3,48}$/.test(error.message) ? error.message : 'RECOVERY_ABORTED')
    process.exitCode = 1
  })
}
