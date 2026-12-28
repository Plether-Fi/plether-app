import assert from 'node:assert/strict'
import { randomUUID } from 'node:crypto'
import { readFileSync } from 'node:fs'
import { createRequire } from 'node:module'
import test from 'node:test'

const connectionString = process.env.KERNEL_TEST_DATABASE_URL
const address = digit => '0x' + digit.repeat(40)
const hash = digit => '0x' + digit.repeat(64)
const outage = 'dual-provider reconciliation unavailable beyond configured threshold'
const cfg = {
  deployment: 'test-' + randomUUID(), chainId: 42161,
  entryPoint: address('1'), entryPointCodeHash: hash('2'),
  paymaster: address('3'), paymasterCodeHash: hash('4'),
  deploymentBlock: 100, deploymentBlockHash: hash('5'),
  minDepositWei: 1n, maxSafeLagSeconds: 600,
}
const scope = [cfg.deployment, cfg.chainId, cfg.entryPoint, cfg.paymaster]

test('outage-only Kernel sponsorship recovery', { skip: !connectionString }, async t => {
  const { Client } = createRequire(new URL('../protection-worker/package.json', import.meta.url))('pg')
  const { inspectLedger, clearOutage } = await import('./recover-kernel-sponsorship.mjs')
  const db = new Client({ connectionString })
  assert.ok(['localhost', '127.0.0.1', '::1'].includes(db.host) || db.host.startsWith('/'), 'Use a local PostgreSQL test database')
  await db.connect()
  t.after(() => db.end())

  // Use the actual constraints. Restrict all DDL and fixtures to this session's temporary schema.
  const schema = readFileSync(new URL('../schema.sql', import.meta.url), 'utf8')
  const start = schema.indexOf('CREATE TABLE IF NOT EXISTS aa_kernel_preparations (')
  const end = schema.indexOf('CREATE TABLE IF NOT EXISTS vault_return_reports (', start)
  assert.ok(start >= 0 && end > start)
  await db.query('SET search_path TO pg_temp')
  await db.query(schema.slice(start, end))

  const seed = (paymaster = cfg.paymaster) => db.query(`
    INSERT INTO aa_kernel_reconciler_state (deployment,chain_id,entry_point,paymaster,
      entry_point_code_hash,paymaster_code_hash,start_block,start_block_hash,
      safe_block,safe_block_hash,safe_timestamp,paused_reason)
    VALUES ($1,$2,$3,$4,$5,$6,$7,$8,123,$9,floor(extract(epoch FROM clock_timestamp()))-10,$10)`,
  [cfg.deployment, cfg.chainId, cfg.entryPoint, paymaster, cfg.entryPointCodeHash,
    cfg.paymasterCodeHash, cfg.deploymentBlock, cfg.deploymentBlockHash, hash('6'), outage])
  const state = async () => (await db.query('SELECT * FROM aa_kernel_reconciler_state ORDER BY paymaster')).rows
  const reserve = (paymaster = cfg.paymaster) => db.query(`
    INSERT INTO aa_kernel_sponsorships (deployment,chain_id,entry_point,paymaster,authorization_id,
      preparation_id,client_key,sender,nonce,max_cost_wei,valid_after,valid_until,unsigned_operation)
    VALUES ($1,$2,$3,$4,'authorization','prep','client',$5,1,1,0,1,'{}')`,
  [cfg.deployment, cfg.chainId, cfg.entryPoint, paymaster, address('7')])
  const pending = async mode => {
    await db.query(`INSERT INTO aa_kernel_preparations (deployment,chain_id,entry_point,sender,owner_address,
      nonce,preparation_id,client_key,mode,unsigned_operation,expires_at)
      VALUES ($1,$2,$3,$4,$4,1,'prep','client',$5,'{}',now()+interval '1 minute')`,
    [cfg.deployment, cfg.chainId, cfg.entryPoint, address('7'), mode])
    await db.query(`INSERT INTO aa_kernel_operations (deployment,chain_id,entry_point,sender,nonce,
      preparation_id,client_key,mode,user_operation_hash,signed_operation)
      SELECT deployment,chain_id,entry_point,sender,nonce,preparation_id,client_key,mode,$1,$2
      FROM aa_kernel_preparations`, [hash('8'), mode === 'sponsored' ? { paymaster: cfg.paymaster } : {}])
  }
  t.beforeEach(async () => {
    await db.query(`TRUNCATE aa_kernel_preparations, aa_kernel_operations, aa_kernel_cancellations,
      aa_kernel_sponsorships, aa_kernel_reconciler_state`)
    await seed()
  })

  await t.test('rejects every scope and deployment pin mismatch', async () => {
    for (const [field, value] of Object.entries({
      deployment: 'other', chainId: 1, entryPoint: address('a'), paymaster: address('a'),
      entryPointCodeHash: hash('a'), paymasterCodeHash: hash('a'), deploymentBlock: 99, deploymentBlockHash: hash('a'),
    })) {
      await assert.rejects(inspectLedger(db, { ...cfg, [field]: value }), /SCOPE_MISMATCH/, field)
    }
  })

  for (const [change, error] of [
    ["paused_reason='provider disagreement'", /NOT_OUTAGE_PAUSED/],
    ['paused_reason=NULL', /NOT_OUTAGE_PAUSED/],
    ['last_success_at=now()', /NOT_OUTAGE_PAUSED/],
    ['safe_block=NULL,safe_block_hash=NULL,safe_timestamp=NULL', /INVALID_CURSOR/],
    ['safe_block=start_block-1', /INVALID_CURSOR/],
    [`safe_block_hash='${hash('0')}'`, /INVALID_CURSOR/],
    ['safe_timestamp=0', /INVALID_CURSOR/],
  ]) {
    await t.test(`refuses ${change}`, async () => {
      await db.query('UPDATE aa_kernel_reconciler_state SET ' + change)
      await assert.rejects(inspectLedger(db, cfg), error)
    })
  }

  await t.test('rechecks reserved and signed obligations even after their validity window', async () => {
    const row = await inspectLedger(db, cfg)
    await reserve()
    await assert.rejects(clearOutage(db, cfg, row), /OUTSTANDING_LIABILITY/)
    await db.query(`UPDATE aa_kernel_sponsorships SET status='signed',signature='0x12',user_operation_hash=$1`, [hash('8')])
    await assert.rejects(clearOutage(db, cfg, row), /OUTSTANDING_LIABILITY/)
    assert.equal((await state())[0].paused_reason, outage)
  })

  await t.test('rechecks pending sponsored operations independently of reservations', async () => {
    const row = await inspectLedger(db, cfg)
    await pending('sponsored')
    await assert.rejects(clearOutage(db, cfg, row), /OUTSTANDING_LIABILITY/)
    assert.equal((await state())[0].paused_reason, outage)
  })

  await t.test('rejects a stale or future cursor at write time', async () => {
    for (const delay of [cfg.maxSafeLagSeconds + 1, -120]) {
      await db.query(`UPDATE aa_kernel_reconciler_state SET safe_timestamp=floor(extract(epoch FROM clock_timestamp()))-$1::bigint`, [delay])
      const row = await inspectLedger(db, cfg)
      await assert.rejects(clearOutage(db, cfg, row), /STALE_OR_CHANGED/)
      assert.deepEqual(await inspectLedger(db, cfg), row)
    }
  })

  await t.test('checks every verified cursor field and detects rewrites at the same height', async () => {
    const row = await inspectLedger(db, cfg)
    for (const field of ['safe_block', 'safe_block_hash', 'safe_timestamp']) {
      await assert.rejects(clearOutage(db, cfg, { ...row, [field]: 'changed' }), /CURSOR_CHANGED/, field)
    }
    await db.query('UPDATE aa_kernel_reconciler_state SET paused_reason=paused_reason')
    await assert.rejects(clearOutage(db, cfg, row), /CURSOR_CHANGED/)
    assert.equal((await state())[0].paused_reason, outage)
  })

  await t.test('backs off while another session holds the Haskell sponsor lock, then permits retry', async () => {
    const row = await inspectLedger(db, cfg)
    const peer = new Client({ connectionString })
    await peer.connect()
    try {
      await peer.query('BEGIN')
      // Match lockKernelSponsorScope in Plether.Database.KernelOperation.
      await peer.query(`SELECT pg_advisory_xact_lock(hashtextextended(
        CAST(jsonb_build_array('plether-kernel',$1::text,$2::text,$3::bigint,$4::text,$5::text) AS text),0))`,
      ['sponsor', ...scope])
      await assert.rejects(clearOutage(db, cfg, row), /SPONSOR_LOCK_BUSY/)
      assert.deepEqual(await inspectLedger(db, cfg), row)
      await peer.query('ROLLBACK')
    } finally {
      await peer.end()
    }
    await clearOutage(db, cfg, row)
  })

  await t.test('only clears the target pause, preserves the cursor and null heartbeat, and refuses replay', async () => {
    await seed(address('9'))
    await reserve()
    await db.query("UPDATE aa_kernel_sponsorships SET status='expired'")
    await reserve(address('9'))
    await pending('eth')
    const [target, neighbor] = await state()
    const row = await inspectLedger(db, cfg)
    await clearOutage(db, cfg, row)
    assert.deepEqual(await state(), [{ ...target, paused_reason: null }, neighbor])
    await assert.rejects(clearOutage(db, cfg, row), /NOT_OUTAGE_PAUSED/)
  })
})
