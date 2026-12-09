import fs from 'node:fs'
import test from 'node:test'
import assert from 'node:assert/strict'
import pg from 'pg'
import { ReturnAttributionWorker } from '../worker.mjs'
import { SOURCE_COMMIT } from '../evidence.mjs'
import { validateRequest } from '../../../../infra/rpc/gateway/server.mjs'
const url = process.env.ATTRIBUTION_TEST_DATABASE_URL
const hash = number => '0x' + BigInt(number).toString(16).padStart(64, '0')
const contracts = Object.fromEntries(['cfdEngine', 'cfdEngineSettlementSidecar', 'orderRouter', 'housePool', 'juniorVault', 'seniorVault', 'terminalNavBookV2', 'pletherOracle'].map((key, i) => [key, { address: '0x' + String(i + 1).padStart(40, '0') }]))
const release = { network: { chainId: 421614 }, release: { deploymentBlock: 2, sourceCommit: SOURCE_COMMIT }, contracts }
async function fixture(run) {
  const db = new pg.Client({ connectionString: url }); await db.connect()
  const schema = 'attribution_' + process.pid + '_' + Math.random().toString(36).slice(2)
  try {
    await db.query(`CREATE SCHEMA "${schema}"`); await db.query(`SET search_path TO "${schema}"`)
    await db.query(fs.readFileSync(new URL('../schema.sql', import.meta.url), 'utf8'))
    let generation = 0, requests = 0, invalid = false
    const client = {
      getBlock: async ({ blockNumber }) => ({ number: blockNumber, hash: hash(blockNumber + BigInt(generation) * 1000n), timestamp: blockNumber }),
      request: async ({ method, params }) => {
        assert.equal(method, 'eth_getLogs'); requests++
        const from = BigInt(params[0].fromBlock), to = BigInt(params[0].toBlock)
        return [{ blockNumber: '0x' + from.toString(16), blockHash: hash(from + BigInt(generation) * 1000n), transactionHash: hash(100),
          address: contracts.housePool.address, topics: [hash(1)], data: '0x', logIndex: '0x0', removed: invalid, ...invalid ? { blockNumber: '0x' + (to + 1n).toString(16) } : {} }]
      },
    }
    const worker = new ReturnAttributionWorker({ db, client, release })
    await run({ db, worker, reorg: () => { generation++ }, invalidate: () => { invalid = true }, requests: () => requests })
  } finally { await db.query(`DROP SCHEMA "${schema}" CASCADE`); await db.end() }
}
test('index restart reuses a committed prefix and appends without duplicates', { skip: !url }, async () => fixture(async ({ db, worker, requests }) => {
  await worker.index(5n); assert.equal(requests(), 1)
  await worker.index(5n); assert.equal(requests(), 1)
  await worker.index(7n)
  assert.equal((await db.query('SELECT count(*) FROM vault_return_logs')).rows[0].count, '2')
  assert.equal((await db.query('SELECT through_block FROM vault_return_index_state')).rows[0].through_block, '7')
}))
test('malformed/noncanonical log batches cannot advance a checkpoint', { skip: !url }, async () => fixture(async ({ db, worker, invalidate }) => {
  await worker.index(5n); invalidate(); await assert.rejects(worker.index(7n), /Noncanonical/)
  assert.equal((await db.query('SELECT through_block FROM vault_return_index_state')).rows[0].through_block, '5')
}))
test('reorgs discard orphaned prefix/evidence and rebuild before reuse', { skip: !url }, async () => fixture(async ({ db, worker, reorg }) => {
  await worker.index(5n)
  await db.query('INSERT INTO vault_return_evidence VALUES($1,$2,$3,$4)', [worker.key, 'orphan', hash(2), '{}'])
  reorg(); await worker.index(5n)
  assert.equal((await db.query('SELECT count(*) FROM vault_return_evidence')).rows[0].count, '0')
  const rows = (await db.query('SELECT block_hash FROM vault_return_logs')).rows
  assert.equal(rows.length, 1); assert.equal(rows[0].block_hash, hash(1002))
}))
test('receipt mismatch cannot cache a settlement trace', { skip: !url }, async () => fixture(async ({ db, worker }) => {
  worker.client.request = async () => ({ transactionHash: hash(99), blockHash: hash(3), blockNumber: '0x3', status: '0x1' })
  await assert.rejects(worker.transactionEvidence(hash(100), hash(3), 3n), /identity\/status/)
  assert.equal((await db.query('SELECT count(*) FROM vault_return_evidence')).rows[0].count, '0')
}))
test('settlement traces satisfy the deployed RPC gateway timeout policy before caching', { skip: !url }, async () => fixture(async ({ db, worker }) => {
  const trace = { type: 'CALL', from: contracts.housePool.address, to: contracts.juniorVault.address }
  worker.client.request = async ({ method, params }) => {
    validateRequest({ jsonrpc: '2.0', id: 1, method, params })
    return method === 'eth_getTransactionReceipt'
      ? { transactionHash: hash(100), blockHash: hash(3), blockNumber: '0x3', status: '0x1', logs: [] }
      : trace
  }
  assert.deepEqual((await worker.transactionEvidence(hash(100), hash(3), 3n)).trace, trace)
  assert.equal((await db.query('SELECT count(*) FROM vault_return_evidence')).rows[0].count, '1')
}))
test('a complete but obsolete history window cannot publish a current report', { skip: !url }, async () => fixture(async ({ db, worker }) => {
  await db.query(`CREATE TABLE vault_performance_snapshots (
    chain_id integer,house_pool_address text,senior_vault_address text,junior_vault_address text,
    epoch_timestamp bigint,block_number numeric,block_hash text,block_timestamp bigint,
    junior_share_price_wad numeric,mark_fresh boolean)`)
  const eligible = Math.floor((Date.now() / 1000 - 120) / 3600) * 3600
  await db.query(`INSERT INTO vault_performance_snapshots
    SELECT $1,$2,$3,$4,$5::bigint-(169-series)*3600,series+1,$6,$5::bigint-(169-series)*3600,1000000000000000000,true
    FROM generate_series(0,168) AS series`,
  [release.network.chainId, worker.address.housePool, worker.address.seniorVault, worker.address.juniorVault, eligible, hash(1)])
  worker.client.getBlock = () => { throw new Error('Obsolete history must be rejected before RPC evidence collection') }
  assert.deepEqual(await worker.run(), { ready: false, reason: 'hourly_history_incomplete' })
  assert.equal((await db.query('SELECT count(*) FROM vault_return_reports')).rows[0].count, '0')
}))

async function currentHistory(db, worker, staleIndices) {
  await db.query(`CREATE TABLE vault_performance_snapshots (
    chain_id integer,house_pool_address text,senior_vault_address text,junior_vault_address text,
    epoch_timestamp bigint,block_number numeric,block_hash text,block_timestamp bigint,
    junior_share_price_wad numeric,mark_fresh boolean)`)
  const eligible = Math.floor((Date.now() / 1000 - 120) / 3600) * 3600
  for (let index = 0; index < 169; index++) {
    const epoch = eligible - (168 - index) * 3600, block = index + 2
    await db.query('INSERT INTO vault_performance_snapshots VALUES($1,$2,$3,$4,$5,$6,$7,$5,$8,$9)',
      [release.network.chainId, worker.address.housePool, worker.address.seniorVault, worker.address.juniorVault,
        epoch, block, hash(block), '1000000000000000000', !staleIndices.includes(index)])
  }
  const timestamp = number => BigInt(eligible) - (170n - number) * 3600n
  worker.client.getBlock = async ({ blockNumber }) => ({ number: blockNumber, hash: hash(blockNumber), timestamp: timestamp(blockNumber) })
  worker.snapshot = async block => {
    const markFresh = !staleIndices.includes(Number(block - 2n))
    const assets = markFresh ? 999999n : 799999n
    return { block, blockHash: hash(block), timestamp: timestamp(block), assets, supply: 999999000n,
      rawSupply: 999999000n, sharePrice: (assets + 1n) * 10n ** 21n / 1000000000n, rawSenior: 0n,
      rawJunior: assets, highWaterMark: 0n, couponCheckpoint: 0n, seniorRateBps: 0n, terminalPnl: 0n, markFresh,
      seniorSupply: 0n, seniorSeedShareFloor: 0n }
  }
}

test('publishes a matching report across stale intermediate hours without attributing fallback losses', { skip: !url }, async () => fixture(async ({ db, worker }) => {
  await currentHistory(db, worker, [106, 107])
  assert.equal((await worker.run()).ready, true)
  const [{ attribution, schema_version }] = (await db.query('SELECT attribution, schema_version FROM vault_return_reports')).rows
  assert.equal(schema_version, 4)
  assert.equal(attribution.netReturnUsdg, '0')
  assert.ok(Object.values(attribution.components).every(component => component.amountUsdg === '0' && component.contributionPp === 0))
  assert.ok(attribution.notes.some(note => note.includes('temporarily stale')))
  assert.equal((await worker.run()).cached, true)
}))

test('snapshot samples senior supply and seed share floor under snapshot:v2 cache key (unit)', async () => {
  const word = value => '0x' + BigInt(value).toString(16).padStart(64, '0')
  const wordsOf = values => '0x' + values.map(v => BigInt(v).toString(16).padStart(64, '0')).join('')
  const store = new Map([[`snapshot:5:${hash(5)}`, { block: '5' }]])
  const db = {
    query: async (sql, params) => {
      if (sql.startsWith('SELECT payload')) {
        const value = store.get(`${params[1]}:${params[2]}`)
        return { rows: value ? [{ payload: value }] : [] }
      }
      if (sql.startsWith('INSERT INTO vault_return_evidence')) {
        store.set(`${params[1]}:${params[2]}`, JSON.parse(params[3]))
        return { rows: [] }
      }
      throw new Error(`Unexpected SQL: ${sql}`)
    },
  }
  const calls = []
  const client = {
    getBlock: async ({ blockNumber }) => ({ number: blockNumber, hash: hash(blockNumber), timestamp: 1795802400n }),
    call: async ({ to, data }) => {
      calls.push({ to: to.toLowerCase(), selector: data.slice(0, 10) })
      const index = calls.length - 1
      if (index === 9) return { data: wordsOf([0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n]) }
      if (index === 10) return { data: wordsOf([0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n, 1n, 0n, 0n]) }
      if (index === 11) return { data: word(1_000_000_000n) }
      if (index === 12) return { data: word(1_000_000_000n) }
      return { data: word(index === 3 ? 10n ** 24n : 1_000_000n) }
    },
  }
  const worker = new ReturnAttributionWorker({ db, client, release })
  const snap = await worker.snapshot(5n)
  assert.equal(calls.length, 13)
  assert.equal(calls[11].to, worker.address.seniorVault)
  assert.equal(calls[12].to, worker.address.seniorVault)
  assert.equal(snap.seniorSupply, 1_000_000_000n)
  assert.equal(snap.seniorSeedShareFloor, 1_000_000_000n)
  assert.ok(store.has(`snapshot:v2:5:${hash(5)}`))
  // Second call hits snapshot:v2 cache without extra RPC calls.
  const cached = await worker.snapshot(5n)
  assert.equal(calls.length, 13)
  assert.equal(cached.seniorSupply, 1_000_000_000n)
  assert.equal(cached.seniorSeedShareFloor, 1_000_000_000n)
})

test('snapshot samples senior supply and seed share floor under snapshot:v2 cache key', { skip: !url }, async () => fixture(async ({ db, worker }) => {
  const word = value => '0x' + BigInt(value).toString(16).padStart(64, '0')
  const wordsOf = values => '0x' + values.map(v => BigInt(v).toString(16).padStart(64, '0')).join('')
  const calls = []
  worker.client.call = async ({ to, data }) => {
    calls.push({ to: to.toLowerCase(), selector: data.slice(0, 10) })
    const index = calls.length - 1
    if (index === 9) return { data: wordsOf([0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n]) }
    if (index === 10) return { data: wordsOf([0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n, 0n, 1n, 0n, 0n]) }
    if (index === 11) return { data: word(1_000_000_000n) }
    if (index === 12) return { data: word(1_000_000_000n) }
    return { data: word(index === 3 ? 10n ** 24n : 1_000_000n) }
  }
  await db.query('INSERT INTO vault_return_evidence VALUES($1,$2,$3,$4::jsonb)', [worker.key, 'snapshot:5', hash(5), '{"block":"5"}'])
  const snap = await worker.snapshot(5n)
  assert.equal(calls.length, 13)
  assert.equal(calls[11].to, worker.address.seniorVault)
  assert.equal(calls[12].to, worker.address.seniorVault)
  assert.equal(snap.seniorSupply, 1_000_000_000n)
  assert.equal(snap.seniorSeedShareFloor, 1_000_000_000n)
  const keys = (await db.query('SELECT evidence_key FROM vault_return_evidence ORDER BY evidence_key')).rows.map(r => r.evidence_key)
  assert.deepEqual(keys, ['snapshot:5', 'snapshot:v2:5'])
}))

for (const index of [0, 168]) test(`rejects a stale reporting endpoint at index ${index}`, { skip: !url }, async () => fixture(async ({ db, worker }) => {
  await currentHistory(db, worker, [index])
  worker.client.getBlock = () => { throw new Error('Stale boundaries must be rejected before RPC evidence collection') }
  assert.deepEqual(await worker.run(), { ready: false, reason: 'stale_period_boundaries' })
  assert.equal((await db.query('SELECT count(*) FROM vault_return_reports')).rows[0].count, '0')
}))

test('init accepts Arbitrum One v2.3.0 release manifest and rejects unknown source commits (unit)', async () => {
  const mainnetRelease = JSON.parse(fs.readFileSync(new URL('../../../../config/perps/arbitrum-one-v2.3.0.json', import.meta.url), 'utf8'))
  const db = { query: async sql => sql.includes('pg_try_advisory_lock') ? { rows: [{ acquired: false }] } : { rows: [] } }
  const v230Worker = new ReturnAttributionWorker({ db, client: {}, release: mainnetRelease })
  assert.equal(v230Worker.sourceCommit, mainnetRelease.release.sourceCommit)
  assert.equal(await v230Worker.init(), false)

  const unsupported = { ...mainnetRelease, release: { ...mainnetRelease.release, sourceCommit: '0'.repeat(40) } }
  const badWorker = new ReturnAttributionWorker({ db, client: {}, release: unsupported })
  await assert.rejects(badWorker.init(), /Unsupported return-attribution release/)
})
