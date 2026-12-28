import assert from 'node:assert/strict'
import { spawnSync } from 'node:child_process'
import { randomBytes } from 'node:crypto'
import { readFileSync } from 'node:fs'
import { createRequire } from 'node:module'
import test from 'node:test'
import { fileURLToPath } from 'node:url'

const connectionString = process.env.CANDLE_TEST_DATABASE_URL
const engine = '0x8f21285d61a401aca4db69e042f991ac3baee602'
const start = 1798185600 // Friday 08:00 UTC, inside a simulated scheduled closure
const configuration = 'sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c'
const open = 1798408800 // Sunday 22:00 UTC
const end = open + 122 * 60 // includes Sunday's shortened daily candle
const now = end + 135
const intervals = [60, 180, 300, 900, 1800, 3600, 86400]

// Injected into the child before evaluating the actual workflow command. No network fallback.
function mockProviders(assert, { start, open, end, now, engine, fault }) {
  Date.now = () => now * 1000
  const word = n => n.toString(16).padStart(64, '0')
  const feeds = ['EUR/USD', 'USD/JPY', 'GBP/USD', 'USD/CAD', 'USD/SEK', 'USD/CHF']
  const pending = new Set()
  for (const feed of feeds) {
    for (let t = start; t < open; t += 86400) pending.add([feed, t, Math.min(t + 86400, open)].join())
    pending.add([feed, open, end].join())
  }
  globalThis.fetch = async (input, options) => {
    assert.equal(options.redirect, 'error')
    if (options.method === 'POST') {
      assert.equal(input, 'https://rpc.mainnet.plether.com/primary')
      assert.equal(options.headers.Authorization, 'Bearer mock-rpc')
      const { id, method, params } = JSON.parse(options.body)
      const reply = result => Response.json({ jsonrpc: '2.0', id, result })
      if (method === 'eth_chainId') return reply('0xa4b1')
      if (method === 'eth_getBlockByNumber') {
        assert.deepEqual(params, ['latest', false])
        return reply({ number: '0x1234', timestamp: '0x' + now.toString(16) })
      }
      assert.equal(method, 'eth_call')
      const [{ to, data }, block] = params
      assert.equal(to, engine)
      if (data === '0x39db295f') {
        assert.equal(pending.size, 0)
        return reply('0x' + word(now - (fault === 'stale mark' ? 100 : 5)))
      }
      assert.equal(block, '0x1234')
      if (data === '0x9067e04d') return reply('0x' + word(1))
      assert.equal(data, '0x951834db' + word(0))
      return reply('0x' + word(start - 3600) + word(open - 172800 + (fault === 'bad closure' ? 60 : 0)))
    }

    assert.equal(options.method, 'GET')
    assert.equal(options.headers.Authorization, 'Bearer mock-history')
    const url = new URL(input)
    const param = name => url.searchParams.get(name)
    assert.match(param('symbol'), /^FX\./)
    const feed = param('symbol').slice(3)
    const channel = feeds.indexOf(feed) < 2 ? 'real_time' : 'fixed_rate@200ms'
    assert.equal(url.origin + url.pathname, `https://pyth.dourolabs.app/v1/${channel}/history`)
    assert.equal(param('resolution'), '1')
    const from = Number(param('from')), to = Number(param('to')) + 1
    assert.ok(pending.delete([feed, from, to].join()))
    if (feed === 'EUR/USD' && (from < open || fault === 'empty live feed')) return Response.json({ s: 'no_data' })
    const t = from === open ? Array.from({ length: (to - from) / 60 }, (_, i) => from + 60 * i) : []
    if (fault === 'closed feed activity' && from === start) t.push(start)
    if (fault === 'live feed gap' && from === open && feed === 'USD/CHF') t.splice(3, 1)
    const c = t.map(() => 1.12)
    if (fault === 'malformed closes' && from === open) c[1] = null
    return Response.json({ s: 'ok', t, c })
  }
}

test('calendar-backed reopened price gap recovery', { skip: !connectionString }, async t => {
  const manifest = fileURLToPath(new URL('../protection-worker/package.json', import.meta.url))
  const { Client } = createRequire(manifest)('pg')
  const schema = 'reopened_' + randomBytes(12).toString('hex')
  const url = new URL(connectionString)
  url.searchParams.set('options', `-c search_path=${schema},pg_catalog`)
  const db = new Client({ connectionString: url.href })
  assert.ok(['localhost', '127.0.0.1', '::1'].includes(db.host) || db.host.startsWith('/'), 'Use a local PostgreSQL test database')
  await db.connect()
  await db.query('CREATE SCHEMA ' + schema)
  t.after(async () => {
    try { await db.query('DROP SCHEMA ' + schema + ' CASCADE') } finally { await db.end() }
  })
  assert.equal((await db.query('SELECT current_schema')).rows[0].current_schema, schema)
  // Shadow the database clock only inside this schema. Keep the script's SQL unchanged.
  for (const fn of ['now', 'statement_timestamp', 'clock_timestamp']) {
    await db.query(`CREATE FUNCTION ${fn}() RETURNS timestamptz LANGUAGE sql AS 'SELECT to_timestamp(${now})'`)
  }
  const ddl = readFileSync(new URL('../schema.sql', import.meta.url), 'utf8')
  for (const [first, last] of [['perps_basket_snapshots', 'perps_basket_snapshots'], ['perps_basket_definitions', 'perps_rollup_coverage']]) {
    const from = ddl.indexOf(`CREATE TABLE IF NOT EXISTS ${first} (`)
    const finalTable = ddl.indexOf(`CREATE TABLE IF NOT EXISTS ${last} (`, from)
    const to = ddl.indexOf('\n);', finalTable)
    assert.ok(from >= 0 && finalTable >= from && to > finalTable)
    await db.query(ddl.slice(from, to + 3))
  }
  t.beforeEach(async () => {
    await db.query(`TRUNCATE perps_basket_definitions, perps_rollup_coverage, perps_basket_observations, perps_basket_candles, perps_basket_snapshots;
      INSERT INTO perps_basket_definitions (series_id,definition_version,configuration_hash,configuration,effective_from)
        VALUES ('dxy-v1','v1','${configuration}','{}',0);
      INSERT INTO perps_rollup_coverage (kind,series_id,interval_seconds,coverage_start,coverage_end,finalized_through,
        generation,derivation_version,last_error)
      SELECT 'price','dxy-v1',n,0,${start}/n*n,(${start}-120)/n*n,7,'v1','price_watermark_gap'
        FROM unnest(ARRAY[${intervals}]) n;
      INSERT INTO perps_rollup_coverage (kind,chain_id,release_router,interval_seconds,derivation_version)
        VALUES ('volume',42161,'test-router',60,'v1');
      INSERT INTO perps_basket_observations (series_id,observation_id,publish_time,basket_price,component_prices,source,source_priority)
      SELECT 'dxy-v1',concat(i,tag),${open}+i*60+offset_s,price+i,'[]','pyth_latest',100
        FROM generate_series(0,123) i
        CROSS JOIN (VALUES ('a',2,3),('b',2,4),('c',42,1),('d',42,2)) v(tag,offset_s,price);
      INSERT INTO perps_basket_observations (series_id,observation_id,publish_time,basket_price,component_prices,source,source_priority)
        VALUES ('dxy-v1','latest',${now}-5,10,'[]','pyth_latest',100);
      INSERT INTO perps_basket_candles (series_id,interval_seconds,bucket_start,raw_open_price,raw_high_price,
        raw_low_price,raw_close_price,first_observation_time,last_observation_time,sample_count,quality)
      SELECT 'dxy-v1',n,(${open}+i*60)/n*n,min(i)+3,max(i)+4,min(i)+1,max(i)+2,
        ${open}+min(i)*60+2,${open}+max(i)*60+42,count(*)*4,'observed'
        FROM generate_series(0,123) i CROSS JOIN unnest(ARRAY[${intervals}]) n GROUP BY n,(${open}+i*60)/n`)
  })

  const script = readFileSync(new URL('./recover-reopened-price-gap.mjs', import.meta.url), 'utf8')
    .replace("'/app/protection/package.json'", JSON.stringify(manifest))
  function run(fault = '') {
    const fixture = JSON.stringify({ start, open, end, now, engine, fault })
    const mocks = `import strict from 'node:assert/strict'\n;(${mockProviders})(strict, ${fixture})\n`
    return spawnSync(process.execPath, ['--input-type=module', '-e', mocks + script, String(start), String(now + 900), 'tester', 'fixture'], {
      encoding: 'utf8', timeout: 15000,
      env: {
        DATABASE_URL: url.href, PERPS_CFD_ENGINE: engine, PERPS_CHAIN_ID: '42161',
        PERPS_CANDLE_WRITE_MODE: 'dual', PERPS_CANDLE_LATENESS_SECONDS: '120',
        PERPS_RPC_URL: 'https://rpc.mainnet.plether.com', PERPS_RPC_AUTH_TOKEN: 'mock-rpc',
        PYTH_HISTORY_URL: 'https://pyth.dourolabs.app/v1', PYTH_API_KEY: 'mock-history',
      },
    })
  }
  const state = async () => (await db.query(`SELECT
    (SELECT jsonb_agg(r ORDER BY kind,interval_seconds) FROM perps_rollup_coverage r) AS coverage,
    (SELECT jsonb_agg(c ORDER BY interval_seconds,bucket_start) FROM perps_basket_candles c) AS candles`)).rows[0]
  async function reject(fault, reason = /Candle proof failed/) {
    const before = await state()
    const result = run(fault)
    assert.equal(result.status, 1, result.stderr || result.stdout)
    assert.match(result.stderr, reason)
    assert.deepEqual(await state(), before)
  }

  await t.test('commits all intervals once, preserving the mutable tail and volume, and rejects replay', async () => {
    const before = await state()
    const result = run()
    assert.equal(result.status, 0, result.stderr)
    const event = JSON.parse(result.stdout)
    assert.equal(event.event, 'basket_reopened_gap_recovered')
    assert.equal(event.end, end)
    const after = await state()
    for (const [i, n] of intervals.entries()) {
      const boundary = end - end % n
      assert.deepEqual(after.coverage[i], {
        ...before.coverage[i], complete: true, last_error: null, generation: 8,
        coverage_end: boundary, finalized_through: boundary,
      })
    }
    assert.deepEqual(after.coverage.at(-1), before.coverage.at(-1))
    assert.deepEqual(after.candles, before.candles.map(c => ({ ...c, finalized: c.bucket_start + c.interval_seconds <= end })))
    await reject()
  })

  for (const fault of ['bad closure', 'stale mark', 'closed feed activity', 'live feed gap', 'empty live feed', 'malformed closes']) {
    await t.test(`rejects ${fault}`, () => reject(fault))
  }
  for (const [fault, sql] of [
    ['activity inside the holiday', `INSERT INTO perps_basket_snapshots (timestamp,interval_seconds,basket_price,component_prices)
      VALUES (${start},60,10,'[]')`],
    ['missing minute', `DELETE FROM perps_basket_candles WHERE interval_seconds=60 AND bucket_start=${open}`],
    ['wrong minute open', `UPDATE perps_basket_candles SET raw_open_price=4 WHERE interval_seconds=60 AND bucket_start=${open}`],
    ['wrong daily sample count', `UPDATE perps_basket_candles SET sample_count=1 WHERE interval_seconds=86400 AND bucket_start<${open}`],
    ['changed basket definition', "UPDATE perps_basket_definitions SET configuration_hash='sha256:' || repeat('a',64)"],
    ['invalid finalization bound', 'UPDATE perps_rollup_coverage SET finalized_through=coverage_start WHERE interval_seconds=900'],
    ['generation drift', 'UPDATE perps_rollup_coverage SET generation=9 WHERE interval_seconds=900'],
    ['stale writer', "DELETE FROM perps_basket_observations WHERE observation_id='latest'"],
  ]) {
    await t.test(`preserves paused state on ${fault}`, async () => {
      await db.query(sql)
      await reject()
    })
  }

  await t.test('rolls back publication if evidence expires before commit', async () => {
    const setClock = time => db.query(`CREATE OR REPLACE FUNCTION clock_timestamp() RETURNS timestamptz
      LANGUAGE sql AS 'SELECT to_timestamp(${time})'`)
    await setClock(end + 241)
    try { await reject() } finally { await setClock(now) }
  })

  await t.test('rolls back the coverage update if finalizing candles fails', async () => {
    await db.query(`CREATE FUNCTION fail_finalization() RETURNS trigger LANGUAGE plpgsql AS $$
      BEGIN
        IF (SELECT count(*) FROM perps_rollup_coverage WHERE complete) = 7 THEN
          RAISE EXCEPTION 'test finalization failure' USING ERRCODE = 'P0123';
        END IF;
        RETURN NEW;
      END $$;
      CREATE TRIGGER rollback_test BEFORE UPDATE ON perps_basket_candles
        FOR EACH ROW EXECUTE FUNCTION fail_finalization()`)
    await reject('', /P0123/)
  })
})
