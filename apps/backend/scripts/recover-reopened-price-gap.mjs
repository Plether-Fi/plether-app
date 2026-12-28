import { createRequire } from 'node:module'
import check from 'node:assert/strict'

const env = process.env
const now = () => Math.floor(Date.now() / 1000)
const engine = '0x8f21285d61a401aca4db69e042f991ac3baee602'
const history = 'https://pyth.dourolabs.app/v1'
const feeds = ['EUR/USD','USD/JPY','GBP/USD','USD/CAD','USD/SEK','USD/CHF']
const intervals = [60,180,300,900,1800,3600,86400]

async function request(url, token, body) {
  check(token?.trim())
  const response = await fetch(url, {
    method: body ? 'POST' : 'GET', body, redirect: 'error',
    headers: { Authorization: 'Bearer ' + token.trim(), 'Content-Type': 'application/json' },
    signal: AbortSignal.timeout(10000)
  })
  check(response.ok)
  return response.json()
}

async function rpc(method, params = []) {
  const {origin} = new URL(env.PERPS_RPC_URL)
  check(/^https:\/\/rpc(-internal)?\.mainnet\.plether\.com$/.test(origin))
  const reply = await request(origin + '/primary', env.PERPS_RPC_AUTH_TOKEN,
    JSON.stringify({jsonrpc:'2.0', id:1, method, params}))
  check(reply.id === 1 && !reply.error && reply.result)
  return reply.result
}

async function reopening(start) {
  check(Number(await rpc('eth_chainId')) === 42161)
  const block = await rpc('eth_getBlockByNumber',['latest',false])
  check(Math.abs(now() - Number(block.timestamp)) <= 15)
  async function read(data, words = 1) {
    const hex = await rpc('eth_call',[{to:engine,data},block.number])
    check(/^0x[0-9a-f]+$/i.test(hex) && hex.length === 2 + 64 * words)
    return hex.slice(2).match(/.{64}/g).map(x => Number('0x'+x))
  }
  const [count] = await read('0x9067e04d') // marketClosureCount()
  check(count <= 32)
  for (let i=0; i<count; i++) {
    const [from, to] = await read('0x951834db'+i.toString(16).padStart(64,'0'),2)
    if (start < from || start >= to) continue
    const open = to + 172800
    const ny = t => new Date(t*1000).toLocaleString('en-US', {
      weekday:'short',hour:'2-digit',minute:'2-digit',second:'2-digit',
      timeZone:'America/New_York',hourCycle:'h23'
    })
    check(ny(to) === 'Fri 17:00:00' && ny(open) === 'Sun 17:00:00')
    return open
  }
  throw Error('Missing closure')
}

async function verifyFeeds(from, to, live) {
  await Promise.all(feeds.map(async (feed,i) => {
    const channel = i < 2 ? 'real_time' : 'fixed_rate@200ms'
    const params = new URLSearchParams({symbol:'FX.'+feed,resolution:1,from,to:to-1})
    const {s,t,c} = await request(history+'/'+channel+'/history?'+params,env.PYTH_API_KEY)
    if (!live && s==='no_data' && t===undefined && c===undefined) return
    check(s === 'ok' && Array.isArray(t) && Array.isArray(c) && t.length === c.length)
    check(t.length === (live ? (to-from)/60 : 0))
    check(t.every((x,j) => x===from+60*j && Number.isFinite(c[j]) && c[j]>0))
  }))
}

async function recover() {
  const [anchor,expires,actor,ref] = process.argv.slice(1)
  const start = Number(anchor), deadline = Number(expires)
  check(actor && ref && env.PERPS_CHAIN_ID === '42161' && env.PERPS_CFD_ENGINE.toLowerCase() === engine)
  check(env.PERPS_CANDLE_WRITE_MODE === 'dual' && env.PERPS_CANDLE_LATENESS_SECONDS === '120')
  check(env.PYTH_HISTORY_URL === history && start%60 === 0 && now()<deadline && deadline<=now()+3600)
  const open = await reopening(start)
  const end = Math.floor((now()-120)/60)*60
  check(open-start <= 259200 && end>open && end-open<=86400)
  for (let t=start;t<open;t+=86400) await verifyFeeds(t,Math.min(open,t+86400),false)
  await verifyFeeds(open,end,true)
  const mark = Number(await rpc('eth_call',[{to:engine,data:'0x39db295f'},'latest']))
  check(mark>=end && Math.abs(now()-mark)<=60)

  const {Client} = createRequire('/app/protection/package.json')('pg')
  const db = new Client({connectionString:env.DATABASE_URL,connectionTimeoutMillis:5000})
  const q = (sql,args) => db.query(sql,args)
  await db.connect()
  try {
    await q("BEGIN; SET LOCAL lock_timeout='1s'; SET LOCAL statement_timeout='15s'")
    await q("SELECT pg_advisory_xact_lock(4278619031), pg_advisory_xact_lock(hashtextextended('price-dataset:dxy-v1:0',0))")
    const scope = "kind='price' AND series_id='dxy-v1' AND chain_id=0 AND release_router=''"
    const rows = (await q(`SELECT * FROM perps_rollup_coverage WHERE ${scope} ORDER BY interval_seconds FOR UPDATE`)).rows
    check(rows.length === intervals.length)
    for (const [i,r] of rows.entries()) {
      const n = intervals[i]
      check(+r.interval_seconds===n && +r.coverage_end===start-start%n && r.generation===rows[0].generation)
      check(!r.complete && r.last_error==='price_watermark_gap' && r.derivation_version==='v1')
      check(r.maintenance_from==null && r.maintenance_to==null && +r.coverage_start<+r.finalized_through)
    }
    const proof = await q(`
      SELECT 1 FROM perps_basket_definitions WHERE series_id='dxy-v1' AND active
      AND definition_version='v1' AND configuration_hash='sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c'
      AND NOT EXISTS (SELECT FROM perps_basket_snapshots WHERE timestamp >= $1 AND timestamp < $2)
      AND NOT EXISTS (SELECT FROM perps_basket_observations WHERE series_id='dxy-v1' AND publish_time >= $1 AND publish_time < $2)
      AND NOT EXISTS (SELECT FROM perps_basket_candles WHERE series_id='dxy-v1' AND bucket_start >= $1 AND bucket_start+interval_seconds <= $2)
      AND EXISTS (SELECT FROM perps_basket_observations WHERE series_id='dxy-v1' AND source_priority=100 AND publish_time BETWEEN extract(epoch from now())-20 AND extract(epoch from now()))
      AND NOT EXISTS (
        SELECT FROM unnest($4::bigint[]) i CROSS JOIN
        LATERAL generate_series($2::bigint/i*i,$3::bigint-i,i) t
        LEFT JOIN perps_basket_candles c ON series_id='dxy-v1' AND interval_seconds=i AND bucket_start=t
        WHERE c.quality IS DISTINCT FROM 'observed' OR
        (raw_open_price,raw_high_price,raw_low_price,raw_close_price,sample_count,first_observation_time,last_observation_time)
        IS DISTINCT FROM (SELECT ROW(
          (array_agg(basket_price ORDER BY publish_time,observation_id))[1],max(basket_price),min(basket_price),
          (array_agg(basket_price ORDER BY publish_time DESC,observation_id DESC))[1],
          count(*)::int,min(publish_time),max(publish_time))
          FROM perps_basket_observations WHERE series_id='dxy-v1'
          AND source_priority=100 AND publish_time>=t AND publish_time<t+i))`,[start,open,end,intervals])
    check(proof.rowCount===1)
    const result = await q(`
      UPDATE perps_rollup_coverage SET generation=generation+1,complete=true,last_error=NULL,
      coverage_end=$1::bigint/interval_seconds*interval_seconds,
      finalized_through=$1::bigint/interval_seconds*interval_seconds,updated_at=now()
      WHERE ${scope} RETURNING generation`,[end])
    check(result.rowCount===7)
    await q(`UPDATE perps_basket_candles c SET finalized=true,updated_at=now()
      FROM perps_rollup_coverage r WHERE ${scope.replace('series_id','r.series_id')}
      AND c.series_id=r.series_id AND c.interval_seconds=r.interval_seconds AND NOT c.finalized
      AND c.bucket_start>=$1::bigint/c.interval_seconds*c.interval_seconds AND c.bucket_start<r.finalized_through`,[rows[0].finalized_through])
    const clock = (await q('SELECT extract(epoch from clock_timestamp()) AS s')).rows[0].s
    check(+clock<deadline && clock-end>=120 && clock-end<=240)
    await q('COMMIT')
    console.log(JSON.stringify({event:'basket_reopened_gap_recovered',actor,ref,start,open,end,generation:result.rows[0].generation}))
  } catch (e) { await q('ROLLBACK'); throw e } finally { await db.end() }
}
await recover().catch(e=>{ console.error('Candle proof failed',e.name,e.code); process.exitCode=1 })
