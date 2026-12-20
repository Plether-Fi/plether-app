import test from 'node:test'
import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import {
  checkBotRoleHierarchy,
  createDiscordClient,
  executePlan,
  extractLinkedStandings,
  formatMarkdownSummary,
  parseArgs,
  planMemberRoleChanges,
  resolveDivisionRoles,
} from './sync-discord-division-roles.mjs'

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), '..')

const SAMPLE_ROLES = [
  { id: '1', name: '@everyone', position: 0 },
  { id: '10', name: 'Iron', position: 10 },
  { id: '11', name: 'Bronze', position: 11 },
  { id: '12', name: 'Silver', position: 12 },
  { id: '13', name: 'Gold', position: 13 },
  { id: '14', name: 'Platinum', position: 14 },
  { id: '15', name: 'Diamond', position: 15 },
  { id: '16', name: 'Plether Divisions', position: 16 },
  { id: '50', name: 'Plethers', position: 5 },
  { id: '99', name: 'Plether Bot', position: 30 },
]

test('extractLinkedStandings keeps only linked badged entries and sorts highest tier first', () => {
  const result = extractLinkedStandings({
    data: {
      week: { startsAt: '2026-12-06T21:00:00.000Z' },
      publishedAt: '2026-12-14T08:41:38.000Z',
      standings: [
        { address: '0x1', displayName: null, tier: 'Bronze' },
        { address: '0x2', displayName: 'walekkr', tier: 'Gold' },
        { address: '0x3', displayName: 'marubak2', tier: 'Platinum' },
        { address: '0x4', displayName: 'akki8299', tier: 'Bronze' },
      ],
    },
  })

  assert.equal(result.totalStandings, 4)
  assert.deepEqual(
    result.entries.map((e) => [e.handle, e.tier]),
    [
      ['marubak2', 'Platinum'],
      ['walekkr', 'Gold'],
      ['akki8299', 'Bronze'],
    ],
  )
})

test('extractLinkedStandings rejects conflicting tiers for the same handle', () => {
  assert.throws(
    () =>
      extractLinkedStandings({
        data: {
          standings: [
            { address: '0x1', displayName: 'dup', tier: 'Bronze' },
            { address: '0x2', displayName: 'DUP', tier: 'Gold' },
          ],
        },
      }),
    /Conflicting tiers/,
  )
})

test('planMemberRoleChanges computes promotions, demotions, duplicate cleanup, and preserves non-division roles', () => {
  const resolved = resolveDivisionRoles(SAMPLE_ROLES)
  const entries = [
    { handle: 'marubak2', key: 'marubak2', tier: 'Platinum' },
    { handle: 'abhidemy', key: 'abhidemy', tier: 'Bronze' },
    { handle: 'duprole', key: 'duprole', tier: 'Silver' },
    { handle: 'fresh', key: 'fresh', tier: 'Iron' },
    { handle: 'alreadyok', key: 'alreadyok', tier: 'Gold' },
    { handle: 'ghost', key: 'ghost', tier: 'Iron' },
  ]
  const members = new Map([
    ['marubak2', { user: { id: 'u1', username: 'marubak2' }, roles: ['13', '50'] }],
    ['abhidemy', { user: { id: 'u2', username: 'abhidemy' }, roles: ['12', '50'] }],
    ['duprole', { user: { id: 'u3', username: 'duprole' }, roles: ['11', '12', '50'] }],
    ['fresh', { user: { id: 'u4', username: 'fresh' }, roles: ['50'] }],
    ['alreadyok', { user: { id: 'u5', username: 'alreadyok' }, roles: ['13', '50'] }],
  ])

  const plan = planMemberRoleChanges(entries, members, resolved)
  const byHandle = Object.fromEntries(plan.map((p) => [p.handle, p]))

  assert.equal(byHandle.marubak2.action, 'promote')
  assert.deepEqual(byHandle.marubak2.rolesToAdd, [{ id: '14', name: 'Platinum' }])
  assert.deepEqual(byHandle.marubak2.rolesToRemove, [{ id: '13', name: 'Gold' }])

  assert.equal(byHandle.abhidemy.action, 'demote')
  assert.deepEqual(byHandle.abhidemy.rolesToAdd, [{ id: '11', name: 'Bronze' }])
  assert.deepEqual(byHandle.abhidemy.rolesToRemove, [{ id: '12', name: 'Silver' }])

  assert.equal(byHandle.duprole.action, 'fix_duplicate')
  assert.deepEqual(byHandle.duprole.rolesToAdd, [])
  assert.deepEqual(byHandle.duprole.rolesToRemove, [{ id: '11', name: 'Bronze' }])

  assert.equal(byHandle.fresh.action, 'assign')
  assert.deepEqual(byHandle.fresh.rolesToAdd, [{ id: '10', name: 'Iron' }])
  assert.deepEqual(byHandle.fresh.rolesToRemove, [])

  assert.equal(byHandle.alreadyok.action, 'unchanged')
  assert.equal(byHandle.ghost.action, 'not_in_server')
})

test('checkBotRoleHierarchy flags roles at or above the bot highest position', () => {
  const resolved = resolveDivisionRoles(SAMPLE_ROLES)
  const lowBot = { roles: ['12'] }
  const highBot = { roles: ['99'] }

  const bad = checkBotRoleHierarchy(SAMPLE_ROLES, lowBot, [...resolved.tierRoles.values()])
  assert.ok(bad.blocked.some((b) => b.includes('Platinum')))

  const good = checkBotRoleHierarchy(SAMPLE_ROLES, highBot, [...resolved.tierRoles.values()])
  assert.deepEqual(good.blocked, [])
})

test('executePlan adds target role before removing old role and skips mutations in dry-run', async () => {
  const calls = []
  const fakeDiscord = {
    async request(method, path) {
      calls.push([method, path])
      return null
    },
  }
  const plan = [
    {
      handle: 'marubak2',
      userId: 'u1',
      targetTier: 'Platinum',
      currentTiers: ['Gold'],
      action: 'promote',
      rolesToAdd: [{ id: '14', name: 'Platinum' }],
      rolesToRemove: [{ id: '13', name: 'Gold' }],
    },
  ]

  await executePlan(fakeDiscord, 'g1', plan, { apply: false })
  assert.equal(calls.length, 0)

  const applied = await executePlan(fakeDiscord, 'g1', plan, { apply: true })
  assert.equal(applied[0].applied, true)
  assert.deepEqual(calls, [
    ['PUT', '/guilds/g1/members/u1/roles/14'],
    ['DELETE', '/guilds/g1/members/u1/roles/13'],
  ])
})

test('createDiscordClient retries HTTP 429 using retry_after', async () => {
  let attempts = 0
  const slept = []
  const client = createDiscordClient('secret-token', {
    async fetchImpl() {
      attempts += 1
      if (attempts === 1) {
        return new Response(JSON.stringify({ retry_after: 0.25 }), {
          status: 429,
          headers: { 'content-type': 'application/json' },
        })
      }
      return new Response(null, {
        status: 204,
        headers: { 'x-ratelimit-remaining': '4' },
      })
    },
    async sleepImpl(ms) {
      slept.push(ms)
    },
  })

  await client.request('PUT', '/guilds/1/members/2/roles/3')
  assert.equal(attempts, 2)
  assert.deepEqual(slept, [400])
})

test('parseArgs handles --only, --apply, --output-json, and --step-summary flags cleanly', () => {
  const parsed = parseArgs([
    '--apply',
    '--only',
    '@Marubak2, walekkr',
    '--include-divisions-role',
    '--output-json',
    'report.json',
    '--step-summary',
    'summary.md',
  ])
  assert.equal(parsed.apply, true)
  assert.equal(parsed.includeDivisionsRole, true)
  assert.equal(parsed.outputJson, 'report.json')
  assert.equal(parsed.stepSummary, 'summary.md')
  assert.deepEqual([...parsed.only], ['marubak2', 'walekkr'])
})

test('formatMarkdownSummary renders promotions table and summary counts', () => {
  const md = formatMarkdownSummary({
    options: { apply: true },
    standingsMeta: {
      weekStartsAt: '2026-12-06T21:00:00.000Z',
      publishedAt: '2026-12-14T08:41:38.000Z',
      entries: [{ handle: 'marubak2' }, { handle: 'ghost' }],
    },
    fetchMode: 'search_fallback',
    results: [
      {
        handle: 'marubak2',
        targetTier: 'Platinum',
        currentTiers: ['Gold'],
        action: 'promote',
        applied: true,
        error: null,
      },
      {
        handle: 'ghost',
        targetTier: 'Iron',
        currentTiers: [],
        action: 'not_in_server',
        applied: false,
        error: null,
      },
    ],
  })

  assert.match(md, /Plether Divisions Discord Role Sync \(`APPLY`\)/)
  assert.match(md, /`PROMOTE` \| `@marubak2` \| Gold \| \*\*Platinum\*\* \| APPLIED/)
  assert.match(md, /Not in server \(1\)/)
})

test('weekly GitHub Actions workflow enforces master-only schedule and environment isolation', () => {
  const workflow = readFileSync(
    resolve(REPO_ROOT, '.github/workflows/sync-discord-division-roles.yml'),
    'utf8',
  )
  assert.match(workflow, /cron:\s*'30 0 \* \* 1'/)
  assert.match(workflow, /cron:\s*'0 3 \* \* 1'/)
  assert.match(workflow, /if:\s*github\.ref == 'refs\/heads\/master'/)
  assert.match(workflow, /environment:\s*divisions-discord-sync/)
  assert.match(workflow, /DISCORD_BOT_TOKEN:\s*\$\{\{\s*secrets\.DISCORD_BOT_TOKEN\s*\}\}/)
  assert.doesNotMatch(workflow, /uses:\s*actions\/[a-z-]+@v\d+/)
})
