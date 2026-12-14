#!/usr/bin/env node
/**
 * Sync Plether Divisions Discord tier roles (Iron -> Diamond) from the
 * authoritative published Divisions standings API.
 *
 * Dry-run by default. Pass --apply to mutate Discord roles.
 *
 * Required environment variable:
 *   DISCORD_BOT_TOKEN   Discord Bot token with "Manage Roles" on the server
 *                       (and ideally "Server Members Intent" enabled in the
 *                       Discord Developer Portal for fast bulk member fetch).
 *
 * Optional environment variables:
 *   DISCORD_GUILD_ID    Target Discord server ID (default: Plether server)
 *   DIVISIONS_API_URL   Divisions standings URL
 *                       (default: https://insights.plether.com/api/insights/v1/divisions/current)
 *
 * Examples:
 *   DISCORD_BOT_TOKEN=... node scripts/sync-discord-division-roles.mjs
 *   DISCORD_BOT_TOKEN=... node scripts/sync-discord-division-roles.mjs --only marubak2 --apply
 *   DISCORD_BOT_TOKEN=... node scripts/sync-discord-division-roles.mjs --apply
 */

import { appendFileSync, writeFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

export const DEFAULT_GUILD_ID = '1478734152026034340'
export const DEFAULT_API_URL = 'https://insights.plether.com/api/insights/v1/divisions/current'
export const DISCORD_API_BASE = 'https://discord.com/api/v10'
export const DIVISION_TIERS = ['Iron', 'Bronze', 'Silver', 'Gold', 'Platinum', 'Diamond']
export const TIER_RANK = Object.fromEntries(DIVISION_TIERS.map((tier, index) => [tier, index]))
export const DIVISIONS_PARTICIPANT_ROLE = 'Plether Divisions'

export function parseArgs(argv) {
  const options = {
    apply: false,
    guildId: process.env.DISCORD_GUILD_ID?.trim() || DEFAULT_GUILD_ID,
    apiUrl: process.env.DIVISIONS_API_URL?.trim() || DEFAULT_API_URL,
    includeDivisionsRole: false,
    only: null,
    outputJson: null,
    stepSummary: null,
    json: false,
    help: false,
  }

  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--apply') {
      options.apply = true
    } else if (arg === '--dry-run') {
      options.apply = false
    } else if (arg === '--include-divisions-role') {
      options.includeDivisionsRole = true
    } else if (arg === '--json') {
      options.json = true
    } else if (arg === '--help' || arg === '-h') {
      options.help = true
    } else if (arg === '--guild-id') {
      const value = argv[++i]
      if (!value || !/^\d{17,22}$/.test(value)) {
        throw new Error('--guild-id must be a valid Discord guild snowflake ID')
      }
      options.guildId = value
    } else if (arg === '--api-url') {
      const value = argv[++i]
      if (!value || !/^https?:\/\//.test(value)) {
        throw new Error('--api-url must be an http(s) URL')
      }
      options.apiUrl = value
    } else if (arg === '--only') {
      const value = argv[++i]
      if (!value) {
        throw new Error('--only requires a comma-separated list of Discord usernames')
      }
      const handles = value
        .split(',')
        .map((item) => item.trim().replace(/^@/, '').toLowerCase())
        .filter(Boolean)
      if (handles.length === 0) {
        throw new Error('--only must include at least one Discord username')
      }
      options.only = new Set(handles)
    } else if (arg === '--output-json') {
      const value = argv[++i]
      if (!value) {
        throw new Error('--output-json requires a file path')
      }
      options.outputJson = value
    } else if (arg === '--step-summary') {
      const value = argv[++i]
      if (!value) {
        throw new Error('--step-summary requires a file path')
      }
      options.stepSummary = value
    } else {
      throw new Error(`Unknown argument: ${arg}`)
    }
  }

  return options
}

export function usageText() {
  return [
    'Usage: DISCORD_BOT_TOKEN=<token> node scripts/sync-discord-division-roles.mjs [options]',
    '',
    'Options:',
    '  --dry-run                 Show planned changes without modifying Discord (default)',
    '  --apply                   Apply role additions and removals in Discord',
    `  --guild-id <id>           Discord server ID (default: ${DEFAULT_GUILD_ID})`,
    `  --api-url <url>           Divisions standings URL (default: ${DEFAULT_API_URL})`,
    '  --only <u1,u2,...>        Only sync the specified Discord username(s)',
    '  --include-divisions-role  Also ensure matched members have the "Plether Divisions" role',
    '  --output-json <path>      Write full JSON sync report to a file',
    '  --step-summary <path>     Write Markdown summary (e.g. $GITHUB_STEP_SUMMARY)',
    '  --json                    Print machine-readable JSON summary to stdout',
    '  -h, --help                Show this help text',
  ].join('\n')
}

export function extractLinkedStandings(payload) {
  const root = payload?.data?.publication ?? payload?.data ?? payload
  const standings = root?.standings
  if (!Array.isArray(standings)) {
    throw new Error('Standings API response did not contain a standings array')
  }

  const byHandle = new Map()
  for (const row of standings) {
    const rawHandle = row?.discordUsername ?? row?.displayName
    if (typeof rawHandle !== 'string' || rawHandle.trim() === '') continue
    const handle = rawHandle.trim()
    const key = handle.toLowerCase()
    const tier = row?.tier
    if (typeof tier !== 'string' || !(tier in TIER_RANK)) {
      throw new Error(`Unexpected tier "${String(tier)}" for handle "${handle}"`)
    }
    const existing = byHandle.get(key)
    if (existing && existing.tier !== tier) {
      throw new Error(
        `Conflicting tiers for handle "${handle}": ${existing.tier} vs ${tier}`,
      )
    }
    byHandle.set(key, {
      handle,
      key,
      tier,
      address: typeof row?.address === 'string' ? row.address : null,
    })
  }

  return {
    weekStartsAt: root?.week?.startsAt ?? null,
    publishedAt: root?.publishedAt ?? null,
    totalStandings: standings.length,
    entries: [...byHandle.values()].sort((a, b) => {
      const rankDiff = TIER_RANK[b.tier] - TIER_RANK[a.tier]
      return rankDiff !== 0 ? rankDiff : a.key.localeCompare(b.key)
    }),
  }
}

export function resolveDivisionRoles(guildRoles, { includeDivisionsRole = false } = {}) {
  const byExactName = new Map()
  for (const role of guildRoles) {
    if (typeof role?.name !== 'string' || typeof role?.id !== 'string') continue
    if (!byExactName.has(role.name)) {
      byExactName.set(role.name, role)
    }
  }

  const tierRoles = new Map()
  const missing = []
  for (const tier of DIVISION_TIERS) {
    const found = byExactName.get(tier)
    if (!found) {
      missing.push(tier)
    } else {
      tierRoles.set(tier, found)
    }
  }

  let participantRole = null
  if (includeDivisionsRole) {
    participantRole = byExactName.get(DIVISIONS_PARTICIPANT_ROLE) ?? null
    if (!participantRole) {
      missing.push(DIVISIONS_PARTICIPANT_ROLE)
    }
  }

  if (missing.length > 0) {
    throw new Error(`Missing Discord server role(s): ${missing.join(', ')}`)
  }

  const roleIdToTier = new Map()
  for (const [tier, role] of tierRoles.entries()) {
    roleIdToTier.set(role.id, tier)
  }

  return { tierRoles, roleIdToTier, participantRole }
}

export function checkBotRoleHierarchy(guildRoles, botMember, managedRoles) {
  const roleById = new Map(guildRoles.map((r) => [r.id, r]))
  const botRoleIds = Array.isArray(botMember?.roles) ? botMember.roles : []
  let botHighestPosition = -1
  for (const roleId of botRoleIds) {
    const role = roleById.get(roleId)
    if (role && typeof role.position === 'number' && role.position > botHighestPosition) {
      botHighestPosition = role.position
    }
  }

  const blocked = []
  for (const role of managedRoles) {
    if (typeof role.position === 'number' && role.position >= botHighestPosition) {
      blocked.push(`${role.name} (pos ${role.position})`)
    }
  }

  return { botHighestPosition, blocked }
}

export function planMemberRoleChanges(
  entries,
  membersByUsername,
  { tierRoles, roleIdToTier, participantRole = null },
) {
  const plan = []

  for (const entry of entries) {
    const member = membersByUsername.get(entry.key)
    if (!member) {
      plan.push({
        handle: entry.handle,
        userId: null,
        targetTier: entry.tier,
        currentTiers: [],
        action: 'not_in_server',
        rolesToAdd: [],
        rolesToRemove: [],
      })
      continue
    }

    const currentRoleSet = new Set(Array.isArray(member.roles) ? member.roles : [])
    const targetRole = tierRoles.get(entry.tier)
    const currentTiers = []
    const rolesToRemove = []

    for (const [roleId, tierName] of roleIdToTier.entries()) {
      if (currentRoleSet.has(roleId)) {
        currentTiers.push(tierName)
        if (roleId !== targetRole.id) {
          rolesToRemove.push({ id: roleId, name: tierName })
        }
      }
    }

    const rolesToAdd = []
    if (!currentRoleSet.has(targetRole.id)) {
      rolesToAdd.push({ id: targetRole.id, name: targetRole.name })
    }
    if (participantRole && !currentRoleSet.has(participantRole.id)) {
      rolesToAdd.push({ id: participantRole.id, name: participantRole.name })
    }

    let action = 'unchanged'
    if (rolesToAdd.length > 0 || rolesToRemove.length > 0) {
      if (currentTiers.length === 0) {
        action = 'assign'
      } else if (currentTiers.includes(entry.tier) && rolesToRemove.length > 0) {
        action = 'fix_duplicate'
      } else {
        const highestCurrent = Math.max(...currentTiers.map((t) => TIER_RANK[t]))
        const targetRank = TIER_RANK[entry.tier]
        if (targetRank > highestCurrent) action = 'promote'
        else if (targetRank < highestCurrent) action = 'demote'
        else action = 'update'
      }
    }

    plan.push({
      handle: entry.handle,
      userId: member.user.id,
      targetTier: entry.tier,
      currentTiers: currentTiers.sort((a, b) => TIER_RANK[b] - TIER_RANK[a]),
      action,
      rolesToAdd,
      rolesToRemove,
    })
  }

  return plan
}

function sleep(ms) {
  return new Promise((resolve) => setTimeout(resolve, ms))
}

export function createDiscordClient(token, { fetchImpl = fetch, sleepImpl = sleep } = {}) {
  const maxRetries = 6

  async function request(method, path, { auditReason } = {}) {
    const url = `${DISCORD_API_BASE}${path}`
    for (let attempt = 0; attempt <= maxRetries; attempt += 1) {
      const headers = {
        Authorization: `Bot ${token}`,
        'User-Agent': 'PletherDivisionsRoleSync/1.0',
      }
      if (auditReason) {
        headers['X-Audit-Log-Reason'] = encodeURIComponent(auditReason)
      }

      const response = await fetchImpl(url, { method, headers })

      if (response.status === 429) {
        let retryAfterSec = Number(response.headers.get('retry-after') ?? 0)
        try {
          const body = await response.json()
          if (typeof body?.retry_after === 'number' && body.retry_after > retryAfterSec) {
            retryAfterSec = body.retry_after
          }
        } catch {
          // Use header fallback
        }
        if (attempt === maxRetries) {
          throw new Error(`Discord rate limited (${method} ${path}) after ${maxRetries} retries`)
        }
        await sleepImpl(Math.ceil((retryAfterSec || 1) * 1000) + 150)
        continue
      }

      const remaining = response.headers.get('x-ratelimit-remaining')
      const resetAfter = Number(response.headers.get('x-ratelimit-reset-after') ?? 0)

      if (!response.ok) {
        let detail = ''
        let code = null
        try {
          const errBody = await response.json()
          code = errBody?.code ?? null
          detail = errBody?.message ?? JSON.stringify(errBody)
        } catch {
          detail = await response.text().catch(() => '')
        }
        const error = new Error(
          `Discord API ${method} ${path} failed (${response.status}${code ? ` code=${code}` : ''}): ${detail}`,
        )
        error.status = response.status
        error.discordCode = code
        throw error
      }

      const data = response.status === 204 ? null : await response.json()

      if (remaining === '0' && resetAfter > 0) {
        await sleepImpl(Math.ceil(resetAfter * 1000) + 100)
      }

      return data
    }
    throw new Error(`Discord API ${method} ${path} exhausted retries`)
  }

  return { request }
}

async function fetchGuildMembersIndex(discord, guildId, targetHandles) {
  const membersByUsername = new Map()

  const indexMember = (member) => {
    const username = member?.user?.username
    if (typeof username === 'string' && username.trim() !== '') {
      membersByUsername.set(username.toLowerCase(), member)
    }
  }

  try {
    let after = '0'
    while (true) {
      const page = await discord.request(
        'GET',
        `/guilds/${guildId}/members?limit=1000&after=${after}`,
      )
      if (!Array.isArray(page) || page.length === 0) break
      for (const member of page) indexMember(member)
      if (page.length < 1000) break
      after = page[page.length - 1].user.id
    }
    return { membersByUsername, mode: 'bulk_list' }
  } catch (err) {
    if (err?.status !== 403) throw err
    // Fallback when Server Members Intent is disabled: query per username.
    for (const handle of targetHandles) {
      const encoded = encodeURIComponent(handle)
      const results = await discord.request(
        'GET',
        `/guilds/${guildId}/members/search?query=${encoded}&limit=10`,
      )
      if (Array.isArray(results)) {
        for (const member of results) indexMember(member)
      }
    }
    return { membersByUsername, mode: 'search_fallback' }
  }
}

export async function executePlan(discord, guildId, plan, { apply = false } = {}) {
  const results = []
  for (const item of plan) {
    if (item.action === 'unchanged' || item.action === 'not_in_server') {
      results.push({ ...item, applied: false, error: null })
      continue
    }
    if (!apply) {
      results.push({ ...item, applied: false, error: null })
      continue
    }

    try {
      const reason = `Plether Divisions sync: ${item.currentTiers.join(',') || 'None'} -> ${item.targetTier}`
      // Add target role(s) first so the member never briefly loses all badges.
      for (const role of item.rolesToAdd) {
        await discord.request(
          'PUT',
          `/guilds/${guildId}/members/${item.userId}/roles/${role.id}`,
          { auditReason: reason },
        )
      }
      for (const role of item.rolesToRemove) {
        await discord.request(
          'DELETE',
          `/guilds/${guildId}/members/${item.userId}/roles/${role.id}`,
          { auditReason: reason },
        )
      }
      results.push({ ...item, applied: true, error: null })
    } catch (err) {
      results.push({ ...item, applied: false, error: err?.message ?? String(err) })
    }
  }
  return results
}

function formatHumanReport({ options, standingsMeta, fetchMode, results }) {
  const lines = []
  const modeLabel = options.apply ? 'APPLY' : 'DRY-RUN (no Discord changes made; pass --apply to execute)'
  lines.push(`Plether Divisions Discord Role Sync [${modeLabel}]`)
  lines.push(`Guild: ${options.guildId} | Source: ${options.apiUrl}`)
  if (standingsMeta.weekStartsAt || standingsMeta.publishedAt) {
    lines.push(
      `Snapshot: week=${standingsMeta.weekStartsAt ?? 'n/a'} published=${standingsMeta.publishedAt ?? 'n/a'} | Linked badged=${standingsMeta.entries.length} | Member lookup=${fetchMode}`,
    )
  }
  lines.push('')

  const changes = results.filter(
    (r) => r.action !== 'unchanged' && r.action !== 'not_in_server',
  )
  const unchanged = results.filter((r) => r.action === 'unchanged')
  const notInServer = results.filter((r) => r.action === 'not_in_server')
  const failed = results.filter((r) => r.error)

  if (changes.length === 0) {
    lines.push('All matched server members already have the exact target Division roles.')
  } else {
    lines.push(`${options.apply ? 'Updated' : 'Planned changes'} (${changes.length}):`)
    for (const item of changes) {
      const from = item.currentTiers.length > 0 ? item.currentTiers.join('+') : 'None'
      const adds = item.rolesToAdd.map((r) => `+${r.name}`).join(' ')
      const removes = item.rolesToRemove.map((r) => `-${r.name}`).join(' ')
      const ops = [adds, removes].filter(Boolean).join(' ')
      const status = item.error ? `FAILED: ${item.error}` : item.applied ? 'APPLIED' : 'PLANNED'
      lines.push(
        `  [${item.action.toUpperCase()}] @${item.handle}: ${from} -> ${item.targetTier} (${ops}) [${status}]`,
      )
    }
  }

  lines.push('')
  lines.push(
    `Summary: changes=${changes.length} (applied=${results.filter((r) => r.applied).length}, failed=${failed.length}), unchanged=${unchanged.length}, not_in_server=${notInServer.length}`,
  )
  if (notInServer.length > 0) {
    lines.push(`Not in server (${notInServer.length}): ${notInServer.map((r) => `@${r.handle}`).join(', ')}`)
  }
  return lines.join('\n')
}

export function formatMarkdownSummary({ options, standingsMeta, fetchMode, results }) {
  const modeLabel = options.apply ? 'APPLY' : 'DRY-RUN'
  const changes = results.filter(
    (r) => r.action !== 'unchanged' && r.action !== 'not_in_server',
  )
  const applied = results.filter((r) => r.applied)
  const failed = results.filter((r) => r.error)
  const unchanged = results.filter((r) => r.action === 'unchanged')
  const notInServer = results.filter((r) => r.action === 'not_in_server')

  const lines = [
    `## Plether Divisions Discord Role Sync (\`${modeLabel}\`)`,
    '',
    `- **Published week:** \`${standingsMeta.weekStartsAt ?? 'n/a'}\` (published \`${standingsMeta.publishedAt ?? 'n/a'}\`)`,
    `- **Linked badged accounts:** ${standingsMeta.entries.length} (lookup mode: \`${fetchMode}\`)`,
    `- **Changes:** ${changes.length} (applied: ${applied.length}, failed: ${failed.length}) | **Unchanged:** ${unchanged.length} | **Not in server:** ${notInServer.length}`,
    '',
  ]

  if (changes.length === 0) {
    lines.push('All matched server members already have the exact target Division roles.')
  } else {
    lines.push('| Action | Discord Handle | Previous | Target | Status |')
    lines.push('|---|---|---|---|---|')
    for (const item of changes) {
      const from = item.currentTiers.length > 0 ? item.currentTiers.join('+') : 'None'
      const status = item.error ? `FAILED: ${item.error}` : item.applied ? 'APPLIED' : 'PLANNED'
      lines.push(
        `| \`${item.action.toUpperCase()}\` | \`@${item.handle}\` | ${from} | **${item.targetTier}** | ${status} |`,
      )
    }
  }

  if (notInServer.length > 0) {
    lines.push('')
    lines.push(
      `<details><summary>Not in server (${notInServer.length})</summary>\n\n${notInServer.map((r) => `\`@${r.handle}\``).join(', ')}\n\n</details>`,
    )
  }

  return `${lines.join('\n')}\n`
}

async function main() {
  const options = parseArgs(process.argv.slice(2))
  if (options.help) {
    console.log(usageText())
    return
  }

  const token = process.env.DISCORD_BOT_TOKEN?.trim().replace(/^Bot\s+/i, '')
  if (!token) {
    throw new Error(
      'DISCORD_BOT_TOKEN is required. Create or copy your Plether Discord bot token and run:\n'
        + '  DISCORD_BOT_TOKEN=... node scripts/sync-discord-division-roles.mjs',
    )
  }

  const standingsResponse = await fetch(options.apiUrl, {
    headers: { Accept: 'application/json', 'User-Agent': 'PletherDivisionsRoleSync/1.0' },
  })
  if (!standingsResponse.ok) {
    throw new Error(`Failed to fetch standings (${standingsResponse.status}) from ${options.apiUrl}`)
  }
  const standingsMeta = extractLinkedStandings(await standingsResponse.json())

  let entries = standingsMeta.entries
  if (options.only) {
    entries = entries.filter((entry) => options.only.has(entry.key))
    const foundKeys = new Set(entries.map((entry) => entry.key))
    const unknown = [...options.only].filter((key) => !foundKeys.has(key))
    if (unknown.length > 0) {
      throw new Error(`--only handle(s) not found in linked standings: ${unknown.join(', ')}`)
    }
  }

  const discord = createDiscordClient(token)
  const [botUser, guildRoles] = await Promise.all([
    discord.request('GET', '/users/@me'),
    discord.request('GET', `/guilds/${options.guildId}/roles`),
  ])

  const resolvedRoles = resolveDivisionRoles(guildRoles, {
    includeDivisionsRole: options.includeDivisionsRole,
  })

  const botMember = await discord.request(
    'GET',
    `/guilds/${options.guildId}/members/${botUser.id}`,
  )
  const managedRoles = [
    ...resolvedRoles.tierRoles.values(),
    ...(resolvedRoles.participantRole ? [resolvedRoles.participantRole] : []),
  ]
  const hierarchy = checkBotRoleHierarchy(guildRoles, botMember, managedRoles)
  if (hierarchy.blocked.length > 0) {
    throw new Error(
      `Bot role hierarchy too low (highest bot role position=${hierarchy.botHighestPosition}). `
        + `Move the bot's role ABOVE these roles in Discord Server Settings -> Roles: ${hierarchy.blocked.join(', ')}`,
    )
  }

  const { membersByUsername, mode: fetchMode } = await fetchGuildMembersIndex(
    discord,
    options.guildId,
    entries.map((entry) => entry.handle),
  )

  const plan = planMemberRoleChanges(entries, membersByUsername, resolvedRoles)
  const results = await executePlan(discord, options.guildId, plan, { apply: options.apply })

  const jsonPayload = {
    mode: options.apply ? 'apply' : 'dry-run',
    guildId: options.guildId,
    apiUrl: options.apiUrl,
    weekStartsAt: standingsMeta.weekStartsAt,
    publishedAt: standingsMeta.publishedAt,
    fetchMode,
    results,
  }

  if (options.outputJson) {
    writeFileSync(options.outputJson, `${JSON.stringify(jsonPayload, null, 2)}\n`, 'utf8')
  }
  if (options.stepSummary) {
    appendFileSync(
      options.stepSummary,
      formatMarkdownSummary({ options, standingsMeta, fetchMode, results }),
      'utf8',
    )
  }

  if (options.json) {
    console.log(JSON.stringify(jsonPayload, null, 2))
  } else {
    console.log(formatHumanReport({ options, standingsMeta, fetchMode, results }))
  }

  if (results.some((r) => r.error)) {
    process.exitCode = 1
  }
}

const isEntrypoint =
  process.argv[1] && fileURLToPath(import.meta.url) === process.argv[1]
if (isEntrypoint) {
  main().catch((err) => {
    console.error(`Error: ${err?.message ?? String(err)}`)
    process.exit(1)
  })
}
