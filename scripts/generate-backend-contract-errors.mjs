#!/usr/bin/env node
/**
 * Generate apps/backend/src/Plether/AA/ContractErrorsGenerated.hs from the
 * complete protocol ABI + NatSpec bundle in
 * apps/insights/src/contracts/generated/perpsContractAbis.json.
 *
 * Usage:
 *   node scripts/generate-backend-contract-errors.mjs
 *   node scripts/generate-backend-contract-errors.mjs --check
 */

import { readFileSync, writeFileSync, existsSync } from 'node:fs'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const scriptDir = dirname(fileURLToPath(import.meta.url))
const repoRoot = resolve(scriptDir, '..')
const checkOnly = process.argv.includes('--check')

const bundlePath = resolve(repoRoot, 'apps/insights/src/contracts/generated/perpsContractAbis.json')
const outputPath = resolve(repoRoot, 'apps/backend/src/Plether/AA/ContractErrorsGenerated.hs')

function canonicalType(input) {
  if (input.type.startsWith('tuple')) {
    const inner = (input.components ?? []).map(canonicalType).join(',')
    return `(${inner})${input.type.slice('tuple'.length)}`
  }
  return input.type
}

function normalizeDoc(text) {
  if (typeof text !== 'string') return null
  const collapsed = text.replace(/\s+/g, ' ').trim()
  return collapsed.length > 0 ? collapsed : null
}

function hsString(text) {
  let out = '"'
  for (const ch of text) {
    const code = ch.codePointAt(0)
    if (ch === '\\') out += '\\\\'
    else if (ch === '"') out += '\\"'
    else if (ch === '\n') out += '\\n'
    else if (ch === '\r') out += '\\r'
    else if (ch === '\t') out += '\\t'
    else if (code >= 0x20 && code <= 0x7e) out += ch
    else out += `\\${code}\\&`
  }
  return `${out}"`
}

const bundle = JSON.parse(readFileSync(bundlePath, 'utf8'))
const artifacts = bundle.artifacts ?? {}

/** @type {Map<string, { sig: string; name: string; doc: string | null }>} */
const errorsBySig = new Map()

for (const artName of Object.keys(artifacts).sort()) {
  const art = artifacts[artName]
  const abi = Array.isArray(art?.abi) ? art.abi : []
  const errDocs = art?.docs?.errors ?? {}

  for (const item of abi) {
    if (item?.type !== 'error' || typeof item.name !== 'string') continue
    const inputs = Array.isArray(item.inputs) ? item.inputs : []
    const sig = `${item.name}(${inputs.map(canonicalType).join(',')})`
    const rawDoc = errDocs[sig] ?? errDocs[item.name]
    const doc = normalizeDoc(rawDoc?.notice) ?? normalizeDoc(rawDoc?.details)
    const existing = errorsBySig.get(sig)
    if (!existing || (!existing.doc && doc)) {
      errorsBySig.set(sig, { sig, name: item.name, doc })
    }
  }
}

const sorted = [...errorsBySig.values()].sort((a, b) =>
  a.sig < b.sig ? -1 : a.sig > b.sig ? 1 : 0,
)

const lines = [
  '{-# LANGUAGE OverloadedStrings #-}',
  '',
  '-- | Auto-generated from apps/insights/src/contracts/generated/perpsContractAbis.json',
  `-- Release: ${bundle.releaseVersion ?? 'unknown'} (${bundle.bundledContracts ?? 0} contracts, ${sorted.length} unique custom errors).`,
  '-- Regenerate with: node scripts/generate-backend-contract-errors.mjs',
  'module Plether.AA.ContractErrorsGenerated',
  '  ( generatedProtocolErrors',
  '  ) where',
  '',
  'import Data.Text (Text)',
  '',
  '-- | (canonicalSignature, errorName, maybeNatSpecDescription)',
  'generatedProtocolErrors :: [(Text, Text, Maybe Text)]',
  'generatedProtocolErrors =',
]

sorted.forEach((entry, index) => {
  const prefix = index === 0 ? '  [ ' : '  , '
  const maybeDoc = entry.doc ? `Just ${hsString(entry.doc)}` : 'Nothing'
  lines.push(`${prefix}(${hsString(entry.sig)}, ${hsString(entry.name)}, ${maybeDoc})`)
})
lines.push('  ]')
lines.push('')

const rendered = lines.join('\n')

if (checkOnly) {
  if (!existsSync(outputPath)) {
    console.error(`Missing generated Haskell module: ${outputPath}`)
    process.exit(1)
  }
  const existing = readFileSync(outputPath, 'utf8')
  if (existing !== rendered) {
    console.error(
      `Out-of-date generated Haskell module: ${outputPath}\n` +
        'Run: node scripts/generate-backend-contract-errors.mjs',
    )
    process.exit(1)
  }
  console.log(`OK: ${outputPath} matches perpsContractAbis.json (${sorted.length} errors)`)
  process.exit(0)
}

writeFileSync(outputPath, rendered)
console.log(`Wrote ${outputPath} (${sorted.length} unique custom errors from ${bundle.bundledContracts} contracts)`)
