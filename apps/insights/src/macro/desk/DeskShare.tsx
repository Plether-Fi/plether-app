import { useQueryClient } from '@tanstack/react-query'
import { macroEventOptions, useMacroManifest } from '../../api/macro'
import { ShareCardModal } from '../../components/ShareCardModal'
import { useProtocolContext } from '../../hooks/useProtocolContext'
import { resolvePerpsChain } from '../../utils/chain'
import type { MacroManifestEventSummary } from '../types'

type Release = Pick<MacroManifestEventSummary, 'slug' | 'catalyst' | 'contentRevision' | 'activeWindowRevision'>

// Use the same immutable snapshot and query cache as the playbook. A study filter
// or a custom chart interval must never change the published event card.
export function DeskShare({ release }: { release: Release }) {
  const client = useQueryClient()
  const { chainId } = useProtocolContext()
  const { data, isStaleData } = useMacroManifest()
  const manifest = data?.manifest
  const { slug } = release
  const summary = manifest?.events.find(event => event.slug === slug)
  if (!manifest?.features.enabled || !summary) return null
  const { exportsEnabled } = manifest.features
  const origin = window.location.origin
  const disabledReason = !exportsEnabled ? 'Social card exports are temporarily disabled.'
    : isStaleData ? 'The release schedule could not be refreshed.' : null

  async function loadCards() {
    if (disabledReason) return []
    const [snapshot, { buildMacroEventViewModel }, { macroShareOptions }] = await Promise.all([
      client.query(macroEventOptions(slug, summary?.assetPath)),
      import('../viewModel'),
      import('../shareStories'),
    ])
    const { event } = snapshot
    if (event.catalyst !== release.catalyst || event.contentRevision !== release.contentRevision ||
        event.activeWindowRevision !== release.activeWindowRevision) return []
    const vm = buildMacroEventViewModel({
      snapshot, nowMs: Date.now() + (data?.serverClockOffsetMs ?? 0), exportsEnabled,
    })
    return macroShareOptions(vm, snapshot, resolvePerpsChain(chainId).name, origin)
  }

  return (
    <ShareCardModal triggerLabel="Share" triggerVariant="secondary" loadMacroCards={loadCards}
      shareUrl={origin + '/macro/' + slug} disabledReason={disabledReason} />
  )
}
