import type { DecodedMask, LpSettlementObservation } from '../../api/liquidity'
import type { Messages } from '.'
import messages from './en.json'

type MaskKind = keyof LpSettlementObservation['masks']

// Bit positions are local to each mask. Keep unknown bits and dependency
// contract names intact, even when the API is ahead of this client.
export function maskLabels({ t, locale }: Messages, kind: MaskKind, mask: DecodedMask) {
  return mask.activeBits.map((bit, index) => {
    const id = `liquidity.mask.${kind}.${String(bit)}`
    const raw = mask.labels?.[index]
    if (locale === 'en' && raw) return raw
    return Object.hasOwn(messages, id) ? t(id as keyof typeof messages) : raw ?? '#' + String(bit)
  })
}
