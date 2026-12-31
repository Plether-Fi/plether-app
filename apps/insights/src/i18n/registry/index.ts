import { useMemo } from 'react'
import { useCatalog } from '..'
import type { ProtocolContractRecord, ProtocolParameterRecord, ProtocolTvlBucket } from '../../api/protocol'
import messages from './en.json'

// The API supplies stable manifest keys. New contracts and parameter names
// remain discoverable immediately, even before a new catalog ships.
export function useRegistry(assetSymbol = 'USDG') {
  const { t, locale } = useCatalog(messages)
  return useMemo(() => {
    function lookup(id: string, fallback: string) {
      return (locale !== 'en' || assetSymbol !== 'USDG') && Object.hasOwn(messages, id)
        ? t(id as keyof typeof messages, { assetSymbol }) : fallback
    }
    return {
      role: (contract: ProtocolContractRecord) => lookup('registry.role.' + contract.key, contract.role),
      name: (param: Pick<ProtocolParameterRecord, 'key' | 'label'>) => lookup('registry.name.' + param.key, param.label),
      description: (param: ProtocolParameterRecord) => lookup('registry.description.' + param.key, param.description),
      bucket: (bucket: ProtocolTvlBucket) => lookup('registry.bucket.' + bucket.key, bucket.label),
      detail: (bucket: ProtocolTvlBucket) => lookup('registry.detail.' + bucket.key, bucket.detail),
    }
  }, [t, locale, assetSymbol])
}
