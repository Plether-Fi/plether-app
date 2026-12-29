function publicId(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
}

export const appId = publicId(import.meta.env.VITE_PRIVY_APP_ID)
export const clientId = publicId(import.meta.env.VITE_PRIVY_CLIENT_ID)
export const selectionKey = `plether.privy.${appId ?? 'unconfigured'}.owner`
