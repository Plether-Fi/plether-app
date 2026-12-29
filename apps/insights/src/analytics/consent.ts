const CHOICE = 'plether.insights.analytics.v1'
const VISITOR = 'plether.insights.visitor.v1'
const SESSION = 'plether.insights.session.v1'
const DAY = 86_400_000

type Consent = 'granted' | 'denied' | 'unset'
const listeners = new Set<() => void>()
let preference: Consent | undefined

export function analyticsAvailable(): boolean {
  if (typeof window === 'undefined' || !import.meta.env.VITE_POSTHOG_KEY?.trim()) return false
  const host = window.location.hostname
  const chain: unknown = import.meta.env.VITE_DEFAULT_CHAIN_ID
  switch (import.meta.env.VITE_DEPLOYMENT_ENV) {
    case 'mainnet': return host === 'insights.plether.com' && chain === '42161'
    case 'sepolia': return host === 'insights.sepolia.plether.com' && chain === '421614'
    case 'development': return import.meta.env.DEV && ['localhost', '127.0.0.1'].includes(host)
    default: return false
  }
}

function read(key: string) {
  try { return window.localStorage.getItem(key) } catch { return null }
}

function save(key: string, value: string | null) {
  try {
    if (value === null) window.localStorage.removeItem(key)
    else window.localStorage.setItem(key, value)
  } catch { /* When storage is unavailable, the choice applies to this page only. */ }
}

export function getConsent(): Consent {
  if (!analyticsAvailable()) return 'unset'
  if (preference === undefined) {
    const stored = read(CHOICE)
    preference = stored === 'granted' || stored === 'denied' ? stored : 'unset'
  }
  return preference
}

function clearIdentity() {
  save(VISITOR, null)
  save(SESSION, null)
}

function syncConsent(event: StorageEvent | PageTransitionEvent) {
  // A page in the back-forward cache can miss a withdrawal in another tab.
  if ('persisted' in event ? !event.persisted : event.key !== CHOICE && event.key !== null) return
  preference = undefined
  listeners.forEach(listener => { listener() })
}

export function subscribeConsent(listener: () => void) {
  if (!listeners.size) {
    window.addEventListener('storage', syncConsent)
    window.addEventListener('pageshow', syncConsent)
  }
  listeners.add(listener)
  return () => {
    listeners.delete(listener)
    if (!listeners.size) {
      window.removeEventListener('storage', syncConsent)
      window.removeEventListener('pageshow', syncConsent)
    }
  }
}

export function setConsent(choice: Exclude<Consent, 'unset'>) {
  if (!analyticsAvailable()) return
  preference = choice
  if (choice === 'denied') {
    // Drop any previous grant first, even if the quota prevents a new write.
    save(CHOICE, null)
    clearIdentity()
  }
  save(CHOICE, choice)
  listeners.forEach(listener => { listener() })
}

// The SDK runs in memory. Persist only an expiring anonymous browser UUID and
// its short-lived session, never the SDK's full URL or attribution state.
export function visitorBootstrap() {
  const now = Date.now()
  const [stored, created] = (read(VISITOR) ?? '').split('|')
  let distinctID = stored
  if (!/^[\da-f]{8}-[\da-f]{4}-4[\da-f]{3}-[89ab][\da-f]{3}-[\da-f]{12}$/.test(stored)
    || !(now >= Number(created) && now - Number(created) < 90 * DAY)) {
    distinctID = crypto.randomUUID()
    save(VISITOR, `${distinctID}|${String(now)}`)
    save(SESSION, null)
  }
  const [id, last] = (read(SESSION) ?? '').split('|')
  const started = parseInt(id.replace('-', '').slice(0, 12), 16)
  const resume = isSessionId(id) && started <= Number(last) && now - started < DAY
    && Number(last) <= now && now - Number(last) < 30 * 60_000
  return { distinctID, isIdentifiedID: false, sessionID: resume ? id : undefined }
}

export function isSessionId(value: unknown): value is string {
  return typeof value === 'string' && /^[\da-f]{8}-[\da-f]{4}-7[\da-f]{3}-[89ab][\da-f]{3}-[\da-f]{12}$/.test(value)
}

export function rememberSession(id: string) {
  save(SESSION, `${id}|${String(Date.now())}`)
}
