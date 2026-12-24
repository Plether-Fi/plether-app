/// <reference types="vitest/config" />
import { defineConfig, type Plugin } from 'vite'
import react from '@vitejs/plugin-react-swc'
import { createHash } from 'node:crypto'
import { existsSync, readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import {
  archivedSnapshotToLiveWindow,
  fetchLiveMacroWindow,
  isValidMacroManifest,
  isValidMacroSlug,
  parseMacroWindowPartParam,
} from './src/macro/windowAdapter.js'
import type { MacroEventSnapshot } from './src/macro/types.ts'

const privyUiHash = createHash('sha256')
  .update(readFileSync(new URL('./node_modules/@privy-io/react-auth/dist/esm/ui.mjs', import.meta.url)))
  .digest('hex').slice(0, 12)

const apiTarget = process.env.VITE_API_PROXY_TARGET ?? 'http://127.0.0.1:3001'
const registrationApiTarget = process.env.VITE_REGISTRATION_API_PROXY_TARGET ?? 'http://127.0.0.1:3003'
const publicDir = resolve(import.meta.dirname, 'public')

function macroDevAdapterPlugin(): Plugin {
  return {
    name: 'plether-macro-dev-adapter',
    configureServer(server) {
      server.middlewares.use((req, res, next) => {
        const rawUrl = req.url ?? '/'
        const parsed = new URL(rawUrl, 'http://localhost')

        if (parsed.pathname === '/macro/current.json') {
          const manifestPath = resolve(publicDir, 'macro/current.json')
          if (!existsSync(manifestPath)) {
            res.statusCode = 404
            res.setHeader('Content-Type', 'application/json; charset=utf-8')
            res.setHeader('Cache-Control', 'no-store')
            res.end(JSON.stringify({ error: { code: 'macro_manifest_missing', message: 'Macro manifest not built.' } }))
            return
          }
          res.statusCode = 200
          res.setHeader('Content-Type', 'application/json; charset=utf-8')
          res.setHeader('Cache-Control', 'no-store')
          res.end(req.method === 'HEAD' ? undefined : readFileSync(manifestPath, 'utf8'))
          return
        }

        if (!parsed.pathname.startsWith('/api/insights/v1/macro/')) {
          next()
          return
        }

        const sendJson = (status: number, body: unknown, cacheControl = 'no-store') => {
          res.statusCode = status
          res.setHeader('Content-Type', 'application/json; charset=utf-8')
          res.setHeader('Cache-Control', cacheControl)
          res.end(req.method === 'HEAD' ? undefined : JSON.stringify(body))
        }

        if (req.method !== 'GET' && req.method !== 'HEAD') {
          res.setHeader('Allow', 'GET, HEAD')
          sendJson(405, { error: { code: 'method_not_allowed', message: 'Only GET and HEAD are supported.' } })
          return
        }

        const match = /^\/api\/insights\/v1\/macro\/events\/([^/]+)\/window$/.exec(parsed.pathname)
        if (!match || !isValidMacroSlug(match[1])) {
          sendJson(404, { error: { code: 'macro_event_not_found', message: 'Unknown Macro event.' } })
          return
        }
        const partParsed = parseMacroWindowPartParam(parsed.searchParams)
        if (!partParsed.ok) {
          sendJson(400, { error: { code: partParsed.code, message: partParsed.message } })
          return
        }
        const windowPart = partParsed.windowPart

        const manifestPath = resolve(publicDir, 'macro/current.json')
        if (!existsSync(manifestPath)) {
          sendJson(503, { error: { code: 'macro_manifest_missing', message: 'Macro manifest not built.' } })
          return
        }
        const manifestRaw: unknown = JSON.parse(readFileSync(manifestPath, 'utf8'))
        if (!isValidMacroManifest(manifestRaw) || !manifestRaw.features.enabled) {
          sendJson(404, { error: { code: 'macro_disabled', message: 'Macro is unavailable.' } })
          return
        }

        const slug = match[1]
        const event = manifestRaw.events.find((item) => item.slug === slug)
        if (!event) {
          sendJson(404, { error: { code: 'macro_event_not_found', message: 'Unknown Macro event.' } })
          return
        }
        if (windowPart === 'press_conference' && !event.pressConferenceWindow) {
          sendJson(404, { error: { code: 'macro_window_part_unavailable', message: 'No press conference window.' } })
          return
        }

        const nowSec = Math.floor(Date.now() / 1000)
        const hasArchived =
          windowPart === 'press_conference'
            ? event.activePressConferenceWindowRevision != null
            : event.activeWindowRevision !== null
        if (hasArchived) {
          const assetPath = resolve(publicDir, event.assetPath.replace(/^\/+/, ''))
          if (existsSync(assetPath)) {
            const snapshot = JSON.parse(readFileSync(assetPath, 'utf8')) as MacroEventSnapshot
            const archived = archivedSnapshotToLiveWindow(snapshot, nowSec, windowPart)
            if (archived) {
              sendJson(200, archived, 'public, max-age=5')
              return
            }
          }
        }

        if (!manifestRaw.features.liveEnabled || !event.liveEnabled) {
          sendJson(503, { error: { code: 'macro_live_disabled', message: 'Live price tracking is disabled.' } })
          return
        }

        const catMeta = manifestRaw.catalysts.find((c) => c.key === event.catalyst)
        const windowPostMinutes: 60 | 90 =
          event.windowPostMinutes === 90 || catMeta?.windowPostMinutes === 90 ? 90 : 60

        let liveEffectiveAt: string | null = event.effectiveAt
        let windowBoundsOverride: { windowStart: number; windowEnd: number; effectiveAt: string | null } | null = null
        let windowStartSec = Number.NaN
        let windowEndSec = Number.NaN

        if (windowPart === 'press_conference' && event.pressConferenceWindow) {
          windowStartSec = Math.floor(Date.parse(event.pressConferenceWindow.startAt) / 1000)
          windowEndSec = Math.floor(Date.parse(event.pressConferenceWindow.endAt) / 1000)
          liveEffectiveAt = event.pressConferenceWindow.scheduledAt
          windowBoundsOverride = {
            windowStart: windowStartSec,
            windowEnd: windowEndSec,
            effectiveAt: event.pressConferenceWindow.scheduledAt,
          }
        } else if (event.effectiveAt) {
          const effSec = Math.floor(Date.parse(event.effectiveAt) / 1000)
          windowStartSec = effSec - 960
          windowEndSec = effSec + windowPostMinutes * 60
        } else if (event.timingPrecision === 'day_only' && event.sessionWindow) {
          windowStartSec = Math.floor(Date.parse(event.sessionWindow.startAt) / 1000)
          windowEndSec = Math.floor(Date.parse(event.sessionWindow.endAt) / 1000)
          liveEffectiveAt = null
          windowBoundsOverride = {
            windowStart: windowStartSec,
            windowEnd: windowEndSec,
            effectiveAt: null,
          }
        } else {
          sendJson(409, { error: { code: 'macro_schedule_suspended', message: 'Release time is suspended.' } })
          return
        }

        const includeCurrent =
          Number.isFinite(windowStartSec) &&
          Number.isFinite(windowEndSec) &&
          nowSec >= windowStartSec &&
          nowSec < windowEndSec + 1800

        void fetchLiveMacroWindow({
          slug,
          effectiveAt: liveEffectiveAt,
          publicationId: manifestRaw.publicationId,
          nowSec,
          includeCurrent,
          expectedBasket: manifestRaw.expectedBasket,
          windowPostMinutes,
          windowPart,
          windowBoundsOverride,
          fetchJson: async (apiPath) => {
            try {
              const target = new URL(apiPath, apiTarget)
              const upstream = await fetch(target, { headers: { Accept: 'application/json' } })
              if (!upstream.ok) {
                return {
                  ok: false,
                  status: upstream.status,
                  code: 'upstream_error',
                  message: `Upstream returned ${String(upstream.status)}`,
                  retryAfter: upstream.headers.get('Retry-After'),
                }
              }
              return { ok: true, status: 200, body: await upstream.json() }
            } catch (err) {
              return {
                ok: false,
                status: 503,
                code: 'upstream_unavailable',
                message: err instanceof Error ? err.message : 'Upstream fetch failed',
              }
            }
          },
        }).then((result) => {
          if (result.ok) {
            sendJson(200, result.body, 'public, max-age=5')
          } else {
            if (result.retryAfter) res.setHeader('Retry-After', result.retryAfter)
            sendJson(result.status, { error: { code: result.code, message: result.message } })
          }
        })
      })
    },
  }
}

export default defineConfig({
  cacheDir: `node_modules/.vite-privy-${privyUiHash}`,
  plugins: [react(), macroDevAdapterPlugin()],
  server: {
    proxy: {
      '^/api/insights/v1/divisions/registrations(?:/|$)': {
        target: registrationApiTarget,
        changeOrigin: true,
      },
      '^/api/insights/v1/competitions/[^/]+/registrations(?:/|$)': {
        target: registrationApiTarget,
        changeOrigin: true,
      },
      '/api/insights/v1': {
        target: apiTarget,
        changeOrigin: true,
      },
    },
  },
  preview: {
    port: 4174,
  },
  test: {
    // Transform the real bridge so integration tests can replace only Privy's
    // authentication boundary while exercising its Wagmi synchronization.
    server: { deps: { inline: ['@privy-io/wagmi'] } },
    environment: 'happy-dom',
    include: ['src/**/*.test.{ts,tsx}'],
    setupFiles: ['./src/test/setup.ts'],
    globals: true,
  },
})
