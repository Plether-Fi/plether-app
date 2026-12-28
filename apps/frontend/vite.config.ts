/// <reference types="vitest/config" />
import { defineConfig, loadEnv, runnerImport, type Plugin, type ProxyOptions, type ResolvedConfig } from 'vite';
import react from '@vitejs/plugin-react-swc';
import { visualizer } from 'rollup-plugin-visualizer';

import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import { pathToFileURL } from 'node:url';
import { fileURLToPath } from 'node:url';
import { storybookTest } from '@storybook/addon-vitest/vitest-plugin';
import { playwright } from '@vitest/browser-playwright';
import { parseGlobalHeaders } from './src/config/devServerHeaders';
const dirname = typeof __dirname !== 'undefined' ? __dirname : path.dirname(fileURLToPath(import.meta.url));
// The pinned SDK's version does not change when our UI adapter changes.
// Include its bytes so a restarted dev server never reuses an older adapter.
const privyUiHash = createHash('sha256')
  .update(fs.readFileSync(path.join(dirname, 'node_modules/@privy-io/react-auth/dist/esm/ui.mjs')))
  .digest('hex').slice(0, 12);
const DEFAULT_API_PROXY_TARGET = 'http://127.0.0.1:3001';
const AA_PROXY_PATHS = new Set([
  '/api/perps/v1/readiness',
  '/api/readiness',
  '/api/perps/v1/rpc',
  '/api/rpc',
  '/api/perps/v1/aa/kernel/rpc',
  '/api/aa/kernel/rpc',
]);
const AA_PROXY_AUTH_HEADER = 'X-Plether-AA-Proxy-Token';
const FAUCET_PROXY_PATH = '/api/perps/v1/testnet/faucet';
const FAUCET_BACKEND_PROXY_PATH = '/api/testnet/faucet';
const FAUCET_PROXY_AUTH_HEADER = 'X-Plether-Faucet-Proxy-Token';
function isFaucetProxyPath(pathname: string) {
  return pathname === FAUCET_PROXY_PATH || pathname === FAUCET_BACKEND_PROXY_PATH ||
    /^\/api(?:\/perps\/v1)?\/testnet\/margin-funding(?:\/[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12})?$/i.test(pathname);
}

type RuntimeEnv = Record<string, string | undefined>;

function parseHeadersFile(): Record<string, string> {
  const raw = fs.readFileSync(path.join(dirname, 'public/_headers'), 'utf-8');
  return parseGlobalHeaders(raw);
}

function apiProxyConfig(
  env: RuntimeEnv,
  authenticateProtectedRoutes = false
): ProxyOptions {
  const target = env.VITE_API_PROXY_TARGET ?? DEFAULT_API_PROXY_TARGET;
  const preserveProxyPath = env.VITE_API_PROXY_PRESERVE_PATH === '1';

  return {
    target,
    changeOrigin: true,
    rewrite: preserveProxyPath
      ? undefined
      : (proxyPath) => proxyPath.replace(/^\/api\/perps\/v1/, '/api'),
    configure: authenticateProtectedRoutes
      ? (proxy) => {
          proxy.on('proxyReq', (proxyRequest, request) => {
            proxyRequest.removeHeader(AA_PROXY_AUTH_HEADER);
            proxyRequest.removeHeader(FAUCET_PROXY_AUTH_HEADER);
            const requestPath = request.url?.split('?', 1)[0];
            if (
              requestPath &&
              AA_PROXY_PATHS.has(requestPath) &&
              env.AA_PROXY_ORIGIN_TOKEN
            ) {
              proxyRequest.removeHeader('CF-Connecting-IP');
              proxyRequest.setHeader(
                AA_PROXY_AUTH_HEADER,
                env.AA_PROXY_ORIGIN_TOKEN
              );
              proxyRequest.setHeader(
                'CF-Connecting-IP',
                request.socket.remoteAddress ?? '127.0.0.1'
              );
            }
            if (
              (
                requestPath !== undefined && isFaucetProxyPath(requestPath)
              ) &&
              env.FAUCET_PROXY_ORIGIN_TOKEN
            ) {
              proxyRequest.removeHeader('CF-Connecting-IP');
              proxyRequest.setHeader(
                FAUCET_PROXY_AUTH_HEADER,
                env.FAUCET_PROXY_ORIGIN_TOKEN
              );
              proxyRequest.setHeader(
                'CF-Connecting-IP',
                request.socket.remoteAddress ?? '127.0.0.1'
              );
            }
          });
        }
      : undefined,
  };
}

function pythHermesProxyConfig(env: RuntimeEnv): ProxyOptions {
  return {
    target: env.VITE_PYTH_HERMES_PROXY_TARGET ?? 'https://hermes.pyth.network',
    changeOrigin: true,
    rewrite: (proxyPath) => proxyPath.replace(/^\/pyth-hermes/, ''),
  };
}

function bridgeDevProxyPlugin(env: RuntimeEnv): Plugin {
  const workerModuleUrl = pathToFileURL(path.join(dirname, 'public/_worker.js')).href;
  type BridgeHandler = (request: Request, url: URL, workerEnv: RuntimeEnv) => Promise<Response>;
  let cachedHandler: Promise<BridgeHandler> | undefined;
  const loadHandler = () => {
    cachedHandler ??= (import(workerModuleUrl) as Promise<{ handleBridgeApiRequest: BridgeHandler }>)
      .then((mod) => mod.handleBridgeApiRequest);
    return cachedHandler;
  };

  return {
    name: 'plether-bridge-dev-proxy',
    configureServer(server) {
      server.middlewares.use((req, res, next) => {
        const rawUrl = req.url;
        if (!rawUrl || !(rawUrl === '/api/bridge/v1' || rawUrl.startsWith('/api/bridge/v1/'))) {
          next();
          return;
        }
        void (async () => {
          const handleBridgeApiRequest = await loadHandler();
          const requestHost = typeof req.headers.host === 'string' && req.headers.host.trim().length > 0
            ? req.headers.host.trim()
            : '127.0.0.1';
          const url = new URL(rawUrl, `http://${requestHost}`);
          const chunks: Buffer[] = [];
          if (req.method !== 'GET' && req.method !== 'HEAD') {
            for await (const chunk of req) {
              chunks.push(typeof chunk === 'string' ? Buffer.from(chunk) : (chunk as Buffer));
            }
          }
          const headers = new Headers();
          for (const [key, value] of Object.entries(req.headers)) {
            if (typeof value === 'string') headers.set(key, value);
            else if (Array.isArray(value)) headers.set(key, value.join(', '));
          }
          const webRequest = new Request(url, {
            method: req.method ?? 'GET',
            headers,
            ...(chunks.length > 0 ? { body: Buffer.concat(chunks) } : {}),
          });
          const response = await handleBridgeApiRequest(webRequest, url, {
            ...env,
            BRIDGE_DEPOSIT_ENABLED: env.BRIDGE_DEPOSIT_ENABLED ?? env.VITE_BRIDGE_DEPOSIT_ENABLED,
          });
          res.statusCode = response.status;
          response.headers.forEach((value, key) => { res.setHeader(key, value); });
          const responseBody = Buffer.from(await response.arrayBuffer());
          res.end(responseBody);
        })().catch((error: unknown) => {
          res.statusCode = 500;
          res.setHeader('Content-Type', 'application/json');
          res.end(JSON.stringify({
            error: {
              code: 'DEV_BRIDGE_PROXY_ERROR',
              message: error instanceof Error ? error.message : 'Bridge dev proxy failed.',
            },
          }));
        });
      });
    },
  };
}

function publicPages(): Plugin {
  let config: ResolvedConfig;
  return {
    name: 'plether-public-pages',
    apply: 'build',
    configResolved(resolved) { config = resolved; },
    generateBundle: {
      order: 'post',
      async handler(_, bundle) {
        if (!('index.html' in bundle)) return;
        const index = bundle['index.html'];
        if (index.type !== 'asset' || typeof index.source !== 'string') return;
        // Use the same public settings and contract manifest as the client.
        const { module } = await runnerImport<{ pages: Record<string, string> }>('./src/prerender.tsx', {
          root: config.root,
          mode: config.mode,
          resolve: { alias: config.resolve.alias },
          define: {
            ...Object.fromEntries(Object.entries(config.env).filter(([key]) => key.startsWith('VITE_'))
              .map(([key, value]) => [`import.meta.env.${key}`, JSON.stringify(value)])),
            ...config.define,
          },
        });
        for (const [route, markup] of Object.entries(module.pages)) {
          this.emitFile({
            type: 'asset',
            fileName: `${route.slice(1)}.html`,
            source: index.source.replace('<div id="root"></div>', () => `<div id="root" data-route="${route}">${markup}</div>`),
          });
        }
        // Only the trading entry needs this chunk. Discover it while parsing
        // HTML instead of waiting for the application bundle to execute.
        const perps = Object.values(bundle).find((file) =>
          file.type === 'chunk' && file.facadeModuleId?.endsWith('/src/pages/Perps.tsx'));
        if (perps) {
          index.source = index.source.replace('</head>',
            `  <link rel="modulepreload" crossorigin href="${config.base}${perps.fileName}">\n  </head>`);
        }
      },
    },
  };
}

function buildCommit(env: RuntimeEnv): string {
  const envCommit = env.VITE_BUILD_COMMIT ?? env.CF_PAGES_COMMIT_SHA;
  if (envCommit) return envCommit.slice(0, 12);

  try {
    return execFileSync('git', ['rev-parse', '--short=12', 'HEAD'], {
      cwd: dirname,
      encoding: 'utf-8',
    }).trim();
  } catch {
    return 'dev';
  }
}

// More info at: https://storybook.js.org/docs/next/writing-tests/integrations/vitest-addon
export default defineConfig(({ mode }) => {
  const env: RuntimeEnv = {
    ...loadEnv(mode, dirname, ''),
    ...process.env,
  };

  const repoRoot = path.resolve(dirname, '../..');
  const configuredManifest = env.PERPS_CORE_MANIFEST?.trim();
  const perpsManifestPath = configuredManifest
    ? (path.isAbsolute(configuredManifest)
        ? configuredManifest
        : path.resolve(repoRoot, configuredManifest))
    : null;

  return {
  ...(perpsManifestPath
    ? {
        resolve: {
          alias: [
            {
              find: /.*config\/perps\/arbitrum-sepolia-v2\.2\.0\.json$/,
              replacement: perpsManifestPath,
            },
          ],
        },
      }
    : {}),
  // Parallel Playwright servers must not replace a developer's optimized
  // dependencies while an open login flow still references those chunks.
  cacheDir: `${env.PLETHER_VITE_CACHE_DIR ?? 'node_modules/.vite'}-privy-${privyUiHash}`,
  define: {
    'import.meta.env.VITE_BUILD_COMMIT': JSON.stringify(buildCommit(env)),
    'import.meta.env.VITE_DEV_API_PROXY_TARGET': JSON.stringify(env.VITE_API_PROXY_TARGET ?? DEFAULT_API_PROXY_TARGET),
  },
  plugins: [
    react(),
    bridgeDevProxyPlugin(env),
    env.VITE_DEPLOYMENT_ENV === 'mainnet' && publicPages(),
    env.ANALYZE === '1' && visualizer({
      filename: 'bundle-stats.html',
      gzipSize: true,
      brotliSize: true,
    }),
  ],
  server: {
    // Playwright traces contain HTML snapshots. Treating those generated files
    // as app pages reloads other open tabs in the middle of authentication.
    watch: { ignored: ['**/.test-results/**', '**/test-results/**', '**/playwright-report/**'] },
    headers: parseHeadersFile(),
    proxy: {
      '/api/perps/v1': apiProxyConfig(env, true),
      '/pyth-hermes': pythHermesProxyConfig(env),
    },
  },
  preview: { headers: parseHeadersFile() },
  build: {
    // CI uploads maps privately and removes them before publishing. Normal
    // local/public builds do not emit source maps.
    sourcemap: env.POSTHOG_SOURCEMAPS === '1' ? 'hidden' : false,
    modulePreload: { polyfill: false },
    rollupOptions: {
      output: {
        manualChunks(id) {
          if (
            id.includes('/node_modules/react/') ||
            id.includes('/node_modules/react-dom/') ||
            id.includes('/node_modules/react-router') ||
            id.includes('/node_modules/scheduler/')
          ) {
            return 'react-vendor';
          }
        },
      },
    },
  },
  test: {
    projects: [
      {
        extends: true,
        plugins: [
          storybookTest({
            configDir: path.join(dirname, '.storybook')
          })
        ],
        test: {
          name: 'storybook',
          browser: {
            enabled: true,
            headless: true,
            provider: playwright({}),
            instances: [{
              browser: 'chromium'
            }]
          },
          setupFiles: ['.storybook/vitest.setup.ts']
        }
      },
      {
        extends: true,
        test: {
          name: 'unit',
          environment: 'happy-dom',
          include: ['src/**/*.test.{ts,tsx}'],
          exclude: [
            'src/**/*.stories.tsx',
            'src/**/*.wallet-integration.test.{ts,tsx}',
            'src/**/*.perps-integration.test.{ts,tsx}',
            'src/**/*.perps-fork.test.{ts,tsx}',
          ],
          setupFiles: ['./src/test/setup.ts'],
          globals: true,
        }
      },
      {
        extends: true,
        test: {
          name: 'wallet-integration',
          environment: 'happy-dom',
          include: ['src/**/*.wallet-integration.test.{ts,tsx}'],
          setupFiles: ['./src/test/setup.ts'],
          server: { deps: { inline: ['@privy-io/wagmi'] } },
          globals: true,
          testTimeout: 10000,
        }
      },
      {
        extends: true,
        test: {
          name: 'perps-integration',
          environment: 'happy-dom',
          include: ['src/**/*.perps-integration.test.{ts,tsx}'],
          setupFiles: ['./src/test/setup.ts'],
          globals: true,
          testTimeout: 30000,
          hookTimeout: 30000,
        }
      },
      {
        extends: true,
        test: {
          name: 'perps-fork',
          environment: 'node',
          include: ['src/**/*.perps-fork.test.{ts,tsx}'],
          globals: true,
          testTimeout: 120000,
          hookTimeout: 60000,
        }
      }
    ]
  },
  };
});
