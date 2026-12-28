# Plether Macro Phase 2 — Backfill (`P2.0`) & Sepolia Rehearsal (`P2.5`) Runbook

This runbook documents the exact operator procedures to:

1. Execute the **`P2.0`** offline 6-feed Pyth historical depth audit and backfill (`plether-macro-export`).
2. Run the **`P2.5`** Sepolia end-to-end rehearsal (local R2 CLI, `--batch`, `--rollback-id`, `--disable-live`, backup GitHub Actions workflow, and `deploy-insights.yml` / `deploy-frontend.yml`).
3. Verify the **Go/No-Go exit gate** before enabling new catalysts (`ppi`, `fomc`, `ecb`, `boj`) on mainnet.

---

## 1. `P2.0` — Live 6-Feed Pyth Historical Depth Audit & Backfill

> **Invariant:** Keep production `apps/insights/data/macro/catalysts.json` restricted to `nfp` and `cpi` until each newly added series passes the coverage gate (**≥ 6 priced releases**) with reviewed windows and provenance.

### Step 1.1 — Generate the export manifest

From `apps/insights`:

```bash
# Missing windows only (for backfill)
npm run macro:export-manifest -- --out /tmp/macro-export-missing.json

# Include existing Dec 2026 windows (for overlap parity audit against observed candles)
npm run macro:export-manifest -- --include-existing --out /tmp/macro-export-all.json
```

### Step 1.2 — Audit 6-feed Pyth depth (read-only, no files overwritten)

From `apps/backend` (requires entitled `PYTH_API_KEY` for Pyth Pro History; default endpoint `https://pyth.dourolabs.app/v1`):

```bash
export PYTH_API_KEY="<your-pyth-pro-api-key>"

cabal run plether-macro-export -- audit \
  --manifest /tmp/macro-export-all.json \
  --out /tmp/macro-pyth-audit.json \
  --delay-ms 2000
```

Inspect `/tmp/macro-pyth-audit.json` to confirm per-feed minute completeness across all 6 configured `dxy-v1` legs (`EUR/USD`, `USD/JPY`, `GBP/USD`, `USD/CAD`, `USD/SEK`, `USD/CHF`) before choosing `12m` vs `24m` vs `36m` coverage targets.

### Step 1.3 — Export candidate windows & verify December overlap parity

```bash
cabal run plether-macro-export -- export \
  --manifest /tmp/macro-export-all.json \
  --out-dir /tmp/macro-candidates \
  --report /tmp/macro-export-report.json \
  --delay-ms 2000

# Verify timestamp alignment & close parity against observed Dec 2026 fixtures
cabal run plether-macro-export -- verify-overlap \
  --reference ../insights/data/macro/windows/cpi-2026-12-10/1.json \
  --reconstructed /tmp/macro-candidates/cpi-2026-12-10/2.json

cabal run plether-macro-export -- verify-overlap \
  --reference ../insights/data/macro/windows/nfp-2026-12-04/1.json \
  --reconstructed /tmp/macro-candidates/nfp-2026-12-04/2.json
```

### Step 1.4 — Review, promote candidate windows, and verify coverage

1. Copy reviewed candidate JSON files into `apps/insights/data/macro/windows/<slug>/<rev>.json` (for BoJ press conferences, `presser-<rev>.json`).
2. Update `activeWindowRevision` (and `activePressConferenceWindowRevision` where applicable) in `apps/insights/data/macro/events.json` along with documented pre-release expectation vintages (`vintageAt < effectiveAt`) — or leave `consensus: null` on historical central-bank rows where third-party vintages are non-redistributable (official statement `Hike / Hold / Cut` + Statement-vs-Presser Reversal still populate cleanly).
3. Run offline validation and build:

```bash
cd apps/insights
npm run macro:check
npm run macro:build
npm run macro:check -- --verify-built
```

---

## 2. `P2.5` — Sepolia End-to-End Rehearsal

### Step 2.1 — Run the automated offline P2.5 rehearsal harness first

Executes all four Phase 2 drills locally (90m FOMC reversal + `2400×1260` PNG card, atomic `--batch` overlapping ECB + US PPI, BoJ dual-window separation + verified-minute promotion, and `--rollback-id` + `--disable-live` + cleanup):

```bash
cd apps/insights
npm run macro:rehearse
```

Inspect the rendered sample card at `apps/insights/dist/rehearsal/rehearsal-fomc-90m.png`.

### Step 2.2 — Pre-flight GitHub CLI verification (per `AGENTS.md`)

Always use `gh` CLI for GitHub Actions deployments and backup workflow runs:

```bash
gh auth status
gh api user --jq .login
gh api repos/Plether-Fi/plether-app/commits/master --jq .sha
gh run list --repo Plether-Fi/plether-app --limit 10
```

### Step 2.3 — Deploy Sepolia Insights & Frontend builds from `master`

```bash
gh workflow run deploy-insights.yml \
  --repo Plether-Fi/plether-app \
  --ref master \
  -f environment=sepolia

gh workflow run deploy-frontend.yml \
  --repo Plether-Fi/plether-app \
  --ref master \
  -f environment=sepolia
```

Monitor each dispatched run with `gh run view <run-id> --repo Plether-Fi/plether-app --json event,headBranch,headSha,status,conclusion,url` and `gh run watch <run-id> --repo Plether-Fi/plether-app --exit-status`.

### Step 2.4 — Live Sepolia R2 Publisher Drills (Local CLI — ~3s path)

Set Sepolia R2 environment variables (`CLOUDFLARE_ACCOUNT_ID`, `R2_ACCESS_KEY_ID`, `R2_SECRET_ACCESS_KEY`, `MACRO_MANIFEST_R2_BUCKET` for `sepolia`):

```bash
cd apps/insights

# 1. Single event hot-publish + automatic post-publish live HTTP verify
npm run macro:publish-actual -- \
  --network sepolia \
  --slug nfp-2027-01-08 \
  --actual 185 \
  --source-url "https://www.bls.gov/bls/news-release/empsit.htm" \
  --verify-origin "https://insights.sepolia.plether.com"

# 2. Render verified 2400x1260 recap PNG directly from live R2 manifest
npm run macro:card -- \
  --network sepolia \
  --slug nfp-2027-01-08 \
  --horizon 15m \
  --manifest "https://insights.sepolia.plether.com/macro/current.json"

# 3. Atomic --batch publish (merges live NFP state + promotes CPI / overlapping cluster)
cat <<'EOF' > /tmp/sepolia-batch.json
[
  {
    "slug": "cpi-2027-01-13",
    "actual": 3,
    "sourceUrl": "https://www.bls.gov/bls/news-release/cpi.htm"
  }
]
EOF

npm run macro:publish-actual -- \
  --network sepolia \
  --batch /tmp/sepolia-batch.json \
  --verify-origin "https://insights.sepolia.plether.com"

# 4. Roll back atomically using the pre-write R2 snapshot ID printed in step 3
npm run macro:publish-actual -- \
  --network sepolia \
  --rollback-id "<previousPublicationId>" \
  --verify-origin "https://insights.sepolia.plether.com"

# 5. Test emergency live kill-switch (keeps static pages & playbooks online)
npm run macro:publish-actual -- \
  --network sepolia \
  --disable-live \
  --verify-origin "https://insights.sepolia.plether.com"

# 6. Clear temporary Sepolia R2 override after verifying Git fallback
npm run macro:publish-actual -- \
  --network sepolia \
  --clear-r2
```

### Step 2.5 — Rehearse Backup GitHub Actions Workflow (`macro-publish-actual.yml`)

Test `dry_run=true` first, then a live Sepolia dispatch from `master`:

```bash
gh workflow run macro-publish-actual.yml \
  --repo Plether-Fi/plether-app \
  --ref master \
  -f environment=sepolia \
  -f mode=single \
  -f slug=nfp-2027-01-08 \
  -f actual=185 \
  -f source_url="https://www.bls.gov/bls/news-release/empsit.htm" \
  -f dry_run=true
```

### Step 2.6 — Live Endpoint Smoke Checks (Sepolia & Mainnet)

Verify after deployment:

- `GET /macro/current.json` returns `200`, `Cache-Control: no-store`, valid JSON schema, and `X-Plether-Macro-Source: r2` (when overridden) or `assets` (when static).
- `GET /macro`, `/macro/nfp`, `/macro/cpi`, `/macro/nfp-2027-01-08`, `/macro/cpi-2027-01-13`, `/macro/methodology` return `200` with canonical `<title>`, `<meta property="og:image">`, and `<link rel="canonical">` without JS.
- `GET /macro/does-not-exist` returns a real HTTP `404` (never SPA `200`).
- `GET /api/insights/v1/macro/events/<slug>/window` and `HEAD` return parity headers; invalid slugs or unknown query params (other than allowlisted `?window=decision|press_conference`) return `400` / `404`.
- Trading app CTA lands on the matching environment root (`https://app.plether.com/?src=insights&macro=<surface>` on mainnet; Sepolia root on testnet) and suppresses on network mismatch.

---

## 3. Mainnet Promotion & Go/No-Go Gate

- [ ] `cd apps/insights && npm run macro:check -- --verify-built && npm run lint && npm test && npm run build && npm run macro:rehearse` passes.
- [ ] `cd apps/frontend && npx vitest run src/analytics/attribution.test.ts src/analytics/client.test.ts src/analytics/perps.test.ts && npm run lint && npm run build` passes.
- [ ] `cd apps/backend && cabal build plether-macro-export && cabal test plether-api-test` passes.
- [ ] Every newly enabled mainnet series (`ppi`, `fomc`, `ecb`, `boj`) has **≥ 6 priced historical releases** in `macro:check`, a reviewed past replay, and an upcoming release page.
- [ ] Every enabled expectation vintage traces to a dated pre-release source (`vintageAt < effectiveAt`).
- [ ] All Sepolia rehearsal drills (single, `--batch`, `--rollback-id`, `--disable-live`, backup Actions workflow, and mobile 360 px / social unfurl checks) pass with zero errors.
