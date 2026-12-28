# Plether Macro Phase 2 — Broader Coverage & Stronger Historical Comparisons

**Status:** Agreed implementation plan (updated after code & methodology review) · 23 December 2026  
**Product:** Plether Insights · `insights.plether.com/macro`  
**Prerequisite:** Reconciliation of Phase 1 January replays (`nfp-2027-01-08` and `cpi-2027-01-13`) and Phase 1 regression fixes below

Phase 2 expands Plether Macro from the two-series January launch (US NFP and US CPI) into a six-series USD catalyst lab covering **US PPI**, **FOMC**, **ECB**, and **BoJ**, deepens historical comparison cohorts to **24–36 months**, introduces **Statement vs. Press Conference Reversal** analytics for FOMC and ECB, adds quarter-ahead calendar discovery and overlap controls directly on `/macro`, and hardens the Cloudflare R2 hot-publish pipeline for clustered multi-series release days.

All Phase 1 invariants remain strictly enforced: public read-only access (no wallet or sign-in), network isolation, lossless integer normalization, no blending of observed OHLC and sampled/reconstructed closes in a cohort, no automatic hawkish/dovish labeling, Plether raw-notional gross sensitivity (`|R| × L × D₀ / (2 − D₀)`) with no theoretical 100%-loss threshold on cards, and Git as the permanent system of record.

---

## Locked Design Decisions

| Decision Area | Agreed Design |
| --- | --- |
| **Rollout Sequence** | **P2.0 (immediate, parallel with schema):** Historical 24–36m backfill & consensus/expectation sourcing. **Phase 2a:** Bundle **US PPI + FOMC**. **Phase 2b:** **ECB + BoJ**. |
| **Central Bank Replay Window** | Extend **FOMC** and **ECB** windows to **`[T−16m, T+90m)`** (106 minute buckets, `−15m`..`+90m`) with a vertical **`+30m` press-conference marker** and independent **`+15m`** (statement) and **`+90m`** (post-presser) checkpoints. Data prints (NFP, CPI, PPI) remain `[T−16m, T+60m)` with `+15m` / `+60m`. |
| **Statement vs. Presser Reversal** | For FOMC and ECB, explicitly compute **`+15m` statement reaction**, **`+30m → +90m` press-conference move**, deterministic reversal classification (`full_reversal`, `fade`, `continuation`, `pre_presser_reversal`, `flat_statement`, `flat_presser`) with a **`0.05%` (5 bps) noise dead-zone** and strict presser-direction attribution (`sign(R_presser) = −sign(R_stmt)`), plus **historical reversal frequency** across eligible prior meetings — surfaced on Series pages, Event recaps, and `+90m` Recap social cards. |
| **Central Bank Expectations** | Distinguish **`cme_fedwatch`** (derived from **30-Day Fed Funds futures** for FOMC) from **`ois_modal`** (OIS-implied rate for ECB/BoJ) and **`economist_survey`** (data prints). Fixed rows: **Higher than expected / As expected / Lower than expected**, plus an optional **Hike / Hold / Cut** action filter and sourced dot-plot/vote context. Because `Hike / Hold / Cut` and Statement-vs-Presser Reversal require zero licensed survey data, FOMC/ECB can ship full 24m price + action + reversal stats even where redistributable historical FedWatch/OIS vintages are sparse. Never infer hawkish/dovish tone from rate alone or assume uniform USD polarity across Fed, ECB, and BoJ. |
| **BoJ Separate Windows** | Keep one permanent URL (`/macro/boj-YYYY-MM-DD`) with two explicit windows: (1) unscheduled Tokyo **Decision Window** (`02:30–04:30 UTC`, `day_only` absolute PLXY chart, no fake countdown; promotes to minute-relative `[T−16m, T+90m)` **only** when an official verified timestamp exists) archived in `windows/<slug>/<rev>.json`; and (2) fixed-minute **Press Conference Window** (`06:15–07:30 UTC`, anchored to `06:30 UTC`) archived in `windows/<slug>/presser-<rev>.json` and queried via allowlisted `?window=decision\|press_conference`. |
| **Historical Horizon Defaults** | Explicit **`12m` / `24m` / `36m`** cohort tabs on Series pages. Monthly data prints (`nfp`, `cpi`, `ppi`) default to **`12m`**; central banks (`fomc`, `ecb`, `boj`, ~8 meetings/year) default to **`24m`**. Uncovered horizons display exact coverage counts and remain disabled/labeled rather than silently falling back. Past event recaps keep their immutable `frozenComparisonSet` resolved at each peer's exact pinned `windowRevision`. |
| **Overlaps & Quarter Calendar** | Intra-catalog `[windowStart, windowEnd)` overlaps (e.g., ECB `12:15 UTC` + US PPI/CPI `12:30 UTC`) are **auto-detected in `builder.ts`** and merged with manual external `overlappingReleases` (e.g., US Jobless Claims). Overlaps are **included by default** with explicit co-event badges and an **"Exclude overlaps"** client-side toggle inside `ScenarioMatrix`. **Currency** (`All / USD / EUR / JPY`), **Importance**, and the **Upcoming Quarter Schedule** live directly on `/macro` (no separate `/macro/calendar` route). |
| **Hardened R2 Publisher** | Fast local CLI (~3s) with **live R2 state merge & stale-catalog rejection**, **R2-native pre-write rollback snapshots**, **immutable per-publish audit records**, **`--batch` atomic multi-event promotion**, and an automatic **post-publish live HTTP verification hook** — plus an optional manual **`gh workflow run` Actions wrapper** for backup editors without local R2 credentials. |
| **Frontend Attribution** | Expand the strict in-memory allowlist in `apps/frontend/src/analytics/attribution.ts` from `hub \| nfp \| cpi` to **`hub \| nfp \| cpi \| ppi \| fomc \| ecb \| boj`** (coarse catalyst tags only; no slugs, UTMs, or wallet IDs). |

---

## Pre-Implementation Foundations & Current Coverage Baseline

### 1. Mandatory Phase 1 Regression Fixes (Resolved & Locked as Permanent Gates)
Two correctness gaps reproduced against Phase 1 have been fixed in the codebase and are permanent regression tests required in `P2.1`:
1. **Sequential R2 hot-publish data loss (`publish-macro-actual.mjs`):** Previously, publishing NFP to R2 and then publishing CPI from an unchanged local `events.json` dropped NFP's live actual. Fixed via `loadExistingR2State` (hydrating ahead-of-Git event snapshots from R2 into the working catalog before building) plus dual fail-closed `StaleLocalCatalogError` guards in both `preparePublishedActualManifest` and `promoteManifestToR2` so a stale local catalog can never erase a confirmed actual or regress any event's `contentRevision` (unless explicit rollback mode is set).
2. **Frozen comparison pinned revision loss (`builder.ts` & `validation.ts`):** Previously, `buildMacroArtifacts` resolved `frozenComparisonSet.peers` through each peer's mutable `activeWindowRevision` instead of `peerRef.windowRevision`. Fixed by resolving each frozen peer at its exact pinned `(slug, windowRevision)` in `builder.ts` and failing validation with `missing_frozen_peer_window` if any pinned archive file is deleted.

### 2. Current Historical Data Baseline & Coverage Gate
Running `npm run macro:check -- --verify-built` on December 23, 2026 reports:

| Series | Inventoried | Priced | Classified Surprises |
| --- | --- | --- | --- |
| **NFP** | 12 | 1 | 0 |
| **CPI** | 12 | 1 | 0 |

Historical data is the critical-path bottleneck — shipping six largely empty series would weaken the product. **Historical backfill and expectation sourcing (`P2.0`) therefore starts immediately in parallel with schema work (`P2.1`)**, with an explicit publication gate: **do not publicly enable any new Phase 2 series until it reaches at least 6 priced historical releases and documented pre-release expectation vintages (or an explicitly reviewed waiver for initial launch tracking).**

### 3. January Reconciliation Gate
Before merging Phase 2a to `master`, review the two January replays (`nfp-2027-01-08`, `cpi-2027-01-13`) and record:
- Eligible sample counts per Scenario Matrix bucket (`price`, `surprise`, `excursion`).
- Observed release-day latency for `macro:publish-actual` (target ≤ 30s to live tabs via R2) and `macro:card` at T+15m.
- Missing minute offsets, generation rollovers, or stale-price warnings during live windows.
- Consented landing-session conversion across `macro=hub`, `macro=nfp`, and `macro=cpi`.

---

## 1. Series Specifications & Rollout Order

### Phase 2a — US PPI + FOMC

| Field | US PPI (`ppi`) | FOMC Rate Decision (`fomc`) |
| --- | --- | --- |
| **Title / Short** | US Producer Price Index (PPI) / `US PPI` | Federal Reserve Rate Decision (FOMC) / `FOMC` |
| **Currency / Importance** | `USD` / `tier2` | `USD` / `tier1` |
| **Reporter** | U.S. Bureau of Labor Statistics (BLS) | Board of Governors of the Federal Reserve System |
| **Primary Instrument / Unit** | First-reported SA monthly % change in Final Demand PPI (`decimalScale: 1`, `%`) | Federal Funds Target Range **upper bound**, in basis points (`decimalScale: 0`, e.g., `425` rendered as `4.25%`, deltas in `bps`) |
| **Timing Precision** | `confirmed_minute` (`13:30 UTC` EST / `12:30 UTC` EDT) | `confirmed_minute` (`19:00 UTC` EST / `18:00 UTC` EDT) |
| **Window & Checkpoints** | `[T−16m, T+60m)` · `+15m` / `+60m` | `[T−16m, T+90m)` · `+15m` (statement) / `+90m` (post-presser) |
| **Secondary Markers** | None | `press_conference` at `T+30m` (`19:30 UTC` / `18:30 UTC`) |
| **Reversal Analytics** | N/A | **Enabled:** `+15m` statement vs. `+30m → +90m` presser reversal & historical frequency |
| **Expectation Method** | `economist_survey` (dated pre-release survey locked at `T`) | `cme_fedwatch` (derived from **30-Day Fed Funds futures** modal upper bound, locked at `T−2h`; distinct from OIS) |
| **Surprise Labels** | `Hotter` / `In line` / `Cooler` | `Higher than expected` / `As expected` / `Lower than expected` |
| **Default Series Horizon** | `12m` | `24m` |
| **Companion Context** | Core PPI (ex-food & energy, m/m), Final Demand PPI (y/y) | Policy action (`Hike / Hold / Cut`, bps delta), SEP dot-plot median (quarter-end meetings), dissenting votes |
| **USD / PLXY Context** | Upstream inflation pipeline into CPI/PCE; hotter prints typically lift US yield expectations | Direct driver of US front-end rates; even `As expected` holds move PLXY sharply on SEP dots or Chair Q&A at `T+30m` |
| **Official URLs** | `https://www.bls.gov/bls/news-release/ppi.htm` · BLS monthly schedule | `https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm` · [CME FedWatch guide](https://www.cmegroup.com/tools-information/quikstrike/cme-fedwatch-tool-user-guide.html) |

### Phase 2b — ECB + BoJ

| Field | ECB Rate Decision (`ecb`) | Bank of Japan Policy Decision (`boj`) |
| --- | --- | --- |
| **Title / Short** | ECB Monetary Policy Decision / `ECB` | Bank of Japan Policy Decision / `BoJ` |
| **Currency / Importance** | `EUR` / `tier1` | `JPY` / `tier1` |
| **Reporter** | European Central Bank (ECB) | Bank of Japan (BoJ) |
| **Primary Instrument / Unit** | **Deposit Facility Rate** in basis points (`decimalScale: 0`, `%` / `bps` delta) | **Uncollateralized Overnight Call Rate target** in basis points (`decimalScale: 0`, `%` / `bps` delta) |
| **Timing Precision** | `confirmed_minute` (`13:15 UTC` CET / `12:15 UTC` CEST) | **`day_only`** for Decision Window; **`confirmed_minute`** for separate fixed Press Conference Window (`06:30 UTC`) |
| **Window & Checkpoints** | `[T−16m, T+90m)` · `+15m` / `+90m` | **Two separate windows:** (1) Decision Window `02:30–04:30 UTC` (absolute PLXY session chart pre-release; promotes to `[T−16m, T+90m)` **only** with verified official minute timestamp, else session-only & excluded from minute cohorts); (2) Press Conference Window `06:15–07:30 UTC` (minute-aligned to fixed `06:30 UTC` Governor presser) |
| **Secondary Markers** | `press_conference` at `T+30m` (`13:45 UTC` / `12:45 UTC`) | Fixed `06:30 UTC` anchor inside its own Press Conference Window (never crammed past `04:30 UTC` on the Decision chart) |
| **Reversal Analytics** | **Enabled:** `+15m` statement vs. `+30m → +90m` presser reversal & historical frequency | N/A while Decision is `day_only`; optional cross-window move shown only when Decision has a verified minute timestamp |
| **Expectation Method** | `ois_modal` (EUR OIS-implied modal Deposit Rate locked at `T−2h`) or `economist_survey` | `ois_modal` (JPY OIS-implied modal policy rate locked at `02:00 UTC`) or `economist_survey` |
| **Surprise Labels** | `Higher than expected` / `As expected` / `Lower than expected` | `Higher than expected` / `As expected` / `Lower than expected` |
| **Default Series Horizon** | `24m` | `24m` |
| **Companion Context** | Policy action (`Hike / Hold / Cut`), Main Refinancing Rate, ECB staff inflation projections | Policy action (`Hike / Hold / Cut`), Outlook Report median CPI (quarterly), vote split |
| **USD / PLXY Polarity Note** | **Inverse-USD basket leg (EUR is the largest weight in PLXY/DXY):** a higher-than-expected ECB rate typically strengthens EUR and pushes PLXY **lower** (never assumed automatically). | **Inverse-USD basket leg (JPY):** a BoJ hike or higher-than-expected rate typically strengthens JPY and pushes PLXY **lower** (never assumed automatically). |
| **Official URLs** | `https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html` | `https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm` |

> **Editorial & Cancellation Policy (all Phase 2 series):** Unscheduled emergency inter-meeting decisions receive their own slug (`fomc-YYYY-MM-DD-emergency`) and are flagged as off-cycle (excluded from regular scheduled cohorts by default). Postponed or cancelled releases preserve their original permanent slug and schedule history.

---

## 2. Schema, Math & Statement-vs-Presser Reversal Engine

### Core Type Changes ([`apps/insights/src/macro/types.ts`](../../apps/insights/src/macro/types.ts))

1. **Catalyst registry expansion:**
   - Widen `MacroCatalystKey` to `'nfp' | 'cpi' | 'ppi' | 'fomc' | 'ecb' | 'boj'`.
   - Extend `MacroCatalyst` with:
     - `category: 'data_release' | 'central_bank'`
     - `currency: 'USD' | 'EUR' | 'JPY'`
     - `importance: 'tier1' | 'tier2'`
     - `valueDisplayMode: 'signed_change' | 'rate_pct_from_bps'` (renders `425` bps as `4.25%` while keeping integer bps surprise deltas like `+25 bps` / `0 bps` / `−25 bps`)
     - `windowPostMinutes: 60 | 90`
     - `secondaryHorizon: '60m' | '90m'`
     - `defaultCohortMonths: 12 | 24 | 36`
     - `expectationMethod: 'economist_survey' | 'cme_fedwatch' | 'ois_modal'`
     - `supportsStatementPresserReversal: boolean` (`true` for `fomc` and `ecb`)
   - Add `nfp`, `cpi`, `ppi`, `fomc`, `ecb`, `boj`, `methodology` to `reservedSlugs` in [`catalysts.json`](../../apps/insights/data/macro/catalysts.json).

2. **Event timing precision, BoJ separate windows & secondary markers:**
   - Extend `MacroEventRecord` with:
     - `timingPrecision: 'confirmed_minute' | 'tentative' | 'day_only'`
     - `sessionWindow?: { startAt: string; endAt: string; label: string } | null` (e.g., BoJ Decision Window `02:30–04:30 UTC`)
     - `pressConferenceWindow?: { scheduledAt: string; startAt: string; endAt: string; label: string } | null` (for BoJ's separate `06:15–07:30 UTC` fixed-minute `06:30 UTC` press conference, so the decision chart and presser chart never span conflicting time ranges)
     - `activePressConferenceWindowRevision?: number | null` (resolves to `windows/<slug>/presser-<rev>.json`, keeping one permanent `/macro/boj-YYYY-MM-DD` event URL while cleanly archiving and polling both windows)
     - `markers: { offsetMinutes: number; atIso: string; kind: 'press_conference' | 'statement' | 'overlap'; label: string }[]` (e.g., FOMC/ECB `T+30m` press conference inside `[T−16m, T+90m)`)
     - `policyAction?: 'hike' | 'hold' | 'cut' | null` (central bank events only; derived deterministically from `firstActual.scaledInt - previousAsKnown.scaledInt` when both exist)
   - **Auto-detected intra-catalog overlaps (`builder.ts`):** Compute overlapping published catalog events automatically whenever two events' effective `[windowStart, windowEnd)` intervals intersect (e.g., ECB `12:15 UTC` + US CPI/PPI `12:30 UTC`), and union them with manual external `overlappingReleases` (e.g., US Initial Jobless Claims) so 24–36m histories never depend on error-prone manual overlap tagging.

3. **Variable-length window math & adapter ([`math.ts`](../../apps/insights/src/macro/math.ts), [`windowAdapter.js`](../../apps/insights/src/macro/windowAdapter.js)):**
   - Parameterize `WINDOW_POST_SECONDS` per catalyst (`3600` for `60m` data prints → 76 buckets; `5400` for `90m` central banks → 106 buckets, `-15m..+90m`).
   - Update `computeWindowBounds(effectiveAtIso, windowPostSeconds)` and `computeCursorPlan` (a 106-minute window still fits within at most two 500-bucket pages).
   - Add `return90m: MacroHorizonReturn | null` and `leverage90m: MacroIndicativeLeverageScale | null` on `MacroWindowMetrics` when `windowPostMinutes === 90`, using the Plether raw-notional formula:
     $$\text{Gross sensitivity (\%)} = |R(k)| \times L \times \frac{D_0}{\text{cap} - D_0}$$
   - For `timingPrecision === 'day_only'` (or `'tentative'`) without a verified minute anchor:
     - Fetch/archive raw PLXY candles across `[sessionWindow.startAt, sessionWindow.endAt)` in **absolute PLXY mode** (`mode: 'raw_plxy'`).
     - Suppress relative returns (`return15m`, `return60m`, `return90m` = `null`) and exclude from minute-aligned cohorts (`exclusionReasons: ['unscheduled_minute_window']`).
     - Render BoJ's separate `pressConferenceWindow` (`06:15–07:30 UTC`, minute-aligned to `06:30 UTC`, stored in `windows/<slug>/presser-<rev>.json` and served via allowlisted `?window=press_conference`) as its own companion chart tab.

4. **Statement vs. Press Conference Reversal (FOMC & ECB):**
   Computed in pure `math.ts` whenever `supportsStatementPresserReversal === true` and finalized buckets at `0m` (`[T−1m, T)`), `+15m` (`[T+14m, T+15m)`), `+30m` (`[T+29m, T+30m)`), and `+90m` (`[T+89m, T+90m)`) are valid, with a versioned noise dead-zone $\varepsilon = 0.05\%$ (`5 bps`, `REVERSAL_MIN_MOVE_PCT = 0.05`):
   - **Statement reaction (`+15m`):**
     $$R_{\text{stmt}} = 100 \times \frac{D(+15\text{m}) - D_0}{D_0}$$
   - **Pre-presser drift (`+15m → +30m`):** $R_{\text{pre\_presser}} = 100 \times (D(+30\text{m}) - D(+15\text{m})) / D(+15\text{m})$ (retained for auditability so pre-presser moves are never misattributed to Q&A).
   - **Press-conference move (`+30m → +90m`):**
     $$R_{\text{presser}} = 100 \times \frac{D(+90\text{m}) - D(+30\text{m})}{D(+30\text{m})}$$
   - **Total meeting move (`+90m`):** $R(+90\text{m}) = 100 \times (D(+90\text{m}) - D_0) / D_0$
   - **Deterministic reversal outcome (`statementPresserReversal.outcome`):**
     - `flat_statement`: $|R_{\text{stmt}}| < \varepsilon$ (initial statement reaction below the `0.05%` noise floor; excluded from reversal-rate numerator so trivial ticks never inflate reversal frequency).
     - `flat_presser`: $|R_{\text{stmt}}| \ge \varepsilon$ and $|R_{\text{presser}}| < \varepsilon$ (unless PLXY already crossed $D_0$ prior to `+30m`, which classifies as `pre_presser_reversal`).
     - `full_reversal`: $|R_{\text{stmt}}| \ge \varepsilon$, $|R_{\text{presser}}| \ge \varepsilon$, **$\text{sign}(R_{\text{presser}}) = -\text{sign}(R_{\text{stmt}})$**, and **$\text{sign}(R(+90\text{m})) = -\text{sign}(R_{\text{stmt}})$** with $|R(+90\text{m})| \ge \varepsilon$ (press conference actively moved against the statement and drove PLXY across $D_0$).
     - `fade`: $|R_{\text{stmt}}| \ge \varepsilon$, $|R_{\text{presser}}| \ge \varepsilon$, and $\text{sign}(R_{\text{presser}}) = -\text{sign}(R_{\text{stmt}})$ without finishing decisively past $D_0$ on the opposite side.
     - `pre_presser_reversal`: $|R_{\text{stmt}}| \ge \varepsilon$, $\text{sign}(R(+90\text{m})) = -\text{sign}(R_{\text{stmt}})$, but $\text{sign}(R_{\text{presser}}) \neq -\text{sign}(R_{\text{stmt}})$ (reversal occurred between `+15m` and `+30m` before Q&A began; never attributed to the press conference).
     - `continuation`: $|R_{\text{stmt}}| \ge \varepsilon$, $|R_{\text{presser}}| \ge \varepsilon$, $\text{sign}(R_{\text{presser}}) = \text{sign}(R_{\text{stmt}})$, and PLXY remained on the same side of $D_0$ at `+90m`.
   - **Completeness guard:** Require complete paths through `+15m`, `+30m`, and `+90m` (no interior gaps) for aggregate eligibility; endpoint-only display allowed with explicit gap notice when interior buckets are missing.
   - **Cohort aggregation (`MacroCohortComparison.statementPresserStats`):**
     - `eligibleCount`, `directionalStatementCount` (`eligibleCount - flatStatementCount`), `fullReversalCount`, `fadeCount`, `continuationCount`, `prePresserReversalCount`, `flatStatementCount`, `flatPresserCount`
     - `fullReversalPct` and `anyOppositePresserPct` (`fullReversal + fade` divided by `directionalStatementCount`, showing both numerator and denominator clearly) rendered as percentages only at `directionalStatementCount ≥ 5` (raw counts with `Small sample` badge at `1–4`, matching Phase 1 display rules).
     - Factual takeaway example: *"PLXY rose 0.24% by +15m on the statement, then fell 0.41% during the press conference (+30m → +90m) — a full reversal to −0.18% by +90m. Historical FOMC full reversals: 4 of 11 directional statements (36%, 0.05% noise floor)."*

5. **Multi-horizon series cohorts (`12m` / `24m` / `36m`):**
   - Extend `MacroSeriesSnapshot` with `defaultHorizonMonths: 12 | 24 | 36` and `cohortsByHorizon: Record<'12m' | '24m' | '36m', MacroHorizonCohortEntry>`.
   - Maintain `cohort` as an alias of `cohortsByHorizon[defaultHorizon]`.
   - Individual `MacroEventSnapshot` recaps resolve each peer in `frozenComparisonSet` at its exact pinned `(slug, windowRevision)`.

6. **Validation rules ([`validation.ts`](../../apps/insights/src/macro/validation.ts)):**
   - Add official hosts to `approvedSourceHosts`: `federalreserve.gov`, `ecb.europa.eu`, `boj.or.jp`, `cmegroup.com` (alongside `bls.gov`).
   - Enforce `missing_frozen_peer_window` whenever a frozen peer's pinned `(slug, windowRevision)` file is missing.
   - Verify `markers[]` timestamps fall strictly inside `[windowStart, windowEnd)` (preventing out-of-range markers like a `06:30 UTC` presser inside a `02:30–04:30 UTC` decision window).
   - Enforce `windowEnd - windowStart === 960 + catalyst.windowPostMinutes * 60` for `confirmed_minute` windows.
   - Validate `activePressConferenceWindowRevision` against `windows/<slug>/presser-<rev>.json` (confirming bounds match `pressConferenceWindow.startAt` / `endAt`) whenever present.

---

## 3. Historical Backfill (`P2.0` — Immediate Parallel Track)

Start immediately alongside `P2.1` so Phase 2a launches with meaningful historical coverage instead of sparse 1-of-12 placeholders:

1. **Offline 6-feed Pyth export (`apps/backend`):**
   - First run a **historical depth audit** across all 6 configured Pyth FX feeds (`EUR/USD`, `USD/JPY`, `GBP/USD`, `USD/CAD`, `USD/SEK`, `USD/CHF`) to measure exact earliest uninterrupted 1-minute availability (so `12m` / `24m` / `36m` coverage expectations match real Pyth Benchmarks history rather than assuming 36m exists).
   - Add a read-only Haskell CLI around `fetchContinuousBasketHistory` taking a JSON manifest of `(slug, windowStart, windowEnd)` intervals (supporting `60m`, `90m`, and BoJ `sessionWindow` / `pressConferenceWindow` intervals).
   - Fetch exact 1-minute closes across all 6 configured Pyth feeds with the pinned `dxy-v1` weights, inversions, base prices, and `displayPriceCap = 200000000`.
   - Require all 6 source closes at every minute (missing legs remain explicit gaps).
   - Cross-check timestamp alignment against the overlapping observed December 2026 fixtures (`cpi-2026-12-10` and `nfp-2026-12-04`) and verify redistribution rights before publication.
   - Label output files `sourceType: 'pyth_reconstructed'` → UI displays **`Reconstructed PLXY · minute closes`**.
2. **Expectation & consensus sourcing (24–36 months) + licensing fallback:**
   - **NFP, CPI, PPI:** Documented, redistributable pre-release economist survey consensus with dated `vintageAt < effectiveAt`.
   - **FOMC:** Dated `T−2h` **CME FedWatch** modal upper-bound target (derived from 30-Day Fed Funds futures) + official Federal Reserve statement / SEP archive.
   - **ECB & BoJ:** Dated `T−2h` (or `02:00 UTC` for BoJ) **OIS modal** policy rate or documented economist survey median + official ECB/BoJ archives.
   - **Zero-licensing fallback for central-bank backfill:** Historical CME FedWatch and Bloomberg/Reuters survey vintages are frequently paywalled/non-redistributable. Because **`Hike / Hold / Cut` policy action** (derived from official Fed/ECB/BoJ statements) and **Statement vs. Press Conference Reversal** require **zero licensed survey data**, FOMC and ECB can ship complete 12–24m price + policy-action + reversal analytics even if historical `Higher/As/Lower than expected` rows only cover meetings with redistributable pre-release vintages, while capturing dated `T−2h` FedWatch/OIS snapshots prospectively for every upcoming meeting.
3. **Mixed provenance cohort rule (unchanged):**
   - Any cohort mixing post-Dec-2026 `observed` OHLC windows with older `pyth_reconstructed` or `legacy_sampled` windows automatically computes first-5m excursions from minute closes across the whole cohort.

---

## 4. Hub Calendar, Filters, Overlaps & Chart UX

- **Macro Hub ([`MacroHubPage.tsx`](../../apps/insights/src/pages/MacroHubPage.tsx)):**
  - Inline filter bar on `/macro`: **Currency** (`All / USD / EUR / JPY`) and **Importance** (`All / Tier 1 only`), applied across the schedule, series cards, and latest replays.
  - Keep the unified hero + `"Following on schedule"` panel, plus an inline **"Upcoming Quarter"** toggle showing the next 90 days grouped by month (with `Tokyo window` badges for BoJ and `Overlap` tags for clustered days).
  - Scale the Series Summary grid cleanly to 6 cards (`grid-cols-1 md:grid-cols-2 xl:grid-cols-3`) displaying currency, `What it measures` + `Why it moves USD` (highlighting inverse-USD polarity for ECB/BoJ), default horizon badge (`12m` vs `24m`), and coverage counts.
- **Series Page ([`MacroSeriesPage.tsx`](../../apps/insights/src/pages/MacroSeriesPage.tsx)):**
  - **`12m` | `24m` | `36m`** cohort tabs with exact `(n/N)` coverage badges (uncovered windows disabled/labeled).
  - Central-bank **Policy Action filter** (`All | Hike | Hold | Cut`) alongside `ScenarioMatrix`.
  - **Statement vs. Press Conference Reversal summary card** on FOMC and ECB Series pages showing historical full-reversal, fade, and continuation counts/rates.
- **Scenario Matrix ([`ScenarioMatrix.tsx`](../../apps/insights/src/macro/ScenarioMatrix.tsx)):**
  - **`Exclude overlaps (N)`** client-side toggle in the Matrix header (off by default; overlapping rows carry explicit co-event badges).
- **Reaction Chart ([`ReactionChart.tsx`](../../apps/insights/src/macro/ReactionChart.tsx)):**
  - Support `maxOffset: 15 | 60 | 90` and labeled secondary vertical dashed markers (`Presser +30m` for FOMC/ECB).
  - For BoJ, render two cleanly separated chart views: **Decision Window (`02:30–04:30 UTC`, absolute PLXY)** and **Press Conference (`06:15–07:30 UTC`, minute-aligned to `06:30 UTC`)** — switching Decision to minute-relative only when an official verified timestamp is published.
- **Event Recap & Social Cards ([`MacroEventPage.tsx`](../../apps/insights/src/pages/MacroEventPage.tsx), [`macroCardSvg.js`](../../apps/insights/src/macro/macroCardSvg.js), [`render-macro-card.mjs`](../../apps/insights/scripts/render-macro-card.mjs)):**
  - Add a **Statement (`+15m`) vs. Press Conference (`+30m → +90m`)** KPI callout & reversal badge on FOMC/ECB recaps.
  - Support `macro:card --horizon 15m|60m|90m` (rendering the `+30m` presser marker and reversal callout on `+90m` PNG cards), keeping the published manifest as default source and explicit `--price-only` mode.

---

## 5. Hardened Cloudflare R2 Publisher & Release-Day Ops

Building directly on [`apps/insights/scripts/publish-macro-actual.mjs`](../../apps/insights/scripts/publish-macro-actual.mjs) and [`apps/insights/public/_worker.js`](../../apps/insights/public/_worker.js):

### R2 Bucket Key Layout (per environment `mainnet` / `sepolia`)
```text
macro/<env>/current.json                              # Active manifest pointer (conditional If-Match PUT)
macro/<env>/assets/<hashed-snapshot>.json             # Content-addressed immutable snapshots (If-None-Match: *)
macro/<env>/snapshots/<publicationId>.json            # Automated pre-write rollback snapshot
macro/<env>/audit/<iso-ts>-<publicationId>.json       # Immutable audit log entry
```

### Hardening Upgrades
1. **Live State Merge & Stale-Catalog Protection (already fixed in Phase 1):** Automatically hydrates ahead-of-Git event snapshots from R2 before building and refuses any write that would drop a confirmed actual or regress an event's `contentRevision`.
2. **Automated Pre-Write Rollback Snapshots:** Copy the current live R2 manifest to `macro/<env>/snapshots/<previousPublicationId>.json` (`If-None-Match: *`) before every conditional swap, and add `--rollback-id <publicationId>` to restore cleanly in one command.
3. **Immutable Revision Audit Log:** Record `macro/<env>/audit/<timestamp>-<publicationId>.json` capturing `actor`, `mode` (`cli` | `github_actions`), `previousPublicationId`, `nextPublicationId`, `previousEtag`, `nextEtag`, `changedEvents[]`, and `uploadedAssets[]`.
4. **Multi-Event Batch Promotion (`--batch <updates.json>`):** Atomically promote clustered releases (e.g., ECB decision + US PPI) in one `publicationId` / `manifestRevision` bump and one conditional `current.json` swap after full local `macro:check`.
5. **Automatic Post-Publish Verification Hook:** Immediately fetch `https://<insights-origin>/macro/current.json` (`cache: 'no-store'`) plus every newly referenced `assetPath`, asserting HTTP `200`, matching `publicationId` / `manifestRevision`, and `X-Plether-Macro-Source: r2`, printing the exact rollback command on failure.
6. **Optional Backup GitHub Actions Workflow (`.github/workflows/macro-publish-actual.yml`):** Manual `gh workflow run` wrapper using environment-scoped R2 secrets for backup editors without local keys, while keeping the local CLI (~3s) as the fast primary release-day path.

---

## 6. Frontend Attribution & Worker Updates

- **`apps/frontend/src/analytics/attribution.ts`:** Expand `InsightsMacroSurface` and `ALLOWED_MACRO_SURFACES` to `hub | nfp | cpi | ppi | fomc | ecb | boj`. Update analytics tests and [`apps/frontend/src/analytics/README.md`](../../apps/frontend/src/analytics/README.md).
- **`apps/insights/src/utils/chain.ts`:** Widen `InsightsMacroTag` to `'hub' | MacroCatalystKey`.
- **`apps/insights/public/_worker.js`:** Resolve per-catalyst `windowPostMinutes` (`60` vs `90`) and BoJ `sessionWindow` / `pressConferenceWindow` bounds server-side in `/api/insights/v1/macro/events/<slug>/window` via an allowlisted `?window=decision|press_conference` selector (default `decision`; reject any other query parameter or unsupported window part), and include all published mainnet series/event routes in `sitemap.xml`.

---

## 7. Build Sequence, Milestones & Exit Gates

| Milestone | Scope | Depends On | Acceptance Criteria |
| --- | --- | --- | --- |
| **P2.0 · Historical backfill & expectation sourcing *(starts immediately)*** | Pyth 6-feed historical depth audit + offline Haskell 6-feed Pyth export (`apps/backend`) + documented 12–36m survey / CME FedWatch / OIS vintages (with public-statement `Hike/Hold/Cut` + reversal fallback for central banks). | None (parallel with P2.1–P2.2) | Reconstructed Dec overlap matches observed windows within tolerance; `macro:check` coverage report verifies ≥ 6 priced prints per series before public activation; `cabal test plether-api-test` passes. |
| **P2.1 · Schema, variable windows, reversal math & regression gates *(starts immediately)*** | `types.ts`, `math.ts`, `validation.ts`, `builder.ts`, `windowAdapter.js`, `_worker.js`: `90m` windows, secondary markers, `cme_fedwatch` vs `ois_modal`, BoJ dual-window contract (`presser-<rev>.json` + `?window=decision\|press_conference`), Statement vs. Presser reversal math (`0.05%` dead-zone + `pre_presser_reversal` guard) & cohort frequency, `12m/24m/36m` cohorts, auto-detected intra-catalog overlaps, plus mandatory regression tests for sequential R2 publish & pinned frozen revisions. | None (development runs in parallel with P2.0; gated only before public Phase 2a enablement) | Unit, CLI & Worker tests pass for `60m`/`90m` windows, reversal classifications (`full_reversal`/`fade`/`continuation`/`pre_presser_reversal`/`flat_statement`/`flat_presser`), `missing_frozen_peer_window`, `StaleLocalCatalogError`, auto-detected overlaps, and `day_only` suppression. |
| **P2.2 · Hardened R2 publisher & backup workflow** | Pre-write R2 rollback snapshots, immutable audit records, `--batch` promotion, `--rollback-id`, post-publish live HTTP verify hook, and `.github/workflows/macro-publish-actual.yml`. | P2.1 | CLI tests verify snapshot creation, audit record payload, atomic batch swap, HTTP 412 conflict handling, rollback, and verifier failure handling; rehearsed on Sepolia R2 bucket. |
| **P2.3 · Phase 2a launch (US PPI + FOMC)** | Add `ppi` and `fomc` with reviewed backfill windows, `ReactionChart` `90m` axis + `+30m` presser marker, Statement-vs-Presser Reversal card & KPI callout, `12m/24m/36m` tabs, `Hike/Hold/Cut` filter, `Exclude overlaps` toggle, `macro:card --horizon 90m`, and frontend attribution `ppi`/`fomc`. | P2.0, P2.1, P2.2, Jan replays reconciled (for mainnet activation) | Coverage gate met; reviewed past replay + upcoming playbook live for US PPI and FOMC; `90m` PNG cards (with presser marker & reversal fact) match browser modal; `macro=ppi`/`macro=fomc` pass frontend tests; Storybook stories updated. |
| **P2.4 · Calendar Hub & Phase 2b launch (ECB + BoJ)** | Currency (`USD/EUR/JPY`), Importance, and Quarter Schedule on `/macro`; add `ecb` (with Statement-vs-Presser Reversal & inverse-USD note) and `boj` (separate `02:30–04:30 UTC` Decision Window + fixed `06:30 UTC` Press Conference Window, verified-timestamp promotion); frontend attribution `ecb`/`boj`. | P2.0, P2.3 | Coverage gate met; ECB + US data overlap renders co-event badge and toggles cleanly; BoJ shows separate Decision & Press Conference views without conflicting timebounds or fake countdowns; direct load 404s, OG previews, and 360 px mobile pass. |
| **P2.5 · Sepolia rehearsal & Mainnet rollout** | End-to-end Sepolia rehearsal covering an overlapping `--batch` publish (ECB + US data), a `90m` FOMC live presser window with reversal calculation, a BoJ session-to-verified-minute transition, rollback via `--rollback-id`, and `gh workflow run` backup publish. | P2.3–P2.4 | All smoke checks, live R2 verification hooks, social unfurls, and rollback drills pass on Sepolia before mainnet deployment via `deploy-insights.yml` and `deploy-frontend.yml`. |

### Verification Commands
- **Insights:** `cd apps/insights && npm run macro:check -- --verify-built && npm run lint && npm test && npm run build`
- **Frontend:** `cd apps/frontend && npx vitest run src/analytics/attribution.test.ts src/analytics/client.test.ts src/analytics/perps.test.ts && npm run lint && npm run build`
- **Backend (historical export):** `cd apps/backend && cabal build && cabal test plether-api-test`

### Phase 2 Exit Gate
- Every newly enabled series (`ppi`, `fomc`, `ecb`, `boj`) passes the historical coverage gate and ships with reviewed past replays and an upcoming release page on mainnet.
- Every published survey, CME FedWatch, or OIS expectation vintage traces to a dated pre-release source (`vintageAt < effectiveAt`).
- FOMC and ECB replays and `+90m` social cards report verified Statement (`+15m`) vs. Press Conference (`+30m → +90m`) reversal outcomes and historical reversal frequencies.
- Publishing actuals via R2 (single or `--batch`) merges live state safely, passes automated live HTTP verification within ~30 seconds, writes an audit record and rollback snapshot, and never mutates prior pre-release cards or frozen archived recaps.
