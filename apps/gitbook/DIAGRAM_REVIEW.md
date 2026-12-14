# GitBook diagram review

Reviewed against **Plether Core v2.3.0** (`config/perps/arbitrum-one-v2.3.0.json`, commit `6000e59b3b1d951f3e5801edf466243346665955`, Arbitrum One canonical Paxos USDG deployment). Covers all **35** diagram assets and their synchronized article references.

## Bridge, swap & direct-transfer funding diagram addition — 2026-12-14

* **Added `bridge-and-direct-transfer-funding.svg` (`trading-on-plether-perps/deposit-via-bridge-swap-or-direct-transfer.md`, 34 → 35 total):** Visualizes the Arbitrum One mainnet LI.FI **Bridge / Swap** rail (connected EVM wallet → `BridgeDepositAdapter.deposit` atomic 1-tx credit or safe Owner Wallet fallback) alongside the Relay **Transfer / CEX** rail (deposit address + QR for exchanges, EVM, Solana and Tron → Owner Wallet USDG → 1-click gasless EIP-3009 handoff into `MarginClearinghouse`).

## Core v2.3.0 mainnet review & update — 2026-12-14

* **Pinned contract release updated:** Migrated `generate-diagrams.mjs` and `diagram-catalog.mjs` from Arbitrum Sepolia `Core v2.2.0` (`config/perps/arbitrum-sepolia-v2.2.0.json`) to active Arbitrum One mainnet `Core v2.3.0` (`config/perps/arbitrum-one-v2.3.0.json`, commit `6000e59b3b1d951f3e5801edf466243346665955`, deployment block `531403016`, 30 Plether contracts + canonical Paxos USDG, schema version 4).
* **Updated `usdg-account-flow.svg`:** Replaced testnet faucet wording with canonical USDG mainnet deposit paths (gasless EIP-3009 owner-wallet deposit, Swap/Bridge & Deposit, and Trading Account deposit).
* **Updated `lp-hourly-epoch-timeline.svg`:** Updated LP owner-wallet gas network reference from Arbitrum Sepolia ETH to Arbitrum One ETH.
* **Updated close-accounting fallback (`final-collection-priority.svg`, `claim-collateral-collection-order.svg`, `protocol-close-collection-order.svg`):** Updated full-close action-charge fallback from committed-order margin to previously released top-ups (preserving committed-order margin of surviving queued opening orders under Core v2.3.0).

## Kernel v4 architecture diagram addition — 2026-12-09

* **Added `kernel-v4-architecture-and-gas-paths.svg` (`how-plether-works/account-abstraction-and-kernel-v4.md`, 33 → 34 total):** Visualizes the owner EOA signer, sponsored (gateway + Alto + verifying paymaster) vs. self-paid ETH (`Pay from wallet`, Alto ETH, or direct off-app `EntryPoint.handleOps`) paths sharing `nonceKey 0`, EntryPoint v0.9 validation, and ERC-7579 single/batch execution on the deterministic Kernel v4 Trading Account.

## Core v2.2.0 review & update — 2026-12-06

* **Pinned contract release updated:** Migrated `generate-diagrams.mjs` to active `config/perps/arbitrum-sepolia-v2.2.0.json` (`39632b624678a74c5e5644232419ac927359107a`, 31 contracts including `HousePoolRedemptionMathSidecar` v3, schema version 4, MockUSDG).
* **Protocol changes verified against existing diagrams:** `minOpenSlippageToleranceBps` lowered to 5 bps (0.05%), `fadMaxStaleness` raised to 5 days (432,000s), legacy day overrides removed, historical order fills floored at `lastPoolReconcilePublishTime`, close position bounds rejected at commit, and LP deposit cancellation / flat-trader free-cash withdrawals unblocked in degraded mode. All 33 SVG diagrams remain semantically accurate.

## Core v2.1.0 review & update — 2026-11-28

* **Pinned contract release updated:** Migrated `generate-diagrams.mjs` to active `config/perps/arbitrum-sepolia-v2.1.0.json` (`d5ef9725f72f5e131272da27004266d8a3d51e50`, 31 contracts including `cfdOrderAdmissionValidator`, schema version 4, MockUSDG).
* **Updated `weekly-market-state-schedule.svg`:** New York live-oracle FAD shoulders updated to `10 minutes` before Friday 17:00 (`Fri 16:50–17:00`) and `5 minutes` after Sunday 17:00 (`Sun 17:00–17:05`).
* **Updated `margin-reduces-future-carry.svg` (filename retained for link stability):** Updated to reflect Core v2.1.0 flat carry on full maximum-profit exposure (`baseCarryBps = 5.00%`, independent of assigned margin or pool utilization); adding position margin raises price equity without reducing future carry.
* **Updated `open-increase-sponsored-submission.svg`:** Updated opening execution reward clamp to `0.01–0.25 USDG`.

## Full Core v2.0.0 review & expansion — 2026-11-20

* **Pinned contract release updated:** Migrated `generate-diagrams.mjs` from archived `config/perps/arbitrum-sepolia-v3.json` (v1.2.2/v1.3.1) to active `config/perps/arbitrum-sepolia-v2.0.0.json` (`1209ca8a5b94a4fb6323c7c4585846ed93db3932`, 30 contracts, schema version 4, MockUSDG).
* **Account-abstraction client updated:** Evidence references updated to `@plether-fi/perps-aa-client@0.4.0` (`e35cf0e0e9b880e07812e36321dee98bd299dcbd`) and self-hosted native AA v2 (`PletherVerifyingPaymaster` + private Alto bundler + first-time Trading Account `safe`-block confirmation wait).
* **Added 3 onboarding diagrams (30 → 33 total):**
  * `plether-system-overview.svg` (`README.md`) — 3-layer map of Pyth FX oracle, gas-sponsored traders and Senior/Junior LP vaults.
  * `dollar-index-bounded-payoff.svg` (`welcome/how-plether-works-in-5-minutes.md`) — inverse raw basket to `PLXY = 2.00 − B` display transform and bounded LONG/SHORT max payouts.
  * `lp-hourly-epoch-timeline.svg` (`liquidity-provider-quickstart.md`) — hourly 5-minute cutoff, strict 4-phase settlement order (`Senior withdraw → Junior withdraw → Junior deposit → Senior deposit`), `Shares ready` / `Withdrawal ready` states and 1-hour cooldown rules.
* **Terminology & semantic updates across existing diagrams:**
  * Removed internal `V2` and `HousePool` user-facing labels from diagram categories, notes and descriptions.
  * Updated `usdg-account-flow.svg` for direct-to-Margin-Account testnet faucet funding (`Get 100,000 USDG`) and owner-wallet shortfall `Transfer & Deposit`.
  * Updated `authorization-and-gas-sponsorship.svg` for native paymaster preparation and first-time Trading Account `safe`-block wait.
  * Updated `trader-claim-lifecycle.svg` and `claim-to-owner-wallet.svg` to reflect onchain aggregate claim coverage checks.

## Source of truth

* **Core Perps contracts:** `Plether-Fi/plether-core`, release **v2.3.0**, commit `6000e59b3b1d951f3e5801edf466243346665955` (`config/perps/arbitrum-one-v2.3.0.json`, deployment block `531403016`).
* **AA client & web integration:** ZeroDev Kernel v4 (`kernel-mainnet-direct-v1`, `perps-aa-arbitrum-one-usdg-230-v2`), `apps/frontend/src/perps-aa/kernelRuntime.ts`, `apps/frontend/src/perps-aa/kernelOperationJournal.ts`, `apps/frontend/src/pages/Vaults.tsx`.

Each of the 35 records in [the manifest](.gitbook/assets/diagrams/diagram-manifest.json) lists its article, SVG, accessible description and reviewed source functions. `diagram-catalog.mjs` is the editable content source. Regeneration fails whenever the pinned contract commit changes so a visual rebuild cannot silently masquerade as a new semantic review.

## Core semantic invariants preserved

| Area | Verified invariant | Primary release source |
| --- | --- | --- |
| Weekly calendar | America/New_York DST-aware schedule: Fri 16:50–17:00 live close-only (10m), Fri 17:00–Sun 17:00 frozen, Sun 17:00–17:05 live close-only (5m). Non-scaled timeline. | `MarketCalendarLib.marketStatus`, `newYorkMarketBoundary` |
| Order lifecycle & failures | Sponsored commit confirmation ≠ execution. Unexpected engine/receipt rollbacks stay pending; only terminal reasons fail an order. Executed and Failed are alternatives. | `OrderV3Types.PendingReason`, `TerminalReason`; `OrderRouterExecutionSidecar` |
| Sponsorship & Kernel v4 | Kernel paymaster data (or EntryPoint v0.9 ETH quote) is prepared before owner signing; sponsored Alto relay and self-paid EntryPoint paths share `nonceKey 0` on Arbitrum One. | `apps/frontend/src/perps-aa/kernelRuntime.ts`, `KernelAttemptRecoveryControls.tsx` |
| Close accounting & carry | Flat carry accrues on full maximum-profit exposure at `baseCarryBps` and collects from active position margin first, then eligible free USDG. Price losses net same-account claims before collectible pledge; action charges use separate sources (full close falls back to previously released top-ups without draining surviving queued open margin, then waives uncollectible charges). | `MarginClearinghouseAccountingLib`, `PositionRiskAccountingLib`, `CfdEnginePlanLib`, `CfdEngineSettlementSidecar` |
| Close execution reward | Reductions and full closes (including TP/SL closes) reserve and pay `0 USDG` execution reward; opens reserve `0.01–0.25 USDG`; TP/SL reserves `0.25 USDG` trigger reward. | `CfdEngine.reserveCloseOrderExecutionBounty`, `PositionProtectionBook` |
| Payouts & claims | Residual price payouts are all-or-nothing after existing claims; funded payouts credit PnL pledge if open or free USDG if flat; unpaid action rebates are waived. | `CfdEngine._payOrRecordTraderClaim`, `_settleTraderClaimBalance` |
| LP waterfall & epochs | Junior absorbs first loss; gains restore Senior high-water mark first; target coupon capped by Junior principal. Hourly settlement runs Senior withdraw → Junior withdraw → Junior deposit → Senior deposit. | `HousePoolWaterfallAccountingLib`, `docs/runbooks/lp-settlement-keeper.md` |

## Visual system

* Self-contained SVGs: no Graphviz runtime, external fonts, raster labels or `foreignObject`.
* **Dark-plum product alignment:** Matches the live Plether frontend and Storybook UI tokens in `apps/frontend/src/index.css` (`--color-app-bg: #250917`, `--color-surface-panel: #3B212D`, `--color-content-primary: #FFF5F9`, `--color-content-secondary: #D8CBD0`, `--color-positive: #00FF99`) combined with [Plether media-kit](https://plether.com/media-kit) swatches (`#FF512F`, `#FFAB96`, `#F7D977`, `#F7E4B2`, `#9A8890`). Low-contrast orange `#FF512F` is reserved strictly for strokes, accent bars and graphics — never small text labels.
* **Bespoke visual primitives for flagship diagrams:** Architecture node-and-arrow flow (`plether-system-overview`), horizontal `0.00–1.00–2.00` inverse payoff axis (`dollar-index-bounded-payoff`), color-coded weekly FX phase strip (`weekly-market-state-schedule`), stacked Senior/Junior loss & HWM recovery bars (`liquidity-pool-tranche-waterfall`, `senior-junior-waterfall-rules`), before/after borrow-base carry bars (`margin-reduces-future-carry`), and 2×2 4-phase LP epoch settlement grid (`lp-hourly-epoch-timeline`).
* Distinct semantic borders and top accent bars (`#00FF99` success, `#F7D977` warning, `#FF512F` danger, `#FFAB96` accent) plus centered lane connectors across all 35 diagrams.
* Consistent 640px artboards (minimum font size 22px; ≥11px at 320px).
* Automated Playwright checks (`verify-diagrams.mjs`) verify real text bounds, pairwise overlaps, ≥4.5:1 contrast and minimum font sizes at 640px, 360px and 320px.

## Rebuild and verify

From the repository root:

```bash
node apps/gitbook/scripts/generate-diagrams.mjs
node apps/gitbook/scripts/generate-diagrams.mjs --check
node --test apps/gitbook/scripts/diagrams.test.mjs
node apps/gitbook/scripts/verify-diagrams.mjs
```

When an article edit shifts screenshot locations, synchronize the separate screenshot inventory without recapturing application images:

```bash
node apps/frontend/scripts/capture-gitbook-screenshots.mjs --sync-manifest-only
```
