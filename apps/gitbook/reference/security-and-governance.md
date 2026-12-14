# Security, audits and governance

> **Immutability prevents silent logic swaps. Timelocks provide notice. Neither guarantees that contracts or parameters are bug-free.**

### Audit and release status

All published Plether Perps audit reports and scan archives are maintained in [`Plether-Fi/plether-core/audits`](https://github.com/Plether-Fi/plether-core/tree/master/audits).

| Date | Auditor / Program | Scope | Audited Commit | Findings Summary | Report |
| --- | --- | --- | --- | --- | --- |
| **Nov 30 – Dec 6, 2026** *(published Dec 11)* | **Immunefi Mitigation Review** (`deltabear`, `McLovin`) | Mitigation review of all 35 Immunefi Audit Competition fix PRs in `packages/perps` (release `v2.1.0`) | [`d5ef9725`](https://github.com/Plether-Fi/plether-core/commit/d5ef9725f72f5e131272da27004266d8a3d51e50) → [`a30cd8a4`](https://github.com/Plether-Fi/plether-core/commit/a30cd8a405adf67abb0208b60bc10217edac2d4a) *(+ PR #187)* | 4 new bugs (2 Critical, 1 Medium fixed; 1 Low acknowledged) + 18 Insights (16 fixed, 2 acknowledged) | [PDF](https://github.com/Plether-Fi/plether-core/blob/master/audits/plether-immunefi-mitigation-review-report-2026-12-11.pdf) |
| **Nov 2–16, 2026** | **Immunefi Audit Competition** (310 researchers, 80,000 USDC pool) | `MarginClearinghouse`, `HousePool`, `TrancheVault`, and all other `packages/perps/src` contracts (~21,400 nSLOC; excludes 6 view-only lenses) | [`a82d4fef`](https://github.com/Plether-Fi/plether-core/commit/a82d4fefb02768e5b3bddcc97dee371eee24fea8) | 63 unique (18 Critical, 10 High, 11 Medium, 24 Low) + 45 Insights | [PDF](https://github.com/Plether-Fi/plether-core/blob/master/audits/plether-immunefi-audit-competition-report-2026-11-16.pdf) |
| **Oct 16, 2026** *(published Oct 26)* | **Cecuro AI Audit** (`cecuro.ai`) | `packages/perps` (part of a 129-file `plether-core` review) | [`6d6622f2`](https://github.com/Plether-Fi/plether-core/commit/6d6622f2871dbdfc4904c20da2e1f7662f5763b6) | 110 after team review (0 Critical, 0 High, 30 Medium, 73 Low, 7 Info; 3 marked invalid) | [PDF](https://github.com/Plether-Fi/plether-core/blob/master/audits/plether-ai-audit-report-2026-10-26.pdf) |
| **Oct 15, 2026** | **Automated Security Scan** | `packages/perps` | — *(scan `d4541b49`)* | 33 total (0 Critical, 0 High, 1 Medium, 12 Low, 20 Info) | [Markdown](https://github.com/Plether-Fi/plether-core/blob/master/audits/scan-plether-fi-plether-core-d4541b49.md) |
| **Apr 14 – May 4, 2026** | **SC Audit Studio** — Pre-Audit Consultation (`oot2k`, `ihtishamSudo`) | `OrderRouter`, `MarginClearinghouse`, `CfdEngine`, `HousePool`, `TrancheVault`, and supporting libraries | [`fc5f03ba`](https://github.com/Plether-Fi/plether-core/commit/fc5f03ba8b91e879e0fa7f0d9be208d4c518a305) → [`86263b00`](https://github.com/Plether-Fi/plether-core/commit/86263b00b6f92301c4cb62fa0aab4317f0cbe7cd) | 28 total (2 High, 7 Medium, 1 Low, 18 Info/QA) | [PDF](https://github.com/Plether-Fi/plether-core/blob/master/audits/plether-pre-audit-report.pdf) |

* **Scope & revision caveats:** Each report applies strictly to its stated contract scope and reviewed commit. Subsequent code changes—including deployment wiring and out-of-scope components such as `perps-aa` paymaster contracts—require review against the exact release commit.
* **Active mainnet release & verification:** The production deployment is **Core v2.3.0** on **Arbitrum One** (`chainId: 42161`, commit [`6000e59b`](https://github.com/Plether-Fi/plether-core/commit/6000e59b3b1d951f3e5801edf466243346665955)), settling in canonical Paxos **USDG** with all 30 Plether contracts verified on Arbiscan and ownership held by a 3-of-5 Safe multisig; it incorporates all Critical, Medium, and PR `#187` insight fixes from the Immunefi Mitigation Review. Always verify the exact source commit, onchain bytecode, oracle configuration, parameter values, admin addresses, and published audit scope before interacting.

### Immutability boundaries

Plether separates immutable core market logic from user-owned account-abstraction smart accounts:

| Component | Upgradeable? | Practical Implication |
| --- | --- | --- |
| **Core Perps & Vault contracts** (`CfdEngine`, `OrderRouter`, `HousePool`, `TrancheVault`, `MarginClearinghouse`, `PositionProtectionBook`, `PletherOracle`, `PletherKernelVerifyingPaymaster`) | **No** (non-upgradeable) | The protocol owner cannot hot-patch deployed logic; a material fix requires deploying a new stack and migrating. The `0.00–2.00` index settlement cap is an immutable constant. |
| **Plether Trading Account (`Kernel v4` UUPS)** | **Owner-only** (ERC-1967 / UUPS proxy) | Upgradeable **solely by the user's own root owner wallet** — never by Plether Labs or protocol governance. Compromising the owner wallet allows an attacker to upgrade or drain the Trading Account, and user-initiated upgrades outside Plether's pinned profile are unsupported. |

### Governance powers and 72-hour timelocks

Most risk-sensitive configuration changes require a **72-hour timelock** (surfaced under **Delayed settings changes** in the Vaults interface):

* **Pool risk settings:** Senior target coupon rate, Senior exposure & share caps, frozen LP withdrawal surcharges, and mark-staleness limits.
* **Junior fee settings:** Junior annual maintenance fee rate and fee recipient.
* **Engine & trading settings:** Margin rates (initial, maintenance, FAD), base carry rate, execution fee, VPI factor, skew limit, settlement buffer, frozen-close spread, and liquidation charge parameters.
* **Oracle & router settings:** Order execution windows, confidence filters, holiday closure overrides, and migrating to a newly deployed `PletherOracle` contract.

#### Immediate emergency controls

Emergency pauses through `EmergencyPauseCoordinator` take effect **immediately** without a 72-hour delay:

* **Router / risk-commitment pause:** Blocks new opens and increases while keeping closes, liquidations, and margin additions open.
* **Pool deposit pause:** Blocks new LP deposits while keeping protective withdrawal controls separate.
* **Hourly LP processing pause:** Halts new epoch activation/funding while preserving pre-boundary cancellations and already-ready claims/refunds.
* **Degraded mode (automatic latch):** Automatically triggered if a terminal settlement reveals effective pool backing below worst-case live liability; blocks new trader risk, new LP deposits, and new LP withdrawal funding until solvency recovers and the owner explicitly clears the latch.

[![Plether Insights banner: Inspect live safety controls onchain — live pause flags and governance events at insights.plether.com/protocol](../.gitbook/assets/banners/insights-security-protocol.svg)](https://insights.plether.com/protocol)

### Self-custody and sponsorship boundaries

* Your connected owner wallet (or Privy embedded EOA) controls your Trading Account through its signature rules.
* Plether's self-hosted paymaster (`PletherKernelVerifyingPaymaster`) and bundler (Alto) can refuse gas sponsorship or go offline, **but they cannot forge your signature, alter signed calldata, or withdraw funds without your authorization**. You can also switch to **Pay with ETH** (paying gas from your Trading Account or owner wallet) at any time.
* Never share your seed phrase, private key, or passkey credentials. Official Plether support will never ask for them.

### Reporting issues

If you find a security vulnerability or an unexpected settlement outcome, preserve:

* Owner-wallet and Trading Account addresses
* Network (`Arbitrum One` or `Arbitrum Sepolia`) and exact timestamps
* UserOperation hash, transaction hashes, Order ID, or deposit/withdrawal reference
* Observed contract error or screenshot

For full risk disclosures, see [Full risk disclosures](../welcome/risks-you-should-understand-first.md) and [Deployments, contracts and live parameters](deployments-and-parameters.md).
