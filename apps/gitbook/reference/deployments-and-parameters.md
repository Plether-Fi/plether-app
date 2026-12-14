# Deployments, contracts and live parameters

> **Always verify the network, token and contract addresses before signing any transaction.**

The active Plether Perps DEX release is **Core v2.3.0** on **Arbitrum One** (`chainId: 42161`).

> **Mainnet vs. testnet web apps**
>
> * **Plether Perps DEX & LP Vaults (mainnet):** [app.plether.com](https://app.plether.com) on **Arbitrum One** (`chainId: 42161`), settling in canonical Paxos **Global Dollar (`USDG`)**.
> * **Plether Perps testnet:** [app.sepolia.plether.com](https://app.sepolia.plether.com) on **Arbitrum Sepolia** (`chainId: 421614`, Core `v2.2.0`), using six-decimal **MockUSDG** (no real-world value) for testing. Legacy Ethereum Spot markets are retired.

### Active release summary

| Field | Value |
| --- | --- |
| **Release version** | `v2.3.0` (schema 4, order interface 3) |
| **Network** | Arbitrum One (`chainId: 42161`) |
| **Release date** | `2026-12-08` (`phase: active`) |
| **Deployment block** | `531403016` (`2026-12-08 11:24 UTC`) |
| **Core source commit** | [`6000e59b3b1d951f3e5801edf466243346665955`](https://github.com/Plether-Fi/plether-core/commit/6000e59b3b1d951f3e5801edf466243346665955) |
| **Owner (3-of-5 Safe multisig)** | `0x715251c1e0f98955c982aa7b1EFc273c57Cc67CB` |
| **Protocol treasury & seed receiver** | `0x3b93F0045c2Bc988A011E78EF7EB444860FB6C19` |
| **Emergency guardian** | `0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B` |
| **AA profile** | `kernel-mainnet-direct-v1` (Kernel v4 / EntryPoint v0.9) |
| **Settlement token** | Global Dollar (`USDG`, 6 decimals, canonical Paxos USDG; EIP-3009 `receiveWithAuthorization` supported) |

You can also inspect the active contracts and your connected Owner Wallet / Trading Account addresses at any time via the **Build** link in the application footer.

[![Plether Insights banner: Verify live parameters and all 31 contracts — onchain risk parameters and verified contract manifest at insights.plether.com/protocol#contracts](../.gitbook/assets/banners/insights-deployments-protocol.svg)](https://insights.plether.com/protocol#contracts)

### Core contract addresses (Arbitrum One)

All 30 deployed Plether contracts (22 top-level plus 8 constructor-created children) have verified source on Arbiscan; the complete manifest including runtime code hashes is published in [`config/perps/arbitrum-one-v2.3.0.json`](https://github.com/Plether-Fi/plether-app/blob/master/config/perps/arbitrum-one-v2.3.0.json).

| Contract | Role | Address |
| --- | --- | --- |
| **USDG (`settlementToken`)** | 6-decimal canonical Paxos Global Dollar margin & settlement token | `0x004B506865409877C9fA29bfb1ebA929984B9bbC` |
| **MarginClearinghouse** | Holds trader Margin Account balances & reserves | `0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8` |
| **CfdEngine** | Core positions, margin, carry, VPI & claims | `0x8F21285D61A401aca4DB69e042f991Ac3bAEe602` |
| **HousePool** | Shared USDG liquidity pool & tranche waterfall | `0x128f195B92b50db1eEBCbBd249d5C5e946DCd786` |
| **SeniorVault (`psLP`)** | Senior LP ERC-4626/async tranche vault (9 decimals) | `0xD9EE316806F230DC687c97908844A1E765C58236` |
| **JuniorVault (`pjLP`)** | Junior LP ERC-4626/async tranche vault (9 decimals) | `0x28cb1A0a534302f4B63775467aC0b7188Cb506f3` |
| **PletherOracle** | 6-feed Pyth FX basket oracle | `0xe6f96A8Ef05aEe09Cc870D9Ebaff9D2874a81ca3` |
| **OrderRouter** | Delayed FIFO order commitment & execution | `0x485703D16fE36369c134dEe2A61c057733E7830f` |
| **OrderLifecycleBook** | Order timing, status & receipt storage | `0xE3452be7c1703c3f16fD80fCaEB61732F43bDAA6` |
| **CfdOrderAdmissionValidator** | Pre-trade open admission & slippage band validator | `0x4AD589648402968cE9Cd69beeEaA64e765052Fac` |
| **PositionProtectionBook** | Onchain TP/SL records & trigger accounting | `0x033A0af62C9EEf6C73bA96C64042aed73e10464F` |
| **CfdClosePreview** | Onchain close-settlement preview helper | `0x9f81525D840B1Cf071B46d53CA29Bd2c39728353` |
| **PerpsPublicLens** | Read-only lens for positions, orders, protocol status & LP queues | `0xf3871a2e8247515CC913aad682951Eb3f2A673FB` |
| **CfdEngineAccountLens** | Read-only lens for Margin Account snapshots, claims & withdrawable USDG | `0x17eC59e7284CB9fb17B5625153c6Af7f58708981` |
| **EmergencyPauseCoordinator** | Coordinated emergency pause control | `0xE54C24a0a8340DD4a2A9d3cc04Cc0bfcFfCF7386` |
| **Pyth** | External Pyth Network contract on Arbitrum One | `0xff1a0f4744e8582DF1aE09D5611b887B6a12925C` |

For step-by-step instructions on closing positions, settling claims, withdrawing Margin Account balances, and redeeming LP vault shares directly onchain without the hosted web app, see the [Direct onchain exit guide](onchain-exit-guide.md).

### Account Abstraction (Kernel v4) infrastructure

See [Account abstraction & Kernel v4](../how-plether-works/account-abstraction-and-kernel-v4.md) for deterministic derivation, gas payment modes, shared nonce lane and custody boundaries.

| Component | Version / Policy | Address |
| --- | --- | --- |
| **EntryPoint** | ERC-4337 v0.9 | `0x433709009b8330fda32311df1c2afa402ed8d009` |
| **KernelFactory** | `kernel-v4-uups` (index `0`, `kernel-mainnet-direct-v1`) | `0xa299a4efee7bbfb2ea5668b30218c45fff78356c` |
| **KernelUUPS Implementation** | ERC-7579 / UUPS proxy implementation | `0xc842fe2ac44046ae3cef033a16c67a9bc287cbd2` |
| **ECDSA Validator** | Kernel v4 root ECDSA validator | `0x439cde78158d8d5249395e40467b44182d57e4ec` |
| **PletherKernelVerifyingPaymaster** | Verifying paymaster (non-upgradeable, EntryPoint v0.9, Safe-owned) | `0x9eef397e778812e2aec79170605efcca40b5e4b5` |

### Plether Dollar Index Pyth feeds & reference rates

Each deployed `PletherOracle` fixes six Pyth FX feeds, their quote inversions, reference coefficients, and 8-decimal base reference prices:

| Component | Pyth Feed | Inverted | Reference Coefficient | Base Reference Rate (8 dec) | Pyth Feed ID |
| --- | --- | --- | --- | --- | --- |
| **EUR/USD** | `EUR/USD` | No | `57.6%` | `1.17500000` (`117500000`) | `0xa995d00bb36a63cef7fd2c287dc105fc8f3d93779f062f09551b0af3e81ec30b` |
| **JPY/USD** | `USD/JPY` | Yes | `13.6%` | `0.00638000` (`638000`) | `0xef2c98c804ba503c6a707e38be4dfbb16683775f195b091252bf24693042fd52` |
| **GBP/USD** | `GBP/USD` | No | `11.9%` | `1.34480000` (`134480000`) | `0x84c2dde9633d93d1bcad84e7dc41c9d56578b7ec52fabedc1f335d673df0a7c1` |
| **CAD/USD** | `USD/CAD` | Yes | `9.1%` | `0.72880000` (`72880000`) | `0x3112b03a41c910ed446852aacf67118cb1bec67b2cd0b9a214c58cc0eaa2ecca` |
| **SEK/USD** | `USD/SEK` | Yes | `4.2%` | `0.10860000` (`10860000`) | `0x8ccb376aa871517e807358d4e3cf0bc7fe4950474dbe6c9ffc21ef64e43fc676` |
| **CHF/USD** | `USD/CHF` | Yes | `3.6%` | `1.26100000` (`126100000`) | `0x0b1e3297e69f162877b577b0d6a47a0d63b2392bc8499e6540da4187a63e28f8` |

### Accounting decimals & canonical units

| Quantity | Precision | Notes |
| --- | --- | --- |
| **USDG (settlement assets)** | `6` decimals | `1 USDG = 1,000,000` atomic units |
| **Index / mark / execution price** | `8` decimals | Fixed settlement bounds `0.00` to `2.00` (`0` to `200,000,000`) |
| **Position size (`PLXY`)** | `18` decimals | Canonical lot quantum: **`100 PLXY`** (`10^20` raw units) |
| **LP Vault shares (`psLP`, `pjLP`)** | `9` decimals | Virtual shares offset: `1,000` |

### Deployment-time economic & risk parameters (Core v2.3.0)

> Risk parameters (other than the immutable `0.00–2.00` settlement range) can be updated via **72-hour timelocked** governance. Always treat live onchain reads and the in-app preview as authoritative.

#### Trading, margin & liquidation

| Parameter | Deployment Value | Notes |
| --- | --- | --- |
| **Initial margin rate** | `0.30%` (`30 bps`) | Protocol ceiling `333x`; UI caps normal leverage conservatively |
| **Maintenance margin rate (live)** | `0.10%` (`10 bps`) | Liquidatable when `positionEquity ≤ maintenanceMargin` |
| **Market-close (FAD) margin rate** | `2.00%` (`200 bps`) | Active Fri 16:50 NY – Sun 17:05 NY and scheduled market closures |
| **Minimum open notional** | `1,000 USDG` | Enforced on open/increase execution |
| **Minimum open slippage tolerance** | `0.05%` (`5 bps`) | Floor on finite open/increase slippage (UI presets cap at `1%`) |
| **Max pending orders per account** | `2` | Active queue entries per Trading Account |
| **Order execution window** | `30 seconds` | Order V3 review `submitBy`: `120s` (45s sign guard / 30s submit guard) |
| **Minimum order settlement delay** | `2 seconds` | Post-commit oracle observations must publish at least `2s` after commit |
| **Liquidation charge** | `0.10%` (`10 bps`, min `1.00 USDG`) | Split **50% keeper** (min `0.50 USDG`) / **50% LP pool** / **0% protocol** |

#### Fees, VPI, carry & oracle policy

| Parameter | Deployment Value | Notes |
| --- | --- | --- |
| **Protocol execution fee** | `0.04%` (`4 bps`) | Charged on executed contract notional (treasury-designated when cash-credited) |
| **Open / increase execution reward** | `0.01%` (`1 bp`), clamped `0.01–0.25 USDG` | Paid to order finalizer / cleaner |
| **Reduce / close execution reward** | `0 USDG` | Applies to voluntary closes and TP/SL closes |
| **TP/SL trigger reward** | `0.25 USDG` | Reserved from free USDG when protection is created |
| **Base annualized carry rate** | `5.00%` (`500 bps`) | Flat annual rate on full maximum-profit exposure (independent of margin or utilization) |
| **VPI factor (`k`)** | `0.01` (`1e16` WAD) | Quadratic skew curve |
| **Max directional skew ratio** | `40%` (`4e17` WAD) | Caps net directional exposure relative to pool depth |
| **Settlement solvency buffer** | `0.25%` (`25 bps`) | Applied to post-trade worst-case directional liability |
| **Frozen-close spread** | `0.50%` (`50 bps`) | Voluntary closes during `oracleFrozen` only; 100% LP-owned |
| **Max basket confidence ratio** | `0.25%` (`25 bps`) | Observations with wider uncertainty are rejected |
| **Adverse confidence multiplier** | `0.25×` (`2,500 bps`) | Applied to opens, live/FAD closes, and liquidations; waived on frozen voluntary closes |
| **Max component publish-time divergence** | `5 seconds` | All 6 Pyth FX feeds must align within 5s |
| **Max frozen oracle staleness** | `5 days` (`432,000s`) | Bounds stale pricing during FX closures |

#### Liquidity pool & tranche vaults

| Parameter | Deployment Value | Notes |
| --- | --- | --- |
| **LP epoch duration** | `1 hour` (`3,600s`) | Submission cutoff: **5 minutes** before each hour |
| **LP withdrawal cooldown** | `1 hour` (`3,600s`) | Starts at deposit activation; restarts on withdrawal cancellation or zero-value share return |
| **Max Senior exposure** | `40,000,000 USDG` | Absolute Senior capital cap |
| **Max Senior share** | `80.00%` (`8,000 bps`) | Governs Senior deposit cap and Junior withdrawal ratio |
| **Junior annual maintenance fee** | `0.00%` (`0 bps`) | Configurable via 72h timelock; when nonzero, collected via share issuance |
| **Frozen LP withdrawal surcharge** | Senior `0.25%` / Junior `0.75%` | Junior fees stay in Junior; Senior fees restore any Senior impairment up to HWM first, with the remainder routed to Junior (or `unassignedAssets` if no non-seed Junior shares remain); live onchain value is authoritative |
| **Governance timelock** | `72 hours` | Applies to pool risk, Junior fee, engine, and router parameter updates |

### Testnet deployment (Arbitrum Sepolia)

A separate testnet environment runs **Core v2.2.0** on **Arbitrum Sepolia** (`chainId: 421614`) at [app.sepolia.plether.com](https://app.sepolia.plether.com) using **MockUSDG** (no real-world value). See [`config/perps/arbitrum-sepolia-v2.2.0.json`](https://github.com/Plether-Fi/plether-app/blob/master/config/perps/arbitrum-sepolia-v2.2.0.json) for Sepolia contract addresses and hashes.
