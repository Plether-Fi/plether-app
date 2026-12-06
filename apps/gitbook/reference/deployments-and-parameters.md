# Deployments, contracts and live parameters

> **Always verify the network, token and contract addresses before signing any transaction.**

The active Plether Perps DEX release is **Core v2.2.0** on **Arbitrum Sepolia**.

> **Mainnet vs. testnet web apps**
>
> * **Plether Perps DEX & LP Vaults (testnet):** [app.sepolia.plether.com](https://app.sepolia.plether.com) on **Arbitrum Sepolia** (`chainId: 421614`), using six-decimal **MockUSDG** (no real-world value).
> * **Legacy Spot app (Ethereum mainnet):** [app.plether.com](https://app.plether.com) currently defaults to the legacy Ethereum `/spot` interface (`plDXY-BULL` / `plDXY-BEAR` in USDC). Perps and Vaults are not live on mainnet yet.

### Active release summary

| Field | Value |
| --- | --- |
| **Release version** | `v2.2.0` (schema 4, order interface 3) |
| **Network** | Arbitrum Sepolia (`chainId: 421614`) |
| **Release date** | `2026-12-06` (`phase: deployed`) |
| **Deployment block** | `335578872` (`2026-12-06 20:24:44 UTC`) |
| **Core source commit** | `39632b624678a74c5e5644232419ac927359107a` |
| **AA profile** | `kernel-sepolia-direct-v1` (Kernel v4 / EntryPoint v0.9) |
| **Settlement token** | Mock USDG (`USDG`, 6 decimals, mock test token; no EIP-3009) |

You can also inspect the active contracts and your connected Owner Wallet / Trading Account addresses at any time via the **Build** link in the application footer.

[![Plether Insights banner: Verify live parameters and all 31 contracts — onchain risk parameters and verified contract manifest at insights.plether.com/protocol#contracts](../.gitbook/assets/banners/insights-deployments-protocol.svg)](https://insights.plether.com/protocol#contracts)

### Core contract addresses (Arbitrum Sepolia)

| Contract | Role | Address |
| --- | --- | --- |
| **MockUSDG (`settlementToken`)** | 6-decimal test margin & settlement token | `0x7dD0D115cC2dd69cB5De0BDe6e12B34c487D9E1D` |
| **MarginClearinghouse** | Holds trader Margin Account balances & reserves | `0x1b9A4F19D86746210f58DFA5b60BE7b938B1747f` |
| **CfdEngine** | Core positions, margin, carry, VPI & claims | `0x422A73695C068794d9517357e054e590f36b3617` |
| **HousePool** | Shared USDG liquidity pool & tranche waterfall | `0xbC989D4110C10155e9a07C33374480fE61Ca66bF` |
| **SeniorVault (`psLP`)** | Senior LP ERC-4626/async tranche vault (9 decimals) | `0xA904a477cb0f34F6e65ed8daA115725106C8d130` |
| **JuniorVault (`pjLP`)** | Junior LP ERC-4626/async tranche vault (9 decimals) | `0xCd50583F91C6017Dda73Bf422329611223283BA0` |
| **PletherOracle** | 6-feed Pyth FX basket oracle | `0x2745e61Dbd1d14DFa69345449A4BD0B057d3674C` |
| **OrderRouter** | Delayed FIFO order commitment & execution | `0x3c1FD71b95EDc38263D4fF6E592D35AC4A93f8Df` |
| **OrderLifecycleBook** | Order timing, status & receipt storage | `0x7e9FEfeC65b686168f8338731038A8aBf3d90278` |
| **CfdOrderAdmissionValidator** | Pre-trade open admission & slippage band validator | `0x0a2a21242C7680dBDA90614aDefD3495989c4B27` |
| **PositionProtectionBook** | Onchain TP/SL records & trigger accounting | `0xa59fca09C5c0267049612515CBea103b7c0DC9E2` |
| **CfdClosePreview** | Onchain close-settlement preview helper | `0xBF30D69433fb22f0318410A3b14eDEc32f727b6a` |
| **PerpsPublicLens** | Read-only lens for positions, orders, protocol status & LP queues | `0xbF13790F6F8987a0B93E5d8Cc6A276F44446c42d` |
| **CfdEngineAccountLens** | Read-only lens for Margin Account snapshots, claims & withdrawable USDG | `0xD8F8796E09366D175c13AAeAC1f1a8f14E993B66` |
| **EmergencyPauseCoordinator** | Coordinated emergency pause control | `0x06Dc33Ac30335E14E01D89d1893D48DD438d50Ba` |
| **Pyth** | External Pyth Network contract on Arbitrum Sepolia | `0x0B73614636C855Bf23F342F307FB981A3e47f42B` |

For step-by-step instructions on closing positions, settling claims, withdrawing Margin Account balances, and redeeming LP vault shares directly onchain without the hosted web app, see the [Direct onchain exit guide](onchain-exit-guide.md).

### Account Abstraction (Kernel v4) infrastructure

See [Account abstraction & Kernel v4](../how-plether-works/account-abstraction-and-kernel-v4.md) for deterministic derivation, gas payment modes, shared nonce lane and custody boundaries.

| Component | Version / Policy | Address |
| --- | --- | --- |
| **EntryPoint** | ERC-4337 v0.9 | `0x433709009b8330fda32311df1c2afa402ed8d009` |
| **KernelFactory** | `kernel-v4-uups` (index `0`, `kernel-sepolia-direct-v1`) | `0xa299a4efee7bbfb2ea5668b30218c45fff78356c` |
| **KernelUUPS Implementation** | ERC-7579 / UUPS proxy implementation (testnet-only) | `0xc842fe2ac44046ae3cef033a16c67a9bc287cbd2` |
| **ECDSA Validator** | Kernel v4 root ECDSA validator | `0x439cde78158d8d5249395e40467b44182d57e4ec` |
| **PletherKernelVerifyingPaymaster** | Verifying paymaster (non-upgradeable, EntryPoint v0.9) | `0x9ff288e30489c4e29b13d6ba960612b5d6db8d50` |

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
| **Position size (`plDXY`)** | `18` decimals | Canonical lot quantum: **`100 plDXY`** (`10^20` raw units) |
| **LP Vault shares (`psLP`, `pjLP`)** | `9` decimals | Virtual shares offset: `1,000` |

### Deployment-time economic & risk parameters (Core v2.2.0)

> Risk parameters (other than the immutable `0.00–2.00` settlement range) can be updated via **72-hour timelocked** governance. Always treat live onchain reads and the in-app preview as authoritative.

#### Trading, margin & liquidation

| Parameter | Deployment Value | Notes |
| --- | --- | --- |
| **Initial margin rate** | `0.30%` (`30 bps`) | Protocol ceiling `333x`; UI caps normal leverage conservatively |
| **Maintenance margin rate (live)** | `0.10%` (`10 bps`) | Liquidatable when `positionEquity ≤ maintenanceMargin` |
| **Market-close (FAD) margin rate** | `2.00%` (`200 bps`) | Active Fri 16:50 NY – Sun 17:05 NY and scheduled market closures |
| **Minimum open notional** | `1,000 USDG` | Enforced on open/increase execution |
| **Minimum open slippage tolerance** | `0.05%` (`5 bps`) | Floor on finite open/increase slippage (`Infinity` / `Market` still allowed) |
| **Max pending orders per account** | `5` | Active queue entries per Trading Account |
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
| **Frozen LP withdrawal surcharge** | Senior `0.25%` / Junior `0.75%` | Retained inside the respective tranche; live onchain value is authoritative |
| **Governance timelock** | `72 hours` | Applies to pool risk, Junior fee, engine, and router parameter updates |
