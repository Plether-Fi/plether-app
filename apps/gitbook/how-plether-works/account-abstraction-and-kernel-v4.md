# Account abstraction & Kernel v4

Every Plether Perps trader operates through a dedicated ERC-4337 smart account — a **Plether Trading Account** — built on **ZeroDev Kernel v4** (ERC-7579) and **EntryPoint v0.9**, paired with Plether's self-hosted verifying paymaster (`PletherKernelVerifyingPaymaster`) and private **Alto** bundler[^bundler].

Separating the **owner signer** from the **Trading Account** lets Plether bundle multi-step trading actions atomically, sponsor network gas for eligible actions, and let traders switch seamlessly between sponsored gas and self-paid ETH without migrating positions, margin or order history.

> For the trader-facing UI walkthrough, activity statuses and recovery buttons, see [Gas-sponsored trading and your Plether Trading Account](../trading-on-plether-perps/gas-sponsored-trading-and-your-plether-trading-account.md). For independent off-app exits using `EntryPoint.handleOps`, see the [Direct onchain exit guide](../reference/onchain-exit-guide.md). **Vault LP** deposits and withdrawals do not use Kernel v4 — they execute directly from your owner wallet.

## Stack overview

Kernel v4 (`kernel-mainnet-direct-v1`) powers every Plether Perps Trading Account:

| Layer | Component | Role |
| --- | --- | --- |
| **Owner signer** | External EVM wallet or Privy embedded wallet (EOA) | Holds custody of signing credentials and authorizes every Trading Account operation |
| **Smart account** | ZeroDev **Kernel v4** (`KernelUUPS`, ERC-7579, `accountIndex = 0`) | Deterministic onchain address that owns Margin Account balances, positions, open orders, TP/SL rules and trader claims |
| **Root validator** | Kernel v4 **ECDSA Validator** | Verifies canonical low-`s` EIP-191 owner EOA signatures on UserOperations[^useroperation] against the deployed account |
| **Account factory** | `KernelFactory` (direct `deploy` initializer) | Deterministically derives and deploys counterfactual Trading Accounts on first use |
| **EntryPoint** | Canonical ERC-4337 **EntryPoint v0.9** | Validates UserOperations, enforces per-account nonces, settles gas prefunds and executes inner calls |
| **Bundler & paymaster** | Self-hosted **Alto** bundler + `PletherKernelVerifyingPaymaster` | Simulates, sponsors (when enabled and eligible) and relays Kernel UserOperations |

![Your owner wallet signs for one deterministic Kernel v4 Trading Account. Sponsored Alto relay and self-paid EntryPoint submission share the same account, positions and nonce lane.](../.gitbook/assets/diagrams/kernel-v4-architecture-and-gas-paths.svg)

## Deterministic derivation & first deployment

Each connected owner EOA maps to **one deterministic Trading Account** per deployment profile (`kernel-mainnet-direct-v1` on Arbitrum One):

* **Fixed derivation inputs:** The counterfactual address is derived from the owner EOA address, the pinned `KernelFactory`, the pinned `KernelUUPS` implementation, the root ECDSA validator initialization data and `accountIndex = 0`. The frontend, API gateway and Divisions registration all use the same derivation.
* **Counterfactual funding:** Because the address is known before deployment, a Trading Account can receive USDG margin funding or native ETH before its contract bytecode exists onchain.
* **Automatic first-operation deployment:** The account's first UserOperation includes `KernelFactory.deploy` initialization data so the smart account is deployed atomically alongside the first trading or margin action (whether gas is sponsored or paid in ETH).
* **Onchain attestation:** Before preparing or continuing after deployment, Plether verifies the account against pinned runtime code hashes across two independent RPC[^rpc] providers — checking the factory, EntryPoint, deployed proxy bytecode, ERC-1967 implementation slot (with empty beacon slot), root ECDSA validator and owner binding.

> **Initial signer requirement:** The initial Kernel v4 ECDSA profile supports external or Privy embedded EOAs — including **EIP-7702 delegated EOAs** (canonical 23-byte `0xef0100` delegation designators) whose wallet signs canonical 65-byte ECDSA signatures. Smart-contract wallets (such as Safe or Coinbase Smart Wallet) remain outside the initial ECDSA profile. For Privy embedded wallets, independent off-app execution via `EntryPoint.handleOps` requires exporting the embedded EOA private key.

## Gas payment modes on one account

All gas payment paths execute through the **same Kernel v4 Trading Account** and share the same positions, Margin Account, orders and EntryPoint nonce lane (`nonceKey = 0`).

In the hosted web app, the **Gas sponsorship** switch in **Trading Account activity** toggles between **Sponsored by Plether** *(default)* and **Pay from wallet**. Trading Account ETH relay via Alto is also supported at the gateway/protocol layer, and direct onchain `EntryPoint.handleOps` works independently of Plether's infrastructure:

| Path | Who pays network gas | Relayer & prompt path | Availability during outages |
| --- | --- | --- | --- |
| **Sponsored by Plether** *(web app default)* | `PletherKernelVerifyingPaymaster`, subject to allowlist, rate limits and gas budgets | 1 signature prompt → Plether gateway → self-hosted **Alto** bundler → `EntryPoint v0.9` | Paused if paymaster, gateway or Alto is unavailable |
| **Pay from wallet** *(web app non-sponsored toggle)* | Connected owner wallet pays outer transaction gas in Arbitrum One ETH | 2 wallet prompts: sign zero-fee Kernel UserOp, then send `EntryPoint.handleOps` directly from owner EOA | Survives paymaster, Alto and unplanned gateway outages (falls back to compiled pins + direct onchain verification; respects explicit operator soft kill-switch) |
| **Pay with ETH (via Alto)** *(gateway/protocol mode)* | Trading Account native ETH and/or `EntryPoint v0.9` ETH deposit (empty paymaster fields) | 1 signature prompt → Plether gateway → self-hosted **Alto** bundler → `EntryPoint v0.9` | Survives paymaster pause; requires gateway & Alto |
| **Direct onchain `EntryPoint.handleOps`** *(off-app exit)* | Owner wallet pays outer transaction gas directly via your own RPC/script | Owner signs zero-fee Kernel UserOp and broadcasts `EntryPoint.handleOps` directly | **Always available** — bypasses web app, gateway, paymaster and Alto (see [Direct onchain exit guide](../reference/onchain-exit-guide.md)) |

### ERC-7579 execution & sponsored authorization

Kernel v4 executes Trading Account actions through ERC-7579 `execute(bytes32 mode, bytes executionData)` using either **single-call** (`0x00`) or **atomic batch** (`0x01`) mode:

* **Atomic 2-call and 3-call batches:**
  * **Deposit margin (from owner wallet, gasless EIP-3009):** `USDG.receiveWithAuthorization` (pulling canonical USDG from the owner wallet into the Trading Account) → `USDG.approve` → `MarginClearinghouse.depositMargin`
  * **Deposit margin (from Trading Account USDG):** `USDG.approve` → `MarginClearinghouse.depositMargin`
  * **Withdraw margin:** `MarginClearinghouse.withdrawMargin` → `USDG.transfer` to the verified owner wallet
* **Single calls:** Open/increase and reduce/close orders (`OrderRouter`), add position margin and settle trader claim (`CfdEngine`), and TP/SL set/edit/remove, protected open, and cancel-protection-and-close (`PositionProtectionBook`).

When **Sponsored by Plether** is active, the gateway decodes the outer Kernel calldata into these inner Perps calls and verifies every target, selector, argument bound and recipient against the strict allowlist with **zero native ETH value**. Withdrawing spare native ETH or residual `EntryPoint v0.9` deposits back to the owner wallet is **not gas-sponsored** and requires ETH mode.

If simulation, dual-RPC account attestation and sponsorship budget checks pass, Plether signs a short-lived KMS-backed paymaster authorization bound to the exact chain, EntryPoint, sender, nonce, gas caps, account code hash, validity window and calldata. An operation prepared in one gas mode cannot be replayed in another; changing the **Gas sponsorship** switch invalidates any unsigned review so the user always signs exact, verified terms.

## Trust boundaries & immutability

| Party | Can do | Cannot do |
| --- | --- | --- |
| **Owner wallet** | Authorize Trading Account operations, switch gas modes at any time, submit directly via `EntryPoint.handleOps`, withdraw spare ETH and eligible USDG | Bypass Perps solvency, margin or oracle rules |
| **Plether paymaster & gateway** | Decide whether to sponsor gas, enforce per-account/global sponsorship budgets, pause sponsorship issuance | Forge owner signatures, modify signed call data, redirect withdrawals away from the verified owner or block direct onchain `EntryPoint.handleOps` exits |
| **Permissionless keepers** | Finalize committed FIFO[^fifo] orders with eligible Pyth observations, trigger armed TP/SL exits, liquidate under-margined positions | Submit voluntary orders on your behalf or move free Margin Account funds |

### Core immutability & Trading Account custody

Core Perps contracts and `PletherKernelVerifyingPaymaster` are **non-upgradeable**. Each Trading Account is a **ZeroDev Kernel v4 (`KernelUUPS`)** ERC-7579 smart account controlled solely by its owner wallet — Plether holds no admin key or upgrade authority over user Trading Accounts (see [Security, audits and governance](../reference/security-and-governance.md#immutability-boundaries)).

* **Pinned profile requirement:** Before preparing, sponsoring or relaying an operation, the app and gateway verify that the Trading Account's proxy bytecode, ERC-1967 implementation (`KernelUUPS`), empty beacon slot, root validator (`ECDSA Validator`) and owner binding match the active deployment profile (`kernel-mainnet-direct-v1`). **User-initiated UUPS upgrades, root-validator swaps or custom modules outside this pinned profile are unsupported** — modifying the account causes Plether's app and gateway to reject operations for it, leaving direct onchain interaction as the only path.
* **Owner-key custody risk:** Because the owner wallet holds full root authority over the UUPS proxy, compromising the owner wallet allows an attacker to drain or upgrade the Trading Account.

## Shared nonce lane, gas accounting & operation recovery

Because a single Trading Account can switch freely between sponsored, Pay-from-wallet and Alto ETH-paid submissions, execution integrity depends on strict nonce and receipt accounting:

* **Single shared nonce lane (`nonceKey = 0`):** All gas modes use EntryPoint nonce key `0`, preventing competing concurrent transactions from executing out of order across tabs or payment modes.
* **Alto ETH-paid EntryPoint prefund vs. Pay-from-wallet outer tx gas:**
  * For **Alto ETH-paid operations** (no paymaster), `EntryPoint v0.9` charges the Trading Account up to:

```text
Max EntryPoint ETH prefund = (verificationGasLimit + callGasLimit + preVerificationGas) × maxFeePerGas
```

  * For **Pay from wallet** (and direct off-app `EntryPoint.handleOps`), the inner UserOperation sets `maxFeePerGas = 0` and `preVerificationGas = 0`, so EntryPoint collects **zero** prefund from the Trading Account. Instead, your owner wallet pays standard Arbitrum EIP-1559 gas (L2 execution + L1 data posting) on the outer `EntryPoint.handleOps` transaction.
* **Trading Account ETH vs. EntryPoint ETH deposit:** Unused prefund from an Alto ETH-paid operation can remain credited inside your account's **EntryPoint v0.9 deposit** rather than returning as raw native ETH. **Trading Account activity** displays both balances separately from Perps USDG margin and lets the owner withdraw spare native ETH and residual EntryPoint deposit back to the verified owner wallet in ETH mode (not gas-sponsored). An Alto ETH-paid withdrawal must leave enough ETH to cover its own prefund, whereas **Pay from wallet** pays gas from the owner EOA and can sweep the balance cleanly.
* **Inclusion ≠ order execution:** Confirming a Kernel UserOperation on `EntryPoint v0.9` means your order **commit** (or margin/TP-SL action) succeeded onchain. Order pricing and finalization still happen in a separate permissionless keeper[^keeper] transaction once the next eligible post-commit Pyth observation publishes (see [How orders execute](how-orders-execute.md)).
* **Durable recovery & cancellation:** Pending operations are tracked in a browser journal and verified against canonical `EntryPoint v0.9` events:
  * **Check status:** Queries canonical onchain inclusion before allowing a new conflicting attempt.
  * **Resend:** Re-broadcasts the exact already-signed UserOperation while its quote and order deadline remain valid.
  * **Cancel with ETH (Alto ETH mode):** Submits an owner-signed, fee-bumped no-op replacement on the same nonce to clear a stuck pending operation.
  * **Speed up / cancel outer tx (Pay from wallet):** Managed directly in your connected owner wallet on the outer `EntryPoint.handleOps` transaction.

## Pinned contracts & live telemetry

The five pinned Arbitrum One Kernel v4 addresses (`EntryPoint v0.9`, `KernelFactory`, `KernelUUPS`, `ECDSA Validator` and `PletherKernelVerifyingPaymaster`) are listed in [Deployments, contracts and live parameters](../reference/deployments-and-parameters.md#account-abstraction-kernel-v4-infrastructure).

[![Plether Insights banner: Inspect live Kernel v4 Trading Accounts — deployed smart accounts, sponsored versus ETH gas split, and live EntryPoint v0.9 operations at insights.plether.com/trading-accounts](../.gitbook/assets/banners/insights-kernel-trading-accounts.svg)](https://insights.plether.com/trading-accounts)

[^bundler]: A service that packages ERC-4337 UserOperations and submits them to EntryPoint for onchain inclusion.
[^useroperation]: A signed ERC-4337 smart-account instruction verified and executed through EntryPoint.
[^rpc]: Remote Procedure Call, an interface used to read state from and broadcast transactions to a blockchain node.
[^fifo]: First in, first out; committed Perps orders are finalized in commitment sequence.
[^keeper]: A permissionless actor or bot that submits order-finalization, TP/SL-trigger or liquidation transactions.
