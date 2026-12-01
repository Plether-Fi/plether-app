# Account abstraction & Kernel v4

Every Plether Perps trader operates through a dedicated ERC-4337 smart account — a **Plether Trading Account** — built on **ZeroDev Kernel v4** (ERC-7579) and **EntryPoint v0.9**, paired with Plether's self-hosted verifying paymaster (`PletherKernelVerifyingPaymaster`) and private **Alto** bundler[^bundler].

Separating the **owner signer** from the **Trading Account** lets Plether bundle multi-step trading actions atomically, sponsor network gas for eligible actions, and let traders switch seamlessly between sponsored gas and self-paid ETH without migrating positions, margin or order history.

> For the trader-facing UI walkthrough, activity statuses and recovery buttons, see [Gas-sponsored trading and your Plether Trading Account](../trading-on-plether-perps/gas-sponsored-trading-and-your-plether-trading-account.md). **Vault LP** deposits and withdrawals do not use Kernel v4 — they execute directly from your owner wallet.

## Stack overview

Kernel v4 (`kernel-sepolia-direct-v1`) is the sole active account-abstraction stack for Plether Perps; legacy SimpleAccount (EntryPoint v0.8) support has been retired.

| Layer | Component | Role |
| --- | --- | --- |
| **Owner signer** | External EVM wallet or Privy embedded wallet (EOA) | Holds custody of signing credentials and authorizes every Trading Account operation |
| **Smart account** | ZeroDev **Kernel v4** (`KernelUUPS`, ERC-7579, `accountIndex = 0`) | Deterministic onchain address that owns Margin Account balances, positions, open orders, TP/SL rules and trader claims |
| **Root validator** | Kernel v4 **ECDSA Validator** | Verifies owner EOA signatures on UserOperations[^useroperation] against the deployed account |
| **Account factory** | `KernelFactory` (direct `deploy` initializer) | Deterministically derives and deploys counterfactual Trading Accounts on first use |
| **EntryPoint** | Canonical ERC-4337 **EntryPoint v0.9** | Validates UserOperations, enforces per-account nonces, settles gas prefunds and executes inner calls |
| **Bundler & paymaster** | Self-hosted **Alto** bundler + `PletherKernelVerifyingPaymaster` | Simulates, sponsors (when enabled and eligible) and relays Kernel UserOperations |

## Deterministic derivation & first deployment

Each connected owner EOA maps to **one deterministic Trading Account** per deployment profile (`kernel-sepolia-direct-v1` on Arbitrum Sepolia):

* **Fixed derivation inputs:** The counterfactual address is derived from the owner EOA address, the pinned `KernelFactory`, the pinned `KernelUUPS` implementation, the root ECDSA validator initialization data and `accountIndex = 0`. The frontend, API gateway, testnet faucet and Divisions registration all use the same derivation.
* **Counterfactual funding:** Because the address is known before deployment, a Trading Account can receive USDG margin funding or native ETH before its contract bytecode exists onchain.
* **Automatic first-operation deployment:** The account's first UserOperation includes `KernelFactory.deploy` initialization data so the smart account is deployed atomically alongside the first trading or margin action (whether gas is sponsored or paid in ETH).
* **Onchain attestation:** Before preparing or continuing after deployment, Plether verifies the account against pinned runtime code hashes across two independent RPC[^rpc] providers — checking the factory, EntryPoint, deployed proxy implementation, root ECDSA validator and owner binding.

> **Initial signer requirement:** The initial Kernel v4 ECDSA profile requires an external or Privy embedded EOA with empty code. Contract wallets and delegated owners are outside the initial ECDSA profile.

## Three gas payment modes on one account

All three payment modes execute through the **same Kernel v4 Trading Account** and share the same positions, Margin Account, orders and EntryPoint nonce lane:

| Mode | Who pays network gas | Relayer path | Survives paymaster pause? |
| --- | --- | --- | --- |
| **Sponsored by Plether** *(default)* | `PletherKernelVerifyingPaymaster`, subject to allowlist, rate limits and gas budgets | Signed Kernel UserOp → Plether gateway → self-hosted **Alto** bundler → `EntryPoint v0.9` | No — falls back to ETH modes |
| **Pay with ETH (via Alto)** | Trading Account native ETH and/or `EntryPoint v0.9` ETH deposit (empty paymaster fields) | Signed Kernel UserOp → Plether gateway → self-hosted **Alto** bundler → `EntryPoint v0.9` | **Yes** |
| **Pay from wallet (direct `EntryPoint.handleOps`)** | Connected owner wallet pays outer transaction gas in Arbitrum Sepolia ETH | Owner signs zero-fee Kernel UserOp and submits `EntryPoint.handleOps` directly from their EOA | **Yes** — also bypasses Alto bundler |

### How sponsored authorization works

When **Sponsored by Plether** is active, the gateway decodes the Kernel outer call data into the inner Perps calls and verifies every call against the strict allowlist (deposit margin, open/increase, reduce/close, add position margin, set/edit/remove TP/SL, settle trader claim, and owner-bound withdrawals) with **zero native value**.

If simulation, account attestation and budget checks pass, Plether signs a short-lived KMS-backed paymaster authorization bound to the exact chain, EntryPoint, sender, nonce, gas caps, validity window and call data. An operation prepared in one gas mode cannot be replayed in another; changing the gas toggle invalidates any unsigned review so the user always signs exact, verified terms.

## Trust boundaries & immutability

| Party | Can do | Cannot do |
| --- | --- | --- |
| **Owner wallet** | Authorize Trading Account operations, switch gas modes at any time, submit directly via `EntryPoint.handleOps`, withdraw spare ETH and eligible USDG | Bypass Perps solvency, margin or oracle rules |
| **Plether paymaster & gateway** | Decide whether to sponsor gas, enforce per-account/global sponsorship budgets, pause sponsorship issuance | Forge owner signatures, modify signed call data, redirect withdrawals away from the verified owner or block self-paid `EntryPoint.handleOps` exits |
| **Permissionless keepers** | Finalize committed FIFO[^fifo] orders with eligible Pyth observations, trigger armed TP/SL exits, liquidate under-margined positions | Submit voluntary orders on your behalf or move free Margin Account funds |

### Testnet UUPS upgradeability vs. mainnet policy

Core Perps contracts are **non-upgradeable**. On **Arbitrum Sepolia**, however, the Kernel v4 Trading Account uses an upgradeable **UUPS proxy** (`KernelUUPS`) for testnet iteration and does not yet satisfy Plether's production immutability requirements. Production mainnet sponsorship is gated separately on satisfying Plether's account immutability or irreversible upgrade-locking policy alongside independent security review.

## Shared nonce lane, ETH prefund & operation recovery

Because a single Trading Account can switch freely between sponsored, Alto ETH-paid and wallet-paid submissions, execution integrity depends on strict nonce and receipt accounting:

* **Single shared nonce lane (`nonceKey = 0`):** All three gas modes use EntryPoint nonce key `0`, preventing competing concurrent transactions from executing out of order across tabs or payment modes.
* **EntryPoint v0.9 ETH prefund:** For self-paid operations (no paymaster), the maximum network gas charge is:

```text
Max ETH prefund = (verificationGasLimit + callGasLimit + preVerificationGas) × maxFeePerGas
```

* **Trading Account ETH vs. EntryPoint ETH deposit:** Unused prefund from an ETH-paid operation can remain credited inside your account's **EntryPoint v0.9 deposit** rather than returning as raw native ETH. **Trading Account activity** displays both balances separately from Perps USDG margin and lets the owner withdraw spare native ETH and residual EntryPoint deposit back to the verified owner wallet.
* **Inclusion ≠ order execution:** Confirming a Kernel UserOperation on `EntryPoint v0.9` means your order **commit** (or margin/TP-SL action) succeeded onchain. Order pricing and finalization still happen in a separate permissionless keeper[^keeper] transaction once the next eligible post-commit Pyth observation publishes (see [How orders execute](how-orders-execute.md)).
* **Durable recovery & cancellation:** Pending operations are tracked in a browser journal and verified against canonical `EntryPoint v0.9` events:
  * **Check status:** Queries canonical onchain inclusion before allowing a new conflicting attempt.
  * **Resend:** Re-broadcasts the exact already-signed UserOperation while its quote and order deadline remain valid.
  * **Cancel with ETH (Alto ETH mode):** Submits an owner-signed, fee-bumped no-op replacement on the same nonce to clear a stuck pending operation.
  * **Speed up / cancel outer tx (Pay from wallet):** Managed directly in your connected owner wallet on the outer `EntryPoint.handleOps` transaction.

## Pinned contracts & live telemetry

The five pinned Arbitrum Sepolia Kernel v4 addresses (`EntryPoint v0.9`, `KernelFactory`, `KernelUUPS`, `ECDSA Validator` and `PletherKernelVerifyingPaymaster`) are listed in [Deployments, contracts and live parameters](../reference/deployments-and-parameters.md#account-abstraction-kernel-v4-infrastructure).

[![Plether Insights banner: Inspect live Kernel v4 Trading Accounts — deployed smart accounts, sponsored versus ETH gas split, and live EntryPoint v0.9 operations at insights.plether.com/trading-accounts](../.gitbook/assets/banners/insights-kernel-trading-accounts.svg)](https://insights.plether.com/trading-accounts)

[^bundler]: A service that packages ERC-4337 UserOperations and submits them to EntryPoint for onchain inclusion.
[^useroperation]: A signed ERC-4337 smart-account instruction verified and executed through EntryPoint.
[^rpc]: Remote Procedure Call, an interface used to read state from and broadcast transactions to a blockchain node.
[^fifo]: First in, first out; committed Perps orders are finalized in commitment sequence.
[^keeper]: A permissionless actor or bot that submits order-finalization, TP/SL-trigger or liquidation transactions.
