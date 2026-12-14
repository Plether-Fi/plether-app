# Gas-sponsored trading and your Plether Trading Account

Plether Perps uses a dedicated ERC-4337 smart account for trading — your **Plether Trading Account** — built on **Kernel v4** (ERC-7579) and **EntryPoint v0.9**, paired with Plether's self-hosted verifying paymaster (`PletherKernelVerifyingPaymaster`) and bundler[^bundler]. Your connected wallet (or Privy embedded sign-in wallet) is the owner and signature surface; the derived Trading Account is the onchain address that submits trading operations and holds all positions, orders, margin and claims.

Plether sponsors network gas for eligible Trading Account operations by default, subject to availability and policy limits. If sponsorship is unavailable or you prefer to self-fund gas, you can switch **Gas sponsorship** off in **Trading Account activity** to use **Pay from wallet** (your owner wallet submits `EntryPoint.handleOps` directly in Arbitrum One ETH; Alto ETH-paid relay from Trading Account ETH is also supported at the protocol/gateway layer). For the underlying smart-account architecture, derivation and trust boundaries, see [Account abstraction & Kernel v4](../how-plether-works/account-abstraction-and-kernel-v4.md).

> Gas sponsorship covers **network gas only**. Protocol execution fees (`0.04%`), VPI[^vpi], carry[^carry], opening-order execution rewards (`0.01–0.25 USDG`), TP/SL trigger reserves (`0.25 USDG`) and the `50 bps`[^bps] frozen-close spread remain USDG[^usdg] costs. **Vault LP actions** are separate: they execute directly from your owner wallet and require Arbitrum One ETH for gas.

## Sign-in methods, owner wallet and Trading Account

You can connect using **email, Google or Passkey** (via Privy embedded wallets) or an **external EVM wallet** (MetaMask, Rabby, WalletConnect and compatible wallets). In every case, your connected EOA is the owner of one deterministic Trading Account:

| Term | Role |
| --- | --- |
| **Owner wallet** | The connected wallet (embedded or external) that authorizes Trading Account actions via signatures |
| **Trading Account** | Your separate ERC-4337 smart-account address that owns positions, pending orders, Margin Account state, tokens and trader claims |
| **Margin Account** | Plether's internal USDG ledger for that Trading Account (not a separate address) |

```text
Owner wallet:     0xOwner...
Trading Account:  0xTrading...
```

Protocol state belongs strictly to the Trading Account address. Connecting a different owner wallet derives a different Trading Account with separate balances and positions. Open **Trading Account activity** (the round activity button beside your connected wallet) to copy either address or open it in a block explorer.

![The owner wallet signs for the distinct Trading Account. Protocol positions, orders, protection, margin and claims are keyed to that Trading Account.](../.gitbook/assets/diagrams/wallet-trading-account-ownership.svg)

## First-time Trading Account deployment

Your Kernel v4 Trading Account is deployed automatically on its first Trading Account operation. After inclusion, the app verifies the deployed proxy implementation, root ECDSA validator, and owner binding onchain before continuing.

## Which actions Plether sponsors

| Sponsored action | What the Trading Account executes |
| --- | --- |
| **Deposit margin** | Atomically approves and deposits an exact amount of Trading Account USDG into the Margin Account |
| **Open or increase** | Commits a risk-increasing order to the global FIFO[^fifo] queue |
| **Reduce or close** | Commits a risk-reducing order to the global FIFO queue (**zero USDG keeper execution reward**) |
| **Add position margin** | Assigns free Margin Account USDG to an existing position |
| **Set, edit or remove TP/SL** | Manages position protection triggers onchain (when enabled for the deployment) |
| **Settle a trader claim** | Credits a serviceable claim balance to the Margin Account |
| **Withdraw margin** | Atomically withdraws eligible USDG and transfers the exact amount to the verified owner wallet |

All sponsored calls send zero native value. Plether's verifying paymaster validates the Trading Account, verified owner and exact allowlisted call data before signing sponsorship. Arbitrary contract calls and unrelated token transfers are rejected.

### Commitment sponsorship vs keeper execution

Gas sponsorship covers the operation that **commits** an order or sets a TP/SL rule. Separate permissionless keeper[^keeper] transactions later execute orders with Pyth oracle[^oracle] data, trigger armed TP/SL exits or clean up expired orders.

In the sponsored web interface:

* Your wallet is never asked to finalize an order or clean up an expired order, and never pays native gas or Pyth update fees for keeper processing.
* **Opens and increases** reserve an opening-order execution reward (`1 bp`, clamped `0.01–0.25 USDG`) paid to the keeper that executes, terminally fails or cleans up the order (funded queued opens remain in FIFO if an existing position is liquidated).
* **Reductions and full closes** (including TP/SL closes) have **zero USDG execution reward**. Committing a close reserves no execution reward, though carry still checkpoints from active position margin first, then eligible free USDG, and TP/SL separately reserves `0.25 USDG` for triggering the protection.
* Expired rows under **Open Orders** display **Keeper cleanup in progress** / **Keeper processing** rather than a manual **Clean Up** button.

## What you sign

For each eligible action, the app prepares the UserOperation[^useroperation], obtains paymaster data from Plether's sponsorship endpoint and asks your owner wallet to sign the authorization hash. Before signing, verify the network, owner wallet, Trading Account, action, USDG amount and (for withdrawals) recipient.

Signing is offchain and costs no gas. The paymaster and bundler can relay your signed operation, but they cannot forge your signature or alter the call data.

![Prepare the Kernel v4 action, request paymaster data (or an ETH gas quote) before the owner signs. Then submit the signed operation and verify the result.](../.gitbook/assets/diagrams/authorization-and-gas-sponsorship.svg)

## Funding, deposits and withdrawals

* **Depositing USDG on Arbitrum One (no ETH needed):** Select **Deposit** under **Margin Account**. **Available to deposit** combines Trading Account and owner-wallet USDG. Canonical Paxos USDG on Arbitrum One supports EIP-3009 (`receiveWithAuthorization`), letting your owner wallet sign a gasless authorization alongside the sponsored deposit batch so no Arbitrum One ETH is required. If your Trading Account already holds enough USDG, one atomic sponsored batch approves and deposits it.
* **Swapping or bridging other stablecoins:** Inside **Deposit**, you can also swap Arbitrum stablecoins (`USDC`, `USDT`, `DAI`, `USDe`, `USDS`) or bridge stablecoins from supported EVM chains, Solana, or Tron into Arbitrum One USDG. *(Origin-chain transactions require gas on the source chain.)*
* **Withdrawing to your owner wallet:** Select **Withdraw** and enter an amount up to **Withdrawable**. One atomic sponsored batch withdraws the USDG from the Margin Account to the Trading Account and transfers that exact amount to your verified owner wallet. The paymaster rejects any withdrawal targeting a different recipient or mismatched amount.

![Review the free amount and verified owner recipient, prepare sponsorship, sign and confirm. Withdrawal remains subject to onchain account-health and balance checks.](../.gitbook/assets/diagrams/sponsored-withdrawal-flow.svg)

## Trading Account activity, Gas sponsorship and operation recovery

Open **Trading Account activity** from the round activity button beside your connected wallet to inspect:

1. **Account addresses, Gas sponsorship and ETH balance:** View both your Owner wallet and Trading Account addresses, toggle **Gas sponsorship** between **Sponsored by Plether** and **Pay from wallet**, and top up or withdraw spare Trading Account ETH / EntryPoint deposits (ETH recovery requires Gas sponsorship turned off).
2. **Operation history and live statuses:** Inspect UserOperation hashes, transaction hashes and live statuses:

| Activity label | Meaning |
| --- | --- |
| **Preparing** | Building the Kernel v4 operation, estimating gas and requesting paymaster or fee quote |
| **Confirm in wallet** | Waiting for your owner-wallet signature |
| **Submitting** | Relaying the signed UserOperation to the bundler (or submitting directly via your owner wallet) |
| **Pending onchain** | Waiting for an inclusion receipt (separate from delayed order execution) |
| **Confirmed** | The Trading Account operation succeeded onchain |
| **Failed onchain** | The included smart-account execution reverted |
| **Dropped / Expired** | The operation expired or was not included within its validity window |
| **Cancelled** | A replacement ETH-paid cancellation superseded the pending operation |
| **Failed** | Preparation, sponsorship or submission did not complete |

3. **Trading status (collapsible live monitor):** Check the health of Plether's offchain execution services directly inside the modal — **Bundler executors**, **Trade keeper**, **Oracle updater**, **Liquidation worker**, **Protection worker** and **LP settlement**.
4. **Local operation recovery:** Pending Kernel v4 operations are persisted in your browser journal. If your session refreshes or a submission outcome is unclear, **Trading Account activity** provides explicit recovery actions:
   * **Check status:** Re-query bundler and onchain EntryPoint v0.9 inclusion state before submitting anything new.
   * **Resend signed operation:** Re-relay an already signed operation while its quote and order deadline remain valid.
   * **Cancel with ETH (ETH-mode gateway ops):** Sign a replacement no-op self-call with a fee bump to clear a stuck nonce.
   * **Discard:** Clear an expired unsent local attempt once verified not submitted.

## Sponsorship limits, ETH fallback and safe retries

Sponsorship can be unavailable due to an unsupported network, non-allowlisted call, per-account or per-IP rate limits, gas-budget caps, failed simulation, invalid nonce/signature or temporary bundler/RPC[^rpc] downtime.

* **ETH fallback preserves your Trading Account:** Turning **Gas sponsorship** off (**Pay from wallet**) — or exiting directly via `EntryPoint.handleOps` using the [Direct onchain exit guide](../reference/onchain-exit-guide.md) — still executes through your Kernel v4 Trading Account, so your Margin Account, positions and orders stay unified.
* **Positions stay live during outages:** Carry continues accruing, pending orders remain in FIFO and liquidation rules still apply while sponsorship is paused or rate-limited.
* **Retry safely:** If an operation fails before submission, no onchain state changed. If an operation was already submitted and its outcome is unclear, inspect **Trading Account activity** (**Check status**) and **Open Orders** before requesting a fresh operation.

[![Plether Insights banner: Check live Paymaster and UserOp receipts — ERC-4337 sponsorship runway and operation telemetry at insights.plether.com/sponsored](../.gitbook/assets/banners/insights-aa-sponsored.svg)](https://insights.plether.com/sponsored)

## Frequently asked questions

* **Do I need a new seed phrase for my Trading Account?** No. Your owner wallet (external or Privy embedded) controls the Trading Account with its existing credentials. Never share your private key or recovery phrase.
* **Can Plether move my funds?** No. The paymaster only decides whether to sponsor gas for operations you sign; it cannot forge signatures or withdraw funds. Margin Account funds remain governed strictly by onchain margin and settlement rules.
* **Why do I still need ETH for some actions?** Eligible Perps trading operations and EIP-3009 USDG Margin Account deposits are gas-sponsored. Same-chain Arbitrum swaps, **Pay from wallet** fallback submissions, and all **Vault LP** deposits, cancellations and withdrawals execute directly from your owner wallet and require Arbitrum One ETH.
* **Why is my order still pending after the sponsored operation confirmed?** Sponsorship confirms the **commit** transaction. Execution is a separate keeper transaction after the next eligible post-commit Pyth price arrives.

[^bundler]: A service that packages smart-account operations and submits them for onchain inclusion.
[^vpi]: Virtual Price Impact, a separate USDG charge or rebate based on how a trade changes pool directional imbalance.
[^carry]: Flat annual time-based cost (`5.00%` APR) charged on a position's full bounded maximum-profit exposure.
[^bps]: Basis points; 100 bps equals 1%.
[^usdg]: USDG (Global Dollar) is Plether's 6-decimal margin and settlement stablecoin on Arbitrum One (the Arbitrum Sepolia testnet uses MockUSDG with no real-world value).
[^fifo]: First in, first out; orders at the front of the queue are processed before later orders.
[^keeper]: A permissionless actor or bot that submits order-finalization or protocol-maintenance transactions.
[^oracle]: A service that supplies external market data to smart contracts; Plether uses Pyth price feeds.
[^useroperation]: A signed smart-account instruction sent to a bundler for onchain inclusion.
[^rpc]: Remote Procedure Call, an interface used to communicate with a blockchain node.
