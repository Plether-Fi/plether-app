# Trader quickstart

> **Sign in or connect your wallet. Fund your Margin Account with USDG. Place your first dollar trade in minutes.**

Trade Plether Perps DEX on **Arbitrum One** (`chainId: 42161`, **Core v2.3.0**) with canonical Paxos **Global Dollar (`USDG`)**. This walkthrough uses an example **2,000 PLXY order at 2x leverage** to show every control. Live prices, fees and limits change—always check the live preview.

Your connected wallet (or Privy social login) controls a separate **Plether Trading Account** that holds your margin and positions. Eligible trading actions and EIP-3009 USDG Margin Account deposits are **gas-sponsored**—you do not need Arbitrum One ETH to deposit USDG or trade.

> **Want to practice risk-free first?** You can run the same workflow on the **Arbitrum Sepolia** testnet (`chainId: 421614`) at [app.sepolia.plether.com](https://app.sepolia.plether.com) using `Get 100,000 USDG` (**MockUSDG**, zero real-world value).

### 1. Connect your wallet

1. Open [app.plether.com](https://app.plether.com) and select `Connect Wallet`.
2. Sign in with **Email**, **Google**, or a **passkey** (which creates an embedded EOA wallet via Privy), **or** connect an external wallet such as **MetaMask**, **Coinbase Wallet**, **Rainbow**, or **WalletConnect**.
3. Confirm the app and wallet are on **Arbitrum One** (chain ID `42161`).

### 2. Fund your Margin Account

Select **Deposit** in **Margin Account** to fund your trading balance in **USDG**:

* **Already hold USDG on Arbitrum One?** Sign a gasless EIP-3009 authorization from your owner wallet (or deposit directly from your Trading Account)—Plether sponsors the Arbitrum One transaction gas so you need **zero Arbitrum ETH**.
* **Holding another stablecoin or on another chain?** Use the built-in **Swap / Bridge & Deposit** flow to swap Arbitrum stablecoins (`USDC`, `USDT`, `DAI`, `USDe`, `USDS`) or bridge from Ethereum, Base, OP Mainnet, Polygon, BNB Chain, Avalanche, Ink, Linea, Solana, or Tron into Arbitrum One USDG.

Wait for confirmation, then verify your balance appears in **Available to Trade**.

![A 10,000 USDG deposit into the Margin Account.](.gitbook/assets/screenshots/storybook-perps-trade-ticket--deposit-margin.png)

See [Your Margin Account](trading-on-plether-perps/your-margin-account.md) for all balance buckets and deposit rules.

### 3. Configure an example order

Check the market banner above the trade ticket. Opening a position requires an **Open** market and a valid preview.

Choose your direction:

| Button | Your view | Profits when the displayed price… |
| --- | --- | --- |
| **Long PLXY Perp** | USD strengthens against the basket | Rises |
| **Short PLXY Perp** | USD weakens against the basket | Falls |

For this walkthrough:

1. Select `Long PLXY Perp`.
2. Enter `2000` in **Order quantity** (typed orders use `100 PLXY` increments).
3. Set **Leverage** to `2x`.
4. Leave **Reduce only**, **Take profit / stop loss**, and **Intraday leverage** unchecked.

![The example long order uses 2,000 PLXY and 2x leverage.](.gitbook/assets/screenshots/storybook-perps-trade-ticket--quickstart-order.png)

**Order quantity** is measured in `PLXY` contracts; **Order exposure** values those contracts in USDG at the current price. Review **Max slippage** (`0.1%` default live; configurable presets from `0.05%` up to `1%`) to set your worst acceptable execution price.

### 4. Review and authorize

Select `Review Long` (or `Review Short`). In **Commit Preview**, check:

* **Order quantity** and **Order exposure** — the trade you intend.
* **Required margin**, **Highest reviewed leverage**, and **Liquidation price** — collateral and risk.
* **Execution limit**, **Estimated fee**, **VPI**, **Adverse oracle confidence spread**, and **Estimated execution reward** — price bounds and costs.

![Commit Preview shows the example order's margin, leverage, price limit and costs.](.gitbook/assets/screenshots/storybook-perps-trade-ticket--quickstart-preview.png)

**Once confirmed onchain, the order is binding and cannot be cancelled.** Its margin and opening execution reward are reserved while it waits in the global FIFO queue.

Select `Confirm Commit` and approve the signature in your wallet (MetaMask may label it `PackedUserOperation`; the human-readable terms are in Plether’s preview).

> **First-time Trading Account confirmation**
>
> Your Trading Account smart contract deploys automatically with your first sponsored action. Waiting for Arbitrum One's `safe` block to confirm that new account before your *next* action can take several minutes; a sticky banner under the header tracks this automatically.

### 5. Wait for keeper execution, then check your position

**Confirmed** means your commitment reached the chain—not that the trade filled. Wait for `Finalizing execution price` to finish.

![Preparation and sponsorship precede the wallet signature. Successful operation confirmation is separate from delayed-order execution.](.gitbook/assets/diagrams/quickstart-sponsored-operation-lifecycle.svg)

A permissionless keeper finalizes the order automatically using the first eligible post-commit Pyth update. Track active commitments in **Open Orders** and completed outcomes in **Order History**. Do not submit a duplicate order while the first is still pending.

Once status reaches **Executed**, open **Position** to verify direction, exposure, **Order quantity**, entry price, leverage, liquidation price, unrealized PnL, and **Cost of carry**. Carry accrues continuously while open—see [Read your position and account health](trading-on-plether-perps/read-your-position-and-account-health.md).

If an order **fails** or **expires** (after 30 seconds), it is never retried automatically; see [Why is my order pending or failed?](trading-on-plether-perps/why-is-my-order-pending-or-failed.md).

### 6. Close when you are ready

In **Position**, select `Close position`, review the close preview, click `Confirm Commit`, authorize in your wallet, and wait for **Executed**. Reductions and closes have **zero USDG keeper execution reward**. A pending close leaves your position exposed until it executes.

Closing releases margin and settles profit into your **Margin Account** (or records a senior [trader claim](trading-on-plether-perps/check-and-settle-a-trader-claim.md) if pool free cash cannot fund a full fresh payout immediately). For partial exits or switching sides, see [Reduce or close a position](trading-on-plether-perps/reduce-or-close-a-position.md).

### 7. Withdraw to your owner wallet

Select `Withdraw` in **Margin Account**, enter an amount within **Withdrawable**, review the verified owner recipient, and sign the sponsored action. Plether withdraws from your Margin Account and transfers the exact USDG to your connected owner wallet in one atomic sponsored batch.

[![Plether Insights banner: Track your live Divisions ranking — automatic weekly percentage return leaderboard at insights.plether.com/divisions](.gitbook/assets/banners/insights-quickstart-divisions.svg)](https://insights.plether.com/divisions)

### Continue from here

* Want to rank on the weekly leaderboard? See [Plether Divisions](get-started/plether-divisions.md).
* Ready to automate exits? Read [Take profit and stop loss](trading-on-plether-perps/take-profit-and-stop-loss.md).
* Hit a snag? Jump to [Trader troubleshooting](trading-on-plether-perps/trader-troubleshooting.md).
