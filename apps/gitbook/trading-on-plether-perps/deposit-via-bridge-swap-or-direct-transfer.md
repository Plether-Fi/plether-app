# Deposit via bridge, swap or direct transfer

> **Arbitrum One mainnet funding rails**
>
> **Bridge / Swap** (powered by **LI.FI**) and **Transfer / CEX** deposit addresses (powered by **Relay**) fund **Arbitrum One mainnet** accounts with real six-decimal **USDG** (`0x004B506865409877C9fA29bfb1ebA929984B9bbC`). On the Arbitrum Sepolia testnet (`app.sepolia.plether.com`), cross-chain funding is disabled—claim free test funds via **`Get 100,000 USDG`** instead.

Every Plether Perps Margin Account is settled in **USDG**[^usdg] on **Arbitrum One**, but you do not need to acquire Arbitrum USDG—or hold Arbitrum ETH—before opening the app. Click **`Deposit`** in the **Margin Account** card to open the three-tab **Deposit margin** modal and choose the rail that matches where your stablecoins live.

## Choose a funding tab

| Tab | Powered by | Best for | Arbitrum ETH needed? | Steps to Margin |
| --- | --- | --- | --- | --- |
| **Arbitrum USDG** | Onchain / Kernel v4 | Arbitrum One USDG already in your Owner Wallet or Trading Account | **No** *(gas-sponsored)*; yes in **Pay from wallet** mode | **1 step** (gasless EIP-3009[^eip3009] authorization, or EOA deposit) |
| **Bridge / Swap** | **LI.FI** | Swapping another Arbitrum stablecoin or bridging from a connected EVM wallet (9 networks) | **No** for cross-chain bridges (1-click atomic or gas-sponsored handoff); **yes** for Arbitrum same-chain swaps or **Pay from wallet** handoffs | **1 transaction** (atomic direct credit) or **2 steps** (bridge + 1-click margin handoff) |
| **Transfer / CEX** | **Relay** | Exchange withdrawals (Binance, Coinbase, Kraken) or transfers from Solana, Tron, or any wallet without connecting it | **No** *(gas-sponsored)*; yes in **Pay from wallet** mode | **2 steps** (send to deposit address + 1-click margin handoff) |

Plether opens the most relevant tab automatically: any in-flight or arrived deposit resumes first. Otherwise, if your Owner Wallet and Trading Account together hold under `1.00 USDG`, Privy sign-in wallets (email, Google, passkey) default to **Transfer / CEX** (when enabled) and external EVM wallets default to **Bridge / Swap**.

![LI.FI routes connected EVM wallets either atomically through BridgeDepositAdapter into MarginClearinghouse or to your Owner Wallet; Relay deposit addresses settle transfers from exchanges, EVM chains, Solana and Tron to your Owner Wallet before a one-click gasless margin handoff.](../.gitbook/assets/diagrams/bridge-and-direct-transfer-funding.svg)

> **Never send funds directly to `MarginClearinghouse` or `BridgeDepositAdapter`.** Always deposit through the in-app **Deposit** modal. Only send Arbitrum One **USDG** if you ever transfer directly to your Trading Account address—sending other assets or using another network can trap funds.

## Bridge / Swap with LI.FI (connected EVM wallet)

Use **Bridge / Swap** when your stablecoins are already in your connected EVM wallet on Arbitrum One or any supported origin chain.

![Deposit margin modal on the Bridge / Swap tab with a Base USDC to Arbitrum One USDG quote](../.gitbook/assets/screenshots/storybook-perps-bridge-deposit--full-deposit-modal.png)

### Supported origin networks and stablecoins

| Network | Chain ID | Supported stablecoins | Notes |
| --- | --- | --- | --- |
| **Arbitrum One** | `42161` | `USDC`, `USDT`, `DAI`, `USDe`, `USDS` | Same-chain swap (uses Arbitrum ETH for swap gas; `0` bridge fee) |
| **Ethereum** | `1` | `USDG`, `USDC`, `USDT`, `DAI`, `USDe`, `USDS` | `USDT` automatically resets any prior non-zero allowance to `0` first |
| **Base** | `8453` | `USDC`, `DAI`, `USDe`, `USDS` | — |
| **OP Mainnet** | `10` | `USDC`, `USDT`, `USDT0`, `DAI` | — |
| **Polygon** | `137` | `USDC`, `USDT`, `DAI` | — |
| **BNB Smart Chain** | `56` | `USDC`, `USDT` | 18-decimal BSC stablecoins |
| **Avalanche** | `43114` | `USDC`, `USDT` | — |
| **Ink** | `57073` | `USDG`, `USDC`, `USDC.e`, `USDT0` | — |
| **Linea** | `59144` | `USDC`, `USDT` | — |

### Step-by-step walkthrough

1. Open **`Deposit`** → **`Bridge / Swap`**.
2. Pick your **origin network** and **stablecoin** (tokens with a non-zero balance sort to the top).
3. Enter an **Amount** (or click **`Max`**) and review **Max slippage** (`0.10%`, `0.25%` default, or `0.50%`).
4. Review the **Route** summary card:
   * **Route badge & ETA:** The bridge or DEX route selected by LI.FI and estimated settlement time. Quotes refresh every `20 seconds` and expire after `30 seconds` (click **`Quote expired — Refresh`** if stale).
   * **Estimated received** and **Minimum received** in Arbitrum One **USDG**.
   * **Destination:** Tells you whether the route credits your Margin Account in one click or lands in your Owner Wallet first (see below).
   * **Est. network & route cost** and **Price impact:**
     * Above **`0.30%`**: warning notice shown.
     * Above **`1.00%`**: requires checking the explicit impact-acceptance box before submitting.
     * Above **`2.00%`**: blocked for safety—lower the amount or bridge native Ethereum/Ink `USDG` instead.
5. Click **`Bridge & deposit`** / **`Swap & deposit`** (or **`Bridge <TOKEN>`** / **`Swap <TOKEN>`** in 2-step mode) and follow the wallet prompts:
   * If needed, the app switches your wallet to the origin network and requests an **exact-amount** token approval (never unlimited; Ethereum Mainnet `USDT` runs a `0`-reset first if a previous allowance exists).
   * Confirm the origin bridge or swap transaction (requires origin-chain native gas, plus any bridge messaging fee on cross-chain routes).
6. Once submitted, you can click **`Close (tracks in background)`** and keep browsing—Plether tracks settlement automatically.

### 1-click atomic margin credit vs. 2-step Owner Wallet handoff

Look at the **Destination** row on the quote card to see how your deposit will finish:

* **`Arbitrum One · Margin Account (1-click)`:** A single origin transaction bridges or swaps into Arbitrum One USDG and invokes Plether's onchain `BridgeDepositAdapter` to credit your **Margin Account** directly—even if your Kernel v4 Trading Account is counterfactual[^counterfactual] (not yet deployed). No second signature is needed. If destination slippage breaches the `97%` onchain safety floor (on deposits `≥ 10 USDG`) or `MarginClearinghouse` is paused, the adapter reverts cleanly and LI.FI delivers your USDG safely to your **Owner Wallet**, where you can finish with the 1-click handoff below.
* **`Arbitrum One · Owner Wallet → Margin`:** LI.FI delivers Arbitrum One USDG to your **Owner Wallet**. When it arrives, click **`Deposit to margin`**:
  * Under **Sponsored by Plether** *(default)*, you sign one offchain **EIP-3009** `receiveWithAuthorization` message with **zero Arbitrum ETH required**, and your Trading Account atomically pulls and deposits the USDG into `MarginClearinghouse`.
  * Under **Pay from wallet**, your Owner Wallet signs standard Arbitrum `approve` and `depositFor` transactions using Arbitrum ETH.

## Direct transfer / CEX withdrawal with Relay (`Transfer / CEX` tab)

Use **Transfer / CEX** to withdraw straight from a centralized exchange (Binance, Coinbase, Kraken) or send from Solana, Tron, or any wallet you do not want to connect. This tab is powered by **Relay**—not LI.FI—and requires **no origin wallet connection and no Arbitrum ETH** (under default gas sponsorship). It is also the easiest way to fund a **Privy email, Google, or passkey** account, since embedded wallets start with zero native gas on external chains.

### Supported networks and tokens

* **All 9 EVM networks and stablecoins** listed above.
* **Solana (SPL):** `USDC`, `USDT`.
* **Tron (TRC-20):** `USDT` *(Tron sweep fees are roughly `2 USD` equivalent, so Tron is best for deposits of `200 USDT` or more).*

### Step-by-step walkthrough

#### Generate a deposit address

1. Open **`Deposit`** → **`Transfer / CEX`**, then choose **Send from network** and your stablecoin.
2. **Check the refund destination:**
   * **EVM networks:** Refunds automatically return to your connected self-custody **Owner Wallet**—never back to an exchange hot wallet.
   * **Solana or Tron:** Paste a valid self-custody Solana or Tron (`T...`) wallet address. **Never paste an exchange deposit address as a refund address.**
3. Click **`Get deposit address`** to generate your deposit address and QR code.

![Relay deposit address and QR code awaiting an incoming transfer](../.gitbook/assets/screenshots/storybook-perps-bridge-deposit--transfer-cex-deposit-address.png)

#### Send funds and credit your Margin Account

1. Send **any amount** of the **exact selected token** on the **exact selected network** to that address from your exchange or wallet.
   > **Asset & network match required:** Sending a different token or using the wrong network to a Relay deposit address may result in permanent loss of funds.
2. Track progress in the modal (*Waiting for transfer → Confirming transfer → Settling USDG*) or close it to track in the background.
3. Once Arbitrum One **USDG** arrives in your **Owner Wallet**, click **`Deposit to margin`** to sign one gas-sponsored EIP-3009 authorization (or EOA `depositFor` in **Pay from wallet** mode). Relay deposit addresses always settle to your Owner Wallet first before this 1-click margin handoff.

![Funds arrived banner and one-click gasless Deposit to margin handoff](../.gitbook/assets/screenshots/storybook-perps-bridge-deposit--transfer-cex-funds-arrived.png)

## Background tracking and recovery

Closing the **Deposit** modal never interrupts a bridge or deposit-address transfer. Active deposits persist in your browser's local storage across page reloads, and Plether polls status every **`8 seconds`** while the tab is visible—displaying a live banner on the trade ticket (*Bridge deposit in progress*, *Settling…*, *USDG arrived → Deposit to margin*, or *needs attention*).

![Partial bridge recovery screen with one-click Swap USDC to USDG button](../.gitbook/assets/screenshots/storybook-perps-bridge-deposit--partial-swap-recovery.png)

| What happened | Where your funds are | What to do next |
| --- | --- | --- |
| **Origin tx reverted (LI.FI)** | Still in your origin wallet | Check origin balance and native gas, refresh the quote, and retry |
| **Transfer refunded (`REFUNDED` / `refund`)** | Returned to your Owner Wallet (EVM) or your Solana/Tron refund address | Verify the refund on the origin explorer before starting a new deposit |
| **1-click margin credit fell back (`PARTIAL` with USDG)** | Arbitrum One **USDG** is in your Owner Wallet | Click **`Deposit to margin`** to finish with a 1-click gasless handoff |
| **Destination swap failed (`PARTIAL` with e.g. Arbitrum `USDC`)** | Intermediate token is in your Arbitrum Owner Wallet | Click **`Swap <TOKEN> to USDG`** to pre-fill an Arbitrum swap directly into USDG |
| **Settled on Arbitrum, margin credit unverified** | Check the Arbiscan transaction link | Wait briefly and refresh balances before initiating another deposit |
| **Relay deposit address expired** | Only affects unused addresses past their deadline (default `7 days`) | Expired addresses clear automatically—select your network and click **`Get deposit address`** for a fresh one before sending |

## Under the hood & verified contracts

### Safety checks and `BridgeDepositAdapter`

* **Edge & client verification:** Quotes are proxied server-side and validated on both the edge and the browser to enforce Arbitrum One (`42161`) and Arbitrum One **USDG** as the destination, verify exact recipient/beneficiary bindings, check canonical router and approval-spender allowlists, and cap origin native `msg.value` (`0` on Arbitrum swaps, `0.05 ETH` on Ethereum/Base/OP/Ink/Linea, `0.10 BNB`, `2 AVAX`, `50 POL`).
* **Slippage & floor bounds:** LI.FI routes enforce `5–50 bps`[^bps] slippage (`25 bps` default) plus a `97%` onchain minimum USDG floor on atomic deposits of `10 USDG` or more; Relay deposit addresses use `50 bps` default slippage (max `100 bps`).
* **`BridgeDepositAdapter` properties:** When enabled for 1-click atomic LI.FI deposits, Plether's adapter contract on Arbitrum One is **immutable and ownerless** (no admin keys or upgradeability), holds **zero idle custody** (pulls only from its caller or pushed balance, deposits 100% into `MarginClearinghouse.depositFor`, reverts on any residual balance, resets allowance to `0`, and rejects native ETH), and is reentrancy-guarded.
* **Third-party risk:** LI.FI, its underlying DEX aggregators and bridges, and Relay are independent third-party routing services with their own smart-contract, liquidity, slippage, and settlement-delay risks. Plether never holds custody of funds in transit.

### Pinned Arbitrum One and LI.FI router contracts

| Component | Role | Address |
| --- | --- | --- |
| **USDG (Arbitrum One)** | 6-decimal Paxos Global Dollar settlement token (EIP-3009 enabled) | `0x004B506865409877C9fA29bfb1ebA929984B9bbC` |
| **`MarginClearinghouse` (Arbitrum One)** | Plether Core v2.3.0 Margin Account clearinghouse (`depositFor`) | `0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8` |
| **LI.FI Diamond (canonical)** | Allowlisted router & spender on Ethereum, Arbitrum, Base, OP Mainnet, Polygon, BNB Chain, Avalanche | `0x1231deb6f5749ef6ce6943a275a1d3e7486f4eae` |
| **LI.FI Arbitrum Executor / ERC20Proxy** | Allowlisted Arbitrum same-chain swap router / approval spender | `0x2dfadab8266483bed9fd9a292ce56596a2d1378d` / `0x5741a7ffe7c39ca175546a54985fa79211290b51` |
| **LI.FI Diamond (Ink / Linea)** | Allowlisted router & spender on Ink / Linea | `0x864b314d4c5a0399368609581d3e8933a63b9232` / `0xde1e598b81620773454588b85d6b5d4eec32573e` |

## Frequently asked questions

* **Do I need Arbitrum ETH to deposit?** Not for cross-chain **Bridge / Swap** deposits, **Transfer / CEX** transfers, or **Arbitrum USDG** deposits under default gas sponsorship (though cross-chain LI.FI routes still require native gas on the *origin* chain, and Arbitrum same-chain swaps require Arbitrum ETH for the swap transaction). If you switch **Gas sponsorship** off (**Pay from wallet**), 2-step margin handoffs require Arbitrum ETH.
* **What is the best way to fund a Privy email, Google, or passkey account?** Use **Transfer / CEX** to send stablecoins from an exchange or another wallet directly to your Relay deposit address, then finish with the 1-click gasless **`Deposit to margin`** handoff—no native gas needed on any chain.
* **Why did my 1-click bridge land in my Owner Wallet instead of my Margin Account?** Either the destination swap slipped below the `97%` onchain floor or `MarginClearinghouse` was temporarily paused, so the adapter reverted cleanly and LI.FI routed your USDG to your Owner Wallet. Click **`Deposit to margin`** to finish with zero Arbitrum ETH.
* **Can I use Bridge / Swap or Transfer / CEX to fund Senior or Junior LP Vaults?** Both tabs target your Perps Margin Account. However, on any 2-step transfer that settles USDG to your Owner Wallet, you can click **`Deposit later`** and use that Owner Wallet USDG on the Vaults page (note that Vault LP actions require Arbitrum ETH for gas).
* **What happens if I deposit while a position is already open?** Just like direct deposits, crediting your Margin Account checkpoints accrued carry first (collecting from active position margin, then free USDG) and adds the remainder to **Available to Trade**.

See [Your Margin Account](your-margin-account.md), [Gas-sponsored trading and your Plether Trading Account](gas-sponsored-trading-and-your-plether-trading-account.md), and [Trader troubleshooting](trader-troubleshooting.md) for how deposited USDG works inside your account.

[^usdg]: Global Dollar (USDG) is Plether's 6-decimal margin and settlement token on Arbitrum One. Testnet uses MockUSDG with no real-world value.
[^eip3009]: ERC-3009 (`receiveWithAuthorization`) lets your Owner Wallet sign an offchain message authorizing your Trading Account to pull an exact USDG amount without spending Arbitrum ETH on gas.
[^counterfactual]: A deterministic smart-account address known before its contract bytecode is deployed onchain; it can receive `MarginClearinghouse.depositFor` margin credits before its first UserOperation deploys the proxy.
[^bps]: Basis points; 100 bps equals 1%.
