# Direct onchain exit guide

> **Plether's core smart contracts are permissionless and self-custodial.** Even without access to the hosted web interface (`app.plether.com`), Plether's API, bundler[^bundler], or gas sponsorship — whether due to regional restrictions, scheduled maintenance, or an outage — you can close open positions, settle trader claims, withdraw margin and Trading Account balances, and redeem Senior or Junior LP[^lp] vault shares directly onchain.

This guide documents the exact onchain contract calls required to exit **Core v2.3.0** Perps and LP Vault positions independently on **Arbitrum One** (`chainId: 42161`) using the addresses in [Deployments, contracts and live parameters](deployments-and-parameters.md) (and can also be practiced end-to-end on the **Arbitrum Sepolia** testnet, `chainId: 421614`).

## Before you start

* **Verify contract addresses first:** Never copy contract addresses from untrusted sources. Obtain the active deployment's addresses from [Deployments, contracts and live parameters](deployments-and-parameters.md) or the checked-in schema-4 release manifest in `Plether-Fi/plether-app`.
* **Use a direct Arbitrum RPC and signer:** You can interact through a block explorer's **Read/Write Contract** interface (such as Arbiscan) for LP Vault actions, or through a local script using `viem`, `ethers`, or Foundry `cast` (recommended for Kernel v4 Trading Account operations).
* **Fund your owner wallet with native ETH:** Because you are bypassing Plether's hosted paymaster and bundler, your **owner wallet** pays native Arbitrum ETH for gas directly. If you also self-finalize a delayed order or settle an overdue LP epoch without waiting for keepers[^keeper], your submitting EOA[^eoa] will pay small native ETH Pyth[^pyth] update fees as well.
* **Privy embedded wallets (email, Google, or passkey sign-in):** External wallets (MetaMask, Rabby, hardware wallets, etc.) already control the owner EOA directly. If you originally created an account via Privy embedded sign-in, direct onchain execution outside the hosted web app requires the exported private key of that embedded owner EOA. Never share your private key or recovery phrase with anyone — official Plether support will never ask for them.

### Know which address owns what

Plether separates Perps trading state from LP Vault ownership:

| Asset or state | Owning address | How to execute directly |
| --- | --- | --- |
| **Perps positions, pending orders, TP/SL, Margin Account USDG, trader claims, idle Trading Account USDG/ETH** | Your derived **Kernel v4 Trading Account** | Sign a Kernel v4 ERC-4337 v0.9 UserOperation with your owner wallet and submit `EntryPoint.handleOps` directly from your owner wallet |
| **Senior (`psLP`) and Junior (`pjLP`) LP shares, pending/claimable deposits, pending/claimable withdrawals** | Your **owner wallet EOA** | Call `SeniorVault` / `JuniorVault` functions directly from your owner wallet (no smart account or UserOperation required) |

---

## Part 1: Exit Perps positions, claims, and Margin Account funds

All Perps state lives under your deterministic **Kernel v4 Trading Account** (`EntryPoint v0.9`). You do not need Plether's bundler or verifying paymaster to operate it — your owner wallet can submit `EntryPoint.handleOps` directly as a standard Arbitrum transaction.

### Step 1: Derive and verify your Trading Account address

Your Trading Account is deployed at index `0` from `KernelFactory` with the pinned root `ECDSA Validator` initialized to your 20-byte `ownerAddress`.

Call `KernelFactory.getAddress(initialPackages, 0)` (view):

```text
Install[] initialPackages = [
  {
    moduleType: 1,                  // ERC-7579 validator module
    module: ECDSA_VALIDATOR,        // pinned Kernel v4 ECDSA validator address
    moduleData: ownerAddress,       // 20-byte owner EOA address (no padding)
    internalData: "0x"
  }
]
uint256 nonce = 0
```

Verify the returned `tradingAccount` before signing anything:

1. Check bytecode (`eth_getCode(tradingAccount)`).
   * **If deployed** (normal if you have ever traded): verify `tradingAccount.root()` equals `0x01` concatenated with `ECDSA_VALIDATOR` (`21 bytes`), and `ECDSA_VALIDATOR.ecdsaValidatorStorage(tradingAccount)` equals `ownerAddress`.
   * **If undeployed** (for example, USDG[^usdg] was sent directly to the counterfactual address before your first trade): include `factory = KernelFactory` and `factoryData = KernelFactory.deploy(initialPackages, 0)` on your first UserOperation below.

### Step 2: Inspect all Perps state and balances

Run these read-only calls against `tradingAccount`:

| Read call | Contract | What to record |
| --- | --- | --- |
| `getPosition(tradingAccount)` | `PerpsPublicLens` | `exists`, `side` (`0` = LONG USD, `1` = SHORT USD), `size` (18 decimals), `entryPrice` (8 decimals raw basket), `marginAssets` (6 decimals), `liquidatable` |
| `activePositionProtectionId(tradingAccount)` | `PositionProtectionBook` | Non-zero `protectionId` means active TP/SL exists and must be handled before or atomically with a manual close |
| `getPositionProtection(protectionId)` | `PositionProtectionBook` | Protection `status` (`2` = Armed, `3` = Triggered, `8` = Latched) and `linkedOrderId` |
| `getPendingOrders(tradingAccount)` | `PerpsPublicLens` | Any pending `orderId`s already waiting in the FIFO[^fifo] queue |
| `getAccountLedgerSnapshot(tradingAccount)` | `CfdEngineAccountLens` | `settlementBalanceAssets`, `freeSettlementAssets`, `activePositionMarginAssets`, `traderClaimBalanceAssets`, `pendingOrderCount` |
| `getWithdrawableAssets(tradingAccount)` | `CfdEngineAccountLens` | Exact USDG currently eligible for `MarginClearinghouse.withdrawMargin` |
| `balanceOf(tradingAccount)` | `USDG` | Idle USDG held directly on the Trading Account outside the clearinghouse |
| `eth_getBalance(tradingAccount)` & `balanceOf(tradingAccount)` | Native ETH / `EntryPoint` | Any native ETH on the Trading Account or EntryPoint v0.9 deposit (if you previously used **Pay with ETH**) |

### Step 3: Submit Trading Account calls via `EntryPoint.handleOps`

Kernel v4 executes single calls and atomic batches through ERC-7579 `execute(bytes32 mode, bytes executionData)`:

* **Single call (`mode = 0x0000...0000`):** `executionData = abi.encodePacked(target, uint256(value), callData)` (20-byte target + 32-byte big-endian wei value + raw calldata).
* **Atomic batch (`mode = 0x0100...0000`, i.e., `1 << 248`):** `executionData = abi.encode((address target, uint256 value, bytes callData)[])`.

Because your owner wallet submits `EntryPoint.handleOps([packedOp], ownerAddress)` directly and pays Arbitrum transaction gas itself, set `maxFeePerGas = 0`, `maxPriorityFeePerGas = 0`, `preVerificationGas = 0`, and omit paymaster fields (`paymasterAndData = 0x`). That way `EntryPoint` requires **zero** ETH prefund on the Trading Account.

```ts
import {
  concatHex, encodeAbiParameters, encodeFunctionData, parseAbi,
  parseAbiParameters, toHex,
  type Address, type Hex, type PublicClient, type WalletClient,
} from 'viem'
import {
  entryPoint09Abi, entryPoint09Address, getUserOperationHash,
  toPackedUserOperation, type UserOperation,
} from 'viem/account-abstraction'

const kernelExecuteAbi = parseAbi([
  'function execute(bytes32 mode, bytes executionData) payable',
])
const batchParams = parseAbiParameters('(address target, uint256 value, bytes callData)[]')
const SINGLE_MODE = toHex(0n, { size: 32 })
const BATCH_MODE = toHex(1n << 248n, { size: 32 })

export function encodeKernelCalls(
  calls: readonly { to: Address; value?: bigint; data?: Hex }[],
): Hex {
  const executionData = calls.length === 1
    ? concatHex([calls[0].to, toHex(calls[0].value ?? 0n, { size: 32 }), calls[0].data ?? '0x'])
    : encodeAbiParameters(batchParams, [
        calls.map(({ to, value, data }) => ({ target: to, value: value ?? 0n, callData: data ?? '0x' })),
      ])
  return encodeFunctionData({
    abi: kernelExecuteAbi,
    functionName: 'execute',
    args: [calls.length === 1 ? SINGLE_MODE : BATCH_MODE, executionData],
  })
}

export async function sendDirectKernelCalls(params: {
  publicClient: PublicClient
  walletClient: WalletClient
  chainId: number
  ownerAddress: Address
  tradingAccount: Address
  calls: readonly { to: Address; value?: bigint; data?: Hex }[]
  callGasLimit?: bigint // 1_600_000n for claims/withdrawals/TP-SL; 4_000_000n for order commits
  factory?: Address     // omit if tradingAccount is already deployed
  factoryData?: Hex     // omit if tradingAccount is already deployed
}) {
  const callData = encodeKernelCalls(params.calls)
  const callGasLimit = params.callGasLimit ?? 1_600_000n

  // Simulate inner execution as EntryPoint first (handleOps catches inner reverts).
  if (!params.factory) {
    await params.publicClient.call({
      account: entryPoint09Address,
      to: params.tradingAccount,
      data: callData,
      gas: callGasLimit,
    })
  }

  const nonce = await params.publicClient.readContract({
    address: entryPoint09Address,
    abi: entryPoint09Abi,
    functionName: 'getNonce',
    args: [params.tradingAccount, 0n], // root nonce key 0
  })

  const userOperation: UserOperation<'0.9'> = {
    sender: params.tradingAccount,
    nonce,
    callData,
    callGasLimit,
    verificationGasLimit: 650_000n,
    preVerificationGas: 0n,
    maxFeePerGas: 0n,
    maxPriorityFeePerGas: 0n,
    signature: '0x',
    ...(params.factory && params.factoryData
      ? { factory: params.factory, factoryData: params.factoryData }
      : {}),
  }

  const userOpHash = getUserOperationHash({
    userOperation,
    chainId: params.chainId,
    entryPointAddress: entryPoint09Address,
    entryPointVersion: '0.9',
  })

  // Kernel v4 ECDSA validator expects a canonical low-s EIP-191 personal_sign signature over userOpHash.
  const signature = await params.walletClient.signMessage({
    account: params.ownerAddress,
    message: { raw: userOpHash },
  })

  const packed = toPackedUserOperation({ ...userOperation, signature })
  return params.walletClient.writeContract({
    account: params.ownerAddress,
    chain: params.walletClient.chain,
    address: entryPoint09Address,
    abi: entryPoint09Abi,
    functionName: 'handleOps',
    args: [[packed], params.ownerAddress],
  })
}
```

> **Always simulate inner calls before calling `handleOps`.** `EntryPoint.handleOps` catches inner execution reverts and can succeed at the outer transaction level while emitting `UserOperationEvent(..., success = false)`. Simulating `callData` with `from: EntryPoint` catches contract reverts before you spend gas.

### Step 4: Close an open Perps position

If `getPosition(tradingAccount).exists` is `false`, skip directly to [Step 5](#step-5-settle-any-trader-claim).

#### 1. Understand raw basket price inversion before setting `targetPrice`

Onchain contracts price the inverse six-currency basket `B` (8 decimals), whereas the web UI displays the dollar index `D = CAP_PRICE - B` (`CAP_PRICE = 200_000_000`, i.e., `2.00000000`).

Read the current 8-decimal raw basket price via `PletherOracle.getLatestPrice()`. Then choose your positive `targetPrice` bound carefully:

| Position being closed | Onchain check on raw `execPrice` | Meaning in displayed USD index (`D`) | How to add slippage tolerance (`bps`) |
| --- | --- | --- | --- |
| **LONG USD (`side = 0`, `isClose = true`)** | `execPrice <= targetPrice` | `D >= 2.00 - targetPrice / 1e8` | Raise raw `targetPrice` **above** current `B`: `min(CAP_PRICE, B * (10_000 + bps) / 10_000)` |
| **SHORT USD (`side = 1`, `isClose = true`)** | `execPrice >= targetPrice` | `D <= 2.00 - targetPrice / 1e8` | Lower raw `targetPrice` **below** current `B`: `max(1, B * (10_000 - bps) / 10_000)` |

#### 2. Build the `OrderRequestV3` full-close struct

Read two live values first:

* `expectedConfigHash = OrderLifecycleBook.currentExecutionConfigHash()`
* `executionWindowSeconds = OrderRouter.maxExecutionWindowSeconds()` (currently `30`)

Construct the `OrderRequestV3` tuple:

| Field | Value for a full exit |
| --- | --- |
| `clientOrderId` | Random non-zero `bytes32` **not** starting with reserved prefix `0x504c455448455221` |
| `side` | Exact live position `side` (`0` = LONG USD, `1` = SHORT USD) |
| `sizeDelta` | Full live position `size` (18 decimals, `100 PLXY` quantum) |
| `marginDelta` | `0` (required for closes) |
| `targetPrice` | Positive 8-decimal raw basket price limit from the table above |
| `isClose` | `true` |
| `bounds.submitBy` | Current Unix timestamp + `120` (`uint64`) |
| `bounds.executionWindowSeconds` | Value from `OrderRouter.maxExecutionWindowSeconds()` |
| `bounds.allowedExecutionModes` | Bitmask: `1` = Live, `2` = FAD[^fad], `4` = Frozen (`oracleFrozen`). Use `3` to restrict to Live/FAD, or `7` to permit closing during weekend/holiday `oracleFrozen` (note `50 bps`[^bps] frozen-close spread applies in Frozen mode) |
| `bounds.expectedConfigHash` | Value from `OrderLifecycleBook.currentExecutionConfigHash()` |
| `bounds.maxExecutionBountyAssets` | `0` (closes carry zero USDG execution reward) |
| `bounds.maxExecutionNotionalAssets` | `type(uint256).max` (or a tighter custom ceiling) |
| `bounds.maxGrossAccountDebitAssets` | `type(uint256).max` |
| `bounds.maxActionChargeAssets` | `type(uint256).max` |
| `bounds.maxExplicitFeesAssets` | `type(uint256).max` |
| `bounds.maxPostPositionSize` | `0` (for full close) or `type(uint256).max` |
| `bounds.minPostSettlementBalanceAssets` | `0` (must be `0` for closes) |
| `bounds.minPostPositionEquityAssets` | `0` |
| `bounds.maxPostLeverageBps` | `4294967295` (`type(uint32).max`) |

#### 3. Commit the close (handling any active TP/SL protection)

Send one of the following inner calls from your Trading Account (use `callGasLimit: 4_000_000n`):

* **No active TP/SL (`activePositionProtectionId == 0`):** call `OrderRouter.commitOrder(request)`.
* **Active `Armed` TP/SL (`status == 2`):** call `PositionProtectionBook.cancelPositionProtectionAndCommitClose(protectionId, request)` to cancel TP/SL and commit your full close atomically. (Alternatively, call `PositionProtectionBook.cancelPositionProtection(protectionId)` first, then `OrderRouter.commitOrder(request)`.)
* **TP/SL already `Triggered` (`3`) or `Latched` (`8`):** a protection close is already in progress. Do not remove it; wait for its `linkedOrderId` to execute, or if `status == 8` (`Latched`), any funded EOA can call `PositionProtectionBook.retryPositionProtectionClose(protectionId)` to re-queue the close.

#### 4. Confirm order execution (or self-finalize permissionlessly)

Committing a close places it in the global FIFO queue; **your position stays open until execution settles.** Read the emitted `orderId` from the transaction logs (or `PerpsPublicLens.getPendingOrders(tradingAccount)`) and check `OrderLifecycleBook.lifecycleStatus(orderId)` (`1` = Pending, `2` = Executed, `3` = Failed) and `OrderLifecycleBook.terminalOutcome(orderId)`.

Under normal conditions, Plether's offchain keepers automatically finalize committed closes within seconds. If no keeper executes your order before its deadline (for example, during a full offchain outage), **any funded EOA** can finalize it permissionlessly:

1. Read `OrderLifecycleBook.orderTiming(orderId)` (`commitTimestamp`, `executionDeadline`).
2. **If `block.timestamp > executionDeadline`:** call `OrderRouter.expireOrder(orderId)` (non-payable, no Pyth data needed) to clear the expired queue entry, then commit a fresh close order.
3. **If still inside the settlement window:**
   * Check `PletherOracle.getOrderExecutionPolicy(true)` and `PletherOracle.minOrderSettlementDelay()` (currently `2` seconds).
   * In Live or FAD mode, fetch the signed 6-feed Pyth update bytes from Pyth Hermes (`https://hermes.pyth.network/v2/updates/price/<publishTime>`) using the six feed IDs listed in [Deployments, contracts and live parameters](deployments-and-parameters.md) for the **first eligible** `publishTime >= commitTimestamp + minOrderSettlementDelay` within the settlement window. (During `oracleFrozen`, an empty `[]` array can be passed when the stored basket is within the staleness limit.)
   * Quote the exact native ETH Pyth fee via `PletherOracle.getOrderExecutionFee(pythUpdateData)`.
   * Call `OrderRouter.executeOrder(orderId, pythUpdateData)` with `{ value: fee }` — or `OrderRouter.executeOrderBatch(orderId, pythUpdateData)` if earlier pending orders sit ahead of yours in the FIFO queue.

See [Keepers and permissionless execution](../how-plether-works/keepers-and-permissionless-execution.md) for full details on Pyth Hermes and FIFO execution.

### Step 5: Settle any trader claim

If `CfdEngineAccountLens.getAccountLedgerSnapshot(tradingAccount).traderClaimBalanceAssets > 0`:

1. Verify aggregate pool coverage: `HousePool.totalAssets() >= CfdEngine.totalTraderClaimBalanceAssets()`. (Claim settlement is all-or-nothing across aggregate claims; see [Check and settle a trader claim](../trading-on-plether-perps/check-and-settle-a-trader-claim.md).)
2. Submit a single Trading Account call via `EntryPoint.handleOps`:
   * Target: `CfdEngine`
   * Call: `settleTraderClaim(tradingAccount)`

When your account is flat, the full settled claim credits your free Margin Account USDG immediately.

### Step 6: Withdraw Margin Account USDG and sweep Trading Account balances

1. Read `withdrawable = CfdEngineAccountLens.getWithdrawableAssets(tradingAccount)` and `idleUsdg = USDG.balanceOf(tradingAccount)`.
2. Submit an atomic batch from your Trading Account via `EntryPoint.handleOps` (using `BATCH_MODE`):
   * Call 1 (if `withdrawable > 0`): `MarginClearinghouse.withdrawMargin(withdrawable)` — moves USDG from the clearinghouse to your Trading Account.
   * Call 2 (if `withdrawable + idleUsdg > 0`): `USDG.transfer(destinationAddress, withdrawable + idleUsdg)` — transfers the USDG to your owner wallet (or any address you control).
3. **Optional ETH cleanup (only if you funded gas with ETH):**
   * If `EntryPoint.balanceOf(tradingAccount) > 0`, submit `EntryPoint.withdrawTo(ownerAddress, depositBalance)` from your Trading Account.
   * If `eth_getBalance(tradingAccount) > 0`, submit a native transfer call `{ to: ownerAddress, value: ethBalance, data: "0x" }` from your Trading Account.

---

## Part 2: Exit Senior (`psLP`) and Junior (`pjLP`) LP Vaults

All LP Vault contracts (`SeniorVault` and `JuniorVault`) are operated **directly from your owner wallet EOA**. You do **not** use a Kernel Trading Account or `EntryPoint.handleOps`, and you can execute every call below via Arbiscan's **Write Contract** tab, `cast send`, or `viem`.

### Step 1: Check your LP balances, cooldown, and hourly request IDs

Run these read-only calls for each tranche (`isSenior = true` for `SeniorVault` / `psLP`, `isSenior = false` for `JuniorVault` / `pjLP`):

| Read call | Contract | What it tells you |
| --- | --- | --- |
| `balanceOf(owner)` | `SeniorVault` / `JuniorVault` | Wallet-held 9-decimal LP shares (`psLP` or `pjLP`) |
| `maxRequestRedeem(owner)` | `SeniorVault` / `JuniorVault` | Wallet shares immediately eligible to queue for withdrawal (returns `0` while your 1-hour wallet cooldown is active) |
| `lastDepositTime(owner)` & `DEPOSIT_COOLDOWN()` | `SeniorVault` / `JuniorVault` | Wallet cooldown unlock timestamp (`lastDepositTime + DEPOSIT_COOLDOWN`) |
| `getTrancheQueues(isSenior)` | `PerpsPublicLens` | `currentEpoch`, `nextRequestEpoch`, `nextRequestCutoffTime`, queue backlogs, and pause flags |
| `getLpRequestState(isSenior, requestId, owner)` | `PerpsPublicLens` | Exact pending, claimable, and refundable deposit/redeem amounts for a specific hourly `requestId` |
| `getLpDepositCooldownState(isSenior, requestId, owner)` | `PerpsPublicLens` | `activationTime`, `cooldownEnd`, and `directRedeemableShares` for a settled deposit `requestId` |

> **Finding your `requestId`:** Each LP deposit or withdrawal `requestId` is the target hourly epoch integer (`floor(targetUnixTimestamp / 3600)`). If you do not remember an older `requestId`, check your owner wallet's past `requestDeposit` or `requestRedeem` transaction receipts on Arbiscan, or query nearby epochs around `currentEpoch` via `PerpsPublicLens.getLpRequestState`.

### Step 2: Handle pending, rejected, or settled deposits

If `getLpRequestState` shows any active deposit state for a `requestId`, choose the matching direct call on `SeniorVault` or `JuniorVault`:

| Deposit state (`getLpRequestState`) | Function to call from owner wallet | Result |
| --- | --- | --- |
| **Pending before target hour** (`pendingDepositAssets > 0`, `currentEpoch < requestId`) | `cancelPendingDeposit(requestId)` | Cancels request and returns escrowed USDG directly to your owner wallet |
| **Rejected epoch** (`refundableDepositAssets > 0`) | `cancelPendingDeposit(requestId)` | Recovers refunded USDG directly to your owner wallet |
| **Settled & cooldown elapsed** (`directRedeemableShares > 0`) | `requestRedeemFromClaimableDeposit(requestId, shares, owner)` | Queues withdrawal directly from vault custody without claiming shares to your wallet first |
| **Settled & moving shares to wallet** (`claimableDepositShares > 0`) | `claimDepositShares(requestId)` | Transfers `psLP` / `pjLP` shares to your owner wallet while preserving the original activation cooldown timestamp |

### Step 3: Queue a withdrawal for wallet-held shares

Once `Vault.maxRequestRedeem(owner) > 0`, call directly on `SeniorVault` or `JuniorVault` from your owner wallet (no ERC-20 `approve` is needed when `msg.sender == owner`):

```solidity
requestRedeem(uint256 shares, address controller, address owner)
// Pass: (sharesToRedeem, ownerAddress, ownerAddress)
```

Keep these contract rules in mind:

* **Full vs. partial redemption:** Partial redemptions must estimate to at least the live minimum (currently `1 USDG`, checkable with `Vault.estimateRedeemAssets(shares)`). Redeeming `100%` of your remaining requestable shares uses the dust-exit exception.
* **5-minute cutoff:** Transactions confirmed strictly more than `5 minutes` before the top of the hour target that hour's epoch; transactions within the final `5 minutes` target the following hour (`getRequestEpochWindow()` returns the exact `nextRequestEpoch`).
* **Frozen-oracle surcharge:** Withdrawals remain available during `oracleFrozen`, but incur a tranche-specific surcharge (currently `0.25%` Senior / `0.75%` Junior). Wait for live pricing if your exit is not urgent.
* **Record the returned `redeemRequestId`** (from the transaction receipt / return value) so you can claim your funded USDG after settlement.

### Step 4: Wait for hourly settlement (or settle permissionlessly)

At each hourly boundary, Plether settles matured epochs in strict 4-phase order: **1. Senior withdraw → 2. Junior withdraw → 3. Junior deposit → 4. Senior deposit**, subject to the withdrawal firewall (trader liabilities + `0.25%` buffer + trader claims reserved first, plus the `80%` max Senior-share cap for Junior withdrawals). See [Withdraw liquidity](../providing-liquidity/withdraw-liquidity.md).

Under normal conditions, Plether's LP settlement keeper settles matured epochs automatically. If an epoch is overdue and no keeper settles it, **any funded EOA** can trigger settlement permissionlessly:

* **With a fresh 6-feed Pyth payload:** fetch the latest 6-feed update bytes from Pyth Hermes (`https://hermes.pyth.network/v2/updates/price/latest`), query `fee = PletherOracle.getUpdateFee(pythUpdateData)`, and call `OrderRouter.settleLpEpoch(pythUpdateData)` with `{ value: fee }`.
* **When the cached mark is already fresh** (or within frozen staleness limits): read `(lastMarkPrice, lastMarkTime)` from `PerpsPublicLens.getProtocolStatus()` and call `HousePool.settleLpEpoch(lastMarkPrice, lastMarkTime)` (non-payable).

### Step 5: Claim funded USDG (or recover refunded shares)

Poll `PerpsPublicLens.getLpRequestState(isSenior, redeemRequestId, owner)`:

* **When `claimableRedeemShares > 0` (`claimableRedeemAssets > 0`):** call directly from your owner wallet:
  ```solidity
  claimRedeem(uint256 requestId, uint256 shares, address receiver, address controller)
  // Pass: (redeemRequestId, claimableRedeemShares, ownerAddress, ownerAddress)
  ```
  This transfers the funded USDG straight to `receiver` and does **not** restart your share cooldown. Partially funded requests can be claimed as liquidity is allocated while any unfunded remainder stays queued in FIFO.
* **If `refundableRedeemShares > 0`** (terminal zero-value share remainder): call `claimRedeemRefund(redeemRequestId, ownerAddress, ownerAddress)`.
* **Cancelling before the target hour** (if you change your mind while `currentEpoch < redeemRequestId`): call `cancelRedeemRequest(redeemRequestId, ownerAddress, ownerAddress)`.

> **Cooldown warning:** Both `cancelRedeemRequest` and `claimRedeemRefund` restart the 1-hour withdrawal cooldown across your entire wallet share balance in that tranche. Claiming funded USDG via `claimRedeem` does **not** restart the cooldown.

---

## Quick reference: exit contract calls

| Step | Contract | Function signature | Caller |
| --- | --- | --- | --- |
| Derive Trading Account | `KernelFactory` | `getAddress((uint256,address,bytes,bytes)[],uint256)` | View |
| Cancel TP/SL + close atomically | `PositionProtectionBook` | `cancelPositionProtectionAndCommitClose(uint64,OrderRequestV3)` | Trading Account (`handleOps`) |
| Cancel TP/SL only | `PositionProtectionBook` | `cancelPositionProtection(uint64)` | Trading Account (`handleOps`) |
| Commit Perps close | `OrderRouter` | `commitOrder(OrderRequestV3)` | Trading Account (`handleOps`) |
| Permissionless order execute | `OrderRouter` | `executeOrder(uint64,bytes[])` *(payable)* | Any funded EOA |
| Permissionless FIFO batch execute | `OrderRouter` | `executeOrderBatch(uint64,bytes[])` *(payable)* | Any funded EOA |
| Expire timed-out order | `OrderRouter` | `expireOrder(uint64)` | Any funded EOA |
| Settle trader claim | `CfdEngine` | `settleTraderClaim(address)` | Trading Account (`handleOps`) |
| Withdraw Margin Account USDG | `MarginClearinghouse` | `withdrawMargin(uint256)` | Trading Account (`handleOps`) |
| Sweep Trading Account USDG | `USDG` | `transfer(address,uint256)` | Trading Account (`handleOps`) |
| Recover EntryPoint ETH deposit | `EntryPoint` | `withdrawTo(address,uint256)` | Trading Account (`handleOps`) |
| Cancel / refund LP deposit | `SeniorVault` / `JuniorVault` | `cancelPendingDeposit(uint256)` | Owner wallet EOA |
| Claim LP deposit shares | `SeniorVault` / `JuniorVault` | `claimDepositShares(uint256)` | Owner wallet EOA |
| Direct withdraw from settled deposit | `SeniorVault` / `JuniorVault` | `requestRedeemFromClaimableDeposit(uint256,uint256,address)` | Owner wallet EOA |
| Queue LP share withdrawal | `SeniorVault` / `JuniorVault` | `requestRedeem(uint256,address,address)` | Owner wallet EOA |
| Permissionless LP epoch settle | `OrderRouter` / `HousePool` | `settleLpEpoch(bytes[])` *(payable)* / `settleLpEpoch(uint256,uint256)` | Any funded EOA |
| Claim funded LP withdrawal USDG | `SeniorVault` / `JuniorVault` | `claimRedeem(uint256,uint256,address,address)` | Owner wallet EOA |
| Reclaim zero-value LP shares | `SeniorVault` / `JuniorVault` | `claimRedeemRefund(uint256,address,address)` | Owner wallet EOA |

## Safety checklist before broadcasting

1. Confirm you are connected to the intended network (**Arbitrum One** `42161` or **Arbitrum Sepolia** `421614`) and that every target address matches [Deployments, contracts and live parameters](deployments-and-parameters.md).
2. Check `PerpsPublicLens.getProtocolStatus()` so you know whether `oracleFrozen`, FAD, degraded mode, or any pause flag is active before closing or redeeming.
3. Simulate every call (`eth_call` / `simulateContract`) before sending — especially inner `Kernel.execute` calldata with `from: EntryPoint` before submitting `EntryPoint.handleOps`.
4. Verify your final USDG balance in your owner wallet on Arbiscan once all transactions confirm.

For related contract details, see [Deployments, contracts and live parameters](deployments-and-parameters.md), [Keepers and permissionless execution](../how-plether-works/keepers-and-permissionless-execution.md), and [Security, audits and governance](security-and-governance.md).

[^bundler]: A service that packages ERC-4337 smart-account UserOperations and submits them to `EntryPoint.handleOps`.
[^lp]: Liquidity provider, a participant that supplies USDG capital to the Senior or Junior tranche vault.
[^keeper]: An unprivileged actor or automated service that submits permissionless order-finalization or LP-settlement transactions.
[^eoa]: Externally owned account, a standard private-key wallet address (such as MetaMask, Rabby, or a hardware wallet).
[^pyth]: Plether's external oracle provider supplying signed updates for the six FX feeds in the Plether Dollar Index.
[^usdg]: USDG (Global Dollar) is Plether's 6-decimal margin and settlement token on Arbitrum One (the Arbitrum Sepolia testnet uses MockUSDG with no real-world value).
[^fifo]: First in, first out; delayed Perps orders execute strictly in order-ID sequence starting at the queue head.
[^fad]: Friday Afternoon Deleverage, Plether's scheduled close-only window around the weekly FX market closure.
[^bps]: Basis points; `100 bps` equals `1%`.
