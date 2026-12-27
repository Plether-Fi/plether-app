# Self-hosted Kernel account abstraction on Arbitrum Sepolia

Kernel v4 is the sole account-abstraction stack for Plether Perps. The API accepts owner-signed operations using the index-zero Kernel v4 UUPS account, EntryPoint 0.9 and a single Plether verifying paymaster (`PletherKernelVerifyingPaymaster`). The same account supports gas sponsorship, self-paid ETH via Alto, and direct Pay-from-wallet EntryPoint submission. SimpleAccount (EntryPoint v0.8) support and the temporary `kernel-canary` stack have been retired; all Kernel v4 infrastructure is managed directly in `infra/terraform/`.

## Qualification and deployment evidence

Run the pinned [local qualification harness](../../scripts/kernel-qualification/run.mjs) with the exact upstream Alto image and direct-factory Core paymaster artifact. It installs the pinned EntryPoint, Kernel factory, implementation and ECDSA validator on an isolated Anvil chain and exercises sponsored and ETH-paid operations. Independently attest the deployed runtime hashes, simulator, paymaster deployment block and hash on two RPC providers at a common safe block. [Source and artifact pins](../../scripts/kernel-qualification/pins.json)

The private Alto v0.9 service (`plether-alto` in `infra/terraform/alto.tf`) uses a managed Arbitrum Sepolia HTTPS RPC from SSM and the pinned upstream `ghcr.io/pimlicolabs/alto:v1.2.8` ARM64 image. Set `ALTO_SAFE_MODE=false` and `ALTO_DANGEROUS_SKIP_USER_OPERATION_VALIDATION=false`. Alto performs normal account and paymaster simulation. The private gateway applies the exact action, owner, fee and runtime policy, and the API and reconciler retain independent RPC checks. Trace-based ERC-7562 opcode, storage, role and reputation checks are outside this Sepolia configuration. [Sepolia AA decision](../adr/0002-self-hosted-account-abstraction.md#kernel-v09-validation-on-sepolia)

Deploy Alto with `.github/workflows/deploy-alto.yml` (`entrypoint_version: '0.9'`), deploy the API and `plether-aa-reconciler` with `.github/workflows/deploy-backend.yml`, and deploy the web app with `.github/workflows/deploy-frontend.yml`.

### Legacy SimpleAccount retirement and database migration

Before or during the production cutover from SimpleAccount to Kernel v4:

1. Apply `infra/terraform/` with the reviewed Kernel v4 profile (`kernel-sepolia-direct-v1`), EntryPoint v0.9 Alto configuration, and `AA_KERNEL_PUBLIC_ADMISSION=true` (preserving the existing `PletherKernelVerifyingPaymaster` KMS key).
2. Run `apps/backend/config/migrations/drop-simple-account-aa-v1.sql` against a backed-up database to drop retired SimpleAccount, close-assistance, and commitment-hint tables (`aa_worker_readiness` and all `aa_kernel_*` tables are retained).
3. Deploy Alto (`deploy-alto.yml`), then backend (`deploy-backend.yml`), then frontend (`deploy-frontend.yml`) and Insights (`deploy-insights.yml`), and verify `/api/aa/status`, `/api/readiness`, and `/api/perps/v1/aa/kernel/rpc`.
4. Decommission any remaining legacy `kernel-canary` ECS services/ALBs once traffic is served exclusively by core `plether-api`, `plether-alto`, and `plether-aa-reconciler`.

### Prior Nitro SafeMode evidence

The previous Staker-aware candidate passed 11 signed operations on local Anvil and two on disposable Nitro. It also included one private Sepolia ETH-paid operation, with 422,896 estimated total gas, 52,102 preverification gas and 320,767 actual gas. Preserve this evidence for its original profile. Qualify the managed RPC, direct factory, new paymaster and real wallets for `kernel-sepolia-direct-v1`. [Disposable Nitro evidence](./evidence/kernel-nitro-safemode-2026-11-20.json) · [Previous Sepolia receipt](https://sepolia.arbiscan.io/tx/0xc6c01aa32bc58de8ec96dd1dafa0c154a006376f9b9a6b6695e1733b17d49fb9)

### Sponsored follow-up canary evidence

The opt-in Sepolia homepage ran App candidate `6b95f26d9350002d110a85f6afcab1f89bf06d6a` against `kernel-sepolia-direct-v1` and API task `plether-sepolia-kernel-api:11`. Both wallets filled a second sponsored order while the first sponsorship reservation was still awaiting safe-chain reconciliation. [App PR #471](https://github.com/Plether-Fi/plether-app/pull/471)

- External filled orders #41451 and #41454 on 2026-11-23 at 20:14:37 and 20:15:26 UTC. At 20:15:28 UTC the reconciler was at block `332071132`, behind the first commit at block `332073685`. [First fill](https://sepolia.arbiscan.io/tx/0x473d9c8867bfe81e02148ae8ec7b1286dfdaeecca43709dbb0c817382fc406e7) · [Second fill](https://sepolia.arbiscan.io/tx/0x8df9ee71712013d8b1f1053232fd68c57ffec3f90a09947b0ae7f3646db55e94)
- Privy filled orders #43909 and #43914 on 2026-11-24 at 08:46:51 and 08:47:33 UTC. The sponsored commits used consecutive EntryPoint nonces `2` and `3`. At 08:47:28 UTC and again at 08:48:32 UTC, the reconciler was at block `332238778`, behind the first commit at block `332240577`. Privy also filled an order using wallet-paid gas before the sponsored pair. [First fill](https://sepolia.arbiscan.io/tx/0x95d63e1ab2a13ba34d0a5b60f6a10ffac22048d69eb223f3c33d4d144fda5d6c) · [Second fill](https://sepolia.arbiscan.io/tx/0x499af0932c73bb2ce4117f8053b86dfd5416be4d00844200b3a291eb9c9255e0) · [Wallet-paid fill](https://sepolia.arbiscan.io/tx/0x7299ebb82363d079d593b5f9255f043990550fb816c91ab4547b896cddd36e46)

The paymaster pause was confirmed through two RPC providers on 2026-11-24. After the pause the homepage manifest reported wallet-paid gas ready and sponsorship unavailable. The running API task had public admission disabled and the two-owner canary allowlist. [Pause transaction](https://sepolia.arbiscan.io/tx/0x944e630e0f92ebf7a5ea0da75deb0c8102f784b3126c919d99cf37a653242969)

The [shared deployment test fixture](../../apps/backend/test/fixtures/kernel-deployment.json) records the reviewed canary profile, gas limits, and safe-head lag bounds. Update its expectations with any reviewed policy change and run the backend, frontend, mocked Terraform, and qualification checks together. Each runtime validates its own inputs.

The [isolated Pages canary procedure](../../scripts/kernel-qualification/pages-canary.md) uses `https://plether-kernel-canary.pages.dev`. Check the intended Privy app's allowed-origin policy first: test an empty development-app list as-is, or add the exact preview origin without removing existing entries if a list is already enforced. Deploy `stage_preview` with the Kernel API route closed to connect the external and Privy wallets and copy each public owner EOA address from Trading Account activity. Set the canary owner allowlist and finish contract and API attestations before `active_canary`. After opening the route, wait for a healthy API target group and verify 403 unauthenticated and 400 authenticated invalid-JSON controls; a new attachment may briefly return 503. Then dispatch `active_canary` and invite wallet approvals. Real wallet approvals and live gas evidence are still required after the active preview is live.

| Field | Value |
| --- | --- |
| `deployment` | `kernel-sepolia-direct-v1` for this deployment and its database scope |
| `chainId`, `entryPointVersion` | `421614`, `"0.9"` |
| `entryPoint`, `entryPointCodeHash` | Canonical v0.9 EntryPoint address and attested runtime hash |
| `factory`, `factoryCodeHash` | Verified KernelFactory address and runtime hash. First UserOperations call its canonical `deploy` initializer directly |
| `implementation`, `implementationCodeHash` | Verified KernelUUPS address and runtime hash |
| `validator`, `validatorCodeHash` | Verified ECDSA validator address and runtime hash |
| `accountCodeHash` | Runtime hash of a real index-zero account from the reviewed factory |
| `accountVersion`, `accountIndex` | `"kernel-v4-uups"`, `0` |

The API needs `DATABASE_URL`, `PERPS_RPC_URL`, `AA_SECURITY_RPC_URL` from an independent provider on a different host, `AA_KERNEL_ALTO_RPC_URL` for private Alto and the trusted Worker-to-origin `AA_PROXY_ORIGIN_TOKEN`. The reconciler needs the database and two RPC providers. Optional `PERPS_RPC_AUTH_TOKEN` authenticates the API's primary RPC. The canary Alto task gets `ALTO_RPC_URL` as the managed HTTPS endpoint from SSM. The API holds the KMS signing permission. API startup requires a deployed Arbitrum Sepolia release. The gateway checks its compiled release pins and reads the target bytecode from both providers before admitting an operation. [Terraform configuration](../../infra/terraform/README.md)

Both Kernel services use `AA_RECONCILER_SECONDARY_RPC_URL` as a fallback only when `AA_SECURITY_RPC_URL` is unset. An empty or invalid value for the preferred setting fails startup. Confirm that each hostname belongs to a separately operated provider.

An isolated Kernel API sharing the live Sepolia database sets `KERNEL_CANARY_API_MODE=true` and `API_BACKGROUND_WORKERS_ENABLED=false`. Startup rejects a canary with generic background workers enabled. The dedicated Kernel reconciler runs as its own service. The canary API and reconciler attach the live AA reconciler database client security group by exact ID. Preserve that group identity while the canary is running; a live core replacement could sever canary database access. Recheck the ID on every canary Terraform plan and retire the canary before replacing it.

## Sponsorship configuration

Deploy a newly reviewed `PletherKernelVerifyingPaymaster` from `plether-core` in the paused state. The direct factory constructor and initCode policy require a new contract address and runtime hash. Fund its EntryPoint gas deposit and attest its code, owner, signer, policy and canonical deployment transaction. The direct factory and paymaster have no required EntryPoint stake for this Sepolia profile. Record the new attested paymaster address and runtime hash in the frontend pins before building the sponsored wallet preview.

Before replacing the old task definitions on the same stack, stop admitting new operations on the Staker-aware deployment and drain its signed ETH-paid and sponsored operations with the old API and reconciler. Check canonical outcomes and confirm that no reservations or accepted account lanes are outstanding. Both deployments share the same EntryPoint nonce lane for a given account even though the database and browser recovery keys are deployment-scoped. Keep the old profile, paymaster binding and cursor for recovery until the drain completes. An unsigned review can be prepared again under the new profile.

Supply `AA_KERNEL_SPONSORSHIP_JSON` to the API and the reconciler with `paymaster`, `paymasterCodeHash`, `policyId`, `signerAddress`, `deploymentBlock`, `deploymentBlockHash`, `minDepositWei`, `verificationGasLimit`, `validitySeconds`, `canaryOwners` and `budget`. The budget object has integer Wei fields `maxCostWei`, `accountOutstandingWei`, `clientOutstandingWei`, `globalOutstandingWei`, `accountHourlyWei`, `globalHourlyWei` and `globalDailyWei`. Set a bounded canary allowlist and confirm the signer address matches the dedicated `AA_KERNEL_PAYMASTER_KMS_KEY_ID` on the API.

Start with both admission flags `AA_KERNEL_ETH_ENABLED` and `AA_KERNEL_SPONSORSHIP_ENABLED` false. Set `AA_KERNEL_CANARY_OWNERS_JSON` to the external and Privy test EOA addresses before enabling either mode. Both modes reject other owners at preparation and fresh submission. The eventual public ETH rollout requires the separate `AA_KERNEL_PUBLIC_ADMISSION=true` switch and removal of the canary list. Test ETH admission first. Enable issuance only after confirming the funded, attested paymaster, fresh reconciliation state, and the sponsor and ETH acceptance cases. Disabling new sponsorship issuance preserves access to already signed authorizations and status. Keep the same deployment scope, paymaster binding and chain evidence until signed authorizations settle or safely expire. Stop issuance and investigate a reconciliation pause before taking administrative action.

## Gateway and verification

The browser posts JSON-RPC to `/api/perps/v1/aa/kernel/rpc`. The Worker forwards it to `/api/aa/kernel/rpc` with its origin token. Responses use `Cache-Control: no-store`.

| Method | Result |
| --- | --- |
| `plether_getKernelManifest` | Version, approved account pins, Perps release, trading addresses, paymaster and independent readiness for each payment mode |
| `plether_prepareUserOperation` | A versioned, immutable operation including the selected payer, bounds, expiry and recovery token. Funding and account state are read at a recent block agreed by both providers |
| `plether_sendUserOperation` | The exact accepted and relayed UserOperation hash |
| `plether_getUserOperationStatus` | Pending status, observed inclusion from both RPCs, or terminal status with safe-chain evidence |
| `plether_prepareUserOperationCancellation` | A fee quote for an owner-approved ETH-paid replacement of a pending ETH operation on the same nonce |
| `plether_sendUserOperationCancellation` | The exact accepted and relayed cancellation hash |

Prepare with `version: 1`, a random 32-byte `preparationId`, `mode` of `"eth"` or `"sponsored"`, `sender`, `callData` and the paired factory fields for an undeployed account. Submit the same preparation ID, version and mode with the full `operation` including the owner signature. Look up status by version, preparation ID and UserOperation hash. Treat the optional recovery token as a credential. The account adapter uses a zero nonce key and the same account for both modes. [Viem adapter](../../apps/frontend/src/perps-aa/kernelAccount.ts) · [Gateway](../../apps/backend/src/Plether/AA/KernelGateway.hs)

Verify initial deployment with each payment mode, then switch the payer for a subsequent operation on the same account. Confirm onchain payer and actual gas, exact hash parity, and recovery from an uncertain relay response. The ETH path must remain available during a sponsor-only pause. Check an ETH-paid operation creates no sponsorship authorization and uses no KMS call. Capture readiness and canonical evidence before enabling either mode on a fresh deployment.

## Recovering from a dual-provider outage

The public [mainnet status](https://insights.plether.com/api/insights/v1/sponsored/status)
and [Sepolia status](https://insights.sepolia.plether.com/api/insights/v1/sponsored/status)
distinguish the admission gate from an on-chain pause. A deposit top-up or an
on-chain unpause cannot clear a database safety pause.

1. Establish the outage timeline from both providers, gateway and node logs.
   Review every subsequent inconsistency and paymaster warning. The ledger
   preserves the first pause reason even if a different fault occurs later.
   Stop if any inconsistency remains unresolved.
2. Require both replicas to report sustained healthy primary probes and
   strict reads. Check the latest, safe and finalized comparisons. Verify
   public admission, the signer address against the enabled KMS public key,
   deposit, bundler and budget. Keep the primary on its authenticated
   `/primary` route and the secondary independently operated.
3. Check that the normal reconciler has continuously scanned from its saved
   cursor and is logging fresh `kernel_aa_reconciliation_caught_up` events.
   It can still scan while issuance is paused. If pruned state prevents
   progress, obtain independently verified historical evidence and replay
   every interval under separate review. Never edit a cursor to jump a gap.
4. Run [recover-kernel-sponsorship.mjs](../../apps/backend/scripts/recover-kernel-sponsorship.mjs)
   with Node 26 in a private one-off task. Use the deployed reconciler's
   image, network, public Kernel settings and four secret references
   (`DATABASE_URL`, `PERPS_RPC_URL`, `PERPS_RPC_AUTH_TOKEN` and
   `AA_SECURITY_RPC_URL`). No signing permission is needed. The script uses
   the protection worker's pinned dependencies. Supply the reviewed script
   as the Node entry point. Never pass secrets as command arguments.
5. Run with no arguments first. The tool requires the exact unavailability
   pause, no pending sponsored operations or open liabilities, recent ledger
   activity and an unchanged agreed safe boundary matching the ledger.
   It checks deployment and runtime pins, deposit and pause state through
   the Plether gateway and the chain-specific Alchemy secondary. A provider
   change requires reviewing the endpoint allowlist first.
6. Review the dry run's `verified` value against the intended network,
   deployment, paymaster, height and hash. Record it with the incident and
   operator identity. Check the latest production caught-up log at that
   height and rule out any subsequent failure. A ledger write alone can also
   result from a repeated pause. Supply the log's safe height and Unix time
   in seconds within two minutes of the event. Only after approval run with
   `--resume '<verified>' --caught-up '<height>@<unix-seconds>'`.
   A moved boundary, changed row or busy sponsor lock requires a new review.
   The command clears only the scoped outage reason under the same advisory
   lock used for sponsorship. It leaves the success timestamp null.
7. Require a subsequent production verification, fresh public status, healthy
   deposit and a true `readiness.sponsored` in `plether_getKernelManifest`.
   Check ETH and wallet readiness, monitor for another pause and verify the
   first real settlement. Do not generate a user operation to test readiness.

## Frontend review and operation recovery

Build the fresh site with `VITE_PERPS_KERNEL_AA_DEPLOYMENT` set to the exact `deployment` value from `AA_KERNEL_PROFILE_JSON`. The frontend requires the selected gateway profile and the compiled Perps release to match. The wallet header opens Trading Account activity even with no history. Its **Gas sponsorship** switch saves the mode per deployment, chain and account. Reviews show the selected payer and the maximum ETH charge for a user-paid operation. A preference change invalidates an unsigned review. The browser signs and submits the reviewed bytes under the shared account lane and keeps the recovery token local.

After connecting a wallet, users can set their preference during account setup or a gateway outage. The pinned Kernel profile derives one account per owner and deployment, so the choice carries over when the account is verified. Both submission modes still require live readiness.

Use **Check status** to recover an uncertain send. An exact resend uses the saved signature and payer. An ETH-paid attempt also offers **Review cancellation**. The owner reviews the maximum ETH cost before signing a fixed, same-nonce replacement. Counterfactual cancellation includes deployment gas and may create the account. On the opt-in Sepolia homepage, Activity shows inclusion from the browser RPC and the journal retains the attempt until safe-chain recovery finishes. An expired attempt that the browser can prove it never relayed offers **Discard unsent operation**. An operation receipt reports the actual gas charge, including for a revert. Order activity reports keeper execution separately from operation inclusion.

On the opt-in Sepolia homepage, a verified successful inclusion lets the owner review the next action in the same gas mode. The browser requires a newer live nonce. The gateway verifies the nonce, funding and account state at the agreed live head. Sponsored follow-ups are enabled for `kernel-sepolia-direct-v1` when the gateway and sponsor allowlists contain the same two owners. The database fences any pending operation at or above the attested nonce and any pending operation in a different gas mode. Older sponsored operations keep their reservations until safe-chain settlement. Deploy the canary API before the homepage. Drain pending operations before rolling back to a version that restores the account-wide pending index.

The two-wallet homepage opt-in uses **Pay from wallet** when Gas sponsorship is off. The owner signs the zero-fee Kernel UserOperation and then sends a zero-value transaction to the pinned EntryPoint from the same wallet. The Arbitrum Sepolia wallet pays the outer gas fee. The gateway's ETH readiness still gates new wallet-paid actions. Wallet-paid attempts share the account nonce and browser journal with earlier Alto attempts. Activity verifies the outer transaction and the inner UserOperation event, and shows the wallet's actual gas charge. Use the owner wallet to speed up or cancel a pending outer transaction.

ETH-paid preparation records a historical block agreed by both providers as a starting point for recovering aged-out receipts. This can be an older safe or finalized block. The quote uses current account state and can proceed before a recent funding transfer is safe.

When the original relay failed to reach the gateway, cancellation review can reserve the same nonce using the exact signed original and its recovery token. The gateway can relay only the reviewed cancellation from that reservation. If an independent lookup lacks canonical evidence, the operation remains pending.

## Onboarding and gas funding

Before showing the ETH funding address, the app derives Kernel index zero from the connected owner and checks the factory, implementation, validator and EntryPoint at a recent block. The gateway agrees on an explicit recent height and hash with two independent RPC providers before preparing or relaying a transaction. For a deployed account it also checks the proxy implementation, root validator and owner. The gateway, testnet margin funding and Insights registration use the same owner derivation. A first UserOperation uses the canonical `KernelFactory.deploy` initializer and is checked again at its canonical inclusion block. The same owner and pinned index-zero derivation retain the same funding address across the factory transport change. Reprepare any unsigned reviews under the new deployment scope.

Use a supported embedded or external EOA with empty code for the initial ECDSA profile. Contract wallets and delegated owners require different onboarding support.

Trading Account activity shows the account's native ETH and any EntryPoint deposit separately from Perps margin. **Add ETH** sends a wallet-paid transfer to the verified Arbitrum Sepolia address or lets the user copy it. Once the transfer is included and both providers report the funds on the same recent chain, return to review for a fresh gas quote. An estimate made to calculate an unfunded account's shortfall is advisory. Preparation and relay use actual chain balances.

For ETH recovery, select the source balance and review the transfer to the verified owner and the maximum network fee. An ETH-paid withdrawal must leave enough prefund for itself. This can leave a small balance. Follow the gateway's current sponsorship policy for owner withdrawals. The local qualification used direct Alto RPC and a local paymaster signature to sweep a remaining EntryPoint deposit after sponsorship resumed. That sweep exercised the contracts and bundler.

The welcome allocation credits testnet USDG margin directly, once per owner and program. It does not supply ETH for gas. Insights registration keeps its existing owner approval and records the verified Kernel trading address.
