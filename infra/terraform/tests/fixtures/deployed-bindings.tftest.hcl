# This suite requires the deployed synthetic fixture. Run through
# node scripts/test-terraform-bindings.mjs; active release files stay untouched.
# Synthetic AWS plans: no credentials, live state, deployment or signing.
mock_provider "aws" {
  mock_data "aws_caller_identity" { defaults = { account_id = "932542905614" } }
  mock_data "aws_availability_zones" { defaults = { names = ["ap-southeast-1a", "ap-southeast-1b"] } }
  mock_data "aws_kms_key" {
    defaults = { arn = "arn:aws:kms:ap-southeast-1:932542905614:key/11111111-1111-1111-1111-111111111111" }
  }
  mock_resource "aws_iam_role" {
    override_during = plan
    defaults        = { arn = "arn:aws:iam::932542905614:role/synthetic-test-role" }
  }
  override_resource {
    override_during = plan
    target          = aws_iam_role.api_execution
    values          = { arn = "arn:aws:iam::932542905614:role/synthetic-api-execution" }
  }
  override_resource {
    override_during = plan
    target          = aws_iam_role.aa_reconciler_execution[0]
    values          = { arn = "arn:aws:iam::932542905614:role/synthetic-aa-reconciler-execution" }
  }
  mock_resource "aws_kms_key" {
    override_during = plan
    defaults        = { arn = "arn:aws:kms:ap-southeast-1:932542905614:key/22222222-2222-2222-2222-222222222222" }
  }
  mock_resource "aws_cloudwatch_log_group" {
    override_during = plan
    defaults        = { arn = "arn:aws:logs:ap-southeast-1:932542905614:log-group:/ecs/plether-sepolia" }
  }
  mock_resource "aws_security_group" {
    override_during = plan
    defaults        = { id = "sg-0123456789abcdef0" }
  }
}
variables {
  api_image_digest                       = "sha256:1111111111111111111111111111111111111111111111111111111111111111"
  log_router_image_digest                = "sha256:2222222222222222222222222222222222222222222222222222222222222222"
  db_allocated_storage                   = 20
  db_storage_type                        = "gp3"
  db_final_snapshot_identifier           = "synthetic-test-final-snapshot"
  rpc_url                                = "https://fixture.invalid/spot"
  perps_rpc_url                          = "https://fixture.invalid/perps"
  keeper_private_key                     = "0x1111111111111111111111111111111111111111111111111111111111111111"
  oracle_updater_private_key             = "0x2222222222222222222222222222222222222222222222222222222222222222"
  liquidation_keeper_private_key         = "0x3333333333333333333333333333333333333333333333333333333333333333"
  db_password                            = "synthetic-test-password-only"
  posthog_project_token                  = "phc_test_fixture"
  consolidate_workers                    = true
  provision_self_hosted_aa               = true
  alb_certificate_arn                    = "arn:aws:acm:ap-southeast-1:932542905614:certificate/11111111-1111-1111-1111-111111111111"
  api_hostname                           = "api.sepolia.example.com"
  aa_proxy_origin_token                  = "0000000000000000000000000000000000000000000000000000000000000001"
  alto_entrypoint_simulation_contract_v9 = "0x0000000000000000000000000000000000000022"
  alto_pimlico_simulation_contract       = "0x95CC02A7B69dD46c6DD6Bd56132A24a235D58948"
  perps_settlement_token                 = "0x0000000000000000000000000000000000000001"
  perps_order_router                     = "0x0000000000000000000000000000000000000017"
  perps_order_lifecycle_book             = "0x0000000000000000000000000000000000000016"
  perps_cfd_engine                       = "0x0000000000000000000000000000000000000003"
  perps_margin_clearinghouse             = "0x0000000000000000000000000000000000000002"
  perps_house_pool                       = "0x0000000000000000000000000000000000000009"
  perps_plether_oracle                   = "0x0000000000000000000000000000000000000014"
  perps_senior_vault                     = "0x000000000000000000000000000000000000000b"
  perps_junior_vault                     = "0x000000000000000000000000000000000000000c"
  perps_settlement_monitor_lens          = "0x000000000000000000000000000000000000001b"
  perps_cfd_engine_settlement_sidecar    = "0x0000000000000000000000000000000000000006"
  perps_cfd_engine_lens                  = "0x000000000000000000000000000000000000000e"
  perps_account_lens                     = "0x000000000000000000000000000000000000000d"
  vault_history_house_pool_address       = "0x0000000000000000000000000000000000000009"
  vault_history_senior_vault_address     = "0x000000000000000000000000000000000000000b"
  vault_history_junior_vault_address     = "0x000000000000000000000000000000000000000c"
  perps_indexer_start_block              = "123"
  vault_history_deployment_block         = "123"
  insights_active_competition_slug       = "testnet-trading-2026-09"
  insights_competition_release_id        = "testnet-trading-2026-09"
}
run "accept_complete_deployed_bindings" {
  command = plan
  assert {
    condition     = local.sepolia_core.release.phase == "active" && local.sepolia_core.release.deploymentBlock == 123 && length(local.sepolia_core.contracts) > 20
    error_message = "The baseline must use the complete deployed synthetic Core release."
  }
}
run "reject_mismatched_perps_settlement_token" {
  command = plan
  variables { perps_settlement_token = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_order_router" {
  command = plan
  variables { perps_order_router = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_order_lifecycle_book" {
  command = plan
  variables { perps_order_lifecycle_book = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard, terraform_data.perps_candle_rollout_guard, terraform_data.lp_settlement_keeper_guard]
}
run "reject_mismatched_perps_cfd_engine" {
  command = plan
  variables { perps_cfd_engine = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_margin_clearinghouse" {
  command = plan
  variables { perps_margin_clearinghouse = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_house_pool" {
  command = plan
  variables { perps_house_pool = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_plether_oracle" {
  command = plan
  variables { perps_plether_oracle = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_senior_vault" {
  command = plan
  variables { perps_senior_vault = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_junior_vault" {
  command = plan
  variables { perps_junior_vault = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_settlement_monitor_lens" {
  command = plan
  variables { perps_settlement_monitor_lens = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_cfd_engine_settlement_sidecar" {
  command = plan
  variables { perps_cfd_engine_settlement_sidecar = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_cfd_engine_lens" {
  command = plan
  variables { perps_cfd_engine_lens = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_account_lens" {
  command = plan
  variables { perps_account_lens = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_vault_history_house_pool_address" {
  command = plan
  variables { vault_history_house_pool_address = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_vault_history_senior_vault_address" {
  command = plan
  variables { vault_history_senior_vault_address = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_vault_history_junior_vault_address" {
  command = plan
  variables { vault_history_junior_vault_address = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_perps_indexer_start_block" {
  command = plan
  variables { perps_indexer_start_block = "124" }
  expect_failures = [terraform_data.deployment_target_guard]
}
run "reject_mismatched_vault_history_deployment_block" {
  command = plan
  variables { vault_history_deployment_block = "124" }
  expect_failures = [terraform_data.deployment_target_guard]
}

# Kernel infrastructure uses the full module with mock AWS resources.
run "prepare_dormant_kernel_bindings_for_api_and_reconciler" {
  command = plan

  variables {
    aa_kernel_canary_owners            = [format("0x%040d", 36)]
    aa_reconciler_max_safe_lag_seconds = tostring(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).safeHeadLagSeconds.maximum)
    aa_reconciler_batch_blocks         = "2000"
    aa_kernel_profile_json             = jsonencode(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).profile)
    aa_kernel_sponsorship_json = jsonencode({
      paymaster            = format("0x%040d", 34)
      paymasterCodeHash    = format("0x%064d", 6)
      policyId             = format("0x%064d", 7)
      signerAddress        = format("0x%040d", 35)
      deploymentBlock      = 123
      deploymentBlockHash  = format("0x%064d", 8)
      minDepositWei        = 1000
      verificationGasLimit = 150000
      validitySeconds      = 300
      canaryOwners         = [format("0x%040d", 36)]
      budget = {
        maxCostWei            = 10
        accountOutstandingWei = 100
        clientOutstandingWei  = 100
        globalOutstandingWei  = 1000
        accountHourlyWei      = 100
        globalHourlyWei       = 1000
        globalDailyWei        = 10000
      }
    })
  }

  assert {
    condition     = local.kernel_aa_backend_configured && local.kernel_aa_sponsorship_configured && !local.kernel_aa_sponsorship_enabled
    error_message = "The dormant Kernel gateway must accept the execution and sponsorship profiles without enabling sponsorship."
  }
  assert {
    condition = contains([for entry in local.kernel_aa_environment : entry.name], "AA_KERNEL_ALTO_RPC_URL") && (
      !contains([for entry in local.kernel_aa_environment : entry.name], "AA_KERNEL_PAYMASTER_KMS_KEY_ID")
      && length(aws_iam_role_policy.api_paymaster_kms_signer) == 0
      && contains(local.kernel_aa_environment, { name = "AA_KERNEL_CANARY_OWNERS_JSON", value = jsonencode(var.aa_kernel_canary_owners) })
      && contains(local.kernel_aa_environment, { name = "AA_KERNEL_PUBLIC_ADMISSION", value = "false" })
      && contains(local.kernel_aa_environment, { name = "AA_READINESS_ENFORCEMENT_ENABLED", value = "false" })
      && contains([for entry in local.kernel_aa_environment : entry.name], "AA_FUNDING_COMPONENTS")
      && contains([for entry in local.kernel_aa_environment : entry.name], "AA_FUNDING_INVENTORY_ID")
      && contains(local.kernel_aa_environment, { name = "AA_KERNEL_MAX_SAFE_LAG_SECONDS", value = var.aa_reconciler_max_safe_lag_seconds })
    )
    error_message = "The Kernel API must use explicit canary admission, readiness/funding env vars, and independent RPCs without access to the paymaster signer."
  }
  assert {
    condition = contains([for entry in local.kernel_aa_reconciler_environment : entry.name], "AA_KERNEL_SPONSORSHIP_JSON") && (
      !contains([for entry in local.kernel_aa_reconciler_environment : entry.name], "AA_KERNEL_PAYMASTER_KMS_KEY_ID")
      && local.kernel_aa_secrets[0].name == "AA_SECURITY_RPC_URL"
      && contains(local.kernel_aa_reconciler_environment, { name = "AA_KERNEL_MAX_SAFE_LAG_SECONDS", value = var.aa_reconciler_max_safe_lag_seconds })
      && contains(local.kernel_aa_reconciler_environment, { name = "AA_KERNEL_RECONCILER_BATCH_BLOCKS", value = "2000" })
      && !contains([for entry in local.kernel_aa_reconciler_environment : entry.name], "AA_KERNEL_RECONCILER_IDLE_POLL_SECONDS")
      && length(aws_cloudwatch_metric_alarm.aa_reconciler_scan) == 0
    )
    error_message = "The reconciler receives the current paymaster anchor and independent RPC without signing access."
  }
}

run "activate_public_kernel_v4_sponsorship_and_eth_fallback" {
  command = plan

  variables {
    alto_desired_count                 = 1
    aa_reconciler_desired_count        = 1
    aa_reconciler_poll_seconds         = "2"
    aa_reconciler_idle_poll_seconds    = "10"
    aa_kernel_public_admission         = true
    aa_kernel_canary_owners            = []
    enable_kernel_aa_eth               = true
    enable_kernel_aa_sponsorship       = true
    aa_reconciler_max_safe_lag_seconds = tostring(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).safeHeadLagSeconds.maximum)
    aa_reconciler_batch_blocks         = "2000"
    aa_kernel_profile_json             = jsonencode(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).profile)
    aa_kernel_sponsorship_json = jsonencode({
      paymaster            = format("0x%040d", 34)
      paymasterCodeHash    = format("0x%064d", 6)
      policyId             = format("0x%064d", 7)
      signerAddress        = format("0x%040d", 35)
      deploymentBlock      = 123
      deploymentBlockHash  = format("0x%064d", 8)
      minDepositWei        = 1000
      verificationGasLimit = 150000
      validitySeconds      = 300
      canaryOwners         = []
      budget = {
        maxCostWei            = 10
        accountOutstandingWei = 100
        clientOutstandingWei  = 100
        globalOutstandingWei  = 1000
        accountHourlyWei      = 100
        globalHourlyWei       = 1000
        globalDailyWei        = 10000
      }
    })
  }

  assert {
    condition = (
      local.kernel_aa_backend_configured
      && local.kernel_aa_sponsorship_configured
      && local.kernel_aa_sponsorship_enabled
      && contains(local.kernel_aa_environment, { name = "AA_KERNEL_PUBLIC_ADMISSION", value = "true" })
      && contains(local.kernel_aa_environment, { name = "AA_KERNEL_ETH_ENABLED", value = "true" })
      && contains(local.kernel_aa_environment, { name = "AA_KERNEL_SPONSORSHIP_ENABLED", value = "true" })
      && !contains([for entry in local.kernel_aa_environment : entry.name], "AA_KERNEL_CANARY_OWNERS_JSON")
      && contains([for entry in local.kernel_aa_environment : entry.name], "AA_KERNEL_PAYMASTER_KMS_KEY_ID")
      && length(aws_iam_role_policy.api_paymaster_kms_signer) == 1
      && length(aws_iam_role_policy.api_paymaster_kms_key_metadata) == 1
      && length(aws_cloudwatch_metric_alarm.keeper_task_missing) == 1
    )
    error_message = "Active Kernel v4 public sponsorship + ETH fallback must enable KMS signing, omit canary owners, and monitor keeper liveness."
  }

  assert {
    condition = (
      contains(local.kernel_aa_reconciler_environment, { name = "AA_KERNEL_RECONCILER_POLL_SECONDS", value = "2" })
      && contains(local.kernel_aa_reconciler_environment, { name = "AA_KERNEL_RECONCILER_IDLE_POLL_SECONDS", value = "10" })
      && contains(local.kernel_aa_reconciler_environment, { name = "AA_KERNEL_RECONCILER_FAILURE_PAUSE_SECONDS", value = "60" })
      && !contains([for entry in local.kernel_aa_environment : entry.name], "AA_KERNEL_RECONCILER_IDLE_POLL_SECONDS")
    )
    error_message = "Only the reconciler should receive the idle interval, preserving active polling and failure pauses."
  }

  assert {
    condition = (
      aws_cloudwatch_log_metric_filter.aa_reconciler_scan["issuance-paused"].metric_transformation[0].value == "$.issuance_paused"
      && aws_cloudwatch_log_metric_filter.aa_reconciler_scan["verification-age"].metric_transformation[0].value == "$.last_success_age_seconds"
      && aws_cloudwatch_log_metric_filter.aa_reconciler_scan["verification-age"].pattern == "{ $.container_name = \"plether-aa-reconciler\" && $.event = \"kernel_aa_reconciliation_scan\" && $.last_success_age_seconds >= 0 }"
      && aws_cloudwatch_metric_alarm.aa_reconciler_scan["issuance-paused"].threshold == 1
      && aws_cloudwatch_metric_alarm.aa_reconciler_scan["issuance-paused"].treat_missing_data == "ignore"
      && aws_cloudwatch_metric_alarm.aa_reconciler_scan["verification-age"].threshold == 90
      && aws_cloudwatch_metric_alarm.aa_reconciler_scan["verification-age"].period == 60
      && aws_cloudwatch_metric_alarm.aa_reconciler_scan["verification-age"].treat_missing_data == "breaching"
    )
    error_message = "Idle polling requires separate alerts for durable pauses and stale or missing verification samples."
  }
}

run "reject_idle_poll_faster_than_active" {
  command = plan

  variables {
    aa_reconciler_poll_seconds      = "2"
    aa_reconciler_idle_poll_seconds = "1"
  }
  expect_failures = [var.aa_reconciler_idle_poll_seconds]
}

run "reject_idle_poll_above_sixty_seconds" {
  command = plan

  variables {
    aa_reconciler_idle_poll_seconds = "61"
  }
  expect_failures = [var.aa_reconciler_idle_poll_seconds]
}

run "reject_noncanonical_idle_poll" {
  command = plan

  variables {
    aa_reconciler_idle_poll_seconds = "010"
  }
  expect_failures = [var.aa_reconciler_idle_poll_seconds]
}

run "accept_kernel_profile_at_minimum_safe_lag" {
  command = plan

  variables {
    aa_kernel_profile_json             = jsonencode(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).profile)
    aa_reconciler_max_safe_lag_seconds = tostring(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).safeHeadLagSeconds.minimum)
  }
}

run "reject_kernel_staker_profile" {
  command = plan

  variables {
    aa_kernel_profile_json = jsonencode(merge(
      jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).profile,
      {
        staker         = format("0x%040d", 9)
        stakerCodeHash = format("0x%064d", 9)
      },
    ))
  }

  expect_failures = [terraform_data.self_hosted_aa_guard]
}
