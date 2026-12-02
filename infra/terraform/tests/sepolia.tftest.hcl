# Synthetic AWS plans: no credentials, live state, deployment or signing.
mock_provider "aws" {
  mock_data "aws_caller_identity" { defaults = { account_id = "932542905614" } }
  mock_data "aws_availability_zones" { defaults = { names = ["ap-southeast-1a", "ap-southeast-1b"] } }
  mock_data "aws_kms_key" {
    defaults = { arn = "arn:aws:kms:ap-southeast-1:932542905614:key/11111111-1111-1111-1111-111111111111" }
  }
  mock_data "aws_ec2_managed_prefix_list" {
    defaults = { id = "pl-31a34658" }
  }
  mock_resource "aws_cloudfront_distribution" {
    override_during = plan
    defaults        = { id = "E1234567890ABC", domain_name = "d111111abcdef8.cloudfront.net" }
  }
  mock_resource "aws_ssm_parameter" {
    override_during = plan
    defaults        = { arn = "arn:aws:ssm:ap-southeast-1:932542905614:parameter/plether/sepolia/synthetic" }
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
    target          = aws_ssm_parameter.posthog_otlp_authorization_header[0]
    values          = { arn = "arn:aws:ssm:ap-southeast-1:932542905614:parameter/plether/sepolia/posthog-otlp-authorization-header" }
  }
  override_resource {
    override_during = plan
    target          = aws_lb_listener.alto[0]
    values          = { arn = "arn:aws:elasticloadbalancing:ap-southeast-1:932542905614:listener/app/plether-sepolia-alto/1111111111111111/2222222222222222" }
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
  override_resource {
    override_during = plan
    target          = aws_ecr_repository.api
    values          = { repository_url = "932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api-sepolia" }
  }
  override_resource {
    override_during = plan
    target          = aws_ecr_repository.otel_log_router
    values          = { repository_url = "932542905614.dkr.ecr.ap-southeast-1.amazonaws.com/plether-otel-log-router-sepolia" }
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
  alto_entrypoint_simulation_contract_v9 = "0x9c3c25a084AE8B1df3B2e82bb07Dac4E115C9Ae1"
  alto_pimlico_simulation_contract       = "0x95CC02A7B69dD46c6DD6Bd56132A24a235D58948"
}

run "runtime_images_are_pinned_by_reviewed_digest" {
  command = plan
  assert {
    condition     = endswith(local.api_image, "@${var.api_image_digest}") && endswith(local.log_router_image, "@${var.log_router_image_digest}")
    error_message = "Application and FireLens task images must use immutable digests."
  }
}

run "running_services_reject_unqualified_bootstrap_images" {
  command = plan
  variables {
    api_image_digest        = ""
    log_router_image_digest = ""
  }
  expect_failures = [terraform_data.runtime_image_guard]
}

run "application_rpc_preserves_the_existing_alchemy_parameter_and_alto" {
  command = plan
  variables {
    application_rpc_url_ssm_parameter_name             = "/plether/sepolia/app-rpc-url"
    perps_rpc_auth_token_ssm_parameter_name            = "/plether/sepolia/rpc-gateway-token"
    aa_reconciler_secondary_rpc_url_ssm_parameter_name = "/plether/sepolia/aa-reconciler-secondary-rpc-url"
    alto_rpc_url_ssm_parameter_name                    = "/plether/sepolia/perps-rpc-url"
  }
  assert {
    condition = (
      aws_ssm_parameter.perps_rpc_url.name == "/plether/sepolia/perps-rpc-url" &&
      nonsensitive(aws_ssm_parameter.perps_rpc_url.value) == "https://fixture.invalid/perps" &&
      local.application_rpc_url_parameter_arn == "arn:aws:ssm:ap-southeast-1:932542905614:parameter/plether/sepolia/app-rpc-url" &&
      local.alto_rpc_url_parameter_arn == "arn:aws:ssm:ap-southeast-1:932542905614:parameter/plether/sepolia/perps-rpc-url"
    )
    error_message = "Application consumers must move to their own parameter without overwriting the original Alchemy value or redirecting Alto."
  }
}

run "reject_application_rpc_from_another_environment" {
  command = plan
  variables {
    application_rpc_url_ssm_parameter_name = "/plether/mainnet/app-rpc-url"
  }
  expect_failures = [var.application_rpc_url_ssm_parameter_name]
}

run "reject_insights_without_release_bindings" {
  command         = plan
  expect_failures = [terraform_data.deployment_target_guard, aws_ecs_task_definition.api]
  variables {
    insights_active_competition_slug = "testnet-trading-2026-09"
    insights_competition_release_id  = "testnet-trading-2026-09"
  }
  assert {
    condition = !local.kernel_aa_backend_configured && contains(local.insights_competition_environment, {
      name = "INSIGHTS_COMPETITION_RELEASE_ID", value = "testnet-trading-2026-09"
    })
    error_message = "The API, indexer, and snapshot worker must share the September release binding without requiring Kernel AA."
  }
}

run "reject_historical_lifecycle_without_release_bindings" {
  command = plan
  variables {
    perps_order_lifecycle_book = "0x519f57a34fb440c42bfd2d8328d2f80349af3872"
  }
  expect_failures = [terraform_data.deployment_target_guard, terraform_data.perps_candle_rollout_guard, terraform_data.lp_settlement_keeper_guard]
}

run "preserve_singapore_identity" {
  command = plan
  assert {
    condition     = !local.alto_safe_mode && local.alto_ecr_image_tag == "v1.2.8-arm64-b37c5697bc53"
    error_message = "Arbitrum Sepolia Kernel v4 Alto must pin v1.2.8 with safe mode disabled for direct-factory validation."
  }
  assert {
    condition     = jsonencode(local.alto_entrypoint) == jsonencode(["node", "/app/src/esm/cli/alto.js"])
    error_message = "Alto must run the upstream CLI entrypoint directly without any preload wrapper."
  }
  assert {
    condition     = aws_ecs_service.api.platform_version == "1.4.0"
    error_message = "AA administration requires the API source service to pin reviewed Fargate 1.4.0."
  }
  assert {
    condition     = aws_ecs_cluster.main.name == "plether-sepolia" && aws_ssm_parameter.perps_rpc_url.name == "/plether/sepolia/perps-rpc-url" && !aws_lb.api.internal && aws_iam_openid_connect_provider.github_actions.url == "https://token.actions.githubusercontent.com"
    error_message = "Existing Singapore identities, public API and shared OIDC provider must be preserved."
  }
  assert {
    condition     = !local.kernel_aa_backend_configured && !local.aa_gateway_enabled && aws_ecs_service.alto[0].desired_count == 0 && aws_ecs_service.aa_reconciler[0].desired_count == 0
    error_message = "Preparation must not start services or enable Kernel AA execution."
  }
}

run "accept_active_kernel_v4_alto_v128" {
  command = plan
  variables {
    aa_reconciler_secondary_rpc_url_ssm_parameter_name = "/plether/sepolia/secondary-rpc-url"
    alto_entrypoint_simulation_contract_v9             = "0x1111111111111111111111111111111111111111"
    alto_desired_count                                 = 1
  }
  assert {
    condition = (
      !local.alto_safe_mode &&
      local.alto_ecr_image_tag == "v1.2.8-arm64-b37c5697bc53" &&
      contains(local.alto_log_router_container.environment, { name = "SERVICE_VERSION", value = "alto-v1.2.8" }) &&
      jsonencode(local.alto_gas_environment) == jsonencode([
        { name = "ALTO_MAX_GAS_PER_USER_OP", value = "17000000" },
        { name = "ALTO_MAX_GAS_PER_BUNDLE", value = "20000000" },
      ]) &&
      contains(local.alto_environment, {
        name  = "ALTO_ENTRYPOINT_SIMULATION_CONTRACT_V9"
        value = "0x1111111111111111111111111111111111111111"
      }) &&
      contains(local.alto_environment, {
        name  = "ALTO_ENTRYPOINTS"
        value = "0x433709009b8330fda32311df1c2afa402ed8d009"
      })
    )
    error_message = "Active Kernel v4 Alto must run v1.2.8 on EntryPoint v0.9 with the v0.9 simulator and 17M/20M gas caps."
  }
  assert {
    condition     = !local.kernel_aa_backend_configured && !local.aa_gateway_enabled
    error_message = "Starting Alto without a Kernel profile must not expose or fund API execution."
  }
}

run "kernel_v4_reconciler_alarms_use_kernel_events" {
  command = plan
  variables {
    operations_alarm_sns_topic_arn = "arn:aws:sns:ap-southeast-1:932542905614:synthetic-operations"
  }
  assert {
    condition = (
      aws_cloudwatch_log_metric_filter.aa_reconciler_heartbeat[0].pattern == "{ $.container_name = \"plether-aa-reconciler\" && $.event = \"kernel_aa_reconciliation_caught_up\" }" &&
      aws_cloudwatch_log_metric_filter.aa_reconciler_paymaster_low_deposit[0].pattern == "{ $.container_name = \"plether-aa-reconciler\" && $.level = \"WARN\" && $.event = \"kernel_aa_paymaster_unavailable\" }" &&
      aws_cloudwatch_log_metric_filter.aa_reconciler_rpc_unavailable[0].pattern == "{ $.container_name = \"plether-aa-reconciler\" && $.level = \"WARN\" && $.event = \"kernel_aa_reconciliation_unavailable\" }" &&
      contains(local.aa_reconciler_fatal_events, "kernel_aa_reconciliation_paused") &&
      contains(local.aa_reconciler_fatal_events, "kernel_aa_reconciler_crashed") &&
      contains(local.aa_reconciler_fatal_events, "kernel_aa_reconciler_schema_invalid")
    )
    error_message = "Reconciler CloudWatch log metric filters must match Kernel v4 structured event names and severities."
  }
}

run "reject_stopped_core_kernel_reconciler_with_oversized_batch" {
  command = plan
  variables {
    aa_reconciler_secondary_rpc_url_ssm_parameter_name = "/plether/sepolia/secondary-rpc-url"
    aa_reconciler_batch_blocks                         = "2001"
  }
  expect_failures = [terraform_data.rpc_log_range_policy_guard]
}

run "reject_kernel_alto_with_v8_entrypoint" {
  command = plan
  variables {
    alto_entrypoint_address = "0x4337084D9E255Ff0702461CF8895CE9E3b5Ff108"
  }
  expect_failures = [terraform_data.self_hosted_aa_guard]
}

run "reject_kernel_without_simulator" {
  command = plan
  variables {
    alto_entrypoint_simulation_contract_v9 = ""
    alto_desired_count                     = 1
  }
  expect_failures = [terraform_data.self_hosted_aa_guard]
}

run "reject_shared_secondary_rpc_parameter" {
  command = plan
  variables {
    aa_reconciler_secondary_rpc_url_ssm_parameter_name = "/plether/sepolia/perps-rpc-url"
  }
  expect_failures = [terraform_data.self_hosted_aa_guard]
}

run "reject_kernel_protection_without_payment_mode" {
  command = plan
  variables {
    enable_kernel_aa_protection_commits = true
    protection_worker_desired_count     = 1
    protection_worker_execution_enabled = true
    protection_worker_private_key       = "0x5555555555555555555555555555555555555555555555555555555555555555"
  }
  expect_failures = [terraform_data.self_hosted_aa_guard]
}

run "reject_kernel_protection_without_running_worker" {
  command = plan
  variables {
    enable_kernel_aa_protection_commits = true
  }
  expect_failures = [terraform_data.self_hosted_aa_guard, aws_ecs_task_definition.protection_worker]
}

run "deployment_metadata_permissions" {
  command = plan
  assert {
    condition = one([
      for s in jsondecode(aws_iam_role_policy.github_deploy_self_hosted_aa[0].policy).Statement : s
      if s.Sid == "InspectAaRpcParameterMetadata"
      ]) == {
      Sid       = "InspectAaRpcParameterMetadata"
      Effect    = "Allow"
      Action    = "ssm:DescribeParameters"
      Resource  = "*"
      Condition = { StringEquals = { "aws:RequestedRegion" = "ap-southeast-1" } }
    }
    error_message = "The metadata list grant must be read-only and region-bound."
  }
  assert {
    condition = one([
      for s in jsondecode(aws_iam_role_policy.github_deploy_self_hosted_aa[0].policy).Statement : s
      if s.Sid == "InspectAaRpcEncryptionKeys"
      ]) == {
      Sid      = "InspectAaRpcEncryptionKeys"
      Effect   = "Allow"
      Action   = "kms:DescribeKey"
      Resource = ["arn:aws:kms:ap-southeast-1:932542905614:key/11111111-1111-1111-1111-111111111111"]
    }
    error_message = "Default-key inspection must not grant decrypt/sign or wildcard key access."
  }
  assert {
    condition = one([
      for s in jsondecode(aws_iam_role_policy.github_deploy_self_hosted_aa[0].policy).Statement : s
      if s.Sid == "InspectAaRpcConsumerPolicies"
      ]) == {
      Sid    = "InspectAaRpcConsumerPolicies"
      Effect = "Allow"
      Action = ["iam:GetRolePolicy", "iam:ListRolePolicies"]
      Resource = [
        "arn:aws:iam::932542905614:role/synthetic-api-execution",
        "arn:aws:iam::932542905614:role/synthetic-aa-reconciler-execution",
      ]
    }
    error_message = "Consumer-policy inspection must be limited to the API/reconciler roles."
  }
  assert {
    condition = one([
      for s in jsondecode(aws_iam_role_policy.github_deploy_self_hosted_aa[0].policy).Statement : s
      if s.Sid == "TagAaTasksOnCreate"
    ]).Condition.StringEquals["aws:RequestTag/Capability"] == "simulation-bootstrap"
    error_message = "One-off AA task tagging must remain scoped to Alto simulation bootstrap."
  }
}

run "deployment_customer_key_metadata_permissions" {
  command = plan
  variables {
    aa_reconciler_secondary_rpc_url_ssm_parameter_name = "/plether/sepolia/secondary-rpc-url"
    aa_reconciler_secondary_rpc_url_kms_key_arn        = "arn:aws:kms:ap-southeast-1:932542905614:key/33333333-3333-3333-3333-333333333333"
  }
  assert {
    condition = one([
      for s in jsondecode(aws_iam_role_policy.github_deploy_self_hosted_aa[0].policy).Statement : s
      if s.Sid == "InspectAaRpcEncryptionKeys"
      ]) == {
      Sid    = "InspectAaRpcEncryptionKeys"
      Effect = "Allow"
      Action = "kms:DescribeKey"
      Resource = [
        "arn:aws:kms:ap-southeast-1:932542905614:key/11111111-1111-1111-1111-111111111111",
        "arn:aws:kms:ap-southeast-1:932542905614:key/33333333-3333-3333-3333-333333333333",
      ]
    }
    error_message = "Customer-key metadata inspection must name only the configured key and SSM default key."
  }
}

run "accept_sepolia_safe_lag" {
  command = plan
  variables { aa_reconciler_max_safe_lag_seconds = "1800" }
  assert {
    condition     = var.aa_reconciler_max_safe_lag_seconds == "1800"
    error_message = "Sepolia must accept the bounded parent-chain finality allowance."
  }
}

run "reject_excessive_safe_lag" {
  command = plan
  variables {
    aa_reconciler_max_safe_lag_seconds = tostring(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).safeHeadLagSeconds.maximum + 1)
  }
  expect_failures = [var.aa_reconciler_max_safe_lag_seconds]
}

run "reject_safe_lag_below_kernel_minimum" {
  command = plan
  variables {
    aa_reconciler_max_safe_lag_seconds = tostring(jsondecode(file("../../apps/backend/test/fixtures/kernel-deployment.json")).safeHeadLagSeconds.minimum - 1)
  }
  expect_failures = [var.aa_reconciler_max_safe_lag_seconds]
}

run "reject_mainnet_extended_safe_lag" {
  command = plan
  variables {
    perps_chain_id                     = "42161"
    aa_reconciler_max_safe_lag_seconds = "1800"
  }
  expect_failures = [var.aa_reconciler_max_safe_lag_seconds]
}

run "reject_incomplete_funding" {
  command = plan
  variables {
    aa_funding_monitors = [{ component = "alto", address = "0x1111111111111111111111111111111111111111", gasLimit = "30000000", valueWei = "0", feeBufferBps = "2500" }]
  }
  expect_failures = [terraform_data.aa_funding_inventory_guard]
}

run "reject_unconfigured_readiness_enforcement" {
  command = plan
  variables { enable_aa_readiness_enforcement = true }
  expect_failures = [terraform_data.deployment_target_guard]
}

run "reject_faucet_keeper_key" {
  command = plan
  variables {
    faucet_private_key        = " 0X1111111111111111111111111111111111111111111111111111111111111111 "
    faucet_proxy_origin_token = "faucet-synthetic-token-not-shared-00000000"
  }
  expect_failures = [aws_ssm_parameter.faucet_private_key]
}

run "reject_faucet_oracle_key" {
  command = plan
  variables {
    faucet_private_key        = " 0X2222222222222222222222222222222222222222222222222222222222222222 "
    faucet_proxy_origin_token = "faucet-synthetic-token-not-shared-00000000"
  }
  expect_failures = [aws_ssm_parameter.faucet_private_key]
}

run "reject_faucet_liquidation_key" {
  command = plan
  variables {
    faucet_private_key        = " 0X3333333333333333333333333333333333333333333333333333333333333333 "
    faucet_proxy_origin_token = "faucet-synthetic-token-not-shared-00000000"
  }
  expect_failures = [aws_ssm_parameter.faucet_private_key]
}

run "reject_faucet_zero_key" {
  command = plan
  variables {
    faucet_private_key        = " 0X0000000000000000000000000000000000000000000000000000000000000000 "
    faucet_proxy_origin_token = "faucet-synthetic-token-not-shared-00000000"
  }
  expect_failures = [aws_ssm_parameter.faucet_private_key]
}

run "accept_dedicated_faucet_key" {
  command = plan
  variables {
    faucet_private_key        = "0x4444444444444444444444444444444444444444444444444444444444444444"
    faucet_proxy_origin_token = "faucet-synthetic-token-not-shared-00000000"
  }
}

run "reject_faucet_lp_settlement_key" {
  command = plan
  variables {
    faucet_private_key        = "0x4444444444444444444444444444444444444444444444444444444444444444"
    lp_settlement_private_key = "0x4444444444444444444444444444444444444444444444444444444444444444"
    faucet_proxy_origin_token = "faucet-synthetic-token-not-shared-00000000"
  }
  expect_failures = [aws_ssm_parameter.faucet_private_key]
}

run "liquidation_backlog_monitoring" {
  command = plan
  variables {
    liquidation_worker_desired_count = 1
    operations_alarm_sns_topic_arn   = "arn:aws:sns:ap-southeast-1:932542905614:synthetic-operations"
  }
  assert {
    condition     = aws_cloudwatch_metric_alarm.liquidation_backlog["oldest-risk"].threshold == 300 && aws_cloudwatch_metric_alarm.liquidation_backlog["without-progress"].threshold == 60 && aws_cloudwatch_metric_alarm.liquidation_backlog["oldest-unchecked"].threshold == 60
    error_message = "Liquidation age, progress and scan coverage thresholds must match the keeper SLOs."
  }
  assert {
    condition     = aws_cloudwatch_metric_alarm.liquidation_watchdog_missing[0].treat_missing_data == "breaching" && aws_cloudwatch_metric_alarm.liquidation_watchdog_missing[0].evaluation_periods == 2
    error_message = "Missing health samples must alarm instead of falsely implying an empty queue."
  }
  assert {
    condition     = aws_cloudwatch_log_metric_filter.liquidation_backlog["without-progress"].metric_transformation[0].value == "$.seconds_without_progress" && aws_cloudwatch_log_metric_filter.liquidation_backlog["oldest-risk"].metric_transformation[0].value == "$.oldest_risk_seconds"
    error_message = "Age metrics must use durable elapsed time rather than count repeated log events."
  }
  assert {
    condition     = contains(aws_cloudwatch_metric_alarm.liquidation_backlog["without-progress"].alarm_actions, var.operations_alarm_sns_topic_arn)
    error_message = "Backlog alarms must reach the configured operations destination."
  }
}

run "api_cloudfront_pass_through_and_alb_lockdown" {
  command = plan
  variables {
    enable_api_cloudfront          = true
    restrict_alb_to_cloudfront     = true
    alb_origin_secret_header_value = "0123456789abcdef0123456789abcdef0123456789abcdef"
  }

  assert {
    condition = (
      length(aws_cloudfront_distribution.api) == 1 &&
      aws_cloudfront_distribution.api[0].price_class == "PriceClass_All" &&
      aws_cloudfront_distribution.api[0].default_cache_behavior[0].viewer_protocol_policy == "https-only" &&
      aws_cloudfront_distribution.api[0].default_cache_behavior[0].cache_policy_id == "4135ea2d-6df8-44a3-9df3-4b5a84be39ad" &&
      aws_cloudfront_distribution.api[0].default_cache_behavior[0].origin_request_policy_id == "b689b0a8-53d0-40ab-baf2-68738e2966ac" &&
      aws_cloudfront_distribution.api[0].viewer_certificate[0].cloudfront_default_certificate == true
    )
    error_message = "API CloudFront must use PriceClass_All, HTTPS-only viewer policy, CachingDisabled, AllViewerExceptHostHeader, and default certificate when no custom alias is set."
  }

  assert {
    condition = alltrue([
      for origin in aws_cloudfront_distribution.api[0].origin :
      origin.domain_name == "api.sepolia.example.com" &&
      origin.custom_origin_config[0].origin_protocol_policy == "https-only" &&
      origin.custom_origin_config[0].origin_read_timeout == 60 &&
      origin.custom_origin_config[0].origin_keepalive_timeout == 60
    ])
    error_message = "API CloudFront origin must point to api_hostname over HTTPS-only with 60s read and keepalive timeouts."
  }

  assert {
    condition = (
      length(aws_security_group.alb.ingress) == 1 &&
      alltrue([
        for rule in aws_security_group.alb.ingress :
        rule.from_port == 443 &&
        rule.to_port == 443 &&
        contains(rule.prefix_list_ids, "pl-31a34658")
      ])
    )
    error_message = "restrict_alb_to_cloudfront must close port 80 and restrict ALB port 443 exclusively to the CloudFront origin-facing managed prefix list."
  }

  assert {
    condition = contains(
      [
        for container in jsondecode(aws_ecs_task_definition.workers[0].container_definitions) :
        one([
          for env in container.environment :
          env.value if env.name == "PERPS_ORACLE_UPDATER_BACKEND_URL"
        ])
        if container.name == "plether-oracle-worker"
      ],
      "https://d111111abcdef8.cloudfront.net"
    )
    error_message = "plether-oracle-worker must route PERPS_ORACLE_UPDATER_BACKEND_URL through CloudFront when enable_api_cloudfront is enabled."
  }

  assert {
    condition = contains(
      flatten([
        for container in jsondecode(aws_ecs_task_definition.workers[0].container_definitions) :
        [for secret in container.secrets : secret.name]
        if container.name == "plether-oracle-worker"
      ]),
      "ALB_ORIGIN_SECRET"
    )
    error_message = "plether-oracle-worker must receive ALB_ORIGIN_SECRET when alb_origin_secret_header_value is configured."
  }
}

run "reject_alb_cloudfront_lockdown_without_distribution" {
  command = plan
  variables {
    enable_api_cloudfront      = false
    restrict_alb_to_cloudfront = true
  }
  expect_failures = [aws_security_group.alb]
}

run "reject_cloudfront_custom_cert_outside_us_east_1" {
  command = plan
  variables {
    enable_api_cloudfront              = true
    api_cloudfront_aliases             = ["edge-api.sepolia.example.com"]
    api_cloudfront_acm_certificate_arn = "arn:aws:acm:ap-southeast-1:932542905614:certificate/11111111-1111-1111-1111-111111111111"
  }
  expect_failures = [aws_cloudfront_distribution.api]
}

run "reject_cloudfront_alias_looping_back_to_api_hostname" {
  command = plan
  variables {
    enable_api_cloudfront              = true
    api_cloudfront_aliases             = ["api.sepolia.example.com"]
    api_cloudfront_acm_certificate_arn = "arn:aws:acm:us-east-1:932542905614:certificate/11111111-1111-1111-1111-111111111111"
  }
  expect_failures = [aws_cloudfront_distribution.api]
}
