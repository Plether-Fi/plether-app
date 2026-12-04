locals {
  # AWS Managed Policies for pure pass-through HTTPS transport acceleration:
  # - CachingDisabled guarantees private auth/registration/OAuth/session
  #   responses are never cached in CloudFront.
  # - AllViewerExceptHostHeader forwards CF-Connecting-IP, origin secrets,
  #   CSRF/registration headers, cookies, and query strings untouched while
  #   sending the ALB's configured api_hostname in the Host header.
  cloudfront_caching_disabled_policy_id       = "4135ea2d-6df8-44a3-9df3-4b5a84be39ad"
  cloudfront_all_viewer_except_host_policy_id = "b689b0a8-53d0-40ab-baf2-68738e2966ac"
  api_cloudfront_origin_id                    = "plether-${local.deployment_name}-alb"
  api_cloudfront_uses_custom_certificate      = trimspace(var.api_cloudfront_acm_certificate_arn) != ""
  api_cloudfront_normalized_aliases           = [for alias in var.api_cloudfront_aliases : trimspace(alias)]
  api_cloudfront_url                          = var.enable_api_cloudfront ? "https://${length(local.api_cloudfront_normalized_aliases) > 0 ? local.api_cloudfront_normalized_aliases[0] : aws_cloudfront_distribution.api[0].domain_name}" : null
}

data "aws_ec2_managed_prefix_list" "cloudfront_origin_facing" {
  count = var.restrict_alb_to_cloudfront ? 1 : 0
  name  = "com.amazonaws.global.cloudfront.origin-facing"
}

resource "aws_cloudfront_distribution" "api" {
  count = var.enable_api_cloudfront ? 1 : 0

  enabled         = true
  is_ipv6_enabled = true
  http_version    = "http2and3"
  price_class     = "PriceClass_All"
  comment         = "Plether ${local.deployment_name} API transport accelerator"
  aliases         = local.api_cloudfront_normalized_aliases

  origin {
    origin_id           = local.api_cloudfront_origin_id
    domain_name         = trimspace(var.api_hostname)
    connection_attempts = 3
    connection_timeout  = 10

    custom_origin_config {
      http_port                = 80
      https_port               = 443
      origin_protocol_policy   = "https-only"
      origin_ssl_protocols     = ["TLSv1.2"]
      origin_read_timeout      = 60
      origin_keepalive_timeout = 60
    }
  }

  default_cache_behavior {
    target_origin_id         = local.api_cloudfront_origin_id
    viewer_protocol_policy   = "https-only"
    allowed_methods          = ["DELETE", "GET", "HEAD", "OPTIONS", "PATCH", "POST", "PUT"]
    cached_methods           = ["GET", "HEAD"]
    compress                 = true
    cache_policy_id          = local.cloudfront_caching_disabled_policy_id
    origin_request_policy_id = local.cloudfront_all_viewer_except_host_policy_id
  }

  restrictions {
    geo_restriction {
      restriction_type = "none"
    }
  }

  viewer_certificate {
    cloudfront_default_certificate = !local.api_cloudfront_uses_custom_certificate
    acm_certificate_arn            = local.api_cloudfront_uses_custom_certificate ? trimspace(var.api_cloudfront_acm_certificate_arn) : null
    ssl_support_method             = local.api_cloudfront_uses_custom_certificate ? "sni-only" : null
    minimum_protocol_version       = local.api_cloudfront_uses_custom_certificate ? "TLSv1.2_2021" : "TLSv1"
  }

  lifecycle {
    precondition {
      condition     = trimspace(var.alb_certificate_arn) != "" && trimspace(var.api_hostname) != ""
      error_message = "enable_api_cloudfront requires an HTTPS ALB with both alb_certificate_arn and api_hostname configured."
    }

    precondition {
      condition     = (length(local.api_cloudfront_normalized_aliases) == 0) == (!local.api_cloudfront_uses_custom_certificate)
      error_message = "api_cloudfront_aliases and api_cloudfront_acm_certificate_arn must either both be empty or both be configured together."
    }

    precondition {
      condition     = !local.api_cloudfront_uses_custom_certificate || startswith(trimspace(var.api_cloudfront_acm_certificate_arn), "arn:aws:acm:us-east-1:")
      error_message = "api_cloudfront_acm_certificate_arn must reference an ACM certificate in us-east-1."
    }

    precondition {
      condition     = !contains([for alias in local.api_cloudfront_normalized_aliases : lower(alias)], lower(trimspace(var.api_hostname)))
      error_message = "api_cloudfront_aliases must not reuse api_hostname while CloudFront connects to api_hostname as its ALB origin."
    }
  }
}
