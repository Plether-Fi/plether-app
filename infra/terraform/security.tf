resource "aws_security_group" "alb" {
  name_prefix = "plether-alb-"
  vpc_id      = aws_vpc.main.id

  dynamic "ingress" {
    for_each = var.restrict_alb_to_cloudfront ? [] : [1]

    content {
      from_port   = 80
      to_port     = 80
      protocol    = "tcp"
      cidr_blocks = var.alb_allowed_cidrs
    }
  }

  ingress {
    description     = var.restrict_alb_to_cloudfront ? "HTTPS from AWS CloudFront origin-facing edge PoPs only" : null
    from_port       = 443
    to_port         = 443
    protocol        = "tcp"
    cidr_blocks     = var.restrict_alb_to_cloudfront ? null : var.alb_allowed_cidrs
    prefix_list_ids = var.restrict_alb_to_cloudfront ? [data.aws_ec2_managed_prefix_list.cloudfront_origin_facing[0].id] : null
  }

  egress {
    description = "Forward API traffic only to the VPC ECS target port"
    from_port   = 3001
    to_port     = 3001
    protocol    = "tcp"
    cidr_blocks = [aws_vpc.main.cidr_block]
  }

  lifecycle {
    create_before_destroy = true

    precondition {
      condition     = !var.restrict_alb_to_cloudfront || var.enable_api_cloudfront
      error_message = "restrict_alb_to_cloudfront requires enable_api_cloudfront = true."
    }
  }
}

resource "aws_security_group" "ecs" {
  name_prefix = "plether-ecs-"
  vpc_id      = aws_vpc.main.id

  ingress {
    from_port       = 3001
    to_port         = 3001
    protocol        = "tcp"
    security_groups = [aws_security_group.alb.id]
  }

  egress {
    description = "Outbound HTTPS for RPC, Pyth, AWS APIs, PostHog, and OAuth"
    from_port   = 443
    to_port     = 443
    protocol    = "tcp"
    cidr_blocks = ["0.0.0.0/0"]
  }

  egress {
    description = "PostgreSQL RDS access within the VPC"
    from_port   = 5432
    to_port     = 5432
    protocol    = "tcp"
    cidr_blocks = [aws_vpc.main.cidr_block]
  }

  egress {
    description = "Internal Alto ALB HTTP traffic within the VPC"
    from_port   = 80
    to_port     = 80
    protocol    = "tcp"
    cidr_blocks = [aws_vpc.main.cidr_block]
  }

  egress {
    description = "VPC DNS resolution (UDP)"
    from_port   = 53
    to_port     = 53
    protocol    = "udp"
    cidr_blocks = [aws_vpc.main.cidr_block]
  }

  egress {
    description = "VPC DNS resolution (TCP)"
    from_port   = 53
    to_port     = 53
    protocol    = "tcp"
    cidr_blocks = [aws_vpc.main.cidr_block]
  }

  lifecycle { create_before_destroy = true }
}

resource "aws_security_group" "rds" {
  name_prefix = "plether-rds-"
  vpc_id      = aws_vpc.main.id

  ingress {
    from_port       = 5432
    to_port         = 5432
    protocol        = "tcp"
    security_groups = [aws_security_group.ecs.id]
  }

  dynamic "ingress" {
    for_each = local.self_hosted_aa_resource_count == 1 ? [1] : []

    content {
      description     = "PostgreSQL from the Kernel-AA reconciler only"
      from_port       = 5432
      to_port         = 5432
      protocol        = "tcp"
      security_groups = [aws_security_group.aa_reconciler_task[0].id]
    }
  }

  lifecycle { create_before_destroy = true }
}
