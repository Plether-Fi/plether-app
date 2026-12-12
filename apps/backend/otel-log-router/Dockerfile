FROM docker.io/amazon/aws-for-fluent-bit:3.5.11@sha256:ff8eae8df7c07f3ee6b59c9963e61c5a0ac1c613b67b7336efa728bc2895b5ea

COPY apps/backend/otel-log-router/otel-enrichment.conf /fluent-bit/etc/otel-enrichment.conf
COPY apps/backend/otel-log-router/plether-parsers.conf /fluent-bit/etc/plether-parsers.conf
COPY apps/backend/otel-log-router/posthog-projection.lua /fluent-bit/etc/posthog-projection.lua
COPY apps/backend/otel-log-router/severity.lua /fluent-bit/etc/severity.lua
COPY apps/backend/otel-log-router/entrypoint.sh /entrypoint.sh

RUN chmod 0755 /entrypoint.sh
