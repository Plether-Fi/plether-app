FROM docker.io/amazon/aws-for-fluent-bit:3.6.0@sha256:940db66f2f06d89f11b32e45b1f7a655f0735bcd10a6ef3bdeec9a2bc3a008e7

COPY apps/backend/otel-log-router/otel-enrichment.conf /fluent-bit/etc/otel-enrichment.conf
COPY apps/backend/otel-log-router/plether-parsers.conf /fluent-bit/etc/plether-parsers.conf
COPY apps/backend/otel-log-router/posthog-projection.lua /fluent-bit/etc/posthog-projection.lua
COPY apps/backend/otel-log-router/severity.lua /fluent-bit/etc/severity.lua
COPY apps/backend/otel-log-router/entrypoint.sh /entrypoint.sh

RUN chmod 0755 /entrypoint.sh
