# syntax=docker/dockerfile:1

FROM scratch AS distcache
FROM scratch AS cabalstore

FROM debian:bookworm-slim AS haskell-toolchain

RUN apt-get update && apt-get install -y --no-install-recommends \
    curl gcc g++ make libffi-dev libgmp-dev zlib1g-dev \
    libpq-dev libsecp256k1-dev pkg-config ca-certificates && \
    rm -rf /var/lib/apt/lists/*

ENV GHCUP_INSTALL_BASE_PREFIX=/opt
RUN curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | \
    BOOTSTRAP_HASKELL_NONINTERACTIVE=1 \
    BOOTSTRAP_HASKELL_GHC_VERSION=9.4.8 \
    BOOTSTRAP_HASKELL_CABAL_VERSION=3.10.3.0 \
    BOOTSTRAP_HASKELL_INSTALL_NO_STACK=1 \
    sh
ENV PATH="/opt/.ghcup/bin:${PATH}"

ARG AWS_RDS_CA_BUNDLE_URL=https://truststore.pki.rds.amazonaws.com/global/global-bundle.pem
ARG AWS_RDS_CA_BUNDLE_SHA256=90a6f1a7978a1b1b096dca6c57511ca48d3b8cf052f8e704baf358f34ea2f21b
RUN curl --proto '=https' --tlsv1.2 --fail --silent --show-error --retry 3 \
      --output /tmp/aws-rds-global-bundle.pem "$AWS_RDS_CA_BUNDLE_URL" && \
    echo "$AWS_RDS_CA_BUNDLE_SHA256  /tmp/aws-rds-global-bundle.pem" | sha256sum --check --strict

WORKDIR /build

# Refresh the package index when the freeze file's index-state can have changed.
COPY apps/backend/cabal.project.freeze ./
RUN cabal update --ignore-project

FROM haskell-toolchain AS builder
ARG TARGETARCH

COPY apps/backend/plether-api.cabal apps/backend/cabal.project ./

COPY apps/backend/app/ app/
COPY apps/backend/src/ src/
COPY apps/backend/schema.sql schema.sql
COPY apps/backend/config/migrations/ config/migrations/
ARG PLETHER_PERPS_RELEASE_MANIFEST=config/perps/arbitrum-sepolia-v2.2.0.json
ENV PLETHER_PERPS_RELEASE_MANIFEST=${PLETHER_PERPS_RELEASE_MANIFEST}
COPY config/perps/ config/perps/
COPY config/rpc-log-range-policy.json config/rpc-log-range-policy.json
COPY apps/backend/test/fixtures/ test/fixtures/
RUN --mount=type=cache,id=plether-backend-dist-newstyle-${TARGETARCH},target=/build/dist-newstyle,sharing=locked \
    --mount=type=cache,id=plether-backend-cabal-store-${TARGETARCH},target=/root/.cabal/store,sharing=locked \
    --mount=type=bind,from=distcache,source=/,target=/tmp/distcache-in \
    --mount=type=bind,from=cabalstore,source=/,target=/tmp/cabalstore-in \
    if [ ! -d /build/dist-newstyle/build ] && [ -d /tmp/distcache-in/dist-newstyle ]; then \
      cp -a /tmp/distcache-in/dist-newstyle/. /build/dist-newstyle/; \
    fi && \
    if [ ! -d /root/.cabal/store/ghc-9.4.8 ] && [ -d /tmp/cabalstore-in/store ]; then \
      cp -a /tmp/cabalstore-in/store/. /root/.cabal/store/; \
    fi && \
    cabal build exe:plether-api exe:plether-aa-reconciler exe:plether-basket-worker exe:plether-keeper exe:plether-liquidation-worker exe:plether-perps-indexer exe:plether-provider-preflight exe:plether-insights-worker exe:plether-insights-admin exe:plether-candle-admin && \
    cp "$(cabal list-bin plether-api)" /build/plether-api-bin && \
    cp "$(cabal list-bin plether-aa-reconciler)" /build/plether-aa-reconciler-bin && \
    cp "$(cabal list-bin plether-basket-worker)" /build/plether-basket-worker-bin && \
    cp "$(cabal list-bin plether-keeper)" /build/plether-keeper-bin && \
    cp "$(cabal list-bin plether-liquidation-worker)" /build/plether-liquidation-worker-bin && \
    cp "$(cabal list-bin plether-perps-indexer)" /build/plether-perps-indexer-bin && \
    cp "$(cabal list-bin plether-provider-preflight)" /build/plether-provider-preflight-bin && \
    cp "$(cabal list-bin plether-insights-worker)" /build/plether-insights-worker-bin && \
    cp "$(cabal list-bin plether-insights-admin)" /build/plether-insights-admin-bin && \
    cp "$(cabal list-bin plether-candle-admin)" /build/plether-candle-admin-bin

FROM builder AS build-cache-export-prep
ARG EXPORT_CABAL_STORE=false
RUN --mount=type=cache,id=plether-backend-dist-newstyle-${TARGETARCH},target=/build/dist-newstyle,sharing=locked \
    --mount=type=cache,id=plether-backend-cabal-store-${TARGETARCH},target=/root/.cabal/store,sharing=locked \
    mkdir -p /export && \
    if [ -d /build/dist-newstyle/build ]; then \
      cp -a /build/dist-newstyle /export/dist-newstyle && \
      rm -rf /export/dist-newstyle/build/*/*/plether-api-*/x; \
    fi && \
    if [ "$EXPORT_CABAL_STORE" = true ] && [ -d /root/.cabal/store/ghc-9.4.8 ]; then \
      cp -a /root/.cabal/store /export/store; \
    fi

FROM scratch AS build-cache-export
COPY --from=build-cache-export-prep /export/ /

FROM node:26-bookworm-slim AS oracle-worker

WORKDIR /oracle
COPY apps/backend/oracle-worker/package.json apps/backend/oracle-worker/package-lock.json ./
RUN npm ci --omit=dev --ignore-scripts --no-audit --no-fund
COPY apps/frontend/scripts/perps-oracle-worker.mjs scripts/perps-oracle-worker.mjs

FROM node:26-bookworm-slim AS protection-worker
WORKDIR /protection
COPY apps/backend/protection-worker/package*.json ./
RUN npm ci --omit=dev --ignore-scripts --no-audit --no-fund
COPY apps/backend/protection-worker/ ./

FROM node:26-bookworm-slim AS return-attribution
WORKDIR /return-attribution
COPY apps/backend/return-attribution/package*.json ./
RUN npm ci --omit=dev --ignore-scripts --no-audit --no-fund
COPY apps/backend/return-attribution/ ./

FROM debian:bookworm-slim

RUN apt-get update && apt-get install -y --no-install-recommends \
    libatomic1 libpq5 libsecp256k1-1 libstdc++6 ca-certificates postgresql-client && \
    rm -rf /var/lib/apt/lists/* && \
    groupadd --gid 10001 plether && \
    useradd --uid 10001 --gid 10001 --home-dir /app --shell /usr/sbin/nologin --no-create-home plether && \
    install -d -o 10001 -g 10001 /app /app/config /app/config/migrations /app/scripts

COPY --from=builder /build/plether-api-bin /usr/local/bin/plether-api
COPY --from=builder /build/plether-aa-reconciler-bin /usr/local/bin/plether-aa-reconciler
COPY --from=builder /build/plether-basket-worker-bin /usr/local/bin/plether-basket-worker
COPY --from=builder /build/plether-keeper-bin /usr/local/bin/plether-keeper
COPY --from=builder /build/plether-liquidation-worker-bin /usr/local/bin/plether-liquidation-worker
COPY --from=builder /build/plether-perps-indexer-bin /usr/local/bin/plether-perps-indexer
COPY --from=builder /build/plether-provider-preflight-bin /usr/local/bin/plether-provider-preflight
COPY --from=builder /build/plether-insights-worker-bin /usr/local/bin/plether-insights-worker
COPY --from=builder /build/plether-insights-admin-bin /usr/local/bin/plether-insights-admin
COPY --from=builder /build/plether-candle-admin-bin /usr/local/bin/plether-candle-admin
COPY --from=builder --chmod=0644 /tmp/aws-rds-global-bundle.pem /etc/ssl/certs/aws-rds-global-bundle.pem
COPY --from=oracle-worker /usr/local/bin/node /usr/local/bin/node
RUN /usr/local/bin/node --version
COPY --chown=10001:10001 --from=oracle-worker /oracle /app/oracle
COPY --chown=10001:10001 --from=protection-worker /protection /app/protection
COPY --chown=10001:10001 --from=return-attribution /return-attribution /app/return-attribution
COPY --chown=10001:10001 config/perps/ /app/config/perps/
COPY --chown=10001:10001 apps/backend/config/addresses.sepolia.json /app/config/addresses.sepolia.json
COPY --chown=10001:10001 apps/backend/config/addresses.arbitrum-sepolia.json /app/config/addresses.arbitrum-sepolia.json
COPY --chown=10001:10001 apps/backend/config/addresses.mainnet.json /app/config/addresses.mainnet.json
COPY --chown=10001:10001 apps/backend/schema.sql /app/schema.sql
COPY --chown=10001:10001 apps/backend/config/migrations/drop-simple-account-aa-v1.sql /app/config/migrations/drop-simple-account-aa-v1.sql
COPY --chown=10001:10001 apps/backend/config/migrations/insights-integrity-epoch-v2.sql /app/config/migrations/insights-integrity-epoch-v2.sql
COPY --chown=10001:10001 apps/backend/config/migrations/insights-snapshot-deferred-fk-v1.sql /app/config/migrations/insights-snapshot-deferred-fk-v1.sql
COPY --chown=10001:10001 apps/backend/config/migrations/insights-integrity-indexes-v2.sql /app/config/migrations/insights-integrity-indexes-v2.sql
COPY --chown=10001:10001 apps/backend/scripts/recover-faucet-nonce.mjs /app/scripts/recover-faucet-nonce.mjs
COPY --chown=10001:10001 apps/backend/scripts/recover-margin-funding-nonce.mjs /app/scripts/recover-margin-funding-nonce.mjs
COPY --chown=10001:10001 apps/backend/scripts/recover-kernel-sponsorship.mjs /app/scripts/recover-kernel-sponsorship.mjs
COPY --chown=10001:10001 apps/backend/config/migrations/testnet-margin-funding-v1.sql /app/config/migrations/testnet-margin-funding-v1.sql
COPY --chown=10001:10001 apps/backend/config/migrations/testnet-faucet-nonce-recovery-v1.sql /app/config/migrations/testnet-faucet-nonce-recovery-v1.sql

WORKDIR /app
USER 10001:10001
EXPOSE 3001

HEALTHCHECK --interval=30s --timeout=5s --start-period=30s --retries=3 \
  CMD node -e "fetch('http://127.0.0.1:' + (process.env.PORT || 3001) + '/api/health').then(r => process.exit(r.ok ? 0 : 1)).catch(() => process.exit(1))"

CMD ["plether-api", "+RTS", "-N", "-c", "-F1.2", "-RTS"]
