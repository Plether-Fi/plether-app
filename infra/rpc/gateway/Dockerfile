FROM node:26-alpine@sha256:5f34ae846dc28d3666d2929d94301a3cf79ca946c36f467525ee869dfb171e33
RUN apk upgrade --no-cache
WORKDIR /app
COPY --chown=node:node infra/rpc/gateway/server.mjs ./server.mjs
COPY --chown=node:node config/rpc-log-range-policy.json /config/rpc-log-range-policy.json
USER node
EXPOSE 3000
CMD ["node", "server.mjs"]
