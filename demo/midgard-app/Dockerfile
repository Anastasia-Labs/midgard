# syntax=docker/dockerfile:1.7@sha256:a57df69d0ea827fb7266491f2813635de6f17269be881f696fbfdf2d83dda33e

ARG MIDGARD_NODE_BUILD_IMAGE=node:24.22.3
ARG MIDGARD_NODE_RUNTIME_IMAGE=node:24.22.3-bookworm-slim

FROM ${MIDGARD_NODE_BUILD_IMAGE} AS sources
RUN corepack enable
WORKDIR /workspace/demo
COPY package.json pnpm-lock.yaml pnpm-workspace.yaml ./
COPY patches ./patches
COPY vendor ./vendor
COPY da-committee-node/package.json ./da-committee-node/package.json
COPY l1-node-transport/package.json ./l1-node-transport/package.json
COPY lucid-midgard/package.json ./lucid-midgard/package.json
COPY mg-node/package.json ./mg-node/package.json
COPY midgard-app/package.json ./midgard-app/package.json
COPY midgard-core/package.json ./midgard-core/package.json
COPY midgard-da/package.json ./midgard-da/package.json
COPY midgard-mpf-native/package.json ./midgard-mpf-native/package.json
COPY midgard-replica/package.json ./midgard-replica/package.json
COPY midgard-fault-proofs/package.json ./midgard-fault-proofs/package.json
COPY midgard-l1-follower/package.json ./midgard-l1-follower/package.json
COPY mg-sequencer/package.json ./mg-sequencer/package.json
COPY midgard-node-tools/package.json ./midgard-node-tools/package.json
COPY midgard-sdk/package.json ./midgard-sdk/package.json
COPY midgard-test-support/package.json ./midgard-test-support/package.json
COPY midgard-user-cli/package.json ./midgard-user-cli/package.json
COPY midgard-validation/package.json ./midgard-validation/package.json
COPY mg-challenger/package.json ./mg-challenger/package.json
RUN --mount=type=cache,id=pnpm,target=/root/.local/share/pnpm/store \
  pnpm install --frozen-lockfile --filter . --filter @al-ft/midgard-app...
COPY scripts/package-tasks.mjs ./scripts/package-tasks.mjs
COPY scripts/lib/vendored-imports.mjs ./scripts/lib/vendored-imports.mjs
COPY midgard-core ./midgard-core
COPY midgard-sdk ./midgard-sdk
COPY midgard-validation ./midgard-validation
COPY lucid-midgard ./lucid-midgard
COPY midgard-user-cli ./midgard-user-cli
COPY midgard-app ./midgard-app

FROM sources AS build
RUN pnpm --filter @al-ft/midgard-core run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-sdk run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-validation run build:contrib-raw
RUN pnpm --filter @al-ft/lucid-midgard run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-user-cli run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-app run build:contrib-raw
RUN --mount=type=cache,id=pnpm,target=/root/.local/share/pnpm/store \
  pnpm --filter @al-ft/midgard-app deploy --prod /prod/midgard-app

# The named build contexts of the public build. BuildKit replaces a stage with
# the context of the same name, so these run only when it was not passed.
FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS release-source
RUN echo "The default image is the public build. Pass --build-context release-source=<repository root>, --build-context onchain=<directory of the public plutus.json> and --build-arg MIDGARD_RELEASE_REVISION=<40-hex commit>, or build --target checkout-profile for a testing image." >&2; exit 1

FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS onchain
RUN echo "Pass --build-context onchain=<directory holding plutus.json and plutus.json.deployment.json>." >&2; exit 1

# Compiles the deployment profile the checkout selects (preprod-testing unless
# regenerated). Never the default: stacks that want it name this target.
FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS checkout-profile
LABEL org.opencontainers.image.title="midgard-app"
WORKDIR /app
RUN groupadd --gid 10001 midgard \
  && useradd --uid 10001 --gid 10001 --no-create-home midgard
COPY --from=build /prod/midgard-app ./
ENV NODE_ENV=production
USER 10001:10001
ENTRYPOINT ["node", "./dist/server/main.js"]

# The default image: generate the public profile, authenticate the independent
# onchain input, then build the workspace with that profile.
FROM sources AS public-build
ARG MIDGARD_DEPLOYMENT_PROFILE=preprod-public
ARG MIDGARD_RELEASE_REVISION
COPY --from=release-source /config/deployments /workspace/config/deployments
COPY --from=release-source /demo/toolchain.json /workspace/demo/toolchain.json
COPY --from=release-source /demo/scripts /workspace/demo/scripts
COPY --from=release-source /onchain/plutarch/src /workspace/onchain/plutarch/src
COPY --from=release-source /onchain/plutarch/app /workspace/onchain/plutarch/app
COPY --from=release-source /onchain/plutarch/midgard-plutarch.cabal /workspace/onchain/plutarch/midgard-plutarch.cabal
COPY --from=release-source /onchain/plutarch/cabal.project /workspace/onchain/plutarch/cabal.project
COPY --from=release-source /onchain/plutarch/blueprint-schema.json /workspace/onchain/plutarch/blueprint-schema.json
COPY --from=release-source /onchain/plutarch/flake.lock /workspace/onchain/plutarch/flake.lock
COPY --from=release-source /scripts/lib/plutarch.mjs /workspace/scripts/lib/plutarch.mjs
COPY --from=release-source /scripts/release/check-image-inputs.mjs /workspace/scripts/release/check-image-inputs.mjs
COPY --from=onchain /plutus.json /workspace/onchain/plutarch/plutus.json
COPY --from=onchain /plutus.json.deployment.json /workspace/onchain/plutarch/plutus.json.deployment.json
RUN node scripts/deployment-profiles.mjs generate "$MIDGARD_DEPLOYMENT_PROFILE" \
  && node ../scripts/release/check-image-inputs.mjs "$MIDGARD_DEPLOYMENT_PROFILE" "$MIDGARD_RELEASE_REVISION" /workspace/public-build-inputs.json
RUN pnpm --filter @al-ft/midgard-core run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-sdk run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-validation run build:contrib-raw
RUN pnpm --filter @al-ft/lucid-midgard run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-user-cli run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-app run build:contrib-raw
RUN --mount=type=cache,id=pnpm,target=/root/.local/share/pnpm/store \
  pnpm --filter @al-ft/midgard-app deploy --prod /prod/public-midgard-app

FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS public-final
ARG MIDGARD_RELEASE_REVISION
LABEL org.opencontainers.image.revision=$MIDGARD_RELEASE_REVISION
LABEL org.opencontainers.image.title="midgard-app"
WORKDIR /app
RUN groupadd --gid 10001 midgard \
  && useradd --uid 10001 --gid 10001 --no-create-home midgard \
  && mkdir -p /app/release
COPY --from=public-build /prod/public-midgard-app ./
COPY --from=public-build /workspace/public-build-inputs.json /app/release/build-inputs.json
ENV NODE_ENV=production
USER 10001:10001
ENTRYPOINT ["node", "./dist/server/main.js"]
