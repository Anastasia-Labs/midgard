# syntax=docker/dockerfile:1.7@sha256:a57df69d0ea827fb7266491f2813635de6f17269be881f696fbfdf2d83dda33e

ARG MIDGARD_NODE_BUILD_IMAGE=node:24.22.3
ARG MIDGARD_NODE_RUNTIME_IMAGE=node:24.22.3-bookworm-slim
ARG MIDGARD_GO_BUILD_IMAGE=golang:1.26.10-bookworm
ARG MIDGARD_RUST_BUILD_IMAGE=rust:1.94.1-bookworm
# Built from demo/. This isolated image owns its copied source and output tree.
# Use the same compiler recipes directly; shared-checkout leases and Git
# receipts belong to contributor builds, and the repository tooling is outside
# this demo context.

FROM ${MIDGARD_RUST_BUILD_IMAGE} AS native-mpf-owner
WORKDIR /src
COPY midgard-mpf-native/native ./midgard-mpf-native
RUN cargo build --release --locked --bin architecture-g-owner \
  --manifest-path midgard-mpf-native/Cargo.toml
RUN mkdir -p /native \
  && cp midgard-mpf-native/target/release/architecture-g-owner /native/ \
  && sha256sum /native/architecture-g-owner \
    | cut -d ' ' -f 1 > /native/architecture-g-owner.sha256 \
  && printf 'MPF_NATIVE_OWNER_BINARY_SHA256=%s\n' "$(cat /native/architecture-g-owner.sha256)" > /native/owner.env

# The node transport sidecar the committee's L1 follower reads its local node
# through; the same recipe as CI and the node and watcher images.
FROM ${MIDGARD_GO_BUILD_IMAGE} AS l1-node-transport
WORKDIR /src/native
COPY l1-node-transport/native/go.mod l1-node-transport/native/go.sum ./
RUN --mount=type=cache,id=midgard-l1-node-transport-go-mod,target=/go/pkg/mod \
  go mod download && go mod verify
COPY l1-node-transport/native ./
RUN --mount=type=cache,id=midgard-l1-node-transport-go-mod,target=/go/pkg/mod \
  --mount=type=cache,id=midgard-l1-node-transport-go-build,target=/root/.cache/go-build \
  test "$(go version | awk '{print $3}')" = "go1.26.10" \
  && go test ./... \
  && CGO_ENABLED=0 go build -trimpath \
    -ldflags="-s -w -buildid=" \
    -o /out/midgard-l1-node-transport .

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
RUN --mount=type=cache,id=pnpm,target=/root/.local/share/pnpm/store pnpm install --frozen-lockfile --filter . --filter da-committee-node...
COPY scripts/package-tasks.mjs ./scripts/package-tasks.mjs
COPY scripts/lib/vendored-imports.mjs ./scripts/lib/vendored-imports.mjs
COPY l1-node-transport ./l1-node-transport
COPY midgard-core ./midgard-core
COPY midgard-da ./midgard-da
COPY midgard-mpf-native ./midgard-mpf-native
COPY midgard-sdk ./midgard-sdk
COPY midgard-l1-follower ./midgard-l1-follower
COPY midgard-validation ./midgard-validation
COPY da-committee-node ./da-committee-node

FROM sources AS build
RUN pnpm --filter @al-ft/l1-node-transport run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-core run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-da run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-mpf-native run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-sdk run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-l1-follower run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-validation run build:contrib-raw
RUN pnpm --filter da-committee-node run build:contrib-raw
RUN --mount=type=cache,id=pnpm,target=/root/.local/share/pnpm/store pnpm --filter da-committee-node deploy --prod /prod/da

# The named build contexts of the public build. BuildKit replaces a stage with
# the context of the same name, so these run only when it was not passed.
FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS release-source
RUN echo "The default image is the public build. Pass --build-context release-source=<repository root>, --build-context onchain=<directory of the public plutus.json> and --build-arg MIDGARD_RELEASE_REVISION=<40-hex commit>, or build --target checkout-profile for a testing image." >&2; exit 1

FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS onchain
RUN echo "Pass --build-context onchain=<directory holding plutus.json and plutus.json.deployment.json>." >&2; exit 1

# Compiles the deployment profile the checkout selects (preprod-testing unless
# regenerated). Never the default: stacks that want it name this target.
FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS checkout-profile
WORKDIR /app
COPY --from=native-mpf-owner /native /app/native
ENV MPF_NATIVE_OWNER_BINARY_PATH=/app/native/architecture-g-owner
COPY --from=build --chown=node:node /prod/da ./
# L1_NODE_TRANSPORT_BINARY_PATH. The full stack mounts its own host
# build over another path instead (midgard-node-tools full-stack/native-ledger.ts).
COPY --from=l1-node-transport /out/midgard-l1-node-transport /usr/local/bin/midgard-l1-node-transport
RUN mkdir -p /var/lib/midgard-da /var/lib/midgard-da-blobs && chown node:node /var/lib/midgard-da /var/lib/midgard-da-blobs
USER node
ENV NODE_ENV=production
ENTRYPOINT ["node"]
CMD ["--env-file=/app/native/owner.env", "dist/index.js"]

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
RUN pnpm --filter @al-ft/l1-node-transport run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-core run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-da run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-mpf-native run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-sdk run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-l1-follower run build:contrib-raw
RUN pnpm --filter @al-ft/midgard-validation run build:contrib-raw
RUN pnpm --filter da-committee-node run build:contrib-raw
RUN --mount=type=cache,id=pnpm,target=/root/.local/share/pnpm/store \
  pnpm --filter da-committee-node deploy --prod /prod/public-da-committee-node

FROM ${MIDGARD_NODE_RUNTIME_IMAGE} AS public-final
ARG MIDGARD_RELEASE_REVISION
LABEL org.opencontainers.image.revision=$MIDGARD_RELEASE_REVISION
WORKDIR /app
COPY --from=native-mpf-owner /native /app/native
ENV MPF_NATIVE_OWNER_BINARY_PATH=/app/native/architecture-g-owner
RUN groupadd --gid 10001 midgard \
  && useradd --uid 10001 --gid 10001 --no-create-home midgard \
  && mkdir -p /app/db /app/release /var/lib/midgard-da /var/lib/midgard-da-blobs \
  && chown 10001:10001 /app/db /var/lib/midgard-da /var/lib/midgard-da-blobs
COPY --from=public-build /prod/public-da-committee-node ./
COPY --from=public-build /workspace/public-build-inputs.json /app/release/build-inputs.json
COPY --from=l1-node-transport /out/midgard-l1-node-transport /usr/local/bin/midgard-l1-node-transport
COPY --from=onchain /plutus.json /onchain/plutarch/plutus.json
COPY --from=onchain /plutus.json.deployment.json /onchain/plutarch/plutus.json.deployment.json
ENV NODE_ENV=production
USER 10001:10001
ENTRYPOINT ["node"]
CMD ["--env-file=/app/native/owner.env", "dist/index.js"]
