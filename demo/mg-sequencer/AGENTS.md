# Operator Runtime

These rules apply to `demo/mg-sequencer`. Paths below are relative to the
repository root.

## Command Placement

Keep the operator binary focused on operating the node. Add test, demo,
benchmark, and acceptance commands to `demo/midgard-node-tools`, which has its
own binary. Do not register them in `demo/mg-sequencer/src/index.ts`. Blind
spot: the lint judges command names only, so a test command with an
operator-sounding name passes. [eslint: midgard/node-cli-operator-commands-only]

## Source Consumers

The tooling package bundles imports from the node's source exports. Use relative
imports within the node and its declared `mg-sequencer/<subpath>` exports from
consumers. Node subpaths do not provide per-module `dist` entrypoints; preserve
source consumption when changing these package boundaries. Blind spot: the lint
bans the `@/` alias and sibling `src`/`dist` paths; it does not check that a
`mg-sequencer/<subpath>` is declared in `exports`, which only fails at module
resolution. [eslint: no-restricted-imports]
