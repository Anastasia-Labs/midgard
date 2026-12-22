<p align="center">
  <img width="150px" src="technical-spec/images/midgard-icon-green.png" align="center" alt="Midgard Logo"/>
  <h1 align="center">Midgard</h1>
  <p align="center">Cardano's first optimistic rollup protocol</p>
</p>

Midgard contains the on-chain protocol, the off-chain SDK, demo node/runtime
implementations, and the LaTeX technical specification in a single repository.

## Repository Map

- `onchain/aiken`: primary Aiken validators, minting policies, and shared
  protocol libraries.
- `onchain/plutarch`: Plutarch Merkle membership/exclusion validators and their
  shared proof utilities.
- `demo/midgard-sdk`: off-chain TypeScript SDK for building Midgard
  transactions and decoding protocol data.
- `demo/midgard-da`: modular block Data Availability (`DaReader` / `DaPublisher`)
  interface, verification engine, adapters (`committee-v1`, `celestia-v1`,
  in-memory), and `midgard-celestia-mock` test harness.
- `demo/mg-sequencer`: demo node runtime, HTTP server, worker loops, and
  integration tests.
- `demo/midgard-node-tools`: end-to-end, stress, and acceptance tooling that
  drives a node from the outside, kept out of the operator binary.
- `demo/mg-challenger`: independent verifier and challenger service.
- `demo/mg-node`: keyless public read/RPC node (UTxO and tx-status queries,
  evaluation, submit routing).
- `technical-spec`: normative protocol design target and diagrams. Its
  conformance status is tracked separately from the implementation.
- `docs`: [contributor references, decisions, and active plans](./docs/README.md).
  Release acceptance lives in `docs/public_testnet_readiness.md`.
- `docs-site`: documentation site covering the SDK, node, watchers, fault
  proofs, and on-chain validators.

## Documentation Guide

- [Contribution guidelines](./CONTRIBUTING.md): repository workflow, hooks, and
  review expectations.
- [Technical specification guide](./technical-spec/README.md): how to build and
  work on the LaTeX spec.
- [Midgard node guide](./demo/mg-sequencer/README.md): runtime setup,
  operational workflows, stress scripts, and test entrypoints.
- [Midgard SDK guide](./demo/midgard-sdk/README.md): packaging, conventions,
  and SDK module layout.
- [Documentation site](./docs-site/README.md): the full guides and reference,
  runnable locally with `pnpm --dir docs-site dev`. CI checks only that
  repository-local links resolve; it does not validate prose claims or code
  examples, so review the affected documentation when implementation behavior
  changes.
- [Documentation policy](./docs/DOCUMENTATION_POLICY.md): source-of-truth,
  evidence, security-claim, and plan-lifecycle rules.
- [Canonical V1 consensus profile](./docs/consensus-profile-v1.md): exact
  versions, feature gates, immutable size bounds, and enforcement ownership.

## Tasks

Prerequisites: Git, Nix, Docker with Compose v2, Node.js 24 (pinned in
`demo/.nvmrc`) and pnpm (the workspace pins `pnpm@11.18.0`). Aiken needs no separate install:
`scripts/aiken` builds and runs the fork that `demo/flake.lock` pins.
Commands run from the repository root. The root `Makefile` wraps the everyday
ones; `make help` lists its targets.

| Action                              | Command                                                                                           |
| ----------------------------------- | ------------------------------------------------------------------------------------------------- |
| Set up a checkout or worktree       | `node scripts/contrib.mjs worktree setup [--package NAME]`                                        |
| Check the local environment         | `node scripts/doctor.mjs`                                                                         |
| Development shell                   | `nix develop ./demo`                                                                              |
| Build every package / one package   | `pnpm --dir demo build` / `node scripts/contrib.mjs build --package NAME`                         |
| Build the contracts (`plutus.json`) | `pnpm --dir demo deployment:build [PROFILE]` (default: the selected one)                          |
| Build a native binary               | `node scripts/contrib.mjs native --package NAME`                                                  |
| Test one file / one package         | `node scripts/contrib.mjs test --package NAME --file PATH` / `pnpm --dir demo --filter NAME test` |
| Test every package                  | `pnpm --dir demo test`                                                                            |
| Lint / format / typecheck           | `pnpm --dir demo lint` / `pnpm --dir demo format` / `pnpm --dir demo typecheck`                   |
| Checks before pushing               | `node scripts/preflight.mjs`                                                                      |
| Test the contracts (one module)     | `cd onchain/aiken && ../../scripts/aiken check -m MODULE`                                         |
| Check or regenerate a golden        | `node scripts/contrib.mjs artifacts check\|sync --channel ID`                                     |
| Generate a devnet                   | `node scripts/contrib.mjs devnet generate --run-id ID`                                            |
| Run a private devnet                | `pnpm --dir demo --filter midgard-node-tools run devnet up --run-dir /ABS/DIR` (Node 24, built)   |
| Run the Preprod stack               | `pnpm --dir demo --filter midgard-node-tools run e2e-stack`                                       |
| Deposit, transfer, withdraw, claim  | `node demo/midgard-user-cli/dist/cli.js deposit\|send\|withdraw\|claim-payout --help`             |
| Run the website (wallet, explorer)  | `node demo/midgard-app/dist/server/main.js --help` (its README lists the settings)                |
| Fund a deployment's role wallets    | `node demo/midgard-node-tools/dist/index.js wallets:fund --help`                                  |
| Inspect a deployment                | `node demo/mg-sequencer/dist/index.js inspect --help`                                             |
| Tear down and reclaim its ADA       | `node demo/mg-sequencer/dist/index.js teardown --help`                                            |
| Build the technical specification   | `make spec`, then open `technical-spec/midgard.pdf`                                               |

`pnpm --dir demo deployment:build` also writes the `plutus.json.deployment.json`
record the node checks; a plain `scripts/aiken build` writes none.

## Contributor guidelines

All contributors must enable the project's standardized git hooks:

```
bash .githooks/install
```

Take a look at the [contribution guidelines](./CONTRIBUTING.md) for more details.
