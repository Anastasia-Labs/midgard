# Contributing

Read [AGENTS.md](AGENTS.md) for repository-wide engineering and verification
requirements. Install the hooks once per clone with `bash .githooks/install`.
The command for every repeated task (setup, build, tests, lint, format, devnet)
is in the [README task table](README.md#tasks).
Run the narrow checks for your changes and record the commands and outcomes
in the pull request. For documentation changes, follow the
[documentation policy](docs/DOCUMENTATION_POLICY.md).

## Plutarch conventions

The conventions below apply to on-chain Plutarch code under `onchain/plutarch/`.
TypeScript follows its package conventions and configured lint rules.

1. Keep modules organized by protocol feature or fault-proof family (`Midgard.Validators.*`, `Midgard.FaultProof.*`) with shared helpers in `Midgard.Lib.*`.
2. Preserve ledger invariants (`onchain/plutarch/docs/ledger-invariants.md`) and cross-validator invariants (`onchain/plutarch/docs/cross-validator-facts.md`) rather than adding redundant on-chain re-checks.
3. Follow the cost-model guidelines in `onchain/plutarch/PORT-STATE.md` (destructure lists/pairs via `case` helpers in `Midgard.Lib.Data`, prefer `#&&`/`#||`/`pinvert` from `Midgard.Lib.Data` over `Plutarch.Prelude`, avoid `equalsData` on small scalar values).
4. Format Plutarch sources with `onchain/plutarch/format` and run `cabal test midgard-tests` plus `pnpm --dir demo deployment:build preprod-testing` to verify CIP-57 blueprint parity, publication sizes, and test coverage.
5. In Cardano, "asset name" and "token name" are used interchangeably; use "asset name" consistently throughout the codebase and documentation.
