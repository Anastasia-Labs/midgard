# Plutarch Contracts

- Build and test inside `nix develop ./onchain/plutarch`. While working, run the
  module's own tests: `cabal test midgard-tests --test-options='-p "/Name/"'`.
- Read `PORT-STATE.md` before writing or changing a validator, and
  `docs/agents/contracts.md` before changing a deployment parameter. A
  validator never re-checks its own parameters.
- Remove a check only by citing the fact in `docs/ledger-invariants.md` or
  `docs/cross-validator-facts.md`, both beside this file, that covers it, and
  never add a check one of them already covers.
- `plutus.json` is build output: never edit or commit it.
