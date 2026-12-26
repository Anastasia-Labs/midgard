# Midgard Plutarch on-chain contracts

Midgard's canonical on-chain Plutus V3 contracts (**593** active validators /
**1,196** handlers), compiled with Plutarch 1.14.0 (Plutus 1.65.0.0, PV11
builtins). See [PORT-STATE.md](PORT-STATE.md) for architecture, invariant
proofs, and L1-completability details.

## Code map

- `src/Midgard/Env.hs` & `src/Midgard/Env/Profiles.hs`: deployment-profile
  constants generated from `config/deployments/*.yaml` plus pure-Plutarch
  verifier script hashes (`phas`, `pexcludes`, `mpf_chunked_verify`) and
  `user_events_witness_script_prefix` derived directly from Plutarch's leaf
  validators.
- `src/Midgard/Validators/`: core protocol validators and step finalizers.
- `src/Midgard/FaultProof/`: fault-proof step skeleton, validation-machine
  libraries, and validation-trace validators (including the 6 Wave-5 CEK loops
  and 3-field `StepDatum` `thread_expiry_v1` support across all 209 dispute
  holders).
- `src/Midgard/Lib/`: shared helpers (script-context access, values, validity
  ranges, linked list, DA params reader, MPF, CBOR, CEK).
- `src/Midgard/Scripts.hs`: every compiled validator keyed by CIP-57 blueprint
  title.
- `blueprint-schema.json`: standalone CIP-57 ABI metadata (`definitions`,
  `parameters`, `datum`, `redeemer`) for all 1,196 handlers.
- `app/Main.hs`: `midgard-export`, emits CIP-57 `plutus.json` (`--profile <name>`,
  `--schema <path>`) and pure-Plutarch pins (`--print-pins`).
- `tests/`: standalone Plutarch test suite (`Testing/`, `Validators/`,
  `Kernels/`, `Captured.hs` + `tests/fixtures/captured/`).
- `docs/ledger-invariants.md`: ledger invariants (`L1`–`L18`) with upstream
  cardano-ledger sources.
- `docs/cross-validator-facts.md`: state-token (`S1`–`S6`) and co-execution
  (`C1`–`C4`) invariants with proofs.

## Build, export, and test

The toolchain is GHC 9.6.6 with the pins in `cabal.project` (Plutus 1.65.0.0,
Plutarch 1.14.0, PV11 builtins). Everything builds and tests standalone with
zero external compiler dependencies:

```sh
cabal build all
cabal test midgard-tests --test-show-details=direct
cabal run midgard-export -- [--profile <name>] [--schema <path>] plutus.json
cabal run midgard-export -- --print-pins
```

## Rules

Read [PORT-STATE.md](PORT-STATE.md), [docs/ledger-invariants.md](docs/ledger-invariants.md),
and [docs/cross-validator-facts.md](docs/cross-validator-facts.md) before
changing validator checks or ABI layouts.
