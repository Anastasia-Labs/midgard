# Capturing emulator transactions as script-context fixtures

These tools record the transactions the fault-proof emulator suites submit, so
`Testing.Capture` can rebuild each script context and run ports on it.

- `capture-setup.ts`: a vitest setup file that wraps `Emulator.submitTx` and
  writes one JSON record (`midgard-emulator-capture/v0`) per submitted
  transaction with a Plutus redeemer: the CBOR, every resolved input, the slot
  configuration, the cost model, and per redeemer the blueprint title and
  parameters its script was applied from.
- `vitest.capture.config.mts`: the suite's own config plus that setup file.
- `run-capture.sh`: one vitest run of the given test files with the hook.
- `verify-mapping.mjs`: re-applies each recorded title and parameters with
  Lucid and checks the script hash against the one the transaction ran.
- `convert.py`: records to `tests/fixtures/captured/<test file>.json`.

**Never run a capture inside this checkout** (no `pnpm install`, no vitest).
Use a private copy `W`: `W/repo` a copy of the repository with dependencies
installed and the same `onchain/plutarch/plutus.json` as the checkout, `W/tools`
a copy of this directory with `node_modules` linked to
`W/repo/demo/midgard-fault-proofs/node_modules`.

```sh
cd W/repo && pnpm install --frozen-lockfile
ln -s ../repo/demo/midgard-fault-proofs/node_modules W/tools/node_modules
W/tools/run-capture.sh tests/<file>.test.ts   # writes W/out/<file>/
node W/tools/verify-mapping.mjs W/out W/repo/onchain/plutarch/plutus.json
python3 -I tools/capture/convert.py W/out tests/fixtures/captured   # from onchain/plutarch
```

Only test files of the `testing-profile` project run against that blueprint;
the converter refuses a script from any other blueprint. A rebuilt blueprint
makes every fixture stale (the exact ex-units test fails): capture again.

Weak points: the hook learns the title and parameters by observing
`WeakMap.prototype.set` on the SDK's private application map
(`midgard-sdk/src/fraud-proof/contracts/blueprint-applications.ts`); if the SDK
changes that map, records lose their titles. The slot zero time is derived as
`time - slot * 1000`, which holds while nothing moves the emulator's clock and
slot apart.
