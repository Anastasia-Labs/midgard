# Verifying a fault-proof family

The commands, in the order to run them. Read this when you reach step 5 (DA
fixture) or step 10 (verify) of the skill. Run everything from the repository
root unless a line says otherwise, and anything longer than a few seconds
under `nice -n 19` with a `timeout`.

CI step names below are those in `.github/workflows/midgard-node-ci.yml` and
`.github/workflows/plutarch-ci.yml`.

## 1. Presence

```bash
node .agents/skills/adding-fault-proof-families/scripts/family-checklist.mjs <category>
```

Exit 0 before anything else. Exit 2 means the script could not read a source
(a moved file or renamed table), not that the family is complete.

## 2. Plutarch

Run Plutarch builds and tests inside the pinned Nix shell:

```bash
nix develop ./onchain/plutarch --command bash -euo pipefail -c \
  'cd onchain/plutarch && cabal build all && cabal test midgard-tests --test-option=-p --test-option="<pattern>"'
```

Read the tasty summary (`All N tests passed`) and verify `N > 0`: a pattern
that matches nothing exits 0 with zero tests run.

## 3. Blueprint

The fault-proofs emulator tests load `onchain/plutarch/plutus.json`
(`realBlueprintPath` in
`demo/midgard-fault-proofs/tests/support/emulator/blueprints.ts`).
`contrib test` rebuilds it after a Plutarch change (`deployment:build`, as CI
does in "Build testnet Plutarch blueprint"), or copies a matching one from
another checkout; the suites' global setup refuses a stale one. Never commit
it.

## 4. Package tests and typechecks

While iterating, run the tests your change reaches, never a whole package
by hand: the fault-proofs suite took 20.5 minutes at eight forks on
2026-09-21 (its `vitest.config.ts`).

```bash
node scripts/contrib.mjs test --package midgard-fault-proofs --changed HEAD
```

Each run builds the stale dists its package needs (the SDK among them) first.

Then gate the change with `node scripts/preflight.mjs --full-local --base
<target-ref>`. It builds and typechecks every package that depends on what
changed (the typechecks enforce most tables in
[touch-points.md](touch-points.md)), and runs lint, format, the goldens and
the tests the change reaches in each package, each as CI runs it.

## 5. Node and DA committee tests

`demo/mg-sequencer` tests need the test Postgres on 127.0.0.1:5433 even for a
single file; without it Vitest reports "No test files found"
(`scripts/start-test-postgres.sh`, header). That script is a no-op when
something already listens on the port.

The DA committee tests derive their deployment input from the blueprint once
per run (`demo/mg-sequencer/tests/helpers/derived-da-deployment-info.ts`), so
a changed contract set needs no regeneration step. Check that the input still
names every contract and that the manifest restores:

```bash
node scripts/contrib.mjs test --package midgard-core --file tests/deployment-manifest-identity.test.ts
node scripts/contrib.mjs test --package da-committee-node --file tests/deployment-fixture.test.ts
```

## 6. What CI runs

| CI step                                                              | Covers                                         |
| -------------------------------------------------------------------- | ---------------------------------------------- |
| Plutarch CI / Build and run Plutarch tests                           | every Plutarch unit test                       |
| Plutarch CI / Verify pure-Plutarch pins and blueprint export         | blueprint export & delegated verifier pins     |
| Midgard Node CI / Build testnet Plutarch blueprint                   | `plutus.json` for later steps                  |
| Midgard Node CI / Build and test Midgard core DA transport           | core identity tables                           |
| Midgard Node CI / Build, typecheck, and test Midgard SDK             | catalogue, token names, contract chain         |
| Midgard Node CI / Typecheck fault-proof tooling                      | registry category coverage                     |
| Midgard Node CI / Test fault-proof tooling                           | registry, classification, adapters, lifecycles |
| Midgard Node CI / Verify DA committee transport and admission        | DA fixture helper                              |
| Midgard Node CI / Test Midgard watcher                               | watcher deployment identity                    |
| Midgard Node CI / Typecheck Midgard node                             | node category tables                           |
| Midgard Node CI / Test Midgard node                                  | role mirror, DA fixture drift                  |
| Midgard Node CI / Typecheck, build, and test Midgard node tools      | journey owner entry                            |

Report which of these you ran locally, with their pass counts, and which you
left to CI.
