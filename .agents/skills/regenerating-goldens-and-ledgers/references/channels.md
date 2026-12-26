# Generated-artifact channels

Every committed file that a script or test writes.
The machine-readable copy is [`../scripts/channels.json`](../scripts/channels.json);
`affected-channels.mjs --verify-table` fails when the tree grows a generator,
ledger or generated file that neither lists nor ignores
[script: .agents/skills/regenerating-goldens-and-ledgers/scripts/affected-channels.mjs].
This page is the prose half: what each channel pins, where CI runs its check, and
what makes it stale. Commands run from the repository root.

**Stale when** lists what the table maps to the channel. Every channel is also
stale when its generator, one of its outputs, or (for workspace producers) any
`src/**` file of the producing package or its runtime workspace dependencies
changes. Those are not repeated per channel.

## Golden and fixture channels

All JSON golden generators share `demo/midgard-core/scripts/golden-channel.mjs`.
`:check` regenerates into a temporary copy and fails on any byte difference;
`:sync` writes the files.

| Channel                          | Outputs                                                                                                                                    | Check (CI)                                                                                                                                                                     | Stale when                                                                                                                                                    |
| -------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `native-tx-carriage-wire-v1`     | `demo/midgard-sdk/tests/fixtures/native-tx-carriage-wire-v1.generated.json`                                                                | `pnpm --dir demo/midgard-sdk run fixtures:native-tx-carriage-wire-v1:check` [ci: Midgard Node CI/Check native V1 carriage wire golden vectors]                                 | midgard-sdk or midgard-core source                                                                                                                            |
| `canonical-decodability-v1`      | `demo/midgard-sdk/tests/fixtures/canonical-decodability-v1.generated.json`                                                                 | `pnpm --dir demo/midgard-sdk run fixtures:canonical-decodability-v1:check` [ci: Midgard Node CI/Check canonical-decodability golden vectors]                                   | midgard-sdk or midgard-core source                                                                                                                            |
| `committed-field-shape-v1`       | `demo/midgard-sdk/tests/fixtures/committed-field-shape-v1.generated.json`                                                                  | `pnpm --dir demo/midgard-sdk run fixtures:committed-field-shape-v1:check` [ci: Midgard Node CI/Check committed-field-shape golden vectors]                                     | midgard-sdk or midgard-core source                                                                                                                            |
| `da-commitment-v1`               | `demo/midgard-sdk/tests/fixtures/da-commitment-v1.generated.json`                                                                          | `pnpm --dir demo/midgard-sdk run fixtures:da-commitment-v1:check` [ci: Midgard Node CI/Check DA commitment golden vectors]                                                     | `demo/midgard-sdk/scripts/da-vector-support.mjs`                                                                                                              |
| `da-bond-pool-v1`                | `demo/midgard-sdk/tests/fixtures/da-bond-pool-v1.generated.json`                                                                           | `pnpm --dir demo/midgard-sdk run fixtures:da-bond-pool-v1:check` [ci: Midgard Node CI/Check DA bond pool golden vectors]                                                       | `demo/midgard-sdk/scripts/da-vector-support.mjs`; `config/deployments/preprod-testing.yaml` (its `da_bond` amounts) and `demo/scripts/deployment-profiles.mjs` |
| `script-decode-haskell-v1`       | `demo/midgard-validation/tests/fixtures/script-decode-haskell-v1.vectors.json`                                                             | `MIDGARD_SCRIPT_DECODE_PROBE=<built probe> pnpm --dir demo/midgard-validation run fixtures:script-decode-haskell-v1:check` [review]: no CI step builds the Haskell probe       | `tests/fixtures/script-decode-step-v1.vectors.mjs`; `demo/midgard-validation/scripts/haskell/ScriptDecodeProbe.hs` or its plutus-core pin                     |
| `retained-da-boundary-corpus-v1` | `demo/midgard-fault-proofs/tests/fixtures/retained-da-boundary-corpus-v1.json`                                                             | `pnpm --dir demo/midgard-fault-proofs run fixtures:retained-da-boundary-corpus-v1:check` [review]: about 30 minutes, no CI step runs it                                        | the boundary producer tests under `demo/midgard-validation/tests/`; `demo/midgard-validation/src`; the consumer suites in `demo/da-committee-node` and `demo/midgard-fault-proofs` |
| `lucid-native-fixtures`          | `demo/lucid-midgard/tests/fixtures/native-high-cardinality.json`, `native-size-balanced-15_5k.json`, `native-ordinary-golden.json`         | the same three suites without `MIDGARD_SYNC_FIXTURES=1` [ci: Midgard Node CI/Test lucid-midgard]                                                                               | lucid-midgard source (and what it depends on)                                                                                                                 |

Notes a reader needs:

- `da-commitment-v1` and `da-bond-pool-v1` encode with their own
  `demo/midgard-sdk/scripts/da-vector-support.mjs`, not the SDK codec, so their
  `:check` does not build the package. The SDK side of both is
  `demo/midgard-sdk/tests/da-golden-vectors.test.ts`, which reproduces every
  fixture hex with the SDK codecs; a mismatch there is fixed in the codec, never
  by regenerating the fixture. `da-bond-pool-v1`'s `ParametersV1` vectors carry
  the preprod-testing `da_bond` amounts, so editing that profile's `da_bond`
  makes the channel stale.

## Documentation and configuration

| Channel                         | Outputs                                                                                                       | Check (CI)                                                                                                                                                | Stale when                                                                                                                                      |
| ------------------------------- | ------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------- |
| `consensus-profile-doc`         | the block of `docs/consensus-profile-v1.md` between the `MIDGARD_CONSENSUS_PROFILE_V1_GENERATED` markers      | `pnpm --dir demo/midgard-core run docs:consensus-profile-v1:check` [ci: Midgard Node CI/Check canonical V1 profile documentation]                         | midgard-core source, including the regenerated `demo/midgard-core/src/generated-deployment-profiles.ts`; `config/deployments/*.yaml`            |
| `public-testnet-parameters-doc` | the table of `docs/public-testnet-parameters.md`                                                              | `pnpm --dir demo/midgard-core run docs:public-testnet-parameters:check` [ci: Midgard Node CI/Check public testnet parameter table]                        | `config/deployments/preprod-public.yaml`                                                                                                        |
| `deployment-profiles`           | `onchain/plutarch/src/Midgard/Env/Profiles.hs`; `demo/midgard-core/src/generated-deployment-profiles.ts`      | `pnpm --dir demo run deployment:check preprod-testing && node --test demo/scripts/deployment-profiles.test.mjs` [ci: Plutarch CI/Check deployment profiles] | `config/deployments/*.yaml`; `config/deployments/plutarch-pins.json`                                                                            |
| `nix-fixed-output-hashes`       | `demo/nix/fixed-output-hashes.json`: the hashes of the pnpm store and Go modules the Nix packages fetch       | `node scripts/release/nix-hashes.mjs`; `--write` takes a stale hash again with Nix [ci: Repo Tools CI/Check the Nix dependency hashes are current]        | `demo/pnpm-lock.yaml`, `demo/patches/*.patch`, the node transport's `go.mod`, `go.sum` and imports, the Node, pnpm and Go pins, the flake files |

Notes:

- `deployment:generate <profile>` rewrites the `SELECTED_DEPLOYMENT_PROFILE`
  line (`demo/scripts/deployment-profiles.mjs`). The committed selection is
  `preprod-testing`. Generating another profile leaves a diff that looks like a
  profile change.
- `deployment:build` also regenerates, then builds the Plutarch blueprint via
  `midgard-export`. It writes `onchain/plutarch/plutus.json` and the gitignored
  `onchain/plutarch/plutus.json.deployment.json`.
  [`config/deployments/README.md`](../../../../config/deployments/README.md) is
  the authority for profiles.

## Ledgers

Execution costs and Van Rossem fit are not channels: script budgets are
ceilings, and fit is checked at submission. Triage for both is on
[ledgers.md](ledgers.md).

## Deliberately not channels

Listed under `ignored` in `channels.json`, each with its reason: the dist source
digest stamp (`demo/midgard-core/scripts/write-dist-source-digest.mjs`, writes
into the gitignored `dist/`), `midgard-node-tools stress-corpus-generate`
(writes a run artifact), the validation benchmark's fixture generator
(`demo/mg-sequencer/tests/benchmarks/scripts/generate-validation-fixtures.mjs`,
`bench:fixtures:generate`, whose two outputs are gitignored), and the frozen
`*.generated.json` parity fixtures retained after the legacy Aiken generators
were removed.

`onchain/plutarch/plutus.json` is a build output, not a channel. See
[SKILL.md](../SKILL.md#the-blueprint).
