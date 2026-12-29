# Notes on each channel

`affected-channels.mjs` prints the commands and [`channels.json`](../scripts/channels.json)
lists the files. This page has what those two do not say.

| Channel                          | Holds                                                 | Note                                                                                                  |
| -------------------------------- | ----------------------------------------------------- | ----------------------------------------------------------------------------------------------------- |
| `native-tx-carriage-wire-v1`     | SDK transaction carriage bytes                        |                                                                                                       |
| `canonical-decodability-v1`      | SDK canonical decoding vectors                        |                                                                                                       |
| `committed-field-shape-v1`       | SDK field shape vectors                               |                                                                                                       |
| `da-commitment-v1`               | data availability commitments                         | See below                                                                                             |
| `da-bond-pool-v1`                | data availability bond pool parameters                | See below. Changes with `da_bond` in the preprod-testing profile                                      |
| `script-decode-haskell-v1`       | script decoding steps                                 | Needs `MIDGARD_SCRIPT_DECODE_PROBE` set to a built Haskell probe. Not checked by CI                   |
| `retained-da-boundary-corpus-v1` | retained payloads at the size limits                  | Takes about 30 minutes. Not checked by CI                                                             |
| `lucid-native-fixtures`          | large and ordinary native transactions                | Three test files that write with `MIDGARD_SYNC_FIXTURES=1`                                            |
| `consensus-profile-doc`          | the generated block of `docs/consensus-profile-v1.md` | Sync `deployment-profiles` first                                                                      |
| `public-testnet-parameters-doc`  | the table in `docs/public-testnet-parameters.md`      |                                                                                                       |
| `deployment-profiles`            | the Haskell and TypeScript deployment profiles        | Generate `preprod-testing`. Another profile changes the selected profile, which must not be committed |
| `nix-fixed-output-hashes`        | hashes of what the Nix packages download              | Sync needs Nix. Changes with the lockfile, patches and pinned tool versions                           |

The two data availability channels are written by a separate encoder, not by the SDK.
`demo/midgard-sdk/tests/da-golden-vectors.test.ts` compares the SDK with them. If that
test fails, fix the SDK codec. Regenerating the file does not help.
