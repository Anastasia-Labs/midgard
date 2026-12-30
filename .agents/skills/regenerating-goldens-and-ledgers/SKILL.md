---
name: regenerating-goldens-and-ledgers
description: Update the committed Midgard files that a generator writes (golden vectors, deployment profiles, documentation tables, Nix hashes). Use when their source changes, when a `fixtures:*:check`, `docs:*:check` or `deployment:check` step fails, or before building `onchain/plutarch/plutus.json`.
---

# Regenerating goldens and ledgers

Never edit a generated file by hand. Find what your change reaches:

```sh
node .agents/skills/regenerating-goldens-and-ledgers/scripts/affected-channels.mjs --base origin/tx-validation
```

It prints each channel (a generator and the files it writes) with its check and sync
commands. Run the checks in the order printed. Exit 1 means a new generator or generated
file is missing from `scripts/channels.json`: add it. Exit 2 means it could not look.

When a check fails, decide which side is wrong. If you meant to change the output, run
the sync command. If not, fix the source. Then read the regenerated diff: it agrees with
the code, right or wrong, so every value that moved needs a reason. Commit source and
output together.

- CI does not check `script-decode-haskell-v1` (needs `MIDGARD_SCRIPT_DECODE_PROBE`) or
  `retained-da-boundary-corpus-v1` (30 minutes). Say whether you did.
- A separate encoder writes the data availability channels. If
  `da-golden-vectors.test.ts` fails, fix the SDK codec; regenerating does not help.
- For `deployment-profiles`, generate `preprod-testing`, and sync it before
  `consensus-profile-doc`.

`onchain/plutarch/plutus.json` is build output and never committed. `contrib test` builds
it when needed; by hand, `pnpm --dir demo run deployment:build preprod-testing`. After a
verifier change, also run `node scripts/update-plutarch-pins.mjs`.

`demo/midgard-core/src/script-budgets.json` is not generated. It holds cost estimates
that planners read; change it by hand.
