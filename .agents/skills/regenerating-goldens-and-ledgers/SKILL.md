---
name: regenerating-goldens-and-ledgers
description: Update the committed Midgard files that a generator writes (golden vectors, deployment profiles, generated documentation tables, Nix hashes). Use when a source they come from changes, when a `fixtures:*:check`, `docs:*:check` or `deployment:check` step fails or says "stale generated artifact", or before building `onchain/plutarch/plutus.json`.
---

# Regenerating goldens and ledgers

Never edit a generated file by hand. Change its source or its generator, regenerate
it, and commit both together.

A **channel** is one generator and the committed files it writes. They are declared in
[`scripts/channels.json`](scripts/channels.json).

1. **Find the channels your change reaches.**

   ```sh
   node .agents/skills/regenerating-goldens-and-ledgers/scripts/affected-channels.mjs --base origin/tx-validation
   ```

   It prints each channel with the reason and its check and sync commands.
   `--files <path>...` asks about given paths instead. Exit 1 means a generator or
   generated file is not in the table yet: add it, or list it under `ignored` with a
   reason. Exit 2 means it could not look, not that nothing is affected.

2. **Check each one**, in the order printed, because later channels can read earlier
   ones.

   ```sh
   node scripts/contrib.mjs artifacts check --channel <id>
   ```

3. **If a check fails, decide which side is wrong.** If you meant to change what the
   generator writes, the file is out of date: run the same command with `sync` in
   place of `check`. If you did not, the source is wrong: fix that.

4. **Read the regenerated diff.** Regenerating makes the file agree with the code,
   right or wrong. Every value that moved needs a reason.

Two channels are not checked by CI, so say in your report whether you checked them:
`script-decode-haskell-v1` and `retained-da-boundary-corpus-v1`. Details are in
[references/channels.md](references/channels.md).

## The blueprint

`onchain/plutarch/plutus.json` is build output of whichever profile was built last. Git
ignores it and it is never committed. `contrib test` builds it when a suite needs it.
To build it yourself:

```sh
pnpm --dir demo run deployment:build preprod-testing
```

After a verifier change, also run `node scripts/update-plutarch-pins.mjs`. It updates
`config/deployments/plutarch-pins.json`, which the deployment profiles read. Profiles
are explained in
[config/deployments/README.md](../../../config/deployments/README.md).

## Script budgets are not generated

`demo/midgard-core/src/script-budgets.json` holds the limits that production planners
use for cost estimates. Change it by hand, and run the tests of the code that reads it.
A fault-proof transaction that is over a ledger limit fails the emulator test that
submits it, and the message names the limit and the overrun.
