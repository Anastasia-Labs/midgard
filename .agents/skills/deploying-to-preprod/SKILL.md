---
name: deploying-to-preprod
description: Deploy Midgard to Preprod with `e2e-stack`, run its wallet journeys, or attach to, resume or diagnose such a run, and say what it proves. Use for "deploy to Preprod", an interrupted or failed `e2e-stack` run, and release-readiness questions.
---

# Deploying to Preprod

One command does everything, and running it again resumes:

```bash
pnpm --dir demo/midgard-node-tools run e2e-stack --config /absolute/stack.json --check
pnpm --dir demo/midgard-node-tools run e2e-stack --config /absolute/stack.json
```

`--check` starts nothing and spends nothing. `--setup-only` stops before the wallet
journeys. Do not run the steps by hand: that skips the journal, the locks and the
identity checks.

- Configuration, secrets, ports and funding:
  [PREPROD_STACK.md](../../../demo/midgard-node-tools/docs/PREPROD_STACK.md).
- **When it stops, look its message up** in
  [PREPROD_RECOVERY.md](../../../demo/midgard-node-tools/docs/PREPROD_RECOVERY.md)
  before you run it again.

## Rules

- A new deployment needs a separate worktree with empty storage. Never empty storage
  that is in use. Attach and resume use the original checkout and configuration file.
- A provider, wallet, data availability, scheduler or lease failure is not a reason to
  deploy again. Deploy fresh only when asked to, or when
  [state-reset.md](../../../docs/agents/state-reset.md) says so. `--fresh-redeploy`
  needs the owner's agreement.
- Never delete the run directory, a service volume or the node's state to get past a
  failure. `demo/mg-sequencer/cardano/db` and `cardano/kupo` are the provider's data and
  take hours to rebuild.
- Manage running services with `demo/mg-sequencer/scripts/operator-compose.sh` and the
  generated `<runDirectory>/services/compose.json`. Plain `docker compose` starts them
  without the generated settings.
- A first start can take hours while Preprod snapshots download. Do not interrupt a slow
  step.
- When a live run finds a defect that always happens, stop, reproduce it in a local or
  emulator test and fix it there.

## What a run proves

It is complete when the command exits 0, `journey-summary.json` says
`wallet-journey-complete` with the configured number of cycles, and every step in
`stack-journal.json` is `complete`. That proves deployment, data availability, finality
and payout.

It does not prove fault proofs, crash recovery or rollback handling. Those need the
live journeys and the watcher's own tests:

```bash
MIDGARD_WATCHER_JOURNEY_STACK_CONFIG=/absolute/stack.json \
  pnpm --dir demo/midgard-node-tools run watcher-journeys:all
node scripts/contrib.mjs test --package mg-challenger
```

`e2e-finalize-summary --stack-config <file> --mode fresh|attach|resume --out-dir <dir>`
re-derives the summary from a stack that is still up. Report every stop and what fixed
it next to the result.
