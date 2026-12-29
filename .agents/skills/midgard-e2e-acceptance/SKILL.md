---
name: midgard-e2e-acceptance
description: Deploy Midgard to Preprod with `e2e-stack` and run the acceptance journeys on it, or attach to, resume or diagnose such a run, and say what it proves. Use for "deploy to Preprod", an interrupted or failed `e2e-stack` run, release-readiness questions, and throughput runs on request.
---

# Midgard Preprod acceptance

One command, `e2e-stack`, deploys, attaches, resumes and runs the wallet journeys. It
records every step in a journal and checks the deployment against Cardano. Do not run
the steps by hand: that skips the journal, the locks and the identity checks.

## Before you change anything

Read [state-reset.md](../../../docs/agents/state-reset.md) and
[PREPROD_STACK.md](../../../demo/midgard-node-tools/docs/PREPROD_STACK.md), which
explains the configuration, secrets, ports, funding and saved records. Then check that
these instructions still match the commands:

```bash
node .agents/skills/midgard-e2e-acceptance/scripts/validate-runbook.mjs
```

If it fails, fix the text it names before you operate a live deployment.

## Kinds of run

The command and the configuration file are the same for each.

- **Fresh**: a new on-chain deployment on empty local storage. Use a separate worktree.
  The stack refuses storage that is already in use.
- **Attach**: the deployment is complete. The stack verifies it and skips every step
  that is confirmed.
- **Resume**: an earlier run stopped. The stack compares each unfinished step with
  Cardano before it repeats anything.
- **Diagnose**: the stack stopped with a message. Look the message up in
  [recovery.md](references/recovery.md) before you run it again.

A provider, wallet, data availability, scheduler or lease failure is not a reason to
deploy again. Deploy fresh only when you were asked to, or when `state-reset.md` says
so.

## Which reference to read

- Before a fresh, attach or resume run:
  [references/live-acceptance.md](references/live-acceptance.md).
- When the stack stops or a service is unhealthy:
  [references/recovery.md](references/recovery.md).
- When asked whether a run proves release readiness, fault proofs or rollback recovery:
  [references/release-readiness.md](references/release-readiness.md).
- When asked for stress or throughput numbers:
  [references/benchmark.md](references/benchmark.md). The journey does not measure them.

## Rules

- Pass `--config` as an absolute path, and use the same file to attach and resume.
- Never wipe the run directory, the service volumes or the node's state to get past a
  failure. `demo/mg-sequencer/cardano/db` and `cardano/kupo` hold the local Preprod
  provider's data, not deployment state.
- Pass `--fresh-redeploy` only when [recovery.md](references/recovery.md) leads you to
  it and the owner has agreed to replace the deployment.
- Manage running services with `demo/mg-sequencer/scripts/operator-compose.sh` and the
  generated `<runDirectory>/services/compose.json`, not with plain `docker compose`.
- Do not rewrite rows in the database, finalize locally or turn off local script
  evaluation to make a run pass.
- Keep `attempts/`, `stack-journal.json` and the receipts. Never put a secret in a
  report.
- When a live run finds a defect that always happens, stop. Reproduce it in a local or
  emulator test and fix it there, then go back to the live run.

## When a run is complete

- The command exits 0, and `<runDirectory>/journey-summary.json` has
  `result: "wallet-journey-complete"` and the configured number of `cycles`.
- Every step in `stack-journal.json` is `complete`.
- The receipts of each cycle show the exact L2 credits and debits with fees, a committed
  transfer that was fetched back through data availability, and the exact L1 payout.
- The node, the watcher and every committee member are ready.

This proves deployment, data availability, finality and payout. It does not prove fault
proofs, crash recovery or rollback handling;
[references/release-readiness.md](references/release-readiness.md) says what does. If
the run needed recovery, report where it stopped and why, next to the result.
