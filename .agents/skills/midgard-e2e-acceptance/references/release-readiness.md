# Release-Readiness Verification

Read this reference when asked whether a live run proves release readiness,
fault proofs, state correction or crash/rollback recovery. An `e2e-stack` run
proves the functional deployment, DA, finality and payout path, and
`e2e-finalize-summary` re-derives that proof from the run's own records, live
node endpoints and Postgres database. Full release readiness also requires the
live 52-family watcher journey suite and the `mg-challenger` recovery and
fork-simulator suites.

## Contents

1. [What the finalizer reads from a stack run](#what-the-finalizer-reads-from-a-stack-run)
2. [Fault-proof and recovery verification](#fault-proof-and-recovery-verification)
3. [What to run and report](#what-to-run-and-report)
4. [Finalizer inputs](#finalizer-inputs)

## What the finalizer reads from a stack run

Run `e2e-finalize-summary` against the same stack configuration, on the host
that ran the stack, while its services are still up. It loads the configuration
the way the stack's `--check` does, so the run directory, node endpoint,
database port and admin key are the stack's own, and it refuses provider
failover and remote endpoints. It writes `summary.json` and `summary.md` with
`functionalVerdict`, `cleanRunVerdict`, `verdict` and `nextSafeAction`.

From the run directory, live node and Postgres database it re-applies the
checks the stack made before confirming each step:

- `stack_run_identity`: `stack-journal.json` belongs to this configuration,
  records exactly the steps it runs, all `complete`, and
  `journey-summary.json` was written from that journal;
- `stack_deposit_credit`: each `cycle-N-deposit` receipt's event and the exact
  configured L2 credit, and the same event's canonical L1 retirement in
  `cycle-N-settlement`;
- `stack_transfer_finality`: each saved signed transfer's identity and fee,
  its commitment, its confirmed-ledger finality in the same block (from
  `cycle-N-settlement`), the unchanged public DA bytes, and the exact sender
  and recipient deltas;
- `stack_withdrawal_payout`: each withdrawal of the transferred output, one
  payout included on Cardano with the exact destination and value, and the
  exact L2 debit;
- `stack_storage_identity` and `stack_settlement`: the database is this run's,
  and still holds one canonical L1 deposit retirement (`absorbed`) and exactly
  one confirmed withdrawal settlement (`settled`), the journal's own, per cycle.

With `--mode fresh`, `stack_fresh_deployment` also requires that this run
directory's `attempts/` ran every command that creates the deployment, and
`stack_attempt_quality` reports any command that failed, timed out or was left
unfinished as recovery evidence.

## Fault-proof and recovery verification

No part of `e2e-stack` runs a fault-proof family, a forced classification, or a
watcher crash/rollback drill. Those are verified directly by dedicated suites:

- **Live 52-family fault-proof & forced-classification journeys**:
  `pnpm --dir demo/midgard-node-tools run watcher-journeys:all` runs every
  family in `FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER` plus forced
  invalid-marked-valid against an owned devnet, an attached `e2e-stack`
  deployment or an attached local `devnet-stack` run, skipping families whose `work/journeys/<family>/result.json`
  already passed for the current deployment so runs are resumable.
- **Watcher crash recovery, rollback and degradation**: verified directly by
  the `mg-challenger` supervisor, journal-integrity, reconciliation-recovery
  and fork-simulator suites (`node scripts/contrib.mjs test --package mg-challenger`).

## What to run and report

To re-derive a completed `e2e-stack` run while its services are still up
(`--stack-config` must be an absolute path):

```bash
REPO_ROOT="$(git rev-parse --show-toplevel)"
pnpm --dir "$REPO_ROOT/demo/midgard-node-tools" run build
cd "$REPO_ROOT"
node demo/midgard-node-tools/dist/index.js e2e-finalize-summary \
  --stack-config "$STACK_CONFIG" --mode fresh \
  --out-dir <summary directory>
```

To drive the resumable 52-family live watcher journeys against an attached
stack (or set `MIDGARD_WATCHER_JOURNEY_RUN_DIR` for an isolated devnet):

```bash
REPO_ROOT="$(git rev-parse --show-toplevel)"
MIDGARD_WATCHER_JOURNEY_STACK_CONFIG="$STACK_CONFIG" \
  pnpm --dir "$REPO_ROOT/demo/midgard-node-tools" run watcher-journeys:all
```

To run the watcher crash, journal, rollback and degradation tests:

```bash
node scripts/contrib.mjs test --package mg-challenger
```

Use `--mode fresh` only for the run that created the deployment; an attached or
resumed run passes `--mode attach` or `--mode resume`. Report the stack gates
from `summary.md` alongside the live watcher-journey and `mg-challenger` test
results, and never report a green wallet journey alone as full release
readiness.

## Finalizer inputs

`e2e-finalize-summary` takes:

- `--stack-config`, `--mode`, `--out-dir`, `--node-log` and
  `--admin-api-key-env`; and
- optional `--stress-summary` (see [benchmark.md](benchmark.md)).
