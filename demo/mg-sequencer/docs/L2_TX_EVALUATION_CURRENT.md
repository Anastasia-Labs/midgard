# Midgard L2 Transaction Evaluation

Status: Active

Last reviewed: 2026-12-10 (ingress, durability boundary, and validation source map).

This is an implementation guide to admission and validation, not another wire
specification. [Midgard transaction format](../../../docs/spec/midgard-tx.md)
owns the concrete format; the [consensus profile](../../../docs/consensus-profile-v1.md)
owns the profile reference. Encoding details belong there and in the shared
codec, rather than in a copied field-count or line-number table here.

## Admission to mempool

1. `POST /submit` checks the required submission media type, body limits,
   and ingress capacity, then decodes the canonical submission envelope.
2. The submit check, on a worker thread, decodes the transaction with the
   shared native decoder (transaction ID and canonical bytes), runs the
   stateless validation (Phase A) once, and derives the transaction's commit
   material, which holds the checked candidate. Invalid native input and every
   Phase A rejection are refused here; ingress does not fall back to
   converting a Cardano transaction.
3. The in-memory pending pool takes or matches the transaction, checking
   first-seen input claims and the lock-free `SpendableView`. A new admission
   returns HTTP 202; a duplicate returns HTTP 200 with its existing status.
   If an input is claimed by a pending tx or definitively absent from a clean
   loaded ledger view, ingress refuses with HTTP 409 (`E_INPUT_SPENT`). If the
   ledger view is reloading or cannot confirm an absent/stale input during a
   canonical recompute window, ingress refuses with retryable HTTP 503
   (`E_LEDGER_VIEW_RELOADING`, `Retry-After: 1`) rather than failing open into
   a 202 cascade.
4. The queue processor takes pending transactions in strict admission order
   (never pulling newer queued txs ahead of a given-back parent batch) and
   passes each checked candidate to stateful Phase B. Phase A does not run
   again.
5. Phase B resolves ledger dependencies, validates against the selected state,
   and returns accepted/rejected outcomes and a UTxO patch. The node's validation
   commit path writes accepted transactions to `mempool` (and rejections to
   `tx_rejections`) and settles the pending pool.

### Durability boundary (HTTP 202 vs durable acceptance)

HTTP 202 means the transaction passed stateless checks and entered this node's
bounded in-memory `PendingPool` (`DEFAULT_PENDING_POOL_MAX_TXS = 50,000`,
~200 MiB at 4 KiB/tx) — **not** that it has been written to Postgres. Durable
storage begins once Phase B settles the transaction into `mempool` or
`tx_rejections`:

- **Graceful stop:** `drainPendingPoolOnStop` immediately stops admitting new
  transactions (`POST /submit` returns HTTP 503, `GET /readyz` reports
  `pending_pool_stopping`, and `GET /pipeline-status` reports
  `pendingPool.draining = true`) and drains the pool across up to
  `VALIDATION_DRAIN_LOOPS` workers for up to `PENDING_POOL_STOP_DRAIN_MS`
  (10 s, matching the default 50,000-tx bound at 5,000 TPS).
- **Crash, OOM, or stop-drain timeout:** any unjudged 202 transactions still in
  memory are dropped (`PendingPoolLive` logs the total count/bytes and a bounded
  sample of lost tx IDs). No ledger state changes and no funds move; `/tx-status`
  returns `not_found`, and clients (including `lucid-midgard`) resubmit them.

Transport/backlog refusal, validation rejection, and retryable operational
failure are distinct outcomes. Use the handler's error response and admission
status rather than treating every failure as an invalid transaction.

## Source map

| Responsibility                                         | Implementation                                                                                                                             |
| ------------------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------ |
| HTTP media type, bounded body read, capacity, response | [`makeSubmitRequestHandler`](../src/commands/http/submit.ts)                                                                               |
| Submit check: decode, Phase A, commit material         | [`checkSubmittedTransaction`](../src/commands/http/transaction-admission.ts)                                                               |
| Pending pool                                           | [`pending-pool.ts`](../src/services/pending-pool.ts)                                                                                       |
| Batch sequencing and validation orchestration          | [`tx-queue-processor.tx-queue-processor-action.ts`](../src/fibers/tx-queue-processor.tx-queue-processor-action.ts)                         |
| Native format and output codecs                        | [`midgard-core/src/codec/`](../../midgard-core/src/codec)                                                                                  |
| Stateless validation                                   | [`validatePhaseASingle` / `runPhaseAValidation`](../../midgard-validation/src/phase-a.ts)                                                  |
| Dependency-aware state validation                      | [`runPhaseBValidationWithPatch`](../../midgard-validation/src/phase-b.ts)                                                                  |
| Script execution and budget handling                   | [`script-evaluation.ts`](../../midgard-validation/src/phase-b/script-evaluation.ts)                                                        |
| Script source and context construction                 | [`script-source.ts`](../../midgard-validation/src/script-source.ts), [`script-context.ts`](../../midgard-validation/src/script-context.ts) |
| Redeemer purpose/index semantics                       | [`midgard-redeemers.ts`](../../midgard-validation/src/midgard-redeemers.ts)                                                                |
| Canonical ledger-output material                       | [`ledger-output-descriptor.ts`](../../midgard-validation/src/ledger-output-descriptor.ts)                                                  |

Protocol-info language advertisement is the exact
`MIDGARD_SUPPORTED_SCRIPT_LANGUAGES` set in the core codec. Native-script handling
inside validation does not add `NativeCardano` to that advertised set.

## Focused verification

From `demo/mg-sequencer`:

```sh
pnpm exec vitest run tests/listen-admission-auth.test.ts tests/native-transaction-integration.test.ts tests/validation-parallelization.test.ts
```

These scenarios exercise ingress, transaction integration, and validation
sequencing. For a codec or script semantic change, also run the affected core
and validation package tests; an ingress test cannot establish script correctness.
Check that the selected files collect tests and report their passing counts.

Acceptance into the mempool is not block inclusion, L1 confirmation, merge,
or withdrawal payability. Those boundaries have their own workflows and
acceptance evidence.
