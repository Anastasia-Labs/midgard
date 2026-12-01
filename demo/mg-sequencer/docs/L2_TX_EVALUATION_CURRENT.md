# Midgard L2 Transaction Evaluation

Status: Active

Last reviewed: 2026-11-29 (ingress and validation source map).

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
3. The in-memory pending pool takes or matches the transaction. A new admission
   returns HTTP 202; a duplicate returns HTTP 200 with its existing status. This
   is queue admission, not successful ledger validation or settlement.
4. The queue processor takes pending transactions in arrival order and passes
   each checked candidate to stateful Phase B. Phase A does not run again.
5. Phase B resolves ledger dependencies, validates against the selected state,
   and returns accepted/rejected outcomes and a UTxO patch. The node's validation
   commit path writes accepted transactions to the mempool and settles the
   pending pool.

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
