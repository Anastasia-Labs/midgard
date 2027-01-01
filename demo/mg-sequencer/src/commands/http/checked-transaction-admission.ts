/**
 * The hand-off of a checked transaction to the pending pool. `/submit` and
 * peer gossip both admit through it once `transaction-admission.ts`'s checks
 * passed.
 */
import { Effect, Either, Option, Runtime } from "effect";

import { UNKNOWN_SPENDABLE_VIEW } from "../../services/admission-input-claims.js";
import { MempoolLedgerCache } from "../../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import {
  type AdmissionResult,
  PendingPool,
  type SubmitSource,
} from "../../services/pending-pool.js";

export type {
  AdmissionRefusal,
  AdmissionResult,
} from "../../services/pending-pool.js";

/**
 * The part of a checked transaction admission needs. Both the checked value
 * `checkSubmittedTransaction` returns and a peer-forwarded tx that passed
 * the same checks fit it.
 */
export type AdmissionCandidate = {
  readonly txId: Buffer;
  readonly txIdHex: string;
  readonly txCanonicalCbor: Buffer;
  readonly txFullHash: Buffer;
  /** The outref items (hex) the tx spends and produces: its input claims. */
  readonly spentOutRefs: readonly string[];
  readonly producedOutRefs: readonly string[];
  /** The tx's commit material (`encodeCommitMaterial`). */
  readonly material: Buffer;
};

/** Admits checked transactions under one submit source, in order; see below. */
export type CheckedTransactionsAdmitter = (
  candidates: readonly AdmissionCandidate[],
  submitSource: SubmitSource,
) => readonly AdmissionResult[];

/**
 * Captures the services admission reads and returns it as a plain
 * synchronous function, so a caller outside Effect (the raw `/submit`
 * handler) admits without a fiber. It admits checked transactions into the
 * pending pool under `submitSource`, in order; each tx gets its own answer
 * (`PendingPoolService.admit`), and one tx's refusal stops no other. The
 * mempool ledger view the input claims are checked against is read without
 * the Phase B lock.
 *
 * A `new` ack means the node holds the tx in memory, not that it stored it:
 * a process that stops before the tx is judged loses it.
 *
 * Admitting a tx wakes the tx-queue processor. Every admission of one
 * event-loop turn shares one wake, sent once the turn's I/O callbacks ran.
 */
export const makeCheckedTransactionsAdmitter = <R>(
  wakeTxQueueProcessor: Effect.Effect<void, never, R>,
): Effect.Effect<CheckedTransactionsAdmitter, never, PendingPool | R> =>
  Effect.gen(function* () {
    const pool = yield* PendingPool;
    const ledgerCache = Option.getOrUndefined(
      yield* Effect.serviceOption(MempoolLedgerCache),
    );
    const runtime = yield* Effect.runtime<R>();
    const runSync = Runtime.runSync(runtime);
    const runFork = Runtime.runFork(runtime);
    const scheduleOnce = (effect: Effect.Effect<void, never, R>) => {
      let scheduled = false;
      const fire = () => {
        scheduled = false;
        runFork(effect);
      };
      return () => {
        if (scheduled) return;
        scheduled = true;
        setImmediate(fire);
      };
    };
    const scheduleWake = scheduleOnce(wakeTxQueueProcessor);
    const scheduleRefresh =
      ledgerCache === undefined
        ? undefined
        : scheduleOnce(ledgerCache.refreshStale);
    return (candidates, submitSource) => {
      if (candidates.length === 0) return [];
      const results = pool.admit(
        candidates.map((candidate) => ({
          txId: candidate.txId,
          txIdHex: candidate.txIdHex,
          txCbor: candidate.txCanonicalCbor,
          txFullHash: candidate.txFullHash,
          spentOutRefs: candidate.spentOutRefs,
          producedOutRefs: candidate.producedOutRefs,
          material: candidate.material,
        })),
        submitSource,
        ledgerCache === undefined
          ? UNKNOWN_SPENDABLE_VIEW
          : runSync(ledgerCache.spendableView),
      );
      for (const result of results) {
        if (Either.isRight(result)) {
          if (result.right.kind === "new") scheduleWake();
        } else if (
          scheduleRefresh !== undefined &&
          result.left._tag === "AdmissionLedgerViewReloadingError"
        ) {
          scheduleRefresh();
        }
      }
      return results;
    };
  });

/**
 * Admits checked transactions under `submitSource`, in order: the admitter
 * above, for Effect callers. It runs in one synchronous step.
 */
export const admitCheckedTransactions = <R>({
  candidates,
  submitSource,
  wakeTxQueueProcessor,
}: {
  readonly candidates: readonly AdmissionCandidate[];
  readonly submitSource: SubmitSource;
  readonly wakeTxQueueProcessor: Effect.Effect<void, never, R>;
}): Effect.Effect<readonly AdmissionResult[], never, PendingPool | R> =>
  Effect.flatMap(
    makeCheckedTransactionsAdmitter(wakeTxQueueProcessor),
    (admit) => Effect.sync(() => admit(candidates, submitSource)),
  );
