/**
 * In-memory pending pool of admitted, not-yet-judged transactions. `/submit`
 * and peer gossip admit synchronously (all methods are synchronous on the
 * single event loop, preventing check/claim/register interleaving); the
 * tx-queue processor takes batches in strict admission order and settles each
 * tx once written to `mempool` or `tx_rejections`.
 *
 * Durability boundary (Design D9): HTTP 202 acknowledges admission into this
 * bounded in-memory queue, NOT Postgres durability (durability starts at
 * Phase B commit). Graceful stop rejects new submits (HTTP 503, `/readyz`
 * reports `pending_pool_stopping`) and drains across validation loops for up
 * to `PENDING_POOL_STOP_DRAIN_MS` (`DEFAULT_PENDING_POOL_MAX_TXS` is sized to
 * drain in that window). On crash/OOM or drain timeout, unjudged txs are
 * dropped, `/tx-status` returns `not_found`, and senders must resubmit.
 */
import { Context, Data, Effect, Either, Layer } from "effect";

import {
  type AdmissionInputClaimStats,
  type AdmissionInputSpentError,
  type AdmissionLedgerViewReloadingError,
  makeAdmissionInputClaims,
  type SpendableView,
} from "./admission-input-claims.js";
import { admissionBacklogLimitsFor } from "./config.admission-backlog.js";
import { NodeConfig } from "./config.js";
import {
  ADMISSION_RECENT_TX_ID_CAPACITY,
  makeRecentTxIds,
} from "./pending-pool.recent-tx-ids.js";

/** How long a stopping node keeps judging the txs its pool still holds. */
export const PENDING_POOL_STOP_DRAIN_MS = 10_000;

/** Maximum number of lost tx IDs included in the shutdown error log sample. */
export const PENDING_POOL_LOST_TX_LOG_SAMPLE_LIMIT = 50;

export type SubmitSource = "native" | "peer";
export type AdmissionStatus = "queued" | "validating" | "accepted" | "rejected";

/** The tx id is pending or recently judged with other witnesses. */
export class TxAdmissionConflictError extends Data.TaggedError(
  "TxAdmissionConflictError",
)<{
  readonly txIdHex: string;
  readonly message: string;
}> {}

/** The pool holds its row or byte bound for this submit source. */
export class TxAdmissionBacklogFullError extends Data.TaggedError(
  "TxAdmissionBacklogFullError",
)<{
  readonly backlog: number;
  readonly maxBacklog: number;
  readonly unit: "rows" | "bytes";
  readonly message: string;
}> {}

/** The node is stopping and takes no more txs. */
export class AdmissionStoppedError extends Data.TaggedError(
  "AdmissionStoppedError",
)<{
  readonly message: string;
}> {}

export type AdmissionRefusal =
  | TxAdmissionConflictError
  | TxAdmissionBacklogFullError
  | AdmissionStoppedError
  | AdmissionInputSpentError
  | AdmissionLedgerViewReloadingError;

export type AdmissionRequest = {
  readonly txId: Buffer;
  readonly txIdHex: string;
  readonly txCbor: Buffer;
  readonly txFullHash: Buffer;
  readonly spentOutRefs: readonly string[];
  readonly producedOutRefs: readonly string[];
  /** Encoded commit material (`encodeCommitMaterial`). */
  readonly material: Buffer;
};

export type AdmissionAck = {
  /** `new` (202) or `duplicate` (200) for pending/recently judged same bytes. */
  readonly kind: "new" | "duplicate";
  readonly txIdHex: string;
  readonly status: AdmissionStatus;
  readonly firstSeenAt: Date;
  readonly lastSeenAt: Date;
};

export type AdmissionResult = Either.Either<AdmissionAck, AdmissionRefusal>;

export type PendingTx = {
  readonly txId: Buffer;
  readonly txIdHex: string;
  readonly txFullHash: Buffer;
  readonly txCbor: Buffer;
  readonly material: Buffer;
  readonly submitSource: SubmitSource;
  /** Admission order: a tx is taken before every tx admitted after it. */
  readonly seq: number;
  readonly admittedAtMs: number;
};

type InFlightBatch = {
  remaining: number;
  readonly maxSeq: number;
};

type Slot = PendingTx & {
  state: "queued" | "validating";
  attempts: number;
  retryAtMs: number;
  batch: InFlightBatch | undefined;
};

export type PendingPoolSize = {
  readonly txs: number;
  readonly bytes: number;
  readonly queued: number;
};

export type PendingPoolOptions = {
  readonly maxTxs: number;
  readonly maxBytes: number;
  readonly retryBaseMs: number;
  readonly retryMaxMs: number;
};

export type PendingPoolService = {
  /** Admits checked txs in order under one submit source. `native` txs check
   * input claims and `spendable`; `peer` txs are never refused for inputs. */
  readonly admit: (
    requests: readonly AdmissionRequest[],
    submitSource: SubmitSource,
    spendable: SpendableView,
  ) => readonly AdmissionResult[];
  /** Takes up to `limit` queued txs in strict admission order (`returned`
   * head prefix first, then `queue` only once `returned` is empty and no
   * newer in-flight batch straddles an older returned slot). */
  readonly take: (limit: number, nowMs: number) => readonly PendingTx[];
  /** Returns validating txs to `returned` with exponential backoff from `nowMs`. */
  readonly giveBack: (txs: readonly PendingTx[], nowMs: number) => void;
  /** Returns validating txs to `returned` with zero delay and without
   * escalating retry backoff (expected epoch retirement, follower write hold,
   * or shutdown interruption). */
  readonly giveBackImmediate: (txs: readonly PendingTx[]) => void;
  /** Removes judged txs and remembers their verdict for duplicate answers. */
  readonly settle: (
    txs: readonly PendingTx[],
    status: "accepted" | "rejected",
  ) => void;
  /** Removes txs without remembering them, so a later offer is taken. */
  readonly forget: (txs: readonly PendingTx[]) => void;
  readonly statusOf: (
    txId: Buffer,
  ) =>
    | { readonly status: AdmissionStatus; readonly firstSeenAt: Date }
    | undefined;
  readonly knows: (txId: Buffer) => boolean;
  readonly size: () => PendingPoolSize;
  readonly oldestQueuedAgeMs: (nowMs: number) => number;
  readonly claimStats: () => AdmissionInputClaimStats;
  readonly stopAccepting: () => void;
  readonly isAccepting: () => boolean;
  readonly held: () => readonly PendingTx[];
};

export class PendingPool extends Context.Tag("PendingPool")<
  PendingPool,
  PendingPoolService
>() {}

export const makePendingPool = (
  options: PendingPoolOptions,
): PendingPoolService => {
  const limits = {
    native: admissionBacklogLimitsFor(
      "native",
      options.maxTxs,
      options.maxBytes,
    ),
    peer: admissionBacklogLimitsFor("peer", options.maxTxs, options.maxBytes),
  };
  const claims = makeAdmissionInputClaims();
  const recent = makeRecentTxIds(ADMISSION_RECENT_TX_ID_CAPACITY);
  const byId = new Map<string, Slot>();
  /** The queue: slots from `head` on wait to be taken, in admission order. */
  let queue: (Slot | undefined)[] = [];
  let head = 0;
  /** Given-back slots, in admission order; all older than the queue's. */
  let returned: Slot[] = [];
  /** Active validating batches (at most `VALIDATION_DRAIN_LOOPS`). */
  const inFlightBatches = new Set<InFlightBatch>();
  let accepting = true;
  let nextSeq = 0;
  let bytes = 0;
  let validating = 0;

  const conflict = (txIdHex: string) =>
    new TxAdmissionConflictError({
      txIdHex,
      message: `Refusing to admit transaction ${txIdHex}: tx_id already exists with different normalized bytes`,
    });

  const known = (
    request: AdmissionRequest,
    nowMs: number,
  ): AdmissionResult | undefined => {
    const slot = byId.get(request.txIdHex);
    if (slot !== undefined)
      return slot.txFullHash.equals(request.txFullHash)
        ? Either.right({
            kind: "duplicate",
            txIdHex: request.txIdHex,
            status: slot.state,
            firstSeenAt: new Date(slot.admittedAtMs),
            lastSeenAt: new Date(nowMs),
          })
        : Either.left(conflict(request.txIdHex));
    const judged = recent.get(request.txId);
    if (judged === undefined) return undefined;
    return judged.txFullHash.equals(request.txFullHash)
      ? Either.right({
          kind: "duplicate",
          txIdHex: request.txIdHex,
          status: judged.status,
          firstSeenAt: judged.firstSeenAt,
          lastSeenAt: new Date(nowMs),
        })
      : Either.left(conflict(request.txIdHex));
  };

  const full = (
    unit: "rows" | "bytes",
    backlog: number,
    maxBacklog: number,
  ): AdmissionResult =>
    Either.left(
      new TxAdmissionBacklogFullError({
        backlog,
        maxBacklog,
        unit,
        message:
          unit === "bytes"
            ? "Submission admission byte backlog is full; retry later"
            : "Submission admission backlog is full; retry later",
      }),
    );

  const admitOne = (
    request: AdmissionRequest,
    submitSource: SubmitSource,
    spendable: SpendableView,
    nowMs: number,
  ): AdmissionResult => {
    if (!accepting)
      return Either.left(
        new AdmissionStoppedError({ message: "The node is stopping" }),
      );
    const answer = known(request, nowMs);
    if (answer !== undefined) return answer;
    const { maxRows, maxBytes } = limits[submitSource];
    if (byId.size >= maxRows) return full("rows", byId.size, maxRows);
    const size = request.txCbor.length + request.material.length;
    if (bytes + size > maxBytes) return full("bytes", bytes, maxBytes);
    const claimed = claims.take({
      txIdHex: request.txIdHex,
      spentOutRefs: request.spentOutRefs,
      producedOutRefs: request.producedOutRefs,
      check: submitSource === "native",
      spendable,
    });
    if (claimed._tag === "Refused") return Either.left(claimed.error);
    const slot: Slot = {
      txId: request.txId,
      txIdHex: request.txIdHex,
      txFullHash: request.txFullHash,
      txCbor: request.txCbor,
      material: request.material,
      submitSource,
      seq: nextSeq++,
      admittedAtMs: nowMs,
      state: "queued",
      attempts: 0,
      retryAtMs: 0,
      batch: undefined,
    };
    byId.set(slot.txIdHex, slot);
    queue.push(slot);
    bytes += size;
    return Either.right({
      kind: "new",
      txIdHex: slot.txIdHex,
      status: "queued",
      firstSeenAt: new Date(nowMs),
      lastSeenAt: new Date(nowMs),
    });
  };

  const releaseFromBatch = (slot: Slot): void => {
    const batch = slot.batch;
    if (batch === undefined) return;
    slot.batch = undefined;
    batch.remaining -= 1;
    if (batch.remaining === 0) inFlightBatches.delete(batch);
  };

  const markValidating = (taken: Slot[]): readonly PendingTx[] => {
    if (taken.length === 0) return taken;
    const batch: InFlightBatch = {
      remaining: taken.length,
      maxSeq: taken[taken.length - 1]!.seq,
    };
    inFlightBatches.add(batch);
    for (const slot of taken) {
      slot.state = "validating";
      slot.attempts += 1;
      slot.batch = batch;
    }
    validating += taken.length;
    return taken;
  };

  /** Removes the slots among `txs` the pool still holds as validating. */
  const remove = (txs: readonly PendingTx[]): readonly Slot[] => {
    const removed: Slot[] = [];
    for (const tx of txs) {
      const slot = byId.get(tx.txIdHex);
      if (slot === undefined || slot !== tx || slot.state !== "validating")
        continue;
      releaseFromBatch(slot);
      byId.delete(slot.txIdHex);
      bytes -= slot.txCbor.length + slot.material.length;
      validating -= 1;
      claims.release(slot.txIdHex);
      removed.push(slot);
    }
    return removed;
  };

  const returnSlots = (
    txs: readonly PendingTx[],
    backoffFromMs: number | undefined,
  ): void => {
    let gaveBack = false;
    for (const tx of txs) {
      const slot = byId.get(tx.txIdHex);
      if (slot === undefined || slot !== tx || slot.state !== "validating")
        continue;
      releaseFromBatch(slot);
      slot.state = "queued";
      if (backoffFromMs === undefined) {
        slot.attempts -= 1;
        slot.retryAtMs = 0;
      } else {
        slot.retryAtMs =
          backoffFromMs +
          Math.min(
            options.retryMaxMs,
            options.retryBaseMs * 2 ** Math.min(slot.attempts - 1, 30),
          );
      }
      validating -= 1;
      returned.push(slot);
      gaveBack = true;
    }
    if (gaveBack) returned.sort((left, right) => left.seq - right.seq);
  };

  return {
    admit: (requests, submitSource, spendable) => {
      const nowMs = Date.now();
      return requests.map((request) =>
        admitOne(request, submitSource, spendable, nowMs),
      );
    },
    take: (limit, nowMs) => {
      if (limit <= 0) return [];
      const taken: Slot[] = [];
      if (returned.length > 0) {
        const oldestReturned = returned[0]!;
        if (oldestReturned.retryAtMs > nowMs) return [];
        // Wait for any newer in-flight batch from a retired/poisoned epoch to
        // give back before resuming so newer queued txs never jump ahead of it.
        for (const batch of inFlightBatches) {
          if (batch.maxSeq > oldestReturned.seq) return [];
        }
        let consumed = 0;
        while (
          consumed < returned.length &&
          taken.length < limit &&
          returned[consumed]!.retryAtMs <= nowMs
        ) {
          taken.push(returned[consumed]!);
          consumed += 1;
        }
        // Never pull newer txs from `queue` while older txs remain in `returned`.
        if (consumed < returned.length) {
          returned = returned.slice(consumed);
          return markValidating(taken);
        }
        returned = [];
      }
      while (taken.length < limit && head < queue.length) {
        taken.push(queue[head]!);
        queue[head] = undefined;
        head += 1;
      }
      if (head >= 1024 && head * 2 >= queue.length) {
        queue = queue.slice(head);
        head = 0;
      }
      return markValidating(taken);
    },
    giveBack: (txs, nowMs) => returnSlots(txs, nowMs),
    giveBackImmediate: (txs) => returnSlots(txs, undefined),
    settle: (txs, status) => {
      for (const slot of remove(txs))
        recent.remember(slot.txId, {
          txFullHash: slot.txFullHash,
          status,
          firstSeenAt: new Date(slot.admittedAtMs),
        });
    },
    forget: (txs) => {
      remove(txs);
    },
    statusOf: (txId) => {
      const slot = byId.get(txId.toString("hex"));
      if (slot !== undefined)
        return { status: slot.state, firstSeenAt: new Date(slot.admittedAtMs) };
      const judged = recent.get(txId);
      return judged === undefined
        ? undefined
        : { status: judged.status, firstSeenAt: judged.firstSeenAt };
    },
    knows: (txId) =>
      byId.has(txId.toString("hex")) || recent.get(txId) !== undefined,
    size: () => ({ txs: byId.size, bytes, queued: byId.size - validating }),
    oldestQueuedAgeMs: (nowMs) => {
      const oldest = returned[0] ?? queue[head];
      return oldest === undefined
        ? 0
        : Math.max(0, nowMs - oldest.admittedAtMs);
    },
    claimStats: claims.stats,
    stopAccepting: () => {
      accepting = false;
    },
    isAccepting: () => accepting,
    held: () => [...byId.values()],
  };
};

/** Bounded pool layer (`PENDING_POOL_MAX_TXS` / `PENDING_POOL_MAX_BYTES`);
 * logs a bounded sample of any unjudged txs dropped when its scope closes. */
export const PendingPoolLive = Layer.scoped(
  PendingPool,
  Effect.gen(function* () {
    const config = yield* NodeConfig;
    const pool = makePendingPool({
      maxTxs: config.PENDING_POOL_MAX_TXS,
      maxBytes: config.PENDING_POOL_MAX_BYTES,
      retryBaseMs: config.VALIDATION_RETRY_BACKOFF_BASE_MS,
      retryMaxMs: config.VALIDATION_RETRY_BACKOFF_MAX_MS,
    });
    yield* Effect.addFinalizer(() =>
      Effect.gen(function* () {
        pool.stopAccepting();
        const held = pool.held();
        if (held.length === 0) return;
        const lostBytes = pool.size().bytes;
        const lostTxIds = held
          .slice(0, PENDING_POOL_LOST_TX_LOG_SAMPLE_LIMIT)
          .map((tx) => tx.txIdHex);
        yield* Effect.logError(
          `The pending pool stopped holding ${held.length.toString()} acknowledged txs (${lostBytes.toString()} bytes) that were not judged; their senders must submit them again.`,
        ).pipe(
          Effect.annotateLogs({
            lostCount: held.length,
            lostBytes,
            lostTxIds,
            lostTxIdsTruncated: held.length > lostTxIds.length,
          }),
        );
      }),
    );
    return pool;
  }),
);
