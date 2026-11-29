/**
 * The pending pool: every transaction this node acknowledged and has not
 * judged yet, held in memory. `/submit` and `/peer/txs` admit into it and
 * answer at once; the tx-queue processor takes batches from it oldest first,
 * validates them, and settles each tx once its verdict is stored (an
 * accepted tx as a `mempool` row, a rejected one as a `tx_rejections` row).
 *
 * Nothing here is written to Postgres, so a tx that is acknowledged and not
 * yet judged when the process stops is lost, and its sender submits it
 * again: the 202 says the node took the tx, never that it stored it.
 *
 * Every method is synchronous. Effect fibers share one event loop, so the
 * duplicate check, the bounds, the input claims and the registration of one
 * admit cannot interleave with another caller's.
 */
import { Context, Data, Effect, Either, Layer, Metric } from "effect";

import {
  type AdmissionInputClaimStats,
  type AdmissionInputSpentError,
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

export type SubmitSource = "native" | "peer";

/** Where a tx this node took stands: in the pool, or judged. */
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

/** Why the pool refused a tx; it holds nothing for it. */
export type AdmissionRefusal =
  | TxAdmissionConflictError
  | TxAdmissionBacklogFullError
  | AdmissionStoppedError
  | AdmissionInputSpentError;

/** A checked tx offered to the pool. */
export type AdmissionRequest = {
  readonly txId: Buffer;
  readonly txIdHex: string;
  readonly txCbor: Buffer;
  readonly txFullHash: Buffer;
  /** The outref items (hex) the tx spends and produces: its input claims. */
  readonly spentOutRefs: readonly string[];
  readonly producedOutRefs: readonly string[];
  /** The tx's encoded Phase A candidate (`encodeCheckedCandidate`). */
  readonly candidate: Uint8Array;
};

/** What the pool answers for a tx it took or already knows. */
export type AdmissionAck = {
  /** `new`: the tx entered the pool (202). `duplicate`: the same bytes are
   * pending or were recently judged (200). */
  readonly kind: "new" | "duplicate";
  readonly txIdHex: string;
  readonly status: AdmissionStatus;
  readonly firstSeenAt: Date;
  readonly lastSeenAt: Date;
};

export type AdmissionResult = Either.Either<AdmissionAck, AdmissionRefusal>;

/** A pending tx as the tx-queue processor takes it. */
export type PendingTx = {
  readonly txId: Buffer;
  readonly txIdHex: string;
  readonly txFullHash: Buffer;
  readonly txCbor: Buffer;
  /** The tx's encoded Phase A candidate (`encodeCheckedCandidate`). */
  readonly candidate: Uint8Array;
  readonly submitSource: SubmitSource;
  /** Admission order: a tx is taken before every tx admitted after it. */
  readonly seq: number;
  readonly admittedAtMs: number;
};

type Slot = PendingTx & {
  state: "queued" | "validating";
  /** Times the tx-queue processor took the tx. */
  attempts: number;
  /** A given-back tx is not taken again before this time. */
  retryAtMs: number;
};

export type PendingPoolSize = {
  /** Txs in the pool, queued and validating. */
  readonly txs: number;
  readonly bytes: number;
  /** Txs waiting to be taken. */
  readonly queued: number;
};

export type PendingPoolOptions = {
  readonly maxTxs: number;
  readonly maxBytes: number;
  /** First delay before a given-back tx is taken again; it doubles with
   * each attempt up to `retryMaxMs`. */
  readonly retryBaseMs: number;
  readonly retryMaxMs: number;
  readonly recentTxIdCapacity?: number;
};

export type PendingPoolService = {
  /**
   * Admits checked txs under one submit source, in order; each gets its own
   * answer. A tx id the pool holds, or judged recently, answers its
   * duplicate ack, or a conflict when the bytes differ. Otherwise the tx
   * must fit the source's share of both bounds, and takes its input claims:
   * a `native` tx spending an input another pending tx claimed, or one that
   * `spendable` says is not in the mempool ledger state and no pending tx
   * produces, is refused. A `peer` tx is never refused for its inputs.
   */
  readonly admit: (
    requests: readonly AdmissionRequest[],
    submitSource: SubmitSource,
    spendable: SpendableView,
  ) => readonly AdmissionResult[];
  /**
   * Takes up to `limit` queued txs, oldest first: given-back txs whose delay
   * has passed, then the queue. Each stays in the pool, validating, until it
   * is settled, forgotten or given back.
   */
  readonly take: (limit: number, nowMs: number) => readonly PendingTx[];
  /** Queues again the txs among `txs` that are still validating, after a
   * delay that grows with each attempt. */
  readonly giveBack: (txs: readonly PendingTx[], nowMs: number) => void;
  /** Removes judged txs and remembers their verdict for duplicate answers. */
  readonly settle: (
    txs: readonly PendingTx[],
    status: "accepted" | "rejected",
  ) => void;
  /** Removes txs without remembering them, so a later offer is taken. */
  readonly forget: (txs: readonly PendingTx[]) => void;
  /** Where a tx this node took stands, while the pool or its memory of
   * recent verdicts holds it. */
  readonly statusOf: (
    txId: Buffer,
  ) =>
    | { readonly status: AdmissionStatus; readonly firstSeenAt: Date }
    | undefined;
  /** Whether the pool holds `txId` or judged it recently. */
  readonly knows: (txId: Buffer) => boolean;
  readonly size: () => PendingPoolSize;
  /** Age of the oldest tx waiting to be taken; 0 when none waits. */
  readonly oldestQueuedAgeMs: (nowMs: number) => number;
  readonly claimStats: () => AdmissionInputClaimStats;
  /** Refuses every later admit; the txs it holds stay takeable. */
  readonly stopAccepting: () => void;
  /** The pool's txs, in admission order. */
  readonly held: () => readonly PendingTx[];
};

export class PendingPool extends Context.Tag("PendingPool")<
  PendingPool,
  PendingPoolService
>() {}

const pendingPoolRefusalCounter = Metric.counter(
  "admission_backlog_reject_total",
  {
    description: "Txs the pending pool refused because a bound was full",
    bigint: true,
    incremental: true,
  },
);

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
  const recent = makeRecentTxIds(
    options.recentTxIdCapacity ?? ADMISSION_RECENT_TX_ID_CAPACITY,
  );
  const byId = new Map<string, Slot>();
  /** The queue: slots from `head` on wait to be taken, in admission order. */
  let queue: (Slot | undefined)[] = [];
  let head = 0;
  /** Given-back slots, in admission order; all older than the queue's. */
  let returned: Slot[] = [];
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
  ): AdmissionResult => {
    pendingPoolRefusalCounter.unsafeUpdate(1n, []);
    return Either.left(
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
  };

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
    const size = request.txCbor.length + request.candidate.length;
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
      candidate: request.candidate,
      submitSource,
      seq: nextSeq,
      admittedAtMs: nowMs,
      state: "queued",
      attempts: 0,
      retryAtMs: 0,
    };
    nextSeq += 1;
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

  /** Removes the slots among `txs` the pool still holds as validating. */
  const remove = (txs: readonly PendingTx[]): readonly Slot[] => {
    const removed: Slot[] = [];
    for (const tx of txs) {
      const slot = byId.get(tx.txIdHex);
      if (slot === undefined || slot !== tx || slot.state !== "validating")
        continue;
      byId.delete(slot.txIdHex);
      bytes -= slot.txCbor.length + slot.candidate.length;
      validating -= 1;
      claims.release(slot.txIdHex);
      removed.push(slot);
    }
    return removed;
  };

  return {
    admit: (requests, submitSource, spendable) => {
      const nowMs = Date.now();
      return requests.map((request) =>
        admitOne(request, submitSource, spendable, nowMs),
      );
    },
    take: (limit, nowMs) => {
      const taken: Slot[] = [];
      if (returned.length > 0) {
        const waiting: Slot[] = [];
        for (const slot of returned) {
          if (taken.length < limit && slot.retryAtMs <= nowMs) taken.push(slot);
          else waiting.push(slot);
        }
        returned = waiting;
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
      for (const slot of taken) {
        slot.state = "validating";
        slot.attempts += 1;
      }
      validating += taken.length;
      return taken;
    },
    giveBack: (txs, nowMs) => {
      let gaveBack = false;
      for (const tx of txs) {
        const slot = byId.get(tx.txIdHex);
        if (slot === undefined || slot !== tx || slot.state !== "validating")
          continue;
        slot.state = "queued";
        slot.retryAtMs =
          nowMs +
          Math.min(
            options.retryMaxMs,
            options.retryBaseMs * 2 ** Math.min(slot.attempts - 1, 30),
          );
        validating -= 1;
        returned.push(slot);
        gaveBack = true;
      }
      if (gaveBack) returned.sort((left, right) => left.seq - right.seq);
    },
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
        return {
          status: slot.state,
          firstSeenAt: new Date(slot.admittedAtMs),
        };
      const judged = recent.get(txId);
      return judged === undefined
        ? undefined
        : { status: judged.status, firstSeenAt: judged.firstSeenAt };
    },
    knows: (txId) =>
      byId.has(txId.toString("hex")) || recent.get(txId) !== undefined,
    size: () => ({
      txs: byId.size,
      bytes,
      queued: byId.size - validating,
    }),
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
    held: () => [...byId.values()],
  };
};

export const pendingPoolBytesGauge = Metric.gauge("pending_pool_bytes", {
  description:
    "Bytes of the txs in the pending pool and of their Phase A candidates",
  bigint: true,
});

const pendingPoolLostCounter = Metric.counter("pending_pool_lost_total", {
  description: "Acknowledged txs the pending pool still held when it stopped",
  bigint: true,
  incremental: true,
});

/**
 * The node's pool, bounded by `PENDING_POOL_MAX_TXS` and
 * `PENDING_POOL_MAX_BYTES`.
 * When its scope closes it names every acknowledged tx it still holds: those
 * are lost with the process.
 */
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
        const lost = pool.held().map((tx) => tx.txIdHex);
        if (lost.length === 0) return;
        yield* Metric.incrementBy(pendingPoolLostCounter, BigInt(lost.length));
        yield* Effect.logError(
          `The pending pool stopped holding ${lost.length.toString()} acknowledged txs that were not judged; their senders must submit them again.`,
        ).pipe(Effect.annotateLogs({ lostTxIds: lost }));
      }),
    );
    return pool;
  }),
);
