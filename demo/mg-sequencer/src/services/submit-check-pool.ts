/**
 * The submit check pool: `worker_threads` that run `/submit` and peer gossip
 * stateless checks off the main thread, separate from the block-validation pool.
 * Requests reserve bounded slot/byte capacity; bodies transfer in coalesced
 * groups (byte- and idle-worker-aware) and failing workers respawn with backoff.
 */
import { Worker } from "node:worker_threads";

import type { SubmissionCheckConfig } from "../commands/http/submission-check.js";
import { resolveWorkerEntry } from "../fibers/resolve-worker-entry.js";
import type {
  SubmitCheckBatch,
  SubmitCheckWorkerMessage,
} from "../workers/utils/submit-check-protocol.js";
import {
  outcomeOf,
  selectDispatchTargets,
  type SubmitCheckBatchTicket,
  type SubmitCheckOutcome,
  type SubmitCheckPool,
  type SubmitCheckPoolOptions,
  type SubmitCheckTicket,
} from "./submit-check-pool.submit-check-outcome.js";
import { BUNDLED_WORKER_EXEC_ARGV } from "./validation-pool.bundled-worker-exec-argv.js";

export type {
  SubmitCheckBatchTicket,
  SubmitCheckOutcome,
  SubmitCheckPool,
  SubmitCheckPoolOptions,
  SubmitCheckPoolStats,
  SubmitCheckTicket,
} from "./submit-check-pool.submit-check-outcome.js";

const FLUSH_AT_ONCE_BODIES = 32;
const FLUSH_DELAY_MS = 1;
const MIN_CHUNK_BODIES = 8;
const MIN_CHUNK_BYTES = 16_384;
const DEFAULT_BATCH_TIMEOUT_MS = 10_000;
export const DEFAULT_START_TIMEOUT_MS = 30_000;
const RESPAWN_BASE_DELAY_MS = 50;
const RESPAWN_MAX_DELAY_MS = 5_000;
const CLOSED_OUTCOME: SubmitCheckOutcome = {
  kind: "unavailable",
  detail: "submit check pool closed",
};

type Posted = {
  readonly raw: boolean;
  readonly buffer: ArrayBuffer;
  readonly settle: (outcome: SubmitCheckOutcome) => void;
};

type InFlight = {
  readonly items: readonly Posted[];
  readonly bytes: number;
  readonly timer: NodeJS.Timeout;
};

type Slot = {
  readonly index: number;
  worker: Worker | null;
  ready: boolean;
  startTimer: NodeJS.Timeout | null;
  inFlightBodies: number;
  inFlightBytes: number;
  readonly batches: Map<number, InFlight>;
  failures: number;
};

/** The built worker module beside `dist/`. */
export const submitCheckWorkerEntry = (): URL =>
  resolveWorkerEntry(import.meta.url, "submit-check.js");

export const createSubmitCheckPool = ({
  size,
  maxQueued,
  maxQueuedBytes,
  config: readConfig,
  entry = submitCheckWorkerEntry(),
  batchTimeoutMs = DEFAULT_BATCH_TIMEOUT_MS,
  startTimeoutMs = DEFAULT_START_TIMEOUT_MS,
  onWorkerStopped,
}: SubmitCheckPoolOptions): SubmitCheckPool => {
  const slots: Slot[] = Array.from({ length: size }, (_, index) => ({
    index,
    worker: null,
    ready: false,
    startTimer: null,
    inFlightBodies: 0,
    inFlightBytes: 0,
    batches: new Map(),
    failures: 0,
  }));
  let pending: Posted[] = [];
  const readingConfig = new Set<readonly Posted[]>();
  let flushTimer: NodeJS.Timeout | null = null;
  let flushQueued = false;
  let nextBatch = 0;
  let held = 0;
  let heldBytes = 0;
  let restarts = 0;
  let closed = false;
  const readyWaiters = new Set<(ready: boolean) => void>();
  const wakeReadyWaiters = (ready: boolean) => {
    for (const wake of [...readyWaiters]) wake(ready);
  };

  const scheduleFlush = () => {
    if (flushQueued || pending.length === 0) return;
    if (pending.length >= FLUSH_AT_ONCE_BODIES) {
      // After the current task, so no outcome settles inside `check`.
      flushQueued = true;
      queueMicrotask(() => {
        void flush();
      });
    } else if (flushTimer === null)
      flushTimer = setTimeout(() => {
        void flush();
      }, FLUSH_DELAY_MS);
  };

  const stop = (slot: Slot, worker: Worker, detail: string) => {
    if (slot.worker !== worker) return;
    slot.worker = null;
    slot.ready = false;
    if (slot.startTimer !== null) clearTimeout(slot.startTimer);
    slot.startTimer = null;
    slot.inFlightBodies = 0;
    slot.inFlightBytes = 0;
    const lost = [...slot.batches.values()];
    slot.batches.clear();
    for (const batch of lost) {
      clearTimeout(batch.timer);
      for (const item of batch.items)
        item.settle({ kind: "unavailable", detail });
    }
    void worker.terminate();
    if (closed) return;
    if (slots.some((other) => other.worker !== null)) scheduleFlush();
    else {
      // No worker is left to load or take the bodies waiting for one.
      const waiting = pending;
      pending = [];
      for (const item of waiting) item.settle({ kind: "unavailable", detail });
    }
    onWorkerStopped?.(slot.index, detail);
    const delay = Math.min(
      RESPAWN_MAX_DELAY_MS,
      RESPAWN_BASE_DELAY_MS * 2 ** slot.failures,
    );
    slot.failures += 1;
    restarts += 1;
    setTimeout(() => {
      if (!closed) spawn(slot);
    }, delay).unref();
  };

  const spawn = (slot: Slot) => {
    const worker = new Worker(entry, {
      execArgv: [...BUNDLED_WORKER_EXEC_ARGV],
    });
    worker.unref();
    slot.worker = worker;
    const stopWorker = (reason: string) =>
      stop(
        slot,
        worker,
        `submit check worker ${slot.index.toString()} ${reason}`,
      );
    slot.startTimer = setTimeout(
      () => stopWorker(`did not load within ${startTimeoutMs.toString()} ms`),
      startTimeoutMs,
    );
    slot.startTimer.unref();
    worker.on("message", (message: SubmitCheckWorkerMessage) => {
      if (slot.worker !== worker) return;
      if ("ready" in message) {
        slot.ready = true;
        if (slot.startTimer !== null) clearTimeout(slot.startTimer);
        slot.startTimer = null;
        wakeReadyWaiters(true);
        scheduleFlush();
        return;
      }
      const { batch, results } = message;
      const inFlight = slot.batches.get(batch);
      if (inFlight === undefined) return;
      slot.batches.delete(batch);
      clearTimeout(inFlight.timer);
      slot.inFlightBodies -= inFlight.items.length;
      slot.inFlightBytes -= inFlight.bytes;
      slot.failures = 0;
      inFlight.items.forEach((item, index) => {
        const result = results[index];
        item.settle(
          result === undefined
            ? { kind: "failed", detail: "submit check worker skipped a body" }
            : outcomeOf(result),
        );
      });
    });
    worker.once("error", (error) =>
      stopWorker(`stopped on an error it did not handle: ${error.message}`),
    );
    worker.once("exit", (code) =>
      stopWorker(`exited with code ${code.toString()}`),
    );
  };

  const send = (
    slot: Slot,
    worker: Worker,
    raw: boolean,
    items: readonly Posted[],
    config: SubmissionCheckConfig,
  ) => {
    const batch = nextBatch++;
    const timer = setTimeout(
      () =>
        stop(
          slot,
          worker,
          `submit check worker ${slot.index.toString()} did not answer a batch within ${batchTimeoutMs.toString()} ms`,
        ),
      batchTimeoutMs,
    );
    timer.unref();
    let bytes = 0;
    const bodies = items.map((item) => {
      bytes += item.buffer.byteLength;
      return item.buffer;
    });
    slot.batches.set(batch, { items, bytes, timer });
    slot.inFlightBodies += items.length;
    slot.inFlightBytes += bytes;
    const message: SubmitCheckBatch = { batch, raw, bodies, config };
    worker.postMessage(message, bodies);
  };

  const dispatch = (
    config: SubmissionCheckConfig,
    live: readonly Slot[],
    raw: boolean,
    items: Posted[],
  ) => {
    if (items.length === 0) return;
    let totalBytes = 0;
    for (const item of items) totalBytes += item.buffer.byteLength;
    const targets = selectDispatchTargets(
      live,
      items.length,
      totalBytes,
      MIN_CHUNK_BODIES,
      MIN_CHUNK_BYTES,
    );
    let start = 0;
    targets.forEach((slot, index) => {
      const end = Math.round(((index + 1) * items.length) / targets.length);
      send(slot, slot.worker!, raw, items.slice(start, end), config);
      start = end;
    });
  };

  const flush = async () => {
    flushQueued = false;
    if (flushTimer !== null) clearTimeout(flushTimer);
    flushTimer = null;
    const items = pending;
    pending = [];
    if (items.length === 0) return;
    if (closed) {
      for (const item of items) item.settle(CLOSED_OUTCOME);
      return;
    }
    let config: SubmissionCheckConfig;
    if (typeof readConfig === "function") {
      readingConfig.add(items);
      try {
        config = await readConfig();
      } catch {
        readingConfig.delete(items);
        if (!closed)
          for (const item of items)
            item.settle({
              kind: "unavailable",
              detail: "protocol parameters unavailable",
            });
        return;
      }
      readingConfig.delete(items);
      if (closed) return;
    } else config = readConfig;
    const live = slots.filter((slot) => slot.worker !== null && slot.ready);
    if (live.length === 0) {
      if (slots.some((slot) => slot.worker !== null)) {
        pending = [...items, ...pending];
        return;
      }
      const unavail: SubmitCheckOutcome = {
        kind: "unavailable",
        detail: "no submit check worker is running",
      };
      for (const item of items) item.settle(unavail);
      return;
    }
    dispatch(
      config,
      live,
      false,
      items.filter((item) => !item.raw),
    );
    dispatch(
      config,
      live,
      true,
      items.filter((item) => item.raw),
    );
  };

  const claimSlots = (count: number, bytes: number) => {
    if (
      closed ||
      !Number.isSafeInteger(count) ||
      count <= 0 ||
      !Number.isSafeInteger(bytes) ||
      bytes < 0 ||
      held + count > maxQueued ||
      heldBytes + bytes > maxQueuedBytes
    )
      return undefined;
    held += count;
    heldBytes += bytes;
    let state: "reserved" | "posted" | "done" = "reserved";
    const free = () => {
      held -= count;
      heldBytes -= bytes;
    };
    return {
      post: () => {
        if (state !== "reserved") return false;
        state = "posted";
        return true;
      },
      finishPosted: () => {
        if (state !== "posted") return false;
        state = "done";
        free();
        return true;
      },
      release: () => {
        if (state !== "reserved") return;
        state = "done";
        free();
      },
    };
  };

  const postRawTransactions = (
    txs: readonly Uint8Array[],
    onDone?: () => void,
  ): Promise<readonly SubmitCheckOutcome[]> =>
    new Promise((resolve) => {
      const outcomes: SubmitCheckOutcome[] = [];
      let left = txs.length;
      if (left === 0) {
        onDone?.();
        resolve(outcomes);
        return;
      }
      txs.forEach((tx, index) => {
        let settled = false;
        const settle = (outcome: SubmitCheckOutcome) => {
          if (settled) return;
          settled = true;
          outcomes[index] = outcome;
          if (--left === 0) {
            onDone?.();
            resolve(outcomes);
          }
        };
        if (closed) settle(CLOSED_OUTCOME);
        else
          pending.push({
            raw: true,
            buffer: new Uint8Array(tx).buffer,
            settle,
          });
      });
      scheduleFlush();
    });

  const reserve = (bytes: number): SubmitCheckTicket | undefined => {
    const claim = claimSlots(1, bytes);
    if (claim === undefined) return undefined;
    return {
      release: claim.release,
      check: (body, onOutcome) => {
        if (!claim.post()) return;
        const settle = (outcome: SubmitCheckOutcome) => {
          if (claim.finishPosted()) onOutcome(outcome);
        };
        if (closed) {
          settle(CLOSED_OUTCOME);
          return;
        }
        const buffer =
          body.byteOffset === 0 && body.byteLength === body.buffer.byteLength
            ? (body.buffer as ArrayBuffer)
            : new Uint8Array(body).buffer;
        pending.push({ raw: false, buffer, settle });
        scheduleFlush();
      },
    };
  };

  const reserveBatch = (
    count: number,
    bytes: number,
  ): SubmitCheckBatchTicket | undefined => {
    const claim = claimSlots(count, bytes);
    if (claim === undefined) return undefined;
    return {
      release: claim.release,
      checkBatch: (txs) => {
        if (txs.length !== count) {
          claim.release();
          return Promise.reject(
            new RangeError(
              `Batch ticket reserved ${count.toString()} slots, got ${txs.length.toString()} txs`,
            ),
          );
        }
        if (!claim.post()) {
          const used: SubmitCheckOutcome = {
            kind: "unavailable",
            detail: "submit check batch ticket already used",
          };
          return Promise.resolve(txs.map(() => used));
        }
        return postRawTransactions(txs, claim.finishPosted);
      },
    };
  };

  const whenReady = (timeoutMs: number): Promise<boolean> => {
    if (slots.some((slot) => slot.worker !== null && slot.ready))
      return Promise.resolve(true);
    if (closed) return Promise.resolve(false);
    return new Promise((resolve) => {
      const wake = (ready: boolean) => {
        clearTimeout(timer);
        readyWaiters.delete(wake);
        resolve(ready);
      };
      const timer = setTimeout(() => wake(false), timeoutMs);
      readyWaiters.add(wake);
    });
  };

  for (const slot of slots) spawn(slot);

  return {
    reserve,
    reserveBatch,
    checkTransactions: (txs) => postRawTransactions(txs),
    whenReady,
    stats: () => ({
      workers: size,
      liveWorkers: slots.filter((slot) => slot.worker !== null).length,
      readyWorkers: slots.filter((slot) => slot.worker !== null && slot.ready)
        .length,
      held,
      heldBytes,
      restarts,
    }),
    close: async () => {
      closed = true;
      if (flushTimer !== null) clearTimeout(flushTimer);
      flushTimer = null;
      wakeReadyWaiters(false);
      const items = pending;
      pending = [];
      for (const item of items) item.settle(CLOSED_OUTCOME);
      for (const batch of readingConfig)
        for (const item of batch) item.settle(CLOSED_OUTCOME);
      readingConfig.clear();
      const workers = slots.flatMap((slot) =>
        slot.worker === null ? [] : [slot.worker],
      );
      for (const slot of slots)
        if (slot.worker !== null)
          stop(slot, slot.worker, "submit check pool closed");
      await Promise.all(workers.map((worker) => worker.terminate()));
    },
  };
};
