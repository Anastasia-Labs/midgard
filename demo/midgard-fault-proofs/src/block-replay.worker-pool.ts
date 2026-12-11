/**
 * Lazy, bounded `worker_threads` pool for parallel stateless L2 transaction
 * pre-validation inside `replayBlockEvents`.
 *
 * Workers run with `execArgv: []` (matching `mg-sequencer`'s bundled worker
 * pool so `--conditions midgard-source` and V8 flags are never inherited),
 * load native `sodium-native` libsodium per thread, and are `unref()`'d so
 * short-lived CLIs and tests exit cleanly. Falls back transparently to
 * time-sliced in-process execution for small blocks or unbuilt checkouts.
 */
import { existsSync } from "node:fs";
import { availableParallelism } from "node:os";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { Worker } from "node:worker_threads";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";

import { ReplayLocalFault } from "./block-replay.faults.js";
import {
  rehydrateBuffers,
  type StatelessL2BlockParams,
  type StatelessL2Result,
  type StatelessL2TxItem,
  validateStatelessL2Tx,
} from "./block-replay.stateless-l2.js";
import type {
  BlockReplayWorkerReply,
  BlockReplayWorkerRequest,
} from "./block-replay.worker.js";

/** Minimum L2 txs in a block before dispatching across worker threads. */
export const PARALLEL_REPLAY_MIN_TXS = 64;
const WORKER_READY_TIMEOUT_MS = 15_000;
const IN_PROCESS_YIELD_BUDGET_MS = 8;

const resolveWorkerEntry = (): string | undefined => {
  const here = dirname(fileURLToPath(import.meta.url));
  for (const candidate of [
    resolve(here, "block-replay.worker.js"),
    resolve(here, "../dist/block-replay.worker.js"),
    resolve(here, "../../dist/block-replay.worker.js"),
  ]) {
    if (existsSync(candidate)) return candidate;
  }
  return undefined;
};

const configuredWorkerCount = (): number => {
  const raw = process.env.MIDGARD_BLOCK_REPLAY_WORKERS;
  if (raw !== undefined && raw.trim().length > 0) {
    const parsed = Number.parseInt(raw, 10);
    if (Number.isFinite(parsed) && parsed >= 0) {
      return Math.min(32, parsed);
    }
  }
  return Math.max(1, Math.min(8, Math.max(1, availableParallelism() - 2)));
};

type PendingCall = {
  readonly resolve: (results: readonly StatelessL2Result[]) => void;
  readonly reject: (error: Error) => void;
};

class PooledWorker {
  readonly worker: Worker;
  readonly ready: Promise<void>;
  private readonly pending = new Map<number, PendingCall>();
  private deadError: Error | undefined;
  private nextId = 1;

  constructor(entry: string) {
    this.worker = new Worker(entry, { execArgv: [] });
    this.worker.unref();
    let resolveReady!: () => void;
    let rejectReady!: (error: Error) => void;
    this.ready = new Promise<void>((res, rej) => {
      resolveReady = res;
      rejectReady = rej;
    });
    const readyTimer = setTimeout(() => {
      const error = new Error(
        `block-replay worker did not become ready within ${WORKER_READY_TIMEOUT_MS.toString()}ms`,
      );
      this.failAll(error);
      rejectReady(error);
      void this.worker.terminate();
    }, WORKER_READY_TIMEOUT_MS);
    readyTimer.unref();

    const fail = (error: Error) => {
      clearTimeout(readyTimer);
      this.failAll(error);
      rejectReady(error);
    };

    this.worker.on(
      "message",
      (msg: { readonly ready?: true } | BlockReplayWorkerReply) => {
        if ("ready" in msg && msg.ready === true) {
          clearTimeout(readyTimer);
          resolveReady();
          return;
        }
        const reply = msg as BlockReplayWorkerReply;
        const call = this.pending.get(reply.id);
        if (call === undefined) return;
        this.pending.delete(reply.id);
        call.resolve(reply.results);
      },
    );
    this.worker.on("error", (error) => {
      fail(error instanceof Error ? error : new Error(String(error)));
    });
    this.worker.on("exit", (code) => {
      fail(
        new Error(`block-replay worker exited with code ${code.toString()}`),
      );
    });
  }

  get alive(): boolean {
    return this.deadError === undefined;
  }

  private failAll(error: Error): void {
    if (this.deadError !== undefined) return;
    this.deadError = error;
    for (const call of this.pending.values()) call.reject(error);
    this.pending.clear();
  }

  async run(
    params: StatelessL2BlockParams,
    items: readonly StatelessL2TxItem[],
  ): Promise<readonly StatelessL2Result[]> {
    await this.ready;
    if (this.deadError !== undefined) throw this.deadError;
    const id = this.nextId++;
    return await new Promise<readonly StatelessL2Result[]>(
      (resolveCall, rejectCall) => {
        this.pending.set(id, { resolve: resolveCall, reject: rejectCall });
        const req: BlockReplayWorkerRequest = { id, params, items };
        this.worker.postMessage(req);
      },
    );
  }

  async close(): Promise<void> {
    this.failAll(new Error("block-replay worker pool closed"));
    await this.worker.terminate();
  }
}

let sharedPool: (PooledWorker | undefined)[] = [];

const ensureWorkers = (entry: string, count: number): PooledWorker[] => {
  const workers: PooledWorker[] = [];
  for (let index = 0; index < count; index += 1) {
    let slot = sharedPool[index];
    if (slot === undefined || !slot.alive) {
      slot = new PooledWorker(entry);
      sharedPool[index] = slot;
    }
    workers.push(slot);
  }
  return workers;
};

/** Terminates all pooled block-replay worker threads cleanly on shutdown. */
export const closeBlockReplayWorkerPool = async (): Promise<void> => {
  const pool = sharedPool;
  sharedPool = [];
  if (pool.length === 0) return;
  await Promise.all(
    pool.map((slot) => (slot === undefined ? undefined : slot.close())),
  );
};

const runInProcessWithYields = async (
  items: readonly StatelessL2TxItem[],
  params: StatelessL2BlockParams,
): Promise<StatelessL2Result[]> => {
  await ledgerEd25519SignatureReady();
  const results: StatelessL2Result[] = new Array(items.length);
  let lastYieldMs = performance.now();
  for (let index = 0; index < items.length; index += 1) {
    if (
      index > 0 &&
      performance.now() - lastYieldMs >= IN_PROCESS_YIELD_BUDGET_MS
    ) {
      await new Promise<void>((resolveYield) => setImmediate(resolveYield));
      lastYieldMs = performance.now();
    }
    results[index] = validateStatelessL2Tx(items[index]!, params);
  }
  return results;
};

/**
 * Pre-validates a contiguous batch of L2 transactions in parallel across
 * worker threads (preserving exact input order), falling back to time-sliced
 * in-process execution for small blocks or unbuilt test checkouts.
 */
export const prevalidateL2Transactions = async (
  items: readonly StatelessL2TxItem[],
  params: StatelessL2BlockParams,
): Promise<readonly StatelessL2Result[]> => {
  if (items.length === 0) return [];
  const workerCount = configuredWorkerCount();
  const entry =
    items.length >= PARALLEL_REPLAY_MIN_TXS && workerCount > 1
      ? resolveWorkerEntry()
      : undefined;
  if (entry === undefined) {
    return await runInProcessWithYields(items, params);
  }
  const activeCount = Math.min(
    workerCount,
    Math.ceil(
      items.length / Math.max(16, Math.floor(PARALLEL_REPLAY_MIN_TXS / 2)),
    ),
  );
  const workers = ensureWorkers(entry, activeCount);
  const maxChunk = Math.min(256, Math.ceil(items.length / activeCount));
  const chunks: {
    readonly offset: number;
    readonly slice: readonly StatelessL2TxItem[];
  }[] = [];
  for (let offset = 0; offset < items.length; offset += maxChunk) {
    chunks.push({ offset, slice: items.slice(offset, offset + maxChunk) });
  }
  const combined: StatelessL2Result[] = new Array(items.length);
  let nextChunk = 0;
  try {
    await Promise.all(
      workers.map(async (worker) => {
        while (nextChunk < chunks.length) {
          const current = chunks[nextChunk]!;
          nextChunk += 1;
          const batch = await worker.run(params, current.slice);
          for (let i = 0; i < batch.length; i += 1) {
            const entryResult = batch[i]!;
            combined[current.offset + i] = entryResult.ok
              ? { ...entryResult, phaseA: rehydrateBuffers(entryResult.phaseA) }
              : entryResult;
          }
          // Yield between 256-tx waves so main-thread HTTP handlers never
          // starve behind back-to-back structured-clone deserializations.
          await new Promise<void>((resolveYield) => setImmediate(resolveYield));
        }
      }),
    );
  } catch (cause) {
    throw new ReplayLocalFault({
      message: `parallel L2 block replay worker failed: ${cause instanceof Error ? cause.message : String(cause)}`,
      cause,
      held: true,
    });
  }
  return combined;
};
