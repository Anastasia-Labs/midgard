import type {
  DaBlobClientHealth,
  DaBlobClientTransaction,
} from "@al-ft/midgard-da/blob-client";
import { Effect } from "effect";
import {
  MessageChannel,
  type MessagePort,
  type TransferListItem,
  type Worker,
  type WorkerOptions,
} from "worker_threads";

import { resolveWorkerEntry } from "../fibers/resolve-worker-entry.js";
import {
  type SpawnedWorker,
  type SpawnWorker,
  spawnWorkerThread,
} from "../fibers/worker-lifecycle.js";
import { WorkerError } from "../workers/utils/common.js";
import type {
  DaThreadEnvelope,
  DaThreadRequest,
} from "./da-thread.messages.js";

type DaThreadWorker = SpawnedWorker &
  Partial<Pick<Worker, "postMessage" | "unref">>;

/** One spawned DA thread and what waits on it. */
type DaThread = {
  readonly worker: DaThreadWorker;
  readonly ready: Promise<void>;
  readonly markReady: () => void;
  readonly failReady: (error: WorkerError) => void;
  readonly healthWaiters: Map<
    number,
    {
      readonly resolve: (health: DaBlobClientHealth) => void;
      readonly reject: (error: WorkerError) => void;
    }
  >;
  /** Resolves when the thread acknowledged shutdown or is gone. */
  readonly ended: Promise<void>;
  readonly end: () => void;
  lost: boolean;
  stopping: boolean;
};

export type DaThreadHost = Readonly<{
  /** Spawns the DA thread if it is not running; resolves when it is ready
   * and rejects with its start failure. */
  start: () => Promise<void>;
  /** Hands accepted transactions to the DA thread, in acceptance order. */
  accept: (transactions: readonly DaBlobClientTransaction[]) => void;
  /** Tells the DA thread a block is expected to end here. */
  mark: () => void;
  /** One end of a new channel to the DA thread, for a commit round's
   * `WorkerInput.daSealPort`; the thread holds the other. */
  sealPort: () => MessagePort;
  health: () => Promise<DaBlobClientHealth>;
  /** Stops the DA thread's client and ends the thread; the host spawns no
   * thread after. */
  stop: () => Promise<void>;
}>;

const daThreadError = (message: string, cause: unknown) =>
  new WorkerError({ worker: "da-thread", message, cause });

/** The DA thread's Postgres use is the restart feed and one sealed-block
 * read or write at a time. */
const defaultDaThreadOptions = (): WorkerOptions => ({
  env: { ...process.env, POSTGRES_WORKER_POOL_SIZE: "2" },
});

const post = (
  thread: DaThread,
  request: DaThreadRequest,
  transferList?: readonly TransferListItem[],
): void => {
  if (thread.worker.postMessage === undefined) {
    throw daThreadError("The DA thread cannot be posted to.", request.type);
  }
  thread.worker.postMessage(request, transferList);
};

/**
 * Owns the DA thread, which holds the sequencer's DA client for the life of
 * the node. Any call spawns the thread when none is running; a thread that
 * errors or exits is noticed once and logged, and the next call spawns a new
 * one. What was posted to a thread that died is not replayed: the new
 * thread's restart feed gives its client every pending transaction, and the
 * seal cuts any transaction its client never saw.
 */
export const makeDaThreadHost = (
  hostOptions: {
    readonly workerEntry?: string | URL;
    readonly workerOptions?: WorkerOptions;
    readonly spawnWorker?: SpawnWorker;
  } = {},
): DaThreadHost => {
  const spawnWorker = hostOptions.spawnWorker ?? spawnWorkerThread;
  let thread: DaThread | undefined;
  let stopped = false;
  let nextRequestId = 0;

  const lose = (target: DaThread, reason: string, cause: unknown): void => {
    if (thread === target) thread = undefined;
    if (target.lost) return;
    target.lost = true;
    const error = daThreadError(reason, cause);
    if (!target.stopping) {
      Effect.runSync(Effect.logWarning(`DA thread: ${reason}`));
    }
    target.failReady(error);
    for (const waiter of target.healthWaiters.values()) {
      waiter.reject(error);
    }
    target.healthWaiters.clear();
    target.end();
  };

  const onEnvelope = (target: DaThread, envelope: DaThreadEnvelope): void => {
    switch (envelope.type) {
      case "ready":
        target.markReady();
        return;
      case "start_failed":
        lose(
          target,
          `the DA thread did not start: ${envelope.message}`,
          envelope.message,
        );
        void target.worker.terminate().catch(() => undefined);
        return;
      case "health": {
        const waiter = target.healthWaiters.get(envelope.requestId);
        target.healthWaiters.delete(envelope.requestId);
        waiter?.resolve(envelope.health);
        return;
      }
      case "shutdown_ack":
        target.end();
        return;
    }
  };

  const ensureThread = (): DaThread => {
    if (stopped) {
      throw daThreadError("The DA thread host is stopped.", "stopped");
    }
    if (thread !== undefined) return thread;
    Effect.runSync(Effect.logInfo("Starting the DA thread"));
    const worker: DaThreadWorker = spawnWorker(
      hostOptions.workerEntry ??
        resolveWorkerEntry(import.meta.url, "da-thread.js"),
      hostOptions.workerOptions ?? defaultDaThreadOptions(),
    );
    let markReady = (): void => undefined;
    let failReady = (_error: WorkerError): void => undefined;
    const ready = new Promise<void>((resolve, reject) => {
      markReady = resolve;
      failReady = reject;
    });
    // A respawn nobody awaits reports its failure through `lose`.
    ready.catch(() => undefined);
    let end = (): void => undefined;
    const ended = new Promise<void>((resolve) => {
      end = resolve;
    });
    const spawned: DaThread = {
      worker,
      ready,
      markReady,
      failReady,
      healthWaiters: new Map(),
      ended,
      end,
      lost: false,
      stopping: false,
    };
    worker.on("message", (envelope: DaThreadEnvelope) =>
      onEnvelope(spawned, envelope),
    );
    worker.on("error", (error: Error) =>
      lose(spawned, `the DA thread failed: ${String(error)}`, error),
    );
    worker.on("exit", (code: number) =>
      lose(spawned, `the DA thread exited with code ${code}`, code),
    );
    worker.unref?.();
    thread = spawned;
    return spawned;
  };

  const sealPort = (): MessagePort => {
    const target = ensureThread();
    const { port1, port2 } = new MessageChannel();
    try {
      post(target, { type: "seal-port", port: port1 }, [port1]);
    } catch (cause) {
      port1.close();
      port2.close();
      throw cause;
    }
    return port2;
  };

  const health = async (): Promise<DaBlobClientHealth> => {
    const target = ensureThread();
    const requestId = nextRequestId;
    nextRequestId += 1;
    const replied = new Promise<DaBlobClientHealth>((resolve, reject) => {
      target.healthWaiters.set(requestId, { resolve, reject });
    });
    try {
      post(target, { type: "health", requestId });
    } catch (cause) {
      target.healthWaiters.delete(requestId);
      throw cause;
    }
    return replied;
  };

  const stop = async (): Promise<void> => {
    stopped = true;
    const target = thread;
    thread = undefined;
    if (target === undefined) return;
    target.stopping = true;
    try {
      post(target, { type: "shutdown" });
      await target.ended;
    } finally {
      await target.worker.terminate().catch(() => undefined);
    }
  };

  return {
    start: async () => ensureThread().ready,
    accept: (transactions) =>
      post(ensureThread(), { type: "accept", transactions }),
    mark: () => post(ensureThread(), { type: "mark" }),
    sealPort,
    health,
    stop,
  };
};
