import { Effect } from "effect";
import {
  MessagePort,
  type TransferListItem,
  type Worker,
  type WorkerOptions,
} from "worker_threads";

import type {
  CommitWorkerEnvelope,
  CommitWorkerRequest,
} from "../workers/utils/commit-block-header.js";
import { WorkerError } from "../workers/utils/common.js";
import { resolveWorkerEntry } from "./resolve-worker-entry.js";
import {
  makeAwaitedWorkerTerminator,
  type SpawnedWorker,
  type SpawnWorker,
  spawnWorkerThread,
  WORKER_TERMINATION_WAIT_MS,
} from "./worker-lifecycle.js";

type CommitWorkerThread = SpawnedWorker &
  Partial<Pick<Worker, "once" | "postMessage" | "ref" | "unref">>;

const GRACEFUL_SHUTDOWN_WAIT_MS = 5_000;

const commitWorkerError = (message: string, cause: unknown) =>
  new WorkerError({ worker: "commit-block-header", message, cause });

const closeUnsentPorts = (
  transferList: readonly TransferListItem[] | undefined,
): void => {
  if (transferList === undefined) return;
  for (const item of transferList) {
    if (item instanceof MessagePort) {
      try {
        item.close();
      } catch {
        // Port may already be transferred or closed.
      }
    }
  }
};

export type CommitWorkerRunOptions<Message, Output> = {
  readonly input: unknown;
  readonly transferList?: readonly TransferListItem[];
  readonly takeOutput: (message: Message) => Output | undefined;
  readonly releaseLedgerLease: () => Promise<void>;
  readonly terminationWaitMs?: number;
};

export type CommitWorkerHost = Readonly<{
  /** Pre-spawns the warm commit worker thread non-blockingly if absent. */
  warm: () => void;
  /** Runs one commit job on the warm worker, respawning after crash or timeout. */
  run: <Message, Output>(
    options: CommitWorkerRunOptions<Message, Output>,
  ) => Effect.Effect<Output, WorkerError>;
  /** Gracefully shuts down the warm worker (reaping Postgres pools & L1 sidecar). */
  close: () => Promise<void>;
}>;

const defaultCommitWorkerOptions = (): WorkerOptions => ({
  env: {
    ...process.env,
    POSTGRES_WORKER_POOL_SIZE: process.env.POSTGRES_WORKER_POOL_SIZE ?? "4",
  },
});

const isCommitWorkerEnvelope = (
  value: unknown,
): value is CommitWorkerEnvelope =>
  typeof value === "object" &&
  value !== null &&
  "type" in value &&
  (value.type === "notice" ||
    value.type === "result" ||
    value.type === "shutdown_ack");

/**
 * Owns a single long-lived warm block-commitment worker thread.
 *
 * Normal jobs reuse the worker (and its warm Postgres pool, derived contracts,
 * libsodium verifier, and FollowerLucid / L1 sidecar) with strict `jobId`
 * correlation. Any crash, protocol error, or Effect interruption (such as an
 * `L1_CONTROL_PLANE` timeout) terminates and discards the worker via
 * `makeAwaitedWorkerTerminator` so `releaseLedgerLease` runs only after the
 * thread confirms exit (bounded by `terminationWaitMs`), and the next job
 * transparently spawns a fresh warm worker.
 */
export const makeCommitWorkerHost = (
  hostOptions: {
    readonly workerEntry?: string | URL;
    readonly workerOptions?: WorkerOptions;
    readonly spawnWorker?: SpawnWorker;
    readonly shutdownWaitMs?: number;
  } = {},
): CommitWorkerHost => {
  const spawnWorker = hostOptions.spawnWorker ?? spawnWorkerThread;
  const shutdownWaitMs =
    hostOptions.shutdownWaitMs ?? GRACEFUL_SHUTDOWN_WAIT_MS;

  type ActiveJob = {
    readonly jobId: number;
    readonly worker: CommitWorkerThread;
    readonly onMessage: (raw: unknown) => void;
    readonly onFatal: (error: WorkerError) => void;
    readonly terminateForClose: () => Promise<unknown>;
  };

  let worker: CommitWorkerThread | undefined;
  let activeJob: ActiveJob | undefined;
  let nextJobId = 0;
  let closed = false;

  const ensureWorker = (): CommitWorkerThread => {
    if (closed) {
      throw commitWorkerError("Commitment worker host is closed.", "closed");
    }
    if (worker !== undefined) return worker;
    Effect.runSync(
      Effect.logInfo("👷 Starting warm block commitment worker..."),
    );
    const spawned: CommitWorkerThread = spawnWorker(
      hostOptions.workerEntry ??
        resolveWorkerEntry(import.meta.url, "commit-block-header.js"),
      hostOptions.workerOptions ?? defaultCommitWorkerOptions(),
    );
    spawned.on("message", (raw: unknown) => {
      if (activeJob?.worker === spawned) {
        activeJob.onMessage(raw);
      }
    });
    spawned.on("error", (error: Error) => {
      if (worker === spawned) worker = undefined;
      if (activeJob?.worker === spawned) {
        activeJob.onFatal(
          commitWorkerError(`Error in commitment worker: ${error}`, error),
        );
      }
    });
    spawned.on("exit", (code: number) => {
      if (worker === spawned) worker = undefined;
      if (activeJob?.worker === spawned) {
        activeJob.onFatal(
          commitWorkerError(
            `Commitment worker exited before producing output with code: ${code}`,
            `exit code ${code}`,
          ),
        );
      }
    });
    spawned.unref?.();
    worker = spawned;
    return spawned;
  };

  const warm = (): void => {
    if (closed || worker !== undefined) return;
    try {
      ensureWorker();
    } catch {
      // The first `run()` retries and surfaces any spawn failure to the caller.
    }
  };

  const run = <Message, Output>({
    input,
    transferList,
    takeOutput,
    releaseLedgerLease,
    terminationWaitMs = WORKER_TERMINATION_WAIT_MS,
  }: CommitWorkerRunOptions<Message, Output>): Effect.Effect<
    Output,
    WorkerError
  > =>
    Effect.async<Output, WorkerError, never>((resume) => {
      if (activeJob !== undefined) {
        closeUnsentPorts(transferList);
        resume(
          Effect.fail(
            commitWorkerError(
              "Commitment worker already has a job in flight.",
              "overlapping job",
            ),
          ),
        );
        return;
      }
      let target: CommitWorkerThread;
      try {
        target = ensureWorker();
      } catch (cause) {
        closeUnsentPorts(transferList);
        resume(
          Effect.fail(
            cause instanceof WorkerError
              ? cause
              : commitWorkerError(
                  `Failed to start commitment worker: ${String(cause)}`,
                  cause,
                ),
          ),
        );
        return;
      }

      const jobId = ++nextJobId;
      const terminate = makeAwaitedWorkerTerminator(
        target,
        releaseLedgerLease,
        {
          waitTimeoutMs: terminationWaitMs,
        },
      );
      let settled = false;
      let killing = false;
      target.ref?.();

      const clearJob = () => {
        if (activeJob?.jobId === jobId) activeJob = undefined;
      };

      const failAndKill = (error: WorkerError) => {
        if (settled) return;
        settled = true;
        killing = true;
        clearJob();
        if (worker === target) worker = undefined;
        void terminate().then(
          () => resume(Effect.fail(error)),
          (cause) =>
            resume(
              Effect.fail(
                commitWorkerError(
                  "Failed to terminate commitment worker.",
                  cause,
                ),
              ),
            ),
        );
      };

      const succeedWarm = (output: Output) => {
        if (settled) return;
        settled = true;
        clearJob();
        if (worker === target) target.unref?.();
        // Belt-and-suspenders: if the worker returned FailureOutput after a
        // transient DB failure that swallowed lease release, ensure the lease
        // is not left held for its 10-minute TTL.
        if (
          typeof output === "object" &&
          output !== null &&
          (output as { readonly type?: unknown }).type === "FailureOutput"
        ) {
          void releaseLedgerLease().catch(() => undefined);
        }
        resume(Effect.succeed(output));
      };

      activeJob = {
        jobId,
        worker: target,
        terminateForClose: () => terminate().catch(() => undefined),
        onMessage: (raw: unknown) => {
          if (!isCommitWorkerEnvelope(raw)) {
            failAndKill(
              commitWorkerError(
                "Commitment worker returned a malformed message envelope.",
                raw,
              ),
            );
            return;
          }
          if (raw.type === "shutdown_ack") return;
          if (raw.jobId !== jobId) {
            failAndKill(
              commitWorkerError(
                `Commitment worker replied with mismatched jobId ${raw.jobId} (expected ${jobId}).`,
                raw.jobId,
              ),
            );
            return;
          }
          if (raw.type === "notice") {
            takeOutput(raw.message as Message);
            return;
          }
          const output = takeOutput(raw.output as Message);
          if (output !== undefined) {
            succeedWarm(output);
          } else {
            failAndKill(
              commitWorkerError(
                "Commitment worker returned an unrecognized result payload.",
                raw.output,
              ),
            );
          }
        },
        onFatal: failAndKill,
      };

      const request: CommitWorkerRequest<unknown> = {
        type: "run",
        jobId,
        input,
      };
      try {
        if (target.postMessage === undefined) {
          throw new Error("Commitment worker lacks postMessage");
        }
        target.postMessage(request, transferList);
      } catch (cause) {
        closeUnsentPorts(transferList);
        failAndKill(
          commitWorkerError(
            `Failed to post job to commitment worker: ${String(cause)}`,
            cause,
          ),
        );
      }

      return Effect.tryPromise(async () => {
        if (settled && !killing) return;
        settled = true;
        killing = true;
        clearJob();
        if (worker === target) worker = undefined;
        await terminate();
      }).pipe(
        Effect.catchAll((error) =>
          Effect.logError(
            `Commitment worker termination after interruption was not confirmed; its ledger MPF lease stays held until the worker stops or the lease TTL expires: ${String(error.cause)}`,
          ),
        ),
        Effect.asVoid,
      );
    });

  const close = async (): Promise<void> => {
    closed = true;
    const target = worker;
    worker = undefined;
    if (target === undefined) return;
    const running = activeJob?.worker === target ? activeJob : undefined;
    if (running !== undefined) {
      let timer: ReturnType<typeof setTimeout> | undefined;
      try {
        await Promise.race([
          running.terminateForClose(),
          new Promise<void>((resolve) => {
            timer = setTimeout(resolve, shutdownWaitMs);
            timer.unref?.();
          }),
        ]);
      } finally {
        clearTimeout(timer);
      }
      return;
    }
    if (target.postMessage === undefined) {
      await target.terminate().catch(() => undefined);
      return;
    }
    let timer: ReturnType<typeof setTimeout> | undefined;
    const exited = new Promise<boolean>((resolve) => {
      const onExit = () => resolve(true);
      if (target.once !== undefined) {
        target.once("exit", onExit);
      } else {
        target.on("exit", onExit);
      }
      timer = setTimeout(() => resolve(false), shutdownWaitMs);
      timer.unref?.();
    });
    let stoppedCleanly = false;
    try {
      const request: CommitWorkerRequest<unknown> = { type: "shutdown" };
      target.postMessage(request);
      stoppedCleanly = await exited;
    } catch {
      stoppedCleanly = false;
    } finally {
      clearTimeout(timer);
    }
    if (!stoppedCleanly) {
      await target.terminate().catch(() => undefined);
    }
  };

  return { warm, run, close };
};

/** Runs one commitment job on `host`, reusing its warm worker thread. */
export const runCommitWorkerInThread = <Message, Output>(
  options: CommitWorkerRunOptions<Message, Output> & {
    readonly host: CommitWorkerHost;
  },
): Effect.Effect<Output, WorkerError> => options.host.run(options);
