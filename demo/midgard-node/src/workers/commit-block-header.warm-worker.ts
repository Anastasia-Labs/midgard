import { closeSharedL1NodeTransports } from "@al-ft/l1-node-transport";
import type { LedgerSignatureVerifierUnavailableError } from "@al-ft/midgard-core";
import { Context, Effect, Exit, Fiber, Layer, Scope } from "effect";
import type { MessagePort } from "worker_threads";

import type { ConfigError } from "../services/config.make-config.js";
import type { DatabaseInitializationError } from "../services/database.js";
import { FollowerLucidLive } from "../services/l1-adapter.follower.js";
import { FollowerL1ChainParametersLive } from "../services/l1-adapter.js";
import { Lucid } from "../services/lucid.js";
import type { NotifyCommitWorkerParent } from "./commit-block-header.commit-explicit-block-header-program.js";
import {
  type CommitBlockWorkerServices,
  commitBlockWorkerServicesLayer,
  type CommitLucidFactory,
} from "./commit-block-header.pending-user-event-counts-up-to.js";
import {
  awaitCommitWorkerVerifier,
  captureCommitWorkerFailure,
  runCommitBlockHeaderWorkerProgram,
} from "./commit-block-header.run-commit-block-header-worker-program.js";
import type {
  CommitWorkerEnvelope,
  CommitWorkerRequest,
  WorkerInput,
  WorkerOutput,
} from "./utils/commit-block-header.js";

const logCommitWorkerOutput = (output: WorkerOutput): void => {
  // The parent reports a failure as `commit_worker_failed` (one warning, an
  // error once escalated, its first line on /readyz), so a failure that
  // repeats every tick logs here at debug.
  const log =
    output.type === "FailureOutput" ? Effect.logDebug : Effect.logInfo;
  const printed = JSON.stringify(output, (_key, value: unknown) =>
    value instanceof Uint8Array ? Buffer.from(value).toString("hex") : value,
  );
  Effect.runSync(log(`👷 Block commitment work completed (${printed}).`));
};

export type CommitWorkerPort = Pick<
  MessagePort,
  "on" | "postMessage" | "close"
>;

const closeTransferredPort = (input: unknown): void => {
  if (
    typeof input === "object" &&
    input !== null &&
    "nativeMpf" in input &&
    typeof (input as { readonly nativeMpf?: { readonly port?: unknown } })
      .nativeMpf?.port === "object"
  ) {
    const port = (
      input as {
        readonly nativeMpf?: { readonly port?: { close?: () => void } };
      }
    ).nativeMpf?.port;
    try {
      port?.close?.();
    } catch {
      // Port may already be closed.
    }
  }
};

/**
 * Serves sequential `run` requests over `port` on one long-lived worker thread,
 * closing shared L1 transports (so no defunct sidecar child outlives the
 * thread) and calling `onShutdown` when `shutdown` arrives.
 */
export const serveWarmCommitWorker = <Input = WorkerInput>(
  port: CommitWorkerPort,
  runJob: (
    input: Input,
    notifyParent: NotifyCommitWorkerParent,
  ) => Promise<WorkerOutput>,
  onShutdown?: () => Promise<void>,
): void => {
  let activeJob: Promise<void> | undefined;
  let shuttingDown = false;

  const post = (envelope: CommitWorkerEnvelope): void => {
    port.postMessage(envelope);
  };

  port.on("message", (raw: CommitWorkerRequest<Input>) => {
    if (raw.type === "shutdown") {
      if (shuttingDown) return;
      shuttingDown = true;
      void (async () => {
        try {
          await activeJob;
        } catch {
          // Handled inside activeJob.
        }
        try {
          await onShutdown?.();
        } catch {
          // Best-effort cleanup so transport teardown and ack still run.
        }
        try {
          await closeSharedL1NodeTransports();
        } catch {
          // Best-effort transport teardown before exiting.
        }
        try {
          post({ type: "shutdown_ack" });
        } finally {
          port.close();
        }
      })();
      return;
    }

    const { jobId, input } = raw;
    if (shuttingDown) {
      closeTransferredPort(input);
      post({
        type: "result",
        jobId,
        output: {
          type: "FailureOutput",
          error: "Commit worker is shutting down",
        },
      });
      return;
    }
    if (activeJob !== undefined) {
      closeTransferredPort(input);
      post({
        type: "result",
        jobId,
        output: {
          type: "FailureOutput",
          error: "Commit worker received overlapping job",
        },
      });
      return;
    }

    const notifyParent: NotifyCommitWorkerParent = (message) =>
      Effect.sync(() => post({ type: "notice", jobId, message }));

    const current = (async () => {
      try {
        const output = await runJob(input, notifyParent);
        logCommitWorkerOutput(output);
        post({ type: "result", jobId, output });
      } catch (cause) {
        const output: WorkerOutput = {
          type: "FailureOutput",
          error: `Block commitment worker failure: ${String(cause)}`,
        };
        logCommitWorkerOutput(output);
        post({ type: "result", jobId, output });
      } finally {
        closeTransferredPort(input);
        activeJob = undefined;
      }
    })();
    activeJob = current;
  });
};

type WarmCommitWorkerRuntime = {
  readonly scope: Scope.CloseableScope;
  readonly services: Context.Context<CommitBlockWorkerServices>;
  readonly getCommitLucid: CommitLucidFactory;
  readonly interruptWarmups: () => Effect.Effect<void>;
};

/**
 * Boots the warm production commit worker on `port`: builds Postgres pool,
 * derived contracts, intent journal, libsodium verifier, and follower Lucid
 * once for the worker's lifetime and reuses them across committed blocks.
 *
 * All background warmups run as tracked Effect fibers so `shutdown` interrupts
 * them deterministically before closing the worker scope and reaping the L1
 * sidecar.
 */
export const startProductionCommitWorker = (port: CommitWorkerPort): void => {
  let runtime: WarmCommitWorkerRuntime | undefined;
  let runtimeFiber:
    | Fiber.RuntimeFiber<
        WarmCommitWorkerRuntime,
        ConfigError | DatabaseInitializationError
      >
    | undefined;
  let shuttingDown = false;

  const buildRuntime: Effect.Effect<
    WarmCommitWorkerRuntime,
    ConfigError | DatabaseInitializationError
  > = Effect.gen(function* () {
    const scope = yield* Scope.make();
    const services = yield* Layer.buildWithScope(
      commitBlockWorkerServicesLayer(FollowerL1ChainParametersLive),
      scope,
    ).pipe(Effect.onError(() => Scope.close(scope, Exit.void)));

    let cachedLucid: Lucid | undefined;
    let lucidFiber: Fiber.RuntimeFiber<Lucid, ConfigError> | undefined;
    let verifierFiber:
      | Fiber.RuntimeFiber<void, LedgerSignatureVerifierUnavailableError>
      | undefined;

    const getCommitLucid: CommitLucidFactory = () =>
      Effect.suspend(() => {
        if (cachedLucid !== undefined) return Effect.succeed(cachedLucid);
        if (lucidFiber === undefined) {
          const fiber = Effect.runFork(
            Layer.buildWithScope(FollowerLucidLive, scope).pipe(
              Effect.provide(services),
              Effect.map((built) => Context.get(built, Lucid)),
              Effect.tap((lucid) =>
                Effect.sync(() => {
                  cachedLucid = lucid;
                }),
              ),
              Effect.ensuring(
                Effect.sync(() => {
                  if (lucidFiber === fiber) lucidFiber = undefined;
                }),
              ),
            ),
          );
          lucidFiber = fiber;
        }
        return Fiber.join(lucidFiber);
      });

    if (!shuttingDown) {
      const vf = Effect.runFork(
        awaitCommitWorkerVerifier().pipe(
          Effect.ensuring(
            Effect.sync(() => {
              if (verifierFiber === vf) verifierFiber = undefined;
            }),
          ),
        ),
      );
      verifierFiber = vf;
      // Trigger lazy FollowerLucidLive warmup in the background; errors are
      // ignored here so the first job retries cleanly if L1 is unreachable.
      Effect.runFork(getCommitLucid().pipe(Effect.ignore));
    }

    const interruptWarmups = (): Effect.Effect<void> =>
      Effect.gen(function* () {
        const active = [lucidFiber, verifierFiber].filter(
          (fiber): fiber is NonNullable<typeof fiber> => fiber !== undefined,
        );
        lucidFiber = undefined;
        verifierFiber = undefined;
        yield* Effect.forEach(active, (fiber) => Fiber.interrupt(fiber), {
          concurrency: "unbounded",
          discard: true,
        });
      });

    return { scope, services, getCommitLucid, interruptWarmups };
  });

  const ensureRuntime: Effect.Effect<
    WarmCommitWorkerRuntime,
    ConfigError | DatabaseInitializationError
  > = Effect.suspend(() => {
    if (runtime !== undefined) return Effect.succeed(runtime);
    if (runtimeFiber === undefined) {
      const fiber = Effect.runFork(
        buildRuntime.pipe(
          Effect.tap((built) =>
            Effect.sync(() => {
              runtime = built;
            }),
          ),
          Effect.ensuring(
            Effect.sync(() => {
              if (runtimeFiber === fiber) runtimeFiber = undefined;
            }),
          ),
        ),
      );
      runtimeFiber = fiber;
    }
    return Fiber.join(runtimeFiber);
  });

  // Start warming immediately on thread boot.
  Effect.runFork(ensureRuntime.pipe(Effect.ignore));

  serveWarmCommitWorker<WorkerInput>(
    port,
    (input, notifyParent) =>
      Effect.runPromise(
        captureCommitWorkerFailure(
          ensureRuntime.pipe(
            Effect.flatMap((warm) =>
              runCommitBlockHeaderWorkerProgram(
                input,
                notifyParent,
                warm.getCommitLucid,
              ).pipe(Effect.provide(warm.services)),
            ),
          ),
        ),
      ),
    async () => {
      shuttingDown = true;
      const pending = runtimeFiber;
      runtimeFiber = undefined;
      if (pending !== undefined) {
        await Effect.runPromise(Fiber.interrupt(pending));
      }
      const target = runtime;
      runtime = undefined;
      if (target !== undefined) {
        await Effect.runPromise(
          target
            .interruptWarmups()
            .pipe(Effect.ensuring(Scope.close(target.scope, Exit.void))),
        );
      }
    },
  );
};
