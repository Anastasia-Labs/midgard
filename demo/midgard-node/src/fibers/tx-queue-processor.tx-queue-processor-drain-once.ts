import { SqlClient } from "@effect/sql/SqlClient";
import { Effect, Metric, Ref, Schedule } from "effect";

import { TxAdmissionsDB } from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import { BatchSql } from "../services/database.js";
import { Globals } from "../services/globals.globals.js";
import { NodeConfig } from "../services/index.js";
import { Lucid } from "../services/lucid.js";
import { MempoolLedgerCache } from "../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { ValidationPool } from "../services/validation-pool.bundled-worker-exec-argv.js";
import { WriteBehind } from "../services/write-behind.summarize-write-behind-telemetry.js";
import {
  validationCoalescedWakeupCounter,
  validationDrainLoopsActiveGauge,
  validationEventWakeupCounter,
  validationOldestQueuedTxAgeGauge,
  validationQueueDepthGauge,
} from "./tx-queue-processor.classify-plutus-evaluation-failure.js";
import { repeatScheduledWithCauseLogging } from "./tx-queue-processor.run-phase-afor-batch.js";
import { txQueueProcessorAction } from "./tx-queue-processor.tx-queue-processor-action.js";

type DrainEnv =
  | SqlClient
  | NodeConfig
  | Globals
  | Lucid
  | WriteBehind
  | ValidationPool
  | MempoolLedgerCache;

const txQueueProcessorDrainLoop = (
  initialRecoverySweep: boolean,
  onFirstSaturation?: () => Effect.Effect<void, never, DrainEnv>,
): Effect.Effect<bigint, DatabaseError | Error, DrainEnv> =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    let handledGeneration = yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION);
    let recoverySweep = initialRecoverySweep;
    let notifiedSaturation = false;
    while (true) {
      const result = yield* txQueueProcessorAction(recoverySweep);
      recoverySweep = false;
      if (result.processed && result.claimedCount >= result.batchSize) {
        if (!notifiedSaturation && onFirstSaturation !== undefined) {
          notifiedSaturation = true;
          yield* onFirstSaturation();
        }
        continue;
      }
      const currentGeneration = yield* Ref.get(
        globals.TX_QUEUE_WAKE_GENERATION,
      );
      if (currentGeneration === handledGeneration) return handledGeneration;
      handledGeneration = currentGeneration;
      yield* Metric.increment(validationCoalescedWakeupCounter);
    }
  });

export const hasUnseenTxQueueWake = (
  handledGeneration: bigint,
  currentGeneration: bigint,
): boolean => currentGeneration !== handledGeneration;

const tryClaimDrainSlot = (globals: Globals, maxLoops: number) =>
  Ref.modify(globals.TX_QUEUE_PROCESSOR_ACTIVE, (active) =>
    active < maxLoops ? [true, active + 1] : [false, active],
  );

const forkDrainedSlot = (
  globals: Globals,
  maxLoops: number,
  sqlClient?: SqlClient,
): Effect.Effect<boolean, never, Exclude<DrainEnv, SqlClient> | SqlClient> =>
  Effect.uninterruptible(
    Effect.gen(function* () {
      const claimed = yield* tryClaimDrainSlot(globals, maxLoops);
      if (!claimed) {
        yield* Metric.increment(validationCoalescedWakeupCounter);
        return false;
      }
      const drain = drainOnceInternal({
        recoverySweep: false,
        preclaimed: true,
      }).pipe(
        sqlClient === undefined
          ? (effect) => effect
          : Effect.provideService(SqlClient, sqlClient),
        Effect.catchAllCause(Effect.logWarning),
      );
      yield* Effect.forkDaemon(drain).pipe(
        Effect.onError(() =>
          Ref.update(globals.TX_QUEUE_PROCESSOR_ACTIVE, (active) =>
            Math.max(0, active - 1),
          ),
        ),
      );
      return true;
    }),
  );

const drainOnceInternal = (
  hooks: {
    /** Whether the first iteration performs lease-expiry recovery and backlog gauges. */
    readonly recoverySweep?: boolean;
    /** Runs right after a slot is claimed; tests inject failures here. */
    readonly afterSlotClaimed?: () => Effect.Effect<void>;
    /** Called once when the loop first hits a full batch while work is live. */
    readonly onFirstSaturation?: () => Effect.Effect<void, never, DrainEnv>;
    /** True when the caller already incremented `TX_QUEUE_PROCESSOR_ACTIVE`. */
    readonly preclaimed?: boolean;
  } = {},
): Effect.Effect<boolean, DatabaseError | Error, DrainEnv> =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    const config = yield* NodeConfig;
    let handledGeneration = 0n;
    return yield* Effect.acquireUseRelease(
      Effect.gen(function* () {
        const claimed =
          hooks.preclaimed === true
            ? true
            : yield* tryClaimDrainSlot(globals, config.VALIDATION_DRAIN_LOOPS);
        handledGeneration = yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION);
        return claimed;
      }),
      (claimed) =>
        Effect.gen(function* () {
          if (!claimed) {
            yield* Metric.increment(validationCoalescedWakeupCounter);
            return false;
          }
          yield* hooks.afterSlotClaimed?.() ?? Effect.void;
          const active = yield* Ref.get(globals.TX_QUEUE_PROCESSOR_ACTIVE);
          yield* validationDrainLoopsActiveGauge(
            Effect.succeed(BigInt(active)),
          );
          handledGeneration = yield* txQueueProcessorDrainLoop(
            hooks.recoverySweep ?? true,
            hooks.onFirstSaturation,
          );
          return true;
        }),
      (claimed) =>
        claimed
          ? Effect.gen(function* () {
              const count = yield* Ref.updateAndGet(
                globals.TX_QUEUE_PROCESSOR_ACTIVE,
                (activeCount) => Math.max(0, activeCount - 1),
              );
              yield* validationDrainLoopsActiveGauge(
                Effect.succeed(BigInt(count)),
              );
              const currentGeneration = yield* Ref.get(
                globals.TX_QUEUE_WAKE_GENERATION,
              );
              if (hasUnseenTxQueueWake(handledGeneration, currentGeneration)) {
                yield* forkDrainedSlot(globals, config.VALIDATION_DRAIN_LOOPS);
              }
            })
          : Effect.void,
    );
  });

/**
 * Runs one drain loop if a drain slot is free. The slot is claimed and
 * released as one bracket: the claim cannot be interrupted, and its release
 * runs however the loop ends, so neither a defect nor a sibling's
 * interruption between the claim and the loop can leak a slot.
 */
export const txQueueProcessorDrainOnce = (
  hooks: {
    /** Whether the first iteration performs lease-expiry recovery and backlog gauges. */
    readonly recoverySweep?: boolean;
    /** Runs right after a slot is claimed; tests inject failures here. */
    readonly afterSlotClaimed?: () => Effect.Effect<void>;
  } = {},
): Effect.Effect<void, DatabaseError | Error, DrainEnv> =>
  drainOnceInternal(hooks).pipe(Effect.asVoid);

export const requestTxQueueProcessorWakeup: Effect.Effect<
  void,
  never,
  Exclude<DrainEnv, SqlClient> | BatchSql
> = Effect.gen(function* () {
  const globals = yield* Globals;
  const config = yield* NodeConfig;
  const batchSql = yield* BatchSql;
  // Increment the wake generation before reserving a drain slot: an exiting
  // drain loop decrements active slots before reading the generation, so no
  // wakeup can be missed and concurrent bursts never spawn excess daemons.
  yield* Ref.update(
    globals.TX_QUEUE_WAKE_GENERATION,
    (generation) => generation + 1n,
  );
  yield* Metric.increment(validationEventWakeupCounter);
  yield* forkDrainedSlot(globals, config.VALIDATION_DRAIN_LOOPS, batchSql).pipe(
    Effect.provideService(SqlClient, batchSql),
  );
});

/**
 * Runs lease-expiry requeue and backlog gauges when all drain slots are busy
 * under sustained saturation so expired leases never starve and metrics stay
 * current.
 */
const runSaturatedRecoveryMaintenance: Effect.Effect<
  void,
  DatabaseError,
  SqlClient
> = Effect.gen(function* () {
  yield* TxAdmissionsDB.requeueExpiredLeases;
  const durableBacklog = yield* TxAdmissionsDB.countBacklog;
  yield* validationQueueDepthGauge(Effect.succeed(durableBacklog));
  const oldestAgeMillis =
    durableBacklog === 0n ? 0 : yield* TxAdmissionsDB.oldestQueuedAgeMs;
  yield* validationOldestQueuedTxAgeGauge(
    Effect.succeed(Math.max(0, oldestAgeMillis)),
  );
});

/**
 * Fiber wrapper that repeats queue-drain and validation work on the provided
 * schedule. Each fallback tick runs one recovery sweep (requeuing expired
 * leases and refreshing backlog gauges), fans out sibling drain loops
 * immediately if the sweep hits a full batch while work is live, and still
 * performs lease-expiry maintenance if all drain slots are already saturated.
 */
export const txQueueProcessorFiber = (
  schedule: Schedule.Schedule<number>,
): Effect.Effect<void, never, DrainEnv> =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    const config = yield* NodeConfig;
    yield* Effect.logInfo("🔶 Tx queue processor fiber started.");
    yield* repeatScheduledWithCauseLogging(
      Effect.gen(function* () {
        const claimed = yield* drainOnceInternal({
          recoverySweep: true,
          onFirstSaturation: () =>
            Effect.forEach(
              Array.from({
                length: Math.max(0, config.VALIDATION_DRAIN_LOOPS - 1),
              }),
              () => forkDrainedSlot(globals, config.VALIDATION_DRAIN_LOOPS),
              { discard: true },
            ),
        });
        if (!claimed) {
          yield* runSaturatedRecoveryMaintenance;
        }
      }),
      schedule,
    );
  });
