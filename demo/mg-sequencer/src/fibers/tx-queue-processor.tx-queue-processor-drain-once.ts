import { SqlClient } from "@effect/sql/SqlClient";
import { Duration, Effect, Metric, Ref, Schedule } from "effect";

import { DatabaseError } from "../database/utils/common.js";
import { BatchSql } from "../services/database.js";
import { Globals } from "../services/globals.globals.js";
import { NodeConfig } from "../services/index.js";
import { Lucid } from "../services/lucid.js";
import { MempoolLedgerCache } from "../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import {
  PENDING_POOL_STOP_DRAIN_MS,
  PendingPool,
} from "../services/pending-pool.js";
import { WriteBehind } from "../services/write-behind.summarize-write-behind-telemetry.js";
import {
  validationCoalescedWakeupCounter,
  validationDrainLoopsActiveGauge,
  validationEventWakeupCounter,
} from "./tx-queue-processor.classify-plutus-evaluation-failure.js";
import { repeatScheduledWithCauseLogging } from "./tx-queue-processor.run-phase-afor-batch.js";
import { txQueueProcessorAction } from "./tx-queue-processor.tx-queue-processor-action.js";

type DrainEnv =
  | SqlClient
  | NodeConfig
  | Globals
  | Lucid
  | WriteBehind
  | MempoolLedgerCache
  | PendingPool;

/**
 * How long a loop whose batch emptied the queue lets admissions gather
 * before it takes the next batch. A batch is one database transaction and
 * costs about 2 ms of main-thread time whatever it holds, so taking each
 * admission as it arrives spends that on every one or two txs. Only a
 * verdict's first appearance on `/tx-status` waits for it; a full batch is
 * followed by the next at once.
 */
export const SHORT_QUEUE_BATCH_PAUSE_MS = 10;

const txQueueProcessorDrainLoop = (
  onFirstSaturation?: () => Effect.Effect<void, never, DrainEnv>,
): Effect.Effect<bigint, DatabaseError | Error, DrainEnv> =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    let handledGeneration = yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION);
    let notifiedSaturation = false;
    while (true) {
      const result = yield* txQueueProcessorAction;
      if (result.processed && result.claimedCount >= result.batchSize) {
        if (!notifiedSaturation && onFirstSaturation !== undefined) {
          notifiedSaturation = true;
          yield* onFirstSaturation();
        }
        continue;
      }
      // The batch emptied the queue. Another live loop follows the wakes;
      // this one's release starts a loop if that one is gone by then.
      if ((yield* Ref.get(globals.TX_QUEUE_PROCESSOR_ACTIVE)) > 1)
        return handledGeneration;
      if (
        (yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION)) === handledGeneration
      )
        return handledGeneration;
      yield* Metric.increment(validationCoalescedWakeupCounter);
      yield* Effect.sleep(Duration.millis(SHORT_QUEUE_BATCH_PAUSE_MS));
      handledGeneration = yield* Ref.get(globals.TX_QUEUE_WAKE_GENERATION);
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
      const drain = drainOnceInternal({ preclaimed: true }).pipe(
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
                yield* forkDrainedSlot(globals, 1);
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
  const batchSql = yield* BatchSql;
  // Increment the wake generation before reserving a drain slot: an exiting
  // drain loop decrements active slots before reading the generation, so no
  // wakeup can be missed. A wake starts a loop only when none is live: the
  // live one takes this admission with its next batch, and the tick adds
  // loops when batches fill.
  yield* Ref.update(
    globals.TX_QUEUE_WAKE_GENERATION,
    (generation) => generation + 1n,
  );
  yield* Metric.increment(validationEventWakeupCounter);
  yield* forkDrainedSlot(globals, 1, batchSql).pipe(
    Effect.provideService(SqlClient, batchSql),
  );
});

/**
 * Fiber wrapper that repeats queue-drain and validation work on the provided
 * schedule. Admissions wake the processor themselves; the tick is what takes
 * a given-back tx once its retry delay has passed. A tick that hits a full
 * batch fans out sibling drain loops at once.
 */
export const txQueueProcessorFiber = (
  schedule: Schedule.Schedule<number>,
): Effect.Effect<void, never, DrainEnv> =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    const config = yield* NodeConfig;
    yield* Effect.logInfo("🔶 Tx queue processor fiber started.");
    yield* repeatScheduledWithCauseLogging(
      drainOnceInternal({
        onFirstSaturation: () =>
          Effect.forEach(
            Array.from({
              length: Math.max(0, config.VALIDATION_DRAIN_LOOPS - 1),
            }),
            () => forkDrainedSlot(globals, config.VALIDATION_DRAIN_LOOPS),
            { discard: true },
          ),
      }).pipe(Effect.asVoid),
      schedule,
    );
  });

/**
 * A stopping node's last use of its pool: it takes no more txs and keeps
 * judging the ones it holds, for at most `PENDING_POOL_STOP_DRAIN_MS`. What
 * is left after that is lost with the process (`PendingPoolLive` names it).
 */
export const drainPendingPoolOnStop: Effect.Effect<void, never, DrainEnv> =
  Effect.gen(function* () {
    const pool = yield* PendingPool;
    pool.stopAccepting();
    if (pool.size().txs === 0) return;
    yield* Effect.logInfo(
      `Judging ${pool.size().txs.toString()} pending txs before the node stops.`,
    );
    yield* Effect.gen(function* () {
      while (pool.size().txs > 0) {
        yield* drainOnceInternal().pipe(
          Effect.catchAllCause(Effect.logWarning),
        );
        yield* Effect.sleep(Duration.millis(20));
      }
    }).pipe(
      Effect.timeout(Duration.millis(PENDING_POOL_STOP_DRAIN_MS)),
      Effect.ignore,
    );
  });
