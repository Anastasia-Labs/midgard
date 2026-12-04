import { SqlClient } from "@effect/sql";
import {
  Chunk,
  Clock,
  Duration,
  Effect,
  Layer,
  Metric,
  Queue,
  Ref,
} from "effect";

import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import {
  DatabaseError,
  sqlErrorToDatabaseError,
} from "../database/utils/common.js";
import { NodeConfig } from "./config.js";
import { BatchSql } from "./database.js";
import {
  mempoolPersistDeltasDurationTimer,
  recordWriteBehindTransactionTelemetry,
  WriteBehind,
  type WriteBehindDepths,
  writeBehindFlushDurationTimer,
  writeBehindInlineFallbackCounter,
  writeBehindQueueDepthGauge,
  type WriteBehindService,
} from "./write-behind.summarize-write-behind-telemetry.js";
import {
  chunkDeltas,
  type DeltaChunk,
  persistWriteBehindInlineOverflowWithRetry,
  rowsIn,
  takeWriteBehindProjectionBatch,
} from "./write-behind.take-write-behind-projection-batch.js";

export const makeWriteBehind = Effect.gen(function* () {
  const nodeConfig = yield* NodeConfig;
  const batchSql = yield* BatchSql;
  // Queue capacity is enforced in rows through reservedRows. The queue itself
  // stores row batches so a 4k accepted batch is O(chunks), not O(transactions).
  const queue = yield* Queue.unbounded<DeltaChunk>();
  const wakeup = yield* Queue.dropping<void>(1);
  const pending = yield* Ref.make<readonly DeltaChunk[]>([]);
  const queuedRows = yield* Ref.make(0);
  const reservedRows = yield* Ref.make(0);
  const reservationLock = yield* Effect.makeSemaphore(1);
  const consumerLock = yield* Effect.makeSemaphore(1);
  const writeLock = yield* Effect.makeSemaphore(1);

  const depths: Effect.Effect<WriteBehindDepths> = Effect.gen(function* () {
    const queueDepth = yield* Ref.get(queuedRows);
    const pendingDepth = rowsIn(yield* Ref.get(pending));
    return {
      queueDepth,
      pendingDepth,
      totalDepth: yield* Ref.get(reservedRows),
    };
  });

  const reportDepth = Effect.gen(function* () {
    const current = yield* depths;
    yield* writeBehindQueueDepthGauge(Effect.succeed(current.totalDepth));
  });

  const persistChunks = (
    chunks: readonly DeltaChunk[],
  ): Effect.Effect<void, DatabaseError> =>
    writeLock
      .withPermits(1)(
        Effect.gen(function* () {
          const transactionStartedAt = performance.now();
          const rowCount = yield* batchSql.withTransaction(
            Effect.gen(function* () {
              const deltas = chunks.flat();
              const currentRowCount = deltas.length;
              if (currentRowCount === 0) {
                return 0;
              }

              // Derived projection: tx deltas have a decode fallback. Avoid
              // making their deferred flush wait for its own WAL sync; the
              // authoritative accepted mempool/ledger transaction remains
              // synchronous.
              yield* batchSql`SET LOCAL synchronous_commit = off`;
              const flushStartedAt = Date.now();
              const startedAt = Date.now();
              yield* MempoolTxDeltasDB.upsertMany(deltas);
              yield* mempoolPersistDeltasDurationTimer(
                Effect.succeed(Duration.millis(Date.now() - startedAt)),
              );
              yield* writeBehindFlushDurationTimer(
                Effect.succeed(Duration.millis(Date.now() - flushStartedAt)),
              );
              return currentRowCount;
            }).pipe(Effect.provideService(SqlClient.SqlClient, batchSql)),
          );
          if (rowCount === 0) {
            return;
          }
          yield* recordWriteBehindTransactionTelemetry(
            rowCount,
            performance.now() - transactionStartedAt,
          );
        }),
      )
      .pipe(
        sqlErrorToDatabaseError(
          "write_behind",
          "Failed to persist the write-behind batch atomically",
        ),
      );

  const enqueueTxDeltas = (
    deltas: DeltaChunk,
  ): Effect.Effect<void, DatabaseError> =>
    Effect.gen(function* () {
      const requestedRows = deltas.length;
      if (requestedRows === 0) {
        return;
      }
      const reservedCount = yield* reservationLock.withPermits(1)(
        Ref.modify(reservedRows, (current) => {
          const count = Math.min(
            requestedRows,
            Math.max(0, nodeConfig.WRITE_BEHIND_QUEUE_CAPACITY - current),
          );
          return [count, current + count] as const;
        }),
      );
      if (reservedCount > 0) {
        yield* Ref.update(queuedRows, (current) => current + reservedCount);
        for (const chunk of chunkDeltas(
          deltas.slice(0, reservedCount),
          nodeConfig.WRITE_BEHIND_MAX_BATCH,
        )) {
          Queue.unsafeOffer(queue, chunk);
        }
        Queue.unsafeOffer(wakeup, undefined);
      }
      if (reservedCount < requestedRows) {
        yield* Metric.increment(writeBehindInlineFallbackCounter);
        for (const chunk of chunkDeltas(
          deltas.slice(reservedCount),
          nodeConfig.WRITE_BEHIND_MAX_BATCH,
        )) {
          yield* persistWriteBehindInlineOverflowWithRetry(
            persistChunks([chunk]),
            nodeConfig.WRITE_BEHIND_FLUSH_INTERVAL_MS,
          );
        }
      }
      yield* reportDepth;
    });

  const takeFirstPendingBatch = Ref.modify(pending, (chunks) => {
    const { batch, remaining } = takeWriteBehindProjectionBatch(
      chunks,
      nodeConfig.WRITE_BEHIND_MAX_BATCH,
    );
    return [batch, remaining] as const;
  });

  const releaseReservedRows = (count: number): Effect.Effect<void> =>
    reservationLock.withPermits(1)(
      Ref.update(reservedRows, (current) => Math.max(0, current - count)),
    );

  const prependPending = (items: readonly DeltaChunk[]): Effect.Effect<void> =>
    Ref.update(pending, (current) => [...items, ...current]);

  const appendPending = (items: readonly DeltaChunk[]): Effect.Effect<void> =>
    Ref.update(pending, (current) => [...current, ...items]);

  const moveQueuedRowsToPending = (
    items: readonly DeltaChunk[],
  ): Effect.Effect<void> =>
    Effect.gen(function* () {
      const rowCount = rowsIn(items);
      if (rowCount === 0) return;
      yield* Ref.update(queuedRows, (current) =>
        Math.max(0, current - rowCount),
      );
      yield* appendPending(items);
    });

  const retainFailedBatch = (
    batch: readonly DeltaChunk[],
  ): Effect.Effect<void> => prependPending(batch);

  const completePersistedBatch = (
    batch: readonly DeltaChunk[],
  ): Effect.Effect<void> => releaseReservedRows(rowsIn(batch));

  const queuedItems = (): Effect.Effect<readonly DeltaChunk[]> =>
    Queue.takeAll(queue).pipe(Effect.map(Chunk.toReadonlyArray));

  const appendQueuedItemsToPending = Effect.gen(function* () {
    const queued = yield* queuedItems();
    yield* moveQueuedRowsToPending(queued);
  });

  const flushOnePendingBatch: Effect.Effect<void, DatabaseError> = Effect.gen(
    function* () {
      const batch = yield* takeFirstPendingBatch;
      if (batch.length === 0) {
        return;
      }
      const result = yield* Effect.either(persistChunks(batch));
      if (result._tag === "Left") {
        yield* retainFailedBatch(batch);
        return yield* Effect.fail(result.left);
      }
      yield* completePersistedBatch(batch);
      yield* reportDepth;
    },
  );

  const flushNow: Effect.Effect<void, DatabaseError> = consumerLock.withPermits(
    1,
  )(
    Effect.gen(function* () {
      yield* appendQueuedItemsToPending;
      while ((yield* Ref.get(pending)).length > 0) {
        yield* flushOnePendingBatch;
        yield* appendQueuedItemsToPending;
      }
      yield* reportDepth;
    }),
  );

  const service: WriteBehindService = {
    enqueueTxDeltas,
    flushNow,
    depths,
    run: Effect.gen(function* () {
      let nonEmptySinceMs = 0;
      while (true) {
        let currentDepth = yield* depths;
        if (currentDepth.totalDepth === 0) {
          nonEmptySinceMs = 0;
          yield* Queue.take(wakeup);
          currentDepth = yield* depths;
          if (currentDepth.totalDepth === 0) {
            continue;
          }
          nonEmptySinceMs = yield* Clock.currentTimeMillis;
        } else if (nonEmptySinceMs === 0) {
          nonEmptySinceMs = yield* Clock.currentTimeMillis;
        }

        const elapsedMs = (yield* Clock.currentTimeMillis) - nonEmptySinceMs;
        if (
          currentDepth.totalDepth >= nodeConfig.WRITE_BEHIND_MAX_BATCH ||
          elapsedMs >= nodeConfig.WRITE_BEHIND_FLUSH_INTERVAL_MS
        ) {
          yield* consumerLock
            .withPermits(1)(
              Effect.gen(function* () {
                yield* appendQueuedItemsToPending;
                yield* flushOnePendingBatch;
              }),
            )
            .pipe(
              Effect.catchAll((error) =>
                Effect.logWarning(
                  `Write-behind flush failed; retained rows will be retried: ${String(error)}`,
                ).pipe(
                  Effect.zipRight(
                    Effect.sleep(
                      Duration.millis(
                        nodeConfig.WRITE_BEHIND_FLUSH_INTERVAL_MS,
                      ),
                    ),
                  ),
                ),
              ),
            );
          nonEmptySinceMs =
            (yield* depths).totalDepth > 0 ? yield* Clock.currentTimeMillis : 0;
          continue;
        }

        yield* Effect.sleep(
          Duration.millis(
            Math.min(10, nodeConfig.WRITE_BEHIND_FLUSH_INTERVAL_MS - elapsedMs),
          ),
        );
      }
    }),
  };

  yield* Effect.addFinalizer(() =>
    service.flushNow.pipe(
      Effect.catchAllCause((cause) =>
        Effect.logError(
          `Write-behind shutdown flush failed with rows retained in memory: ${String(cause)}`,
        ),
      ),
    ),
  );
  return service;
});

export const WriteBehindLive = Layer.scoped(WriteBehind, makeWriteBehind);
