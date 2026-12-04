import { Duration, Effect } from "effect";

import type * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";

/** Rows the write-behind holds; queued rows are chunked to the batch cap. */
export type DeltaChunk = readonly MempoolTxDeltasDB.TxDelta[];

export const rowsIn = (chunks: readonly DeltaChunk[]): number =>
  chunks.reduce((sum, chunk) => sum + chunk.length, 0);

export const chunkDeltas = (
  deltas: DeltaChunk,
  maxRows: number,
): readonly DeltaChunk[] => {
  const chunks: DeltaChunk[] = [];
  for (let offset = 0; offset < deltas.length; offset += maxRows) {
    chunks.push(deltas.slice(offset, offset + maxRows));
  }
  return chunks;
};

/** Selects up to the row cap in one transaction. */
export const takeWriteBehindProjectionBatch = (
  chunks: readonly DeltaChunk[],
  maxRowsPerProjection: number,
): {
  readonly batch: readonly DeltaChunk[];
  readonly remaining: readonly DeltaChunk[];
} => {
  let deltaCapacity = Math.max(1, maxRowsPerProjection);
  const batch: DeltaChunk[] = [];
  const remaining: DeltaChunk[] = [];
  for (const chunk of chunks) {
    if (deltaCapacity === 0) {
      remaining.push(chunk);
      continue;
    }
    const selectedRows = Math.min(chunk.length, deltaCapacity);
    batch.push(chunk.slice(0, selectedRows));
    if (selectedRows < chunk.length) {
      remaining.push(chunk.slice(selectedRows));
    }
    deltaCapacity -= selectedRows;
  }
  return { batch, remaining };
};

/**
 * Keeps queue-overflow rows owned by the producer until their inline write
 * succeeds. The iterative retry is deliberate: returning the persistence
 * error would strand derived rows after the authoritative accept transaction
 * has already committed, while recursive retries could grow the JS stack.
 */
export const persistWriteBehindInlineOverflowWithRetry = <E, R>(
  persist: Effect.Effect<void, E, R>,
  retryDelayMs: number,
): Effect.Effect<void, never, R> =>
  Effect.gen(function* () {
    const delayMs = Math.max(1, Math.floor(retryDelayMs));
    let attempt = 0;
    while (true) {
      const result = yield* Effect.either(persist);
      if (result._tag === "Right") return;
      attempt += 1;
      if (attempt === 1 || attempt % 10 === 0) {
        yield* Effect.logWarning(
          `Write-behind inline overflow persistence failed; retaining producer backpressure and retrying (attempt=${attempt.toString()}): ${String(result.left)}`,
        );
      }
      yield* Effect.sleep(Duration.millis(delayMs));
    }
  });
