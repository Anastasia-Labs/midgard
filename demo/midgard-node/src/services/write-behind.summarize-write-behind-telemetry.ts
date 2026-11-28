import { Context, Duration, Effect, Metric } from "effect";

import * as AddressHistoryDB from "../database/addressHistory.js";
import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import { DatabaseError } from "../database/utils/common.js";

export type WriteBehindItem =
  | {
      readonly kind: "tx_deltas";
      readonly deltas: readonly MempoolTxDeltasDB.TxDelta[];
    }
  | {
      readonly kind: "address_history";
      readonly entries: readonly AddressHistoryDB.Entry[];
    };

export type WriteBehindDepths = {
  readonly queueDepth: number;
  readonly pendingDepth: number;
  readonly totalDepth: number;
};

export type WriteBehindService = {
  readonly enqueueTxDeltas: (
    deltas: readonly MempoolTxDeltasDB.TxDelta[],
  ) => Effect.Effect<void, DatabaseError>;
  readonly enqueueAddressHistory: (
    entries: readonly AddressHistoryDB.Entry[],
  ) => Effect.Effect<void, DatabaseError>;
  readonly flushNow: Effect.Effect<void, DatabaseError>;
  readonly depths: Effect.Effect<WriteBehindDepths>;
  readonly run: Effect.Effect<void>;
};

export class WriteBehind extends Context.Tag("WriteBehind")<
  WriteBehind,
  WriteBehindService
>() {}

export const writeBehindQueueDepthGauge = Metric.gauge(
  "write_behind_queue_depth",
  {
    description: "Queued and pending write-behind rows",
  },
);

export const writeBehindFlushDurationTimer = Metric.timer(
  "write_behind_flush_duration",
  "Duration of write-behind database flushes",
);

export const writeBehindTransactionDurationTimer = Metric.timer(
  "write_behind_transaction_duration",
  "Total duration of successful write-behind transactions including commit",
);

export const writeBehindFlushCounter = Metric.counter(
  "write_behind_flush_total",
  {
    description: "Successful write-behind database flushes",
    bigint: true,
    incremental: true,
  },
);

export const writeBehindFlushRowsCounter = Metric.counter(
  "write_behind_flush_rows_total",
  {
    description: "Rows persisted by the write-behind writer",
    bigint: true,
    incremental: true,
  },
);

export const writeBehindInlineFallbackCounter = Metric.counter(
  "write_behind_inline_fallback_total",
  {
    description:
      "Write-behind enqueue attempts that activated synchronous overflow persistence",
    bigint: true,
    incremental: true,
  },
);

export const mempoolPersistDeltasDurationTimer = Metric.timer(
  "mempool_persist_deltas_duration",
  "Duration of deferred mempool tx delta upserts",
);

export const mempoolPersistAddressHistoryDurationTimer = Metric.timer(
  "mempool_persist_address_history_duration",
  "Duration of deferred address-history persistence",
);

export const recordWriteBehindTransactionTelemetry = (
  rowCount: number,
  durationMs: number,
): Effect.Effect<void> =>
  Effect.gen(function* () {
    yield* writeBehindTransactionDurationTimer(
      Effect.succeed(Duration.millis(durationMs)),
    );
    yield* Metric.increment(writeBehindFlushCounter);
    yield* Metric.incrementBy(writeBehindFlushRowsCounter, BigInt(rowCount));
  });

export const itemRowCount = (item: WriteBehindItem): number =>
  item.kind === "tx_deltas" ? item.deltas.length : item.entries.length;

export const sliceItem = (
  item: WriteBehindItem,
  start: number,
  end?: number,
): WriteBehindItem =>
  item.kind === "tx_deltas"
    ? { kind: "tx_deltas", deltas: item.deltas.slice(start, end) }
    : { kind: "address_history", entries: item.entries.slice(start, end) };

export const chunkItem = (
  item: WriteBehindItem,
  maxRows: number,
): readonly WriteBehindItem[] => {
  const chunks: WriteBehindItem[] = [];
  for (let offset = 0; offset < itemRowCount(item); offset += maxRows) {
    chunks.push(sliceItem(item, offset, offset + maxRows));
  }
  return chunks;
};
