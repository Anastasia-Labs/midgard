import { Metric } from "effect";

export const softFeedDroppedBatchesCounter = Metric.counter(
  "soft_feed_dropped_batches_total",
  {
    description:
      "Total soft-confirmation batches dropped by the sequencer publisher",
    incremental: true,
  },
);

export const softFeedPublishBytesCounter = Metric.counter(
  "soft_feed_publish_bytes_total",
  {
    description:
      "Total wire bytes published onto the soft-confirmation GossipSub topic",
    incremental: true,
  },
);

export const softFeedUncompressedBytesCounter = Metric.counter(
  "soft_feed_uncompressed_bytes_total",
  {
    description:
      "Total uncompressed CBOR tx-delta bytes encoded by the soft-feed publisher",
    incremental: true,
  },
);

export const softFeedPublishedBatchesCounter = Metric.counter(
  "soft_feed_published_batches_total",
  {
    description: "Total signed soft-confirmation batches published",
    incremental: true,
  },
);

export const softFeedPublishedTxsCounter = Metric.counter(
  "soft_feed_published_txs_total",
  {
    description: "Total L2 tx deltas published onto the soft-confirmation feed",
    incremental: true,
  },
);

export const softFeedLagMsGauge = Metric.gauge("soft_feed_lag_ms", {
  description:
    "Observed latency (ms) from first tx enqueue to soft-feed GossipSub publish completion",
});

export const softFeedStreamRestartsCounter = Metric.counter(
  "soft_feed_stream_restarts_total",
  {
    description:
      "Times the sequencer restarted its soft-confirmation stream, so that every subscriber reloads the pending pool",
    incremental: true,
  },
);

export const recordSoftFeedStreamRestart = (): void => {
  softFeedStreamRestartsCounter.unsafeUpdate(1, []);
};

export const recordSoftFeedDropMetric = (reason: string): void => {
  Metric.tagged(softFeedDroppedBatchesCounter, "reason", reason).unsafeUpdate(
    1,
    [],
  );
};

export const recordSoftFeedPublishMetrics = (
  input: Readonly<{
    wireBytes: number;
    uncompressedBytes: number;
    txCount: number;
    lagMs: number;
  }>,
): void => {
  softFeedPublishedBatchesCounter.unsafeUpdate(1, []);
  softFeedPublishedTxsCounter.unsafeUpdate(input.txCount, []);
  softFeedPublishBytesCounter.unsafeUpdate(input.wireBytes, []);
  softFeedUncompressedBytesCounter.unsafeUpdate(input.uncompressedBytes, []);
  softFeedLagMsGauge.unsafeUpdate(input.lagMs, []);
};
