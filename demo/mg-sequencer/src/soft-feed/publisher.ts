import {
  prepareSoftFeedTxsPayload,
  signPreEncodedSoftFeedBatch,
  SOFT_FEED_DEFAULT_MIN_COMPRESS_BYTES,
  SOFT_FEED_DEFAULT_ZSTD_LEVEL,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SOFT_FEED_MAX_TXS_PER_BATCH,
  type SoftFeedCompressionMode,
  SoftFeedContentEncoding,
  type SoftFeedEncodedPayload,
  type SoftFeedEncodeOptions,
  softFeedGossipTopic,
  type SoftFeedSigner,
  type SoftFeedTxDelta,
} from "@al-ft/midgard-core/soft-feed";

import {
  recordSoftFeedDropMetric,
  recordSoftFeedPublishMetrics,
} from "./metrics.js";

export const DEFAULT_SOFT_FEED_FLUSH_INTERVAL_MS = 75;
export const DEFAULT_SOFT_FEED_MAX_BATCH_TXS = 1_024;
/**
 * Target uncompressed batch size before zstd compression (2 MiB uncompressed
 * typically compresses 3–5x to ~400–700 KiB, well inside the 2 MiB wire limit;
 * incompressible batches automatically split into valid wire frames).
 */
export const DEFAULT_SOFT_FEED_MAX_BATCH_BYTES = 2 * 1024 * 1024;
export const DEFAULT_SOFT_FEED_MAX_PENDING_PUBLISHES = 32;

const V2_FRAME_HEADER_HEADROOM_BYTES = 256;

export type SoftFeedPublisherDropReason =
  | "queue_full"
  | "invalid_parent_hash"
  | "batch_too_large"
  | "encode_or_sign_error"
  | "publish_error";

export type SoftFeedPublisherStats = Readonly<{
  publishedBatches: number;
  publishedTxs: number;
  zstdBatches: number;
  identityBatches: number;
  publishWireBytesTotal: number;
  publishUncompressedBytesTotal: number;
  droppedBatches: number;
  droppedByReason: Readonly<Record<string, number>>;
  publishErrors: number;
  pendingPublishes: number;
  maxPendingPublishes: number;
  lastLagMs: number;
  compressionRatio: number;
}>;

export type SoftFeedPublisherOptions = Readonly<{
  hubOraclePolicyId: string;
  signer: SoftFeedSigner;
  sequenceBase?: bigint;
  onSigned?: (parent: string, seq: bigint, wire: Buffer, count: number) => void;
  /** Publishes signed v2 wire batch bytes onto the soft-feed GossipSub topic. */
  publish: (topic: string, payload: Uint8Array) => Promise<unknown>;
  /** Batching window in ms (target: 50-100 ms; default 75 ms). */
  flushIntervalMs?: number;
  /** Max txs per batch (default 1,024; capped at SOFT_FEED_MAX_TXS_PER_BATCH = 2,048). */
  maxBatchTxs?: number;
  /** Target uncompressed batch bytes before flushing (default 2 MiB). */
  maxBatchBytes?: number;
  /** Bounded in-flight async compress+publish pipeline depth (default 32). */
  maxPendingPublishes?: number;
  /** Compression mode (`"auto"` compresses with zstd only when smaller; default `"auto"`). */
  compression?: SoftFeedCompressionMode;
  /** Zstd compression level in `[1, 19]` (default 3). */
  zstdLevel?: number;
  /** Minimum uncompressed CBOR bytes before `"auto"` attempts zstd (default 512). */
  minCompressBytes?: number;
  nowMs?: () => number;
  onPublishError?: (error: unknown) => void;
  onDrop?: (reason: SoftFeedPublisherDropReason, txCount: number) => void;
}>;

export type SoftFeedPublisher = Readonly<{
  topic: string;
  /** Enqueues one accepted L2 tx delta under `parentHeaderHash` (56-char hex). */
  enqueue(parentHeaderHashHex: string, delta: SoftFeedTxDelta): void;
  /**
   * Enqueues a streaming micro-batch of accepted L2 tx deltas under
   * `parentHeaderHash` (56-char hex) in execution order.
   */
  enqueueBatch(
    parentHeaderHashHex: string,
    deltas: readonly SoftFeedTxDelta[],
  ): void;
  /** Flushes any queued soft deltas and awaits in-flight publishes. */
  flush(): Promise<void>;
  /** Live telemetry for published wire bytes, compression ratio, drops, and lag. */
  stats(): SoftFeedPublisherStats;
  /** Stops timers and flushes pending deltas before returning. */
  close(): Promise<void>;
}>;

const approxDeltaBytes = (delta: SoftFeedTxDelta): number => {
  let bytes = 64 + delta.txCbor.length + delta.spentOutRefs.length * 40;
  for (const out of delta.producedOutputs) bytes += 48 + out.outputCbor.length;
  return bytes;
};

/**
 * Batches accepted deltas for gossip and signed replay.
 * Pipelined 2-stage design:
 *  1. Encodes & zstd-compresses `txs` asynchronously on libuv's thread pool
 *     so compression never blocks the sequencer event loop.
 *  2. Signs the compressed v2 wire frame with strictly monotonic
 *     `(parentHeaderHash, seq)` and publishes in FIFO order.
 */
export const createSoftFeedPublisher = (
  options: SoftFeedPublisherOptions,
): SoftFeedPublisher => {
  const topic = softFeedGossipTopic(options.hubOraclePolicyId);
  const policyIdBuf = Buffer.from(
    options.hubOraclePolicyId.trim().toLowerCase(),
    "hex",
  );
  const flushIntervalMs = Math.max(
    10,
    options.flushIntervalMs ?? DEFAULT_SOFT_FEED_FLUSH_INTERVAL_MS,
  );
  const maxBatchTxs = Math.min(
    SOFT_FEED_MAX_TXS_PER_BATCH,
    Math.max(1, options.maxBatchTxs ?? DEFAULT_SOFT_FEED_MAX_BATCH_TXS),
  );
  const maxBatchBytes = Math.max(
    4_096,
    options.maxBatchBytes ?? DEFAULT_SOFT_FEED_MAX_BATCH_BYTES,
  );
  const maxPendingPublishes = Math.max(
    1,
    options.maxPendingPublishes ?? DEFAULT_SOFT_FEED_MAX_PENDING_PUBLISHES,
  );
  const encodeOptions: SoftFeedEncodeOptions = {
    compression: options.compression ?? "auto",
    zstdLevel: options.zstdLevel ?? SOFT_FEED_DEFAULT_ZSTD_LEVEL,
    minCompressBytes:
      options.minCompressBytes ?? SOFT_FEED_DEFAULT_MIN_COMPRESS_BYTES,
  };
  const nowMs = options.nowMs ?? (() => Date.now());

  let currentParentHex: string | undefined;
  let currentParentBuf: Buffer | undefined;
  let queued: SoftFeedTxDelta[] = [];
  let queuedBytes = 0;
  let firstQueuedAtMs: number | undefined;
  let timer: NodeJS.Timeout | undefined;
  let flushChain: Promise<void> = Promise.resolve();
  let closed = false;
  let interrupted = false;

  // Ordered publish-stage sequence state (updated strictly inside flushChain).
  let publishedParentHex: string | undefined;
  let publishedSeq = 0n;

  let pendingPublishes = 0;
  let publishedBatches = 0;
  let publishedTxs = 0;
  let zstdBatches = 0;
  let identityBatches = 0;
  let publishWireBytesTotal = 0;
  let publishUncompressedBytesTotal = 0;
  let droppedBatches = 0;
  const droppedByReason = new Map<string, number>();
  let publishErrors = 0;
  let lastLagMs = 0;

  const recordDrop = (
    reason: SoftFeedPublisherDropReason,
    txCount: number,
  ): void => {
    // Never sign a later delta as the missing batch. Network failures are
    // recoverable because the signed frame is already available for replay.
    if (reason !== "publish_error" && reason !== "invalid_parent_hash")
      interrupted = true;
    droppedBatches += 1;
    droppedByReason.set(reason, (droppedByReason.get(reason) ?? 0) + 1);
    recordSoftFeedDropMetric(reason);
    options.onDrop?.(reason, txCount);
  };

  const clearTimer = (): void => {
    if (timer !== undefined) {
      clearTimeout(timer);
      timer = undefined;
    }
  };

  const publishChunkOrdered = async (
    parentHex: string,
    parentBuf: Buffer,
    txs: readonly SoftFeedTxDelta[],
    payloadPromise: Promise<SoftFeedEncodedPayload>,
    enqueuedAtMs: number,
  ): Promise<void> => {
    if (interrupted) return;
    let encodedPayload: SoftFeedEncodedPayload;
    try {
      encodedPayload = await payloadPromise;
    } catch (error) {
      publishErrors += 1;
      recordDrop("encode_or_sign_error", txs.length);
      options.onPublishError?.(error);
      return;
    }

    if (
      encodedPayload.txsPayloadBytes.length + V2_FRAME_HEADER_HEADROOM_BYTES >
      SOFT_FEED_MAX_MESSAGE_BYTES
    ) {
      if (txs.length > 1) {
        const mid = Math.floor(txs.length / 2);
        const left = txs.slice(0, mid);
        const right = txs.slice(mid);
        const leftPromise = prepareSoftFeedTxsPayload(left, encodeOptions);
        const rightPromise = prepareSoftFeedTxsPayload(right, encodeOptions);
        leftPromise.catch(() => undefined);
        rightPromise.catch(() => undefined);
        await publishChunkOrdered(
          parentHex,
          parentBuf,
          left,
          leftPromise,
          enqueuedAtMs,
        );
        await publishChunkOrdered(
          parentHex,
          parentBuf,
          right,
          rightPromise,
          enqueuedAtMs,
        );
        return;
      }
      publishErrors += 1;
      recordDrop("batch_too_large", txs.length);
      options.onPublishError?.(
        new Error(
          `soft-feed batch exceeded max bytes (${encodedPayload.txsPayloadBytes.length.toString()})`,
        ),
      );
      return;
    }

    if (publishedParentHex !== parentHex) {
      publishedParentHex = parentHex;
      publishedSeq = options.sequenceBase ?? 0n;
    }
    const batchSeq = publishedSeq + 1n;

    let encoded;
    try {
      encoded = signPreEncodedSoftFeedBatch(
        {
          hubOraclePolicyId: policyIdBuf,
          parentHeaderHash: parentBuf,
          seq: batchSeq,
          publishedAtMs: BigInt(Math.max(0, Math.floor(nowMs()))),
        },
        encodedPayload,
        options.signer,
      );
      options.onSigned?.(parentHex, batchSeq, encoded.wire, txs.length);
    } catch (error) {
      publishErrors += 1;
      recordDrop("encode_or_sign_error", txs.length);
      options.onPublishError?.(error);
      return;
    }

    publishedSeq = batchSeq;
    try {
      await options.publish(topic, encoded.wire);
    } catch (error) {
      publishErrors += 1;
      recordDrop("publish_error", txs.length);
      options.onPublishError?.(error);
      return;
    }

    const lagMs = Math.max(0, Math.floor(nowMs() - enqueuedAtMs));
    publishedBatches += 1;
    publishedTxs += txs.length;
    if (encoded.contentEncoding === SoftFeedContentEncoding.zstd) {
      zstdBatches += 1;
    } else {
      identityBatches += 1;
    }
    publishWireBytesTotal += encoded.wireBytes;
    publishUncompressedBytesTotal += encoded.uncompressedBytes;
    lastLagMs = lagMs;
    recordSoftFeedPublishMetrics({
      wireBytes: encoded.wireBytes,
      uncompressedBytes: encoded.uncompressedBytes,
      txCount: txs.length,
      lagMs,
    });
  };

  const drainQueued = (): void => {
    clearTimer();
    if (
      queued.length === 0 ||
      currentParentHex === undefined ||
      currentParentBuf === undefined
    ) {
      return;
    }
    const parentHex = currentParentHex;
    const parentBuf = currentParentBuf;
    const txs = queued;
    const enqueuedAtMs = firstQueuedAtMs ?? nowMs();
    queued = [];
    queuedBytes = 0;
    firstQueuedAtMs = undefined;

    if (interrupted) return;
    if (pendingPublishes >= maxPendingPublishes) {
      recordDrop("queue_full", txs.length);
      return;
    }

    pendingPublishes += 1;
    const payloadPromise = prepareSoftFeedTxsPayload(txs, encodeOptions);
    payloadPromise.catch(() => undefined);
    flushChain = flushChain
      .then(() =>
        publishChunkOrdered(
          parentHex,
          parentBuf,
          txs,
          payloadPromise,
          enqueuedAtMs,
        ),
      )
      .finally(() => {
        pendingPublishes -= 1;
      });
  };

  const scheduleFlush = (): void => {
    if (timer !== undefined || closed) return;
    timer = setTimeout(() => {
      timer = undefined;
      drainQueued();
    }, flushIntervalMs);
    timer.unref?.();
  };

  const ensureParent = (
    parentHeaderHashHex: string,
    txCount: number,
  ): boolean => {
    if (parentHeaderHashHex === currentParentHex) return true;
    const parentHex = parentHeaderHashHex.trim().toLowerCase();
    if (!/^[0-9a-f]{56}$/u.test(parentHex)) {
      recordDrop("invalid_parent_hash", txCount);
      options.onPublishError?.(
        new Error("soft-feed parentHeaderHash must be 28-byte hex"),
      );
      return false;
    }
    if (currentParentHex !== parentHex) {
      drainQueued();
      currentParentHex = parentHex;
      currentParentBuf = Buffer.from(parentHex, "hex");
    }
    return true;
  };

  const pushDelta = (delta: SoftFeedTxDelta): void => {
    const deltaBytes = approxDeltaBytes(delta);
    if (
      queued.length > 0 &&
      (queued.length >= maxBatchTxs || queuedBytes + deltaBytes > maxBatchBytes)
    ) {
      drainQueued();
    }
    if (queued.length === 0) firstQueuedAtMs = nowMs();
    queued.push(delta);
    queuedBytes += deltaBytes;
    if (queued.length >= maxBatchTxs || queuedBytes >= maxBatchBytes) {
      drainQueued();
    }
  };

  return Object.freeze({
    topic,
    enqueue(parentHeaderHashHex: string, delta: SoftFeedTxDelta): void {
      if (closed || interrupted) return;
      if (!ensureParent(parentHeaderHashHex, 1)) return;
      pushDelta(delta);
      if (queued.length > 0) scheduleFlush();
    },
    enqueueBatch(
      parentHeaderHashHex: string,
      deltas: readonly SoftFeedTxDelta[],
    ): void {
      if (closed || interrupted || deltas.length === 0) return;
      if (!ensureParent(parentHeaderHashHex, deltas.length)) return;
      for (const delta of deltas) pushDelta(delta);
      if (queued.length > 0) scheduleFlush();
    },
    async flush(): Promise<void> {
      drainQueued();
      await flushChain;
    },
    stats(): SoftFeedPublisherStats {
      const reasons: Record<string, number> = {};
      for (const [reason, count] of droppedByReason) reasons[reason] = count;
      return {
        publishedBatches,
        publishedTxs,
        zstdBatches,
        identityBatches,
        publishWireBytesTotal,
        publishUncompressedBytesTotal,
        droppedBatches,
        droppedByReason: reasons,
        publishErrors,
        pendingPublishes,
        maxPendingPublishes,
        lastLagMs,
        compressionRatio:
          publishWireBytesTotal > 0
            ? publishUncompressedBytesTotal / publishWireBytesTotal
            : 1,
      };
    },
    async close(): Promise<void> {
      if (closed) return;
      closed = true;
      drainQueued();
      await flushChain;
    },
  });
};
