import {
  signAndEncodeSoftFeedBatchCbor,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SOFT_FEED_MAX_TXS_PER_BATCH,
  softFeedGossipTopic,
  type SoftFeedSigner,
  type SoftFeedTxDelta,
} from "@al-ft/midgard-core/soft-feed";

export type SoftFeedPublisherOptions = Readonly<{
  hubOraclePolicyId: string;
  signer: SoftFeedSigner;
  /** Publishes signed CBOR batch bytes onto the soft-feed GossipSub topic. */
  publish: (topic: string, payload: Uint8Array) => Promise<unknown>;
  /** Batching window in ms (ADR target: 50-100 ms; default 75 ms). */
  flushIntervalMs?: number;
  maxBatchTxs?: number;
  maxBatchBytes?: number;
  nowMs?: () => number;
  onPublishError?: (error: unknown) => void;
}>;

export type SoftFeedPublisher = Readonly<{
  topic: string;
  /** Enqueues one accepted L2 tx delta under `parentHeaderHash` (56-char hex). */
  enqueue(parentHeaderHashHex: string, delta: SoftFeedTxDelta): void;
  /** Flushes any queued soft deltas immediately. */
  flush(): Promise<void>;
  /** Stops timers and flushes pending deltas before returning. */
  close(): Promise<void>;
}>;

const approxDeltaBytes = (delta: SoftFeedTxDelta): number => {
  let bytes = 64 + delta.txCbor.length + delta.spentOutRefs.length * 40;
  for (const out of delta.producedOutputs) bytes += 48 + out.outputCbor.length;
  return bytes;
};

/**
 * Push-only, $O(1)$-cost batched Ed25519-signed soft-confirmation publisher
 * for `mg-sequencer`. Collects accepted tx deltas over a 50-100 ms window
 * (or until batch size bounds are hit) and publishes one signed GossipSub
 * message per batch on `/midgard/<hubOraclePolicyId>/soft-feed/v1`.
 */
export const createSoftFeedPublisher = (
  options: SoftFeedPublisherOptions,
): SoftFeedPublisher => {
  const topic = softFeedGossipTopic(options.hubOraclePolicyId);
  const policyIdBuf = Buffer.from(
    options.hubOraclePolicyId.trim().toLowerCase(),
    "hex",
  );
  const flushIntervalMs = Math.max(10, options.flushIntervalMs ?? 75);
  const maxBatchTxs = Math.min(
    SOFT_FEED_MAX_TXS_PER_BATCH,
    Math.max(1, options.maxBatchTxs ?? 256),
  );
  const maxBatchBytes = Math.min(
    SOFT_FEED_MAX_MESSAGE_BYTES - 1024,
    Math.max(4096, options.maxBatchBytes ?? 512 * 1024),
  );
  const nowMs = options.nowMs ?? (() => Date.now());

  let currentParentHex: string | undefined;
  let currentParentBuf: Buffer | undefined;
  let seq = 0n;
  let queued: SoftFeedTxDelta[] = [];
  let queuedBytes = 0;
  let timer: NodeJS.Timeout | undefined;
  let flushChain: Promise<void> = Promise.resolve();
  let closed = false;

  const clearTimer = () => {
    if (timer !== undefined) {
      clearTimeout(timer);
      timer = undefined;
    }
  };

  let pendingPublishes = 0;
  const maxPendingPublishes = 8;

  const dispatchBatch = (
    parentHeaderHash: Buffer,
    batchSeq: bigint,
    txs: readonly SoftFeedTxDelta[],
  ): void => {
    if (pendingPublishes >= maxPendingPublishes) {
      // Soft-feed is best-effort ephemeral hints; drop rather than retain unbounded buffers.
      return;
    }
    let wire: Buffer;
    try {
      wire = signAndEncodeSoftFeedBatchCbor(
        {
          hubOraclePolicyId: policyIdBuf,
          parentHeaderHash,
          seq: batchSeq,
          publishedAtMs: BigInt(Math.max(0, Math.floor(nowMs()))),
          txs,
        },
        options.signer,
      );
    } catch (error) {
      options.onPublishError?.(error);
      return;
    }
    if (wire.length > SOFT_FEED_MAX_MESSAGE_BYTES) {
      options.onPublishError?.(
        new Error(`soft-feed batch exceeded max bytes (${wire.length})`),
      );
      return;
    }
    pendingPublishes += 1;
    flushChain = flushChain
      .then(() => options.publish(topic, wire))
      .then(
        () => undefined,
        (error: unknown) => {
          options.onPublishError?.(error);
        },
      )
      .finally(() => {
        pendingPublishes -= 1;
      });
  };

  const drainQueued = (): void => {
    clearTimer();
    if (queued.length === 0 || currentParentBuf === undefined) return;
    const txs = queued;
    queued = [];
    queuedBytes = 0;
    seq += 1n;
    dispatchBatch(currentParentBuf, seq, txs);
  };

  const scheduleFlush = (): void => {
    if (timer !== undefined || closed) return;
    timer = setTimeout(() => {
      timer = undefined;
      drainQueued();
    }, flushIntervalMs);
    timer.unref?.();
  };

  return Object.freeze({
    topic,
    enqueue(parentHeaderHashHex: string, delta: SoftFeedTxDelta): void {
      if (closed) return;
      if (parentHeaderHashHex !== currentParentHex) {
        const parentHex = parentHeaderHashHex.trim().toLowerCase();
        if (!/^[0-9a-f]{56}$/u.test(parentHex)) {
          options.onPublishError?.(
            new Error("soft-feed parentHeaderHash must be 28-byte hex"),
          );
          return;
        }
        if (currentParentHex !== parentHex) {
          drainQueued();
          currentParentHex = parentHex;
          currentParentBuf = Buffer.from(parentHex, "hex");
          seq = 0n;
        }
      }
      const deltaBytes = approxDeltaBytes(delta);
      if (
        queued.length > 0 &&
        (queued.length >= maxBatchTxs ||
          queuedBytes + deltaBytes > maxBatchBytes)
      ) {
        drainQueued();
      }
      queued.push(delta);
      queuedBytes += deltaBytes;
      if (queued.length >= maxBatchTxs || queuedBytes >= maxBatchBytes) {
        drainQueued();
      } else {
        scheduleFlush();
      }
    },
    async flush(): Promise<void> {
      drainQueued();
      await flushChain;
    },
    async close(): Promise<void> {
      if (closed) return;
      closed = true;
      drainQueued();
      await flushChain;
    },
  });
};
