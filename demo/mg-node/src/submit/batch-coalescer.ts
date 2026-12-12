import {
  compressSubmitBatchZstd,
  encodeProxySubmitBatch,
  encodeSubmitBatch,
  SUBMIT_BATCH_CONTENT_ENCODING_ZSTD,
  SUBMIT_BATCH_DEFAULT_ZSTD_LEVEL,
  SUBMIT_BATCH_MAX_TXS,
  SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
  SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES,
  type SubmitBatchResponse,
  V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";

export const DEFAULT_SUBMIT_BATCH_FLUSH_WINDOW_MS = 5;
export const DEFAULT_SUBMIT_BATCH_MAX_TXS = 128;
export const DEFAULT_SUBMIT_BATCH_COMPRESS_THRESHOLD_BYTES = 256;

export type SubmitBatchingOptions = Readonly<{
  /** Enable coalescing micro-batch forwarding to upstream `/submit/batch`. */
  enabled?: boolean;
  /** Flush delay window in milliseconds for partial micro-batches. Default: 5. */
  flushWindowMs?: number;
  /** Maximum transactions per coalesced upstream batch (1..512). Default: 128. */
  maxBatchTxs?: number;
  /** Maximum uncompressed batch payload size in bytes. */
  maxBatchBytes?: number;
  /** Compress coalesced upstream batches with zstd. Default: true. */
  compressZstd?: boolean;
  /** Minimum uncompressed byte length before zstd compression is applied. Default: 256. */
  compressThresholdBytes?: number;
  /** Zstd compression level (1..19). Default: 1. */
  zstdLevel?: number;
}>;

export type CoalescedForwardResult = Readonly<{
  status: number;
  bodyText?: string;
  bodyObject?: Readonly<Record<string, unknown>>;
  contentType: string;
  retryAfter?: string;
}>;

export type UpstreamBatchTransportResult = Readonly<{
  status: number;
  bodyText: string;
  contentType: string;
  retryAfter?: string;
}>;

export type CoalescerStats = Readonly<{
  batchesDispatched: number;
  txsCoalesced: number;
  compressedBytes: number;
  uncompressedBytes: number;
}>;

type QueuedTx = Readonly<{
  txCbor: Buffer;
  clientIp?: string;
  resolve: (result: CoalescedForwardResult) => void;
}>;

const MISSING_CLIENT_IP_BODY: Readonly<Record<string, unknown>> = Object.freeze(
  {
    error: "Socket peer identity is unavailable",
    error_code: "E_HTTP_CLIENT_IDENTITY_UNAVAILABLE",
  },
);

export const MISSING_CLIENT_IP_RESULT: CoalescedForwardResult = Object.freeze({
  status: 503,
  bodyObject: MISSING_CLIENT_IP_BODY,
  bodyText: JSON.stringify(MISSING_CLIENT_IP_BODY),
  contentType: "application/json",
  retryAfter: "5",
});

const parseBatchResponse = (
  bodyText: string,
  expectedLength: number,
): SubmitBatchResponse | undefined => {
  try {
    const parsed = JSON.parse(bodyText) as Partial<SubmitBatchResponse>;
    if (
      parsed === null ||
      typeof parsed !== "object" ||
      !Array.isArray(parsed.results) ||
      parsed.results.length !== expectedLength
    ) {
      return undefined;
    }
    for (const item of parsed.results) {
      if (
        item === null ||
        typeof item !== "object" ||
        typeof item.status !== "number" ||
        item.body === null ||
        typeof item.body !== "object" ||
        Array.isArray(item.body)
      ) {
        return undefined;
      }
    }
    return parsed as SubmitBatchResponse;
  } catch {
    return undefined;
  }
};

/**
 * Coalesces concurrent single `/submit` and `/submit/batch` transactions into
 * bounded zstd-compressed micro-batches over persistent upstream connections
 * and demultiplexes deterministic per-tx responses back to every caller.
 */
export const createSubmitBatchCoalescer = (
  options: Readonly<{
    forwardClientIp: boolean;
    batching?: SubmitBatchingOptions;
    retryAfterSeconds: number;
    sendUpstreamBatch: (
      headers: Record<string, string>,
      body: Buffer,
    ) => Promise<UpstreamBatchTransportResult>;
    compressBatch?: (bytes: Uint8Array, level: number) => Promise<Buffer>;
  }>,
) => {
  const cfg = options.batching ?? {};
  const compressBatch = options.compressBatch ?? compressSubmitBatchZstd;
  const flushWindowMs = Math.max(
    0,
    cfg.flushWindowMs ?? DEFAULT_SUBMIT_BATCH_FLUSH_WINDOW_MS,
  );
  const maxBatchTxs = Math.max(
    1,
    Math.min(
      SUBMIT_BATCH_MAX_TXS,
      cfg.maxBatchTxs ?? DEFAULT_SUBMIT_BATCH_MAX_TXS,
    ),
  );
  const defaultMaxBytes = options.forwardClientIp
    ? SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES
    : SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES;
  const maxBatchBytes = Math.min(
    defaultMaxBytes,
    Math.max(1024, cfg.maxBatchBytes ?? defaultMaxBytes),
  );
  const compressZstd = cfg.compressZstd !== false;
  const compressThresholdBytes =
    cfg.compressThresholdBytes ?? DEFAULT_SUBMIT_BATCH_COMPRESS_THRESHOLD_BYTES;
  const zstdLevel = cfg.zstdLevel ?? SUBMIT_BATCH_DEFAULT_ZSTD_LEVEL;
  if (!Number.isSafeInteger(zstdLevel) || zstdLevel < 1 || zstdLevel > 19) {
    throw new RangeError(
      `Submit batch zstdLevel must be an integer in [1, 19], got ${String(zstdLevel)}`,
    );
  }

  let pending: QueuedTx[] = [];
  let pendingBytes = 0;
  let flushTimer: NodeJS.Timeout | null = null;
  let closed = false;
  const inFlight = new Set<Promise<void>>();

  let batchesDispatched = 0;
  let txsCoalesced = 0;
  let compressedBytes = 0;
  let uncompressedBytes = 0;

  const estimatedItemBytes = (txCbor: Buffer): number =>
    txCbor.byteLength + (options.forwardClientIp ? 24 : 8);

  const dispatchChunk = (chunk: readonly QueuedTx[]): void => {
    if (chunk.length === 0) return;
    batchesDispatched += 1;
    txsCoalesced += chunk.length;

    const task = (async () => {
      let encoded: Buffer;
      let contentType: string;
      try {
        if (options.forwardClientIp) {
          contentType = V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE;
          encoded = encodeProxySubmitBatch(
            chunk.map((item) => ({
              clientIp: item.clientIp!,
              txCbor: item.txCbor,
            })),
            { maxTxs: maxBatchTxs, maxBytes: maxBatchBytes },
          );
        } else {
          contentType = V1_SUBMISSION_BATCH_MEDIA_TYPE;
          encoded = encodeSubmitBatch(
            chunk.map((item) => item.txCbor),
            { maxTxs: maxBatchTxs, maxBytes: maxBatchBytes },
          );
        }
      } catch (error) {
        const bodyObject = {
          error:
            error instanceof Error
              ? error.message
              : "Failed to encode submit batch",
        };
        const failure: CoalescedForwardResult = {
          status: 400,
          bodyObject,
          bodyText: JSON.stringify(bodyObject),
          contentType: "application/json",
        };
        for (const item of chunk) item.resolve(failure);
        return;
      }

      uncompressedBytes += encoded.byteLength;
      const headers: Record<string, string> = { "content-type": contentType };
      let wireBody = encoded;
      if (compressZstd && encoded.byteLength >= compressThresholdBytes) {
        try {
          wireBody = await compressBatch(encoded, zstdLevel);
          headers["content-encoding"] = SUBMIT_BATCH_CONTENT_ENCODING_ZSTD;
        } catch (error) {
          const bodyObject = {
            error:
              error instanceof Error
                ? error.message
                : "Failed to compress submit batch",
          };
          const failure: CoalescedForwardResult = {
            status: 500,
            bodyObject,
            bodyText: JSON.stringify(bodyObject),
            contentType: "application/json",
          };
          for (const item of chunk) item.resolve(failure);
          return;
        }
      }
      compressedBytes += wireBody.byteLength;
      headers["content-length"] = wireBody.byteLength.toString();

      let upstream: UpstreamBatchTransportResult;
      try {
        upstream = await options.sendUpstreamBatch(headers, wireBody);
      } catch {
        const bodyObject = {
          error: "All configured sequencer submit endpoints are unreachable",
        };
        const failure: CoalescedForwardResult = {
          status: 503,
          bodyObject,
          bodyText: JSON.stringify(bodyObject),
          contentType: "application/json",
          retryAfter: options.retryAfterSeconds.toString(),
        };
        for (const item of chunk) item.resolve(failure);
        return;
      }

      if (
        upstream.status === 200 ||
        upstream.status === 207 ||
        upstream.status === 503
      ) {
        const parsed = parseBatchResponse(upstream.bodyText, chunk.length);
        if (parsed !== undefined) {
          for (let i = 0; i < chunk.length; i += 1) {
            const itemResult = parsed.results[i]!;
            chunk[i]!.resolve({
              status: itemResult.status,
              bodyObject: itemResult.body,
              contentType: "application/json",
              ...(itemResult.retryAfter === undefined
                ? {}
                : { retryAfter: itemResult.retryAfter }),
            });
          }
          return;
        }
      }

      const fallback: CoalescedForwardResult = {
        status: upstream.status,
        bodyText: upstream.bodyText,
        contentType: upstream.contentType,
        ...(upstream.retryAfter === undefined
          ? {}
          : { retryAfter: upstream.retryAfter }),
      };
      for (const item of chunk) item.resolve(fallback);
    })();

    inFlight.add(task);
    void task.finally(() => inFlight.delete(task));
  };

  const flushNow = (): void => {
    if (flushTimer !== null) {
      clearTimeout(flushTimer);
      flushTimer = null;
    }
    if (pending.length === 0) return;
    const batch = pending;
    pending = [];
    pendingBytes = 0;
    dispatchChunk(batch);
  };

  const scheduleFlush = (): void => {
    if (flushTimer !== null || pending.length === 0) return;
    if (flushWindowMs === 0) {
      queueMicrotask(flushNow);
      return;
    }
    flushTimer = setTimeout(flushNow, flushWindowMs);
    flushTimer.unref?.();
  };

  const enqueue = (
    txCbor: Buffer,
    clientIp: string | undefined,
  ): Promise<CoalescedForwardResult> => {
    if (closed) {
      const bodyObject = { error: "Submit router is closing" };
      return Promise.resolve({
        status: 503,
        bodyObject,
        bodyText: JSON.stringify(bodyObject),
        contentType: "application/json",
        retryAfter: options.retryAfterSeconds.toString(),
      });
    }
    if (options.forwardClientIp && clientIp === undefined) {
      return Promise.resolve(MISSING_CLIENT_IP_RESULT);
    }
    const itemWeight = estimatedItemBytes(txCbor);
    // Reserve ~16 bytes for outer CBOR array header + version.
    if (pending.length > 0 && pendingBytes + itemWeight + 16 > maxBatchBytes) {
      flushNow();
    }
    return new Promise<CoalescedForwardResult>((resolve) => {
      pending.push({ txCbor, clientIp, resolve });
      pendingBytes += itemWeight;
      if (pending.length >= maxBatchTxs || pendingBytes + 16 >= maxBatchBytes) {
        flushNow();
      } else {
        scheduleFlush();
      }
    });
  };

  return Object.freeze({
    enqueue,
    enqueueMany(
      txs: readonly Buffer[],
      clientIp: string | undefined,
    ): Promise<readonly CoalescedForwardResult[]> {
      return Promise.all(txs.map((tx) => enqueue(tx, clientIp)));
    },
    flush: flushNow,
    stats: (): CoalescerStats => ({
      batchesDispatched,
      txsCoalesced,
      compressedBytes,
      uncompressedBytes,
    }),
    async close(): Promise<void> {
      closed = true;
      flushNow();
      await Promise.all([...inFlight]);
    },
  });
};
