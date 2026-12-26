import {
  compressSubmitBatchZstd,
  encodeProxySubmitBatch,
  encodeSubmitBatch,
  SUBMIT_BATCH_CONTENT_ENCODING_ZSTD,
  SUBMIT_BATCH_DEFAULT_ZSTD_LEVEL,
  SUBMIT_BATCH_MAX_TXS,
  SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
  SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES,
  type SubmitBatchItemResult,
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

// Validate the complete response before handing any client a result.
// A generic 503 applies to the request, a batch 503 to individual items.
const parseBatchResponse = (
  { status, bodyText }: UpstreamBatchTransportResult,
  expectedLength: number,
): readonly SubmitBatchItemResult[] | "refused" | undefined => {
  if (status >= 400 && status !== 503) return "refused";
  try {
    const parsed = JSON.parse(bodyText) as Partial<SubmitBatchResponse>;
    if (parsed === null || typeof parsed !== "object") return undefined;
    if (
      status === 503 &&
      parsed.results === undefined &&
      "error" in parsed &&
      typeof parsed.error === "string"
    )
      return "refused";
    if (
      !Array.isArray(parsed.results) ||
      parsed.results.length !== expectedLength
    )
      return undefined;
    const results = new Array<SubmitBatchItemResult>(expectedLength);
    let accepted = 0;
    let allRetryable = true;
    for (const item of parsed.results) {
      if (
        item === null ||
        typeof item !== "object" ||
        !Number.isInteger(item.index) ||
        item.index < 0 ||
        item.index >= expectedLength ||
        results[item.index] !== undefined ||
        item.body === null ||
        typeof item.body !== "object" ||
        Array.isArray(item.body) ||
        (item.retryAfter !== undefined && typeof item.retryAfter !== "string")
      )
        return undefined;
      if (item.status === 200 || item.status === 202) {
        const id = item.body.txId;
        if (
          typeof id !== "string" ||
          !/^[0-9a-f]{64}$/u.test(id) ||
          (item.txId !== undefined && item.txId !== id)
        )
          return undefined;
        accepted += 1;
      } else if (
        !Number.isInteger(item.status) ||
        item.status < 400 ||
        item.status > 599
      ) {
        return undefined;
      }
      if (item.status !== 503) allRetryable = false;
      results[item.index] = item;
    }
    return status ===
      (accepted === expectedLength ? 200 : allRetryable ? 503 : 207) &&
      parsed.acceptedCount === accepted &&
      parsed.rejectedCount === expectedLength - accepted
      ? results
      : undefined;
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

  // Reserve space for the outer CBOR array header and version.
  const envelopeBytes = 16;
  let pending: QueuedTx[] = [];
  let pendingBytes = envelopeBytes;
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

      const results = parseBatchResponse(upstream, chunk.length);
      if (results === undefined) {
        const failure: CoalescedForwardResult = {
          status: 503,
          bodyObject: { error: "Invalid sequencer batch response" },
          contentType: "application/json",
          retryAfter: options.retryAfterSeconds.toString(),
        };
        for (const item of chunk) item.resolve(failure);
      } else if (results === "refused") {
        for (const item of chunk) item.resolve(upstream);
      } else {
        for (const [index, result] of results.entries()) {
          chunk[index]!.resolve({
            status: result.status,
            bodyObject: result.body,
            contentType: "application/json",
            ...(result.retryAfter === undefined
              ? {}
              : { retryAfter: result.retryAfter }),
          });
        }
      }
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
    pendingBytes = envelopeBytes;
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

  const refusal = (
    clientIp: string | undefined,
  ): CoalescedForwardResult | undefined => {
    if (closed) {
      const bodyObject = { error: "Submit router is closing" };
      return {
        status: 503,
        bodyObject,
        bodyText: JSON.stringify(bodyObject),
        contentType: "application/json",
        retryAfter: options.retryAfterSeconds.toString(),
      };
    }
    return options.forwardClientIp && clientIp === undefined
      ? MISSING_CLIENT_IP_RESULT
      : undefined;
  };

  const queueTx = (
    txCbor: Buffer,
    clientIp: string | undefined,
  ): Promise<CoalescedForwardResult> => {
    const itemWeight = estimatedItemBytes(txCbor);
    if (pending.length > 0 && pendingBytes + itemWeight > maxBatchBytes) {
      flushNow();
    }
    return new Promise<CoalescedForwardResult>((resolve) => {
      pending.push({ txCbor, clientIp, resolve });
      pendingBytes += itemWeight;
      if (pending.length >= maxBatchTxs || pendingBytes >= maxBatchBytes) {
        flushNow();
      } else {
        scheduleFlush();
      }
    });
  };

  return Object.freeze({
    enqueue(txCbor: Buffer, clientIp: string | undefined) {
      const error = refusal(clientIp);
      return error ? Promise.resolve(error) : queueTx(txCbor, clientIp);
    },
    enqueueMany(
      txs: readonly Buffer[],
      clientIp: string | undefined,
    ): Promise<readonly CoalescedForwardResult[]> {
      const error = refusal(clientIp);
      if (error) return Promise.resolve(txs.map(() => error));

      // Upstream requests run concurrently. Keep a client batch that fits one
      // request together so a child cannot reach admission before its parent.
      if (pending.length > 0 && txs.length > 1 && txs.length <= maxBatchTxs) {
        const bytes = txs.reduce((sum, tx) => sum + estimatedItemBytes(tx), 0);
        if (
          envelopeBytes + bytes <= maxBatchBytes &&
          (pending.length + txs.length > maxBatchTxs ||
            pendingBytes + bytes > maxBatchBytes)
        ) {
          flushNow();
        }
      }
      return Promise.all(txs.map((tx) => queueTx(tx, clientIp)));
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
