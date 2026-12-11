/**
 * Zstd compression/decompression guards and canonical CBOR tx-delta encoding
 * for the Midgard soft-confirmation feed.
 */
import * as zlib from "node:zlib";

import {
  encodeCbor,
  readCborArrayHeader,
  readCborBytes,
} from "./codec/cbor.js";
import {
  SOFT_FEED_DEFAULT_MIN_COMPRESS_BYTES,
  SOFT_FEED_DEFAULT_ZSTD_LEVEL,
  SOFT_FEED_MAX_INPUTS_PER_TX,
  SOFT_FEED_MAX_OUTPUTS_PER_TX,
  SOFT_FEED_MAX_TXS_PER_BATCH,
  SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES,
  SoftFeedContentEncoding,
  SoftFeedDecompressionError,
  SoftFeedDecompressionLimitError,
  type SoftFeedEncodedPayload,
  type SoftFeedEncodeOptions,
  type SoftFeedProducedOutput,
  type SoftFeedTxDelta,
} from "./soft-feed.types.js";

export const requireLength = (
  bytes: Buffer,
  expected: number,
  field: string,
): Buffer => {
  if (bytes.length !== expected) {
    throw new Error(`${field} must be ${expected.toString()} bytes`);
  }
  return bytes;
};

const assertZstdAvailable = (): void => {
  if (
    typeof zlib.zstdCompress !== "function" ||
    typeof zlib.zstdCompressSync !== "function" ||
    typeof zlib.zstdDecompress !== "function" ||
    typeof zlib.zstdDecompressSync !== "function"
  ) {
    throw new Error(
      "Native zstd requires Node.js >=22.15.0 (node:zlib zstd APIs unavailable)",
    );
  }
};

const normalizeZstdLevel = (level?: number): number => {
  const resolved = level ?? SOFT_FEED_DEFAULT_ZSTD_LEVEL;
  if (!Number.isSafeInteger(resolved) || resolved < 1 || resolved > 19) {
    throw new RangeError("soft-feed zstdLevel must be an integer in [1, 19]");
  }
  return resolved;
};

export const normalizeMaxUncompressedBytes = (requested?: number): number => {
  if (requested === undefined) return SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES;
  if (
    !Number.isSafeInteger(requested) ||
    requested <= 0 ||
    requested > SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES
  ) {
    throw new RangeError(
      `soft-feed maxUncompressedBytes must be an integer in [1, ${SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES.toString()}]`,
    );
  }
  return requested;
};

const isBufferTooLargeError = (error: unknown): boolean =>
  typeof error === "object" &&
  error !== null &&
  "code" in error &&
  (error as { code?: unknown }).code === "ERR_BUFFER_TOO_LARGE";

const encodeTxDeltaTuple = (tx: SoftFeedTxDelta): readonly unknown[] => [
  tx.txId,
  tx.txCbor,
  tx.spentOutRefs,
  tx.producedOutputs.map((out) => [out.outRef, out.outputCbor]),
];

/** Encodes `txs` into canonical CBOR array bytes. */
export const encodeSoftFeedTxsCbor = (
  txs: readonly SoftFeedTxDelta[],
): Buffer => {
  if (txs.length === 0 || txs.length > SOFT_FEED_MAX_TXS_PER_BATCH) {
    throw new RangeError(
      `soft-feed batch tx count must be in [1, ${SOFT_FEED_MAX_TXS_PER_BATCH.toString()}]`,
    );
  }
  return encodeCbor(txs.map(encodeTxDeltaTuple));
};

const finalizeEncodedPayload = (
  txsCbor: Buffer,
  compressed: Buffer,
  mode: "auto" | "zstd",
): SoftFeedEncodedPayload =>
  mode === "auto" && compressed.length >= txsCbor.length
    ? {
        contentEncoding: SoftFeedContentEncoding.identity,
        txsPayloadBytes: txsCbor,
        uncompressedBytes: txsCbor.length,
      }
    : {
        contentEncoding: SoftFeedContentEncoding.zstd,
        txsPayloadBytes: compressed,
        uncompressedBytes: txsCbor.length,
      };

/**
 * Encodes and optionally zstd-compresses `txs` asynchronously on libuv's thread
 * pool so large micro-batches never stall the event loop.
 */
export const prepareSoftFeedTxsPayload = async (
  txs: readonly SoftFeedTxDelta[],
  options: SoftFeedEncodeOptions = {},
): Promise<SoftFeedEncodedPayload> => {
  const txsCbor = encodeSoftFeedTxsCbor(txs);
  const mode = options.compression ?? "auto";
  const minCompressBytes = Math.max(
    0,
    options.minCompressBytes ?? SOFT_FEED_DEFAULT_MIN_COMPRESS_BYTES,
  );
  if (
    mode === "identity" ||
    (mode === "auto" && txsCbor.length < minCompressBytes)
  ) {
    return {
      contentEncoding: SoftFeedContentEncoding.identity,
      txsPayloadBytes: txsCbor,
      uncompressedBytes: txsCbor.length,
    };
  }
  assertZstdAvailable();
  const level = normalizeZstdLevel(options.zstdLevel);
  const compressed = await new Promise<Buffer>((resolve, reject) => {
    zlib.zstdCompress(
      txsCbor,
      { params: { [zlib.constants.ZSTD_c_compressionLevel]: level } },
      (error, result) => {
        if (error !== null) {
          reject(error);
          return;
        }
        resolve(result);
      },
    );
  });
  return finalizeEncodedPayload(txsCbor, compressed, mode);
};

/** Synchronous variant of `prepareSoftFeedTxsPayload`. */
export const prepareSoftFeedTxsPayloadSync = (
  txs: readonly SoftFeedTxDelta[],
  options: SoftFeedEncodeOptions = {},
): SoftFeedEncodedPayload => {
  const txsCbor = encodeSoftFeedTxsCbor(txs);
  const mode = options.compression ?? "auto";
  const minCompressBytes = Math.max(
    0,
    options.minCompressBytes ?? SOFT_FEED_DEFAULT_MIN_COMPRESS_BYTES,
  );
  if (
    mode === "identity" ||
    (mode === "auto" && txsCbor.length < minCompressBytes)
  ) {
    return {
      contentEncoding: SoftFeedContentEncoding.identity,
      txsPayloadBytes: txsCbor,
      uncompressedBytes: txsCbor.length,
    };
  }
  assertZstdAvailable();
  const level = normalizeZstdLevel(options.zstdLevel);
  const compressed = zlib.zstdCompressSync(txsCbor, {
    params: { [zlib.constants.ZSTD_c_compressionLevel]: level },
  });
  return finalizeEncodedPayload(txsCbor, compressed, mode);
};

export const decompressSoftFeedPayload = (
  bytes: Uint8Array,
  maxOutputLength: number,
): Promise<Buffer> => {
  assertZstdAvailable();
  const cap = normalizeMaxUncompressedBytes(maxOutputLength);
  return new Promise<Buffer>((resolve, reject) => {
    zlib.zstdDecompress(bytes, { maxOutputLength: cap }, (error, result) => {
      if (error !== null) {
        reject(
          isBufferTooLargeError(error)
            ? new SoftFeedDecompressionLimitError(cap)
            : new SoftFeedDecompressionError(
                `soft-feed zstd decompression failed: ${error.message}`,
                { cause: error },
              ),
        );
        return;
      }
      resolve(result);
    });
  });
};

export const decompressSoftFeedPayloadSync = (
  bytes: Uint8Array,
  maxOutputLength: number,
): Buffer => {
  assertZstdAvailable();
  const cap = normalizeMaxUncompressedBytes(maxOutputLength);
  try {
    return zlib.zstdDecompressSync(bytes, { maxOutputLength: cap });
  } catch (error) {
    if (isBufferTooLargeError(error)) {
      throw new SoftFeedDecompressionLimitError(cap);
    }
    throw new SoftFeedDecompressionError(
      `soft-feed zstd decompression failed: ${error instanceof Error ? error.message : String(error)}`,
      { cause: error },
    );
  }
};

/** Strictly decodes the canonical CBOR `txs` array payload with hard bounds. */
export const decodeSoftFeedTxsCbor = (
  bytes: Uint8Array,
): readonly SoftFeedTxDelta[] => {
  let offset = 0;
  const txsHeader = readCborArrayHeader(bytes, offset, "soft_feed.txs");
  if (
    txsHeader.length === 0 ||
    txsHeader.length > SOFT_FEED_MAX_TXS_PER_BATCH
  ) {
    throw new Error("soft_feed.txs count out of range");
  }
  offset = txsHeader.nextOffset;

  const txs: SoftFeedTxDelta[] = [];
  for (let i = 0; i < txsHeader.length; i += 1) {
    const txArr = readCborArrayHeader(bytes, offset, "soft_feed.tx");
    if (txArr.length !== 4) throw new Error("soft_feed.tx must have 4 fields");
    offset = txArr.nextOffset;

    const txIdField = readCborBytes(bytes, offset, "soft_feed.tx.tx_id");
    const txId = requireLength(txIdField.value, 32, "soft_feed.tx.tx_id");
    offset = txIdField.nextOffset;

    const txCborField = readCborBytes(bytes, offset, "soft_feed.tx.tx_cbor");
    offset = txCborField.nextOffset;

    const spentHeader = readCborArrayHeader(
      bytes,
      offset,
      "soft_feed.tx.spent",
    );
    if (spentHeader.length > SOFT_FEED_MAX_INPUTS_PER_TX) {
      throw new Error("soft_feed.tx.spent exceeds limit");
    }
    offset = spentHeader.nextOffset;
    const spentOutRefs: Buffer[] = [];
    for (let s = 0; s < spentHeader.length; s += 1) {
      const refField = readCborBytes(bytes, offset, "soft_feed.tx.spent.item");
      spentOutRefs.push(
        requireLength(refField.value, 38, "soft_feed.tx.spent.item"),
      );
      offset = refField.nextOffset;
    }

    const prodHeader = readCborArrayHeader(
      bytes,
      offset,
      "soft_feed.tx.produced",
    );
    if (prodHeader.length > SOFT_FEED_MAX_OUTPUTS_PER_TX) {
      throw new Error("soft_feed.tx.produced exceeds limit");
    }
    offset = prodHeader.nextOffset;
    const producedOutputs: SoftFeedProducedOutput[] = [];
    for (let p = 0; p < prodHeader.length; p += 1) {
      const pair = readCborArrayHeader(
        bytes,
        offset,
        "soft_feed.tx.produced.item",
      );
      if (pair.length !== 2) {
        throw new Error("soft_feed.tx.produced.item must have 2 fields");
      }
      offset = pair.nextOffset;
      const refField = readCborBytes(
        bytes,
        offset,
        "soft_feed.tx.produced.ref",
      );
      const outRef = requireLength(
        refField.value,
        38,
        "soft_feed.tx.produced.ref",
      );
      offset = refField.nextOffset;
      const outField = readCborBytes(
        bytes,
        offset,
        "soft_feed.tx.produced.output",
      );
      offset = outField.nextOffset;
      producedOutputs.push({ outRef, outputCbor: outField.value });
    }

    txs.push({
      txId,
      txCbor: txCborField.value,
      spentOutRefs,
      producedOutputs,
    });
  }

  if (offset !== bytes.length) {
    throw new Error("soft_feed has trailing bytes");
  }
  return txs;
};
