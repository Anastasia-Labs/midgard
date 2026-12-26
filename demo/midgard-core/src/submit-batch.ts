import {
  encodeCborArrayRaw,
  encodeCborBytes,
  encodeCborUnsigned,
  readCborArrayHeader,
  readCborBytes,
  readCborUnsigned,
} from "./codec/cbor.js";
import {
  encodeHttpAddressBytes,
  formatHttpAddressBytes,
  SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
  SubmitBatchCodecError,
} from "./submit-batch.compression.js";

export {
  compressSubmitBatchZstd,
  decompressSubmitBatchZstd,
  encodeHttpAddressBytes,
  formatHttpAddressBytes,
  parseSubmitBatchContentEncoding,
  SUBMIT_BATCH_CONTENT_ENCODING_ZSTD,
  SUBMIT_BATCH_DEFAULT_ZSTD_LEVEL,
  SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
  SubmitBatchCodecError,
  type SubmitBatchErrorCode,
} from "./submit-batch.compression.js";

export const V1_SUBMISSION_MEDIA_TYPE = "application/vnd.midgard.v1+cbor";
export const V1_SUBMISSION_BATCH_MEDIA_TYPE =
  "application/vnd.midgard.v1.batch+cbor";
export const V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE =
  "application/vnd.midgard.v1.proxy-batch+cbor";
export const SUBMIT_BATCH_ENVELOPE_VERSION = 1n;

/** Maximum transactions accepted in one canonical `POST /submit/batch` frame. */
export const SUBMIT_BATCH_MAX_TXS = 512;
/** Maximum uncompressed bytes for a trusted-proxy coalesced batch payload (2 MiB). */
export const SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES = 2 * 1024 * 1024;
/** Maximum HTTP request body size accepted on `POST /submit/batch` (2 MiB). */
export const SUBMIT_BATCH_HTTP_BODY_MAX_BYTES = 2 * 1024 * 1024;

export type ProxySubmitBatchEntry = Readonly<{
  clientIp: string;
  txCbor: Buffer;
}>;

export type DecodedSubmitBatch = Readonly<{
  version: typeof SUBMIT_BATCH_ENVELOPE_VERSION;
  transactions: readonly Buffer[];
}>;

export type DecodedProxySubmitBatch = Readonly<{
  version: typeof SUBMIT_BATCH_ENVELOPE_VERSION;
  entries: readonly ProxySubmitBatchEntry[];
}>;

export type SubmitBatchItemResult = Readonly<{
  index: number;
  status: number;
  txId?: string;
  body: Readonly<Record<string, unknown>>;
  retryAfter?: string;
}>;

export type SubmitBatchResponse = Readonly<{
  results: readonly SubmitBatchItemResult[];
  acceptedCount: number;
  rejectedCount: number;
}>;

export type SubmitBatchBounds = Readonly<{
  maxTxs?: number;
  maxBytes?: number;
}>;

const assertBatchBounds = (count: number, maxTxs: number): void => {
  if (count === 0) {
    throw new SubmitBatchCodecError(
      "empty_batch",
      400,
      "Submit batch must contain at least one transaction",
    );
  }
  if (count > maxTxs) {
    throw new SubmitBatchCodecError(
      "too_many_txs",
      400,
      `Submit batch exceeds maximum transaction count (${count.toString()} > ${maxTxs.toString()})`,
    );
  }
};

/**
 * Encodes a public client batch submission as canonical CBOR:
 * `[version = 1, [txCbor_0, txCbor_1, ...]]`.
 */
export const encodeSubmitBatch = (
  transactions: readonly Uint8Array[],
  bounds: SubmitBatchBounds = {},
): Buffer => {
  const maxTxs = bounds.maxTxs ?? SUBMIT_BATCH_MAX_TXS;
  const maxBytes = bounds.maxBytes ?? SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES;
  assertBatchBounds(transactions.length, maxTxs);
  const encodedTxs = transactions.map((tx, idx) => {
    if (tx.byteLength === 0) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        `Batch transaction at index ${idx.toString()} must not be empty`,
      );
    }
    return encodeCborBytes(tx);
  });
  const encoded = encodeCborArrayRaw([
    encodeCborUnsigned(SUBMIT_BATCH_ENVELOPE_VERSION),
    encodeCborArrayRaw(encodedTxs),
  ]);
  if (encoded.byteLength > maxBytes) {
    throw new SubmitBatchCodecError(
      "batch_too_large",
      413,
      `Submit batch exceeds maximum uncompressed size (${encoded.byteLength.toString()} > ${maxBytes.toString()} bytes)`,
    );
  }
  return encoded;
};

/**
 * Decodes a canonical CBOR public client batch:
 * `[version = 1, [txCbor_0, ...]]`.
 */
export const decodeSubmitBatch = (
  bytes: Uint8Array,
  bounds: SubmitBatchBounds = {},
): DecodedSubmitBatch => {
  const maxTxs = bounds.maxTxs ?? SUBMIT_BATCH_MAX_TXS;
  const maxBytes = bounds.maxBytes ?? SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES;
  if (bytes.byteLength > maxBytes) {
    throw new SubmitBatchCodecError(
      "batch_too_large",
      413,
      `Submit batch exceeds maximum uncompressed size (${bytes.byteLength.toString()} > ${maxBytes.toString()} bytes)`,
    );
  }
  try {
    const outer = readCborArrayHeader(bytes, 0, "submit_batch");
    if (outer.length !== 2) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        "Submit batch envelope must contain exactly two fields",
      );
    }
    const version = readCborUnsigned(
      bytes,
      outer.nextOffset,
      "submit_batch.version",
    );
    if (version.value !== SUBMIT_BATCH_ENVELOPE_VERSION) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        `Unsupported submit batch version ${version.value.toString()}`,
      );
    }
    const list = readCborArrayHeader(
      bytes,
      version.nextOffset,
      "submit_batch.transactions",
    );
    assertBatchBounds(list.length, maxTxs);
    const transactions = new Array<Buffer>(list.length);
    let offset = list.nextOffset;
    for (let i = 0; i < list.length; i += 1) {
      const tx = readCborBytes(bytes, offset, "submit_batch.tx");
      if (tx.value.byteLength === 0) {
        throw new SubmitBatchCodecError(
          "malformed_batch",
          400,
          `Batch transaction at index ${i.toString()} must not be empty`,
        );
      }
      transactions[i] = tx.value;
      offset = tx.nextOffset;
    }
    if (offset !== bytes.byteLength) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        "Submit batch has trailing bytes",
      );
    }
    return Object.freeze({
      version: SUBMIT_BATCH_ENVELOPE_VERSION,
      transactions,
    });
  } catch (error) {
    if (error instanceof SubmitBatchCodecError) throw error;
    throw new SubmitBatchCodecError(
      "malformed_batch",
      400,
      "Invalid canonical V1 submit batch envelope",
    );
  }
};

/**
 * Encodes a trusted-proxy coalesced batch submission as canonical CBOR:
 * `[version = 1, [[clientIpBytes_0, txCbor_0], ...]]`.
 */
export const encodeProxySubmitBatch = (
  entries: readonly Readonly<{ clientIp: string; txCbor: Uint8Array }>[],
  bounds: SubmitBatchBounds = {},
): Buffer => {
  const maxTxs = bounds.maxTxs ?? SUBMIT_BATCH_MAX_TXS;
  const maxBytes = bounds.maxBytes ?? SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES;
  assertBatchBounds(entries.length, maxTxs);
  const encodedEntries = entries.map((entry, idx) => {
    if (entry.txCbor.byteLength === 0) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        `Proxy batch transaction at index ${idx.toString()} must not be empty`,
      );
    }
    const ipBytes = encodeHttpAddressBytes(entry.clientIp);
    return encodeCborArrayRaw([
      encodeCborBytes(ipBytes),
      encodeCborBytes(entry.txCbor),
    ]);
  });
  const encoded = encodeCborArrayRaw([
    encodeCborUnsigned(SUBMIT_BATCH_ENVELOPE_VERSION),
    encodeCborArrayRaw(encodedEntries),
  ]);
  if (encoded.byteLength > maxBytes) {
    throw new SubmitBatchCodecError(
      "batch_too_large",
      413,
      `Proxy submit batch exceeds maximum uncompressed size (${encoded.byteLength.toString()} > ${maxBytes.toString()} bytes)`,
    );
  }
  return encoded;
};

/**
 * Decodes a canonical CBOR trusted-proxy coalesced batch:
 * `[version = 1, [[clientIpBytes_0, txCbor_0], ...]]`.
 */
export const decodeProxySubmitBatch = (
  bytes: Uint8Array,
  bounds: SubmitBatchBounds = {},
): DecodedProxySubmitBatch => {
  const maxTxs = bounds.maxTxs ?? SUBMIT_BATCH_MAX_TXS;
  const maxBytes = bounds.maxBytes ?? SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES;
  if (bytes.byteLength > maxBytes) {
    throw new SubmitBatchCodecError(
      "batch_too_large",
      413,
      `Proxy submit batch exceeds maximum uncompressed size (${bytes.byteLength.toString()} > ${maxBytes.toString()} bytes)`,
    );
  }
  try {
    const outer = readCborArrayHeader(bytes, 0, "proxy_submit_batch");
    if (outer.length !== 2) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        "Proxy submit batch envelope must contain exactly two fields",
      );
    }
    const version = readCborUnsigned(
      bytes,
      outer.nextOffset,
      "proxy_submit_batch.version",
    );
    if (version.value !== SUBMIT_BATCH_ENVELOPE_VERSION) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        `Unsupported proxy submit batch version ${version.value.toString()}`,
      );
    }
    const list = readCborArrayHeader(
      bytes,
      version.nextOffset,
      "proxy_submit_batch.entries",
    );
    assertBatchBounds(list.length, maxTxs);
    const entries = new Array<ProxySubmitBatchEntry>(list.length);
    let offset = list.nextOffset;
    for (let i = 0; i < list.length; i += 1) {
      const tuple = readCborArrayHeader(
        bytes,
        offset,
        "proxy_submit_batch.item",
      );
      if (tuple.length !== 2) {
        throw new SubmitBatchCodecError(
          "malformed_batch",
          400,
          "Proxy batch item must be a 2-element [clientIp, txCbor] array",
        );
      }
      const ipRaw = readCborBytes(
        bytes,
        tuple.nextOffset,
        "proxy_submit_batch.client_ip",
      );
      const clientIp = formatHttpAddressBytes(ipRaw.value);
      const tx = readCborBytes(
        bytes,
        ipRaw.nextOffset,
        "proxy_submit_batch.tx",
      );
      if (tx.value.byteLength === 0) {
        throw new SubmitBatchCodecError(
          "malformed_batch",
          400,
          `Proxy batch transaction at index ${i.toString()} must not be empty`,
        );
      }
      entries[i] = { clientIp, txCbor: tx.value };
      offset = tx.nextOffset;
    }
    if (offset !== bytes.byteLength) {
      throw new SubmitBatchCodecError(
        "malformed_batch",
        400,
        "Proxy submit batch has trailing bytes",
      );
    }
    return Object.freeze({
      version: SUBMIT_BATCH_ENVELOPE_VERSION,
      entries,
    });
  } catch (error) {
    if (error instanceof SubmitBatchCodecError) throw error;
    throw new SubmitBatchCodecError(
      "malformed_batch",
      400,
      "Invalid canonical V1 proxy submit batch envelope",
    );
  }
};
