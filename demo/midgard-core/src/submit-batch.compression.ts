import * as zlib from "node:zlib";

import { httpAddressBytes, normalizeHttpIpAddress } from "./http-address.js";

export const SUBMIT_BATCH_CONTENT_ENCODING_ZSTD = "zstd";
/** Maximum uncompressed bytes for a public client `POST /submit/batch` payload (1 MiB). */
export const SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES = 1 * 1024 * 1024;
/** Fast low-latency default zstd level for coalesced submit batches. */
export const SUBMIT_BATCH_DEFAULT_ZSTD_LEVEL = 1;

export type SubmitBatchErrorCode =
  | "malformed_batch"
  | "empty_batch"
  | "too_many_txs"
  | "batch_too_large"
  | "invalid_client_ip"
  | "invalid_compression"
  | "decompression_limit_exceeded"
  | "unsupported_encoding";

export class SubmitBatchCodecError extends Error {
  constructor(
    readonly code: SubmitBatchErrorCode,
    readonly status: 400 | 413 | 415,
    message: string,
  ) {
    super(message);
    this.name = "SubmitBatchCodecError";
  }
}

const isIpv4MappedIpv6Bytes = (bytes: Uint8Array): boolean =>
  bytes.length === 16 &&
  bytes.subarray(0, 10).every((b) => b === 0) &&
  bytes[10] === 0xff &&
  bytes[11] === 0xff;

/** Encodes a normalized IPv4 (4 bytes) or IPv6 (16 bytes) literal. */
export const encodeHttpAddressBytes = (ip: string): Buffer => {
  const normalized = normalizeHttpIpAddress(ip);
  if (normalized === undefined) {
    throw new SubmitBatchCodecError(
      "invalid_client_ip",
      400,
      `Invalid client IP address: ${JSON.stringify(ip)}`,
    );
  }
  return Buffer.from(httpAddressBytes(normalized));
};

/** Formats canonical 4-byte IPv4 or 16-byte IPv6 bytes into a normalized IP string. */
export const formatHttpAddressBytes = (bytes: Uint8Array): string => {
  if (bytes.length === 4) {
    return `${bytes[0]!}.${bytes[1]!}.${bytes[2]!}.${bytes[3]!}`;
  }
  if (bytes.length !== 16 || isIpv4MappedIpv6Bytes(bytes)) {
    throw new SubmitBatchCodecError(
      "invalid_client_ip",
      400,
      "Client IP bytes must be 4-byte IPv4 or canonical 16-byte IPv6",
    );
  }
  const words = new Array<number>(8);
  for (let i = 0; i < 8; i += 1) {
    words[i] = (bytes[2 * i]! << 8) | bytes[2 * i + 1]!;
  }
  let bestStart = -1;
  let bestLen = 0;
  for (let i = 0; i < 8; ) {
    if (words[i] !== 0) {
      i += 1;
      continue;
    }
    let j = i;
    while (j < 8 && words[j] === 0) j += 1;
    const len = j - i;
    if (len >= 2 && len > bestLen) {
      bestStart = i;
      bestLen = len;
    }
    i = j;
  }
  if (bestStart === -1) return words.map((w) => w.toString(16)).join(":");
  const left = words
    .slice(0, bestStart)
    .map((w) => w.toString(16))
    .join(":");
  const right = words
    .slice(bestStart + bestLen)
    .map((w) => w.toString(16))
    .join(":");
  return `${left}::${right}`;
};

/** Validates and normalizes `Content-Encoding` for `POST /submit/batch`. */
export const parseSubmitBatchContentEncoding = (
  header: string | readonly string[] | undefined,
): "identity" | "zstd" => {
  if (header === undefined) return "identity";
  if (Array.isArray(header)) {
    throw new SubmitBatchCodecError(
      "unsupported_encoding",
      415,
      "Unsupported Content-Encoding; only identity or zstd is accepted",
    );
  }
  const normalized = (header as string).trim().toLowerCase();
  if (normalized === "" || normalized === "identity") return "identity";
  if (normalized === SUBMIT_BATCH_CONTENT_ENCODING_ZSTD) return "zstd";
  throw new SubmitBatchCodecError(
    "unsupported_encoding",
    415,
    `Unsupported Content-Encoding ${JSON.stringify(header)}; only identity or zstd is accepted`,
  );
};

/** Compresses a canonical submit batch with native Node zstd. */
export const compressSubmitBatchZstd = (
  bytes: Uint8Array,
  level = SUBMIT_BATCH_DEFAULT_ZSTD_LEVEL,
): Promise<Buffer> => {
  if (!Number.isSafeInteger(level) || level < 1 || level > 19) {
    return Promise.reject(
      new RangeError("Submit batch zstd level must be an integer in [1, 19]"),
    );
  }
  return new Promise((resolve, reject) => {
    zlib.zstdCompress(
      bytes,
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
};

/**
 * Decompresses a zstd-encoded submit batch with a strict native
 * `maxOutputLength` decompression-bomb guard.
 */
export const decompressSubmitBatchZstd = (
  bytes: Uint8Array,
  maxUncompressedBytes = SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
): Promise<Buffer> => {
  if (bytes.byteLength === 0) {
    return Promise.reject(
      new SubmitBatchCodecError(
        "invalid_compression",
        400,
        "Empty zstd compressed submit batch",
      ),
    );
  }
  if (
    !Number.isSafeInteger(maxUncompressedBytes) ||
    maxUncompressedBytes <= 0
  ) {
    return Promise.reject(
      new RangeError("maxUncompressedBytes must be a positive safe integer"),
    );
  }
  return new Promise((resolve, reject) => {
    zlib.zstdDecompress(
      bytes,
      { maxOutputLength: maxUncompressedBytes },
      (error, result) => {
        if (error !== null) {
          const errCode = (error as NodeJS.ErrnoException).code;
          if (
            errCode === "ERR_BUFFER_TOO_LARGE" ||
            errCode === "ZSTD_error_dstSize_tooSmall"
          ) {
            reject(
              new SubmitBatchCodecError(
                "decompression_limit_exceeded",
                413,
                `Decompressed submit batch exceeds maximum size (${maxUncompressedBytes.toString()} bytes)`,
              ),
            );
            return;
          }
          reject(
            new SubmitBatchCodecError(
              "invalid_compression",
              400,
              "Invalid zstd compressed submit batch",
            ),
          );
          return;
        }
        if (result.byteLength > maxUncompressedBytes) {
          reject(
            new SubmitBatchCodecError(
              "decompression_limit_exceeded",
              413,
              `Decompressed submit batch exceeds maximum size (${maxUncompressedBytes.toString()} bytes)`,
            ),
          );
          return;
        }
        resolve(result);
      },
    );
  });
};
