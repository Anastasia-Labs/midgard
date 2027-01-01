import {
  DA_BLOB_CLOSE_INNER_BYTES,
  DA_BLOB_MAX_BYTES,
  DA_BLOCK_MAX_BLOBS,
  DA_BLOCK_MAX_BYTES,
} from "./da-blob.constants.js";

const assertSafeLength = (value: number, fieldName: string): number => {
  if (!Number.isSafeInteger(value) || value < 0) {
    throw new RangeError(`${fieldName} must be a non-negative safe integer`);
  }
  return value;
};

/** Canonical-CBOR argument bytes for a non-negative integer/length. */
export const canonicalCborArgumentSize = (value: number): number => {
  const length = assertSafeLength(value, "CBOR argument");
  if (length < 24) return 1;
  if (length <= 0xff) return 2;
  if (length <= 0xffff) return 3;
  if (length <= 0xffff_ffff) return 5;
  return 9;
};

export const canonicalCborByteStringSize = (byteLength: number): number => {
  const length = assertSafeLength(byteLength, "CBOR byte string length");
  return canonicalCborArgumentSize(length) + length;
};

/**
 * Mirrors ZSTD_COMPRESSBOUND from zstd.h for the safe-integer payload domain.
 * This is a worst-case single-frame bound, not an expected compression ratio.
 */
export const zstdCompressBound = (sourceBytes: number): number => {
  const length = assertSafeLength(sourceBytes, "zstd source length");
  const smallInputMargin =
    length < 128 * 1024 ? Math.floor((128 * 1024 - length) / 2048) : 0;
  const result = length + Math.floor(length / 256) + smallInputMargin;
  if (!Number.isSafeInteger(result)) {
    throw new RangeError("zstd compression bound exceeds safe integer range");
  }
  return result;
};

/** Exact canonical-CBOR bytes for DaPayloadEnvelopeV1. */
export const daPayloadEnvelopeEncodedSize = ({
  innerBytes,
  bodyBytes,
}: {
  readonly innerBytes: number;
  readonly bodyBytes: number;
}): number =>
  1 + // fixed array(5)
  1 + // version=1
  1 + // content encoding
  canonicalCborArgumentSize(innerBytes) +
  canonicalCborByteStringSize(32) +
  canonicalCborByteStringSize(bodyBytes);

/** Worst-case wire length of one zstd blob. */
export const daBlobSizeUpperBound = (innerBytes: number): number =>
  daPayloadEnvelopeEncodedSize({
    innerBytes,
    bodyBytes: zstdCompressBound(innerBytes),
  });

/**
 * Entry bytes available before cutting. Reserve an array head, the widest
 * envelope and the zstd small-input margin per blob. Summing the remaining
 * zstd overhead over all blobs costs at most 1/256 of their total input.
 * The committee can mark early up to the manifest limit. Smaller backends
 * cut at seal only, so two adjacent lists together exceed the close point
 * (less one array head), bounding their number even with large entries.
 */
export const maxDaBlockEntryBytes = (
  frameLimit: number = DA_BLOCK_MAX_BYTES,
): number => {
  const limit = Math.min(
    assertSafeLength(frameLimit, "DA block limit"),
    DA_BLOCK_MAX_BYTES,
  );
  const head = canonicalCborArgumentSize(DA_BLOB_CLOSE_INNER_BYTES);
  const blobs =
    limit === DA_BLOCK_MAX_BYTES
      ? DA_BLOCK_MAX_BLOBS
      : Math.min(
          DA_BLOCK_MAX_BLOBS,
          1 + 2 * Math.floor(limit / (DA_BLOB_CLOSE_INNER_BYTES - head)),
        );
  const envelope =
    daPayloadEnvelopeEncodedSize({
      innerBytes: DA_BLOB_CLOSE_INNER_BYTES,
      bodyBytes: DA_BLOB_MAX_BYTES,
    }) - DA_BLOB_MAX_BYTES;
  const available = limit - blobs * (envelope + zstdCompressBound(0));
  return Math.max(0, Math.floor((available * 256) / 257) - blobs * head);
};

/** The frame-pressure stages reached, highest first, in percent of the
 * effective inner limit. */
export const DA_PAYLOAD_FRAME_PRESSURE_STAGES = [90, 75, 50] as const;

/** Frame-pressure stages, in percent of the effective inner limit; 0 is none
 * reached. */
export type DaPayloadFramePressureStage =
  | 0
  | (typeof DA_PAYLOAD_FRAME_PRESSURE_STAGES)[number];

/**
 * The highest pressure stage `innerBytes` has reached against
 * `effectiveInnerLimit`: stage s is reached exactly when
 * innerBytes >= ceil(effectiveInnerLimit * s / 100). Below 50% it is 0.
 */
export const daPayloadFramePressureStage = (
  innerBytes: number,
  effectiveInnerLimit: number,
): DaPayloadFramePressureStage => {
  const bytes = assertSafeLength(innerBytes, "DA payload inner bytes");
  const limit = assertSafeLength(
    effectiveInnerLimit,
    "DA effective inner limit",
  );
  for (const stage of DA_PAYLOAD_FRAME_PRESSURE_STAGES) {
    if (bytes * 100 >= limit * stage) return stage;
  }
  return 0;
};
