/**
 * Wire limits, error types, and data types for the Midgard soft-confirmation feed.
 */

export const SOFT_FEED_SCHEMA_VERSION_V1 = 1;
export const SOFT_FEED_SCHEMA_VERSION_V2 = 2;
export type SoftFeedSchemaVersion =
  | typeof SOFT_FEED_SCHEMA_VERSION_V1
  | typeof SOFT_FEED_SCHEMA_VERSION_V2;

/** Maximum wire size (in bytes) of one signed soft-feed batch message (2 MiB). */
export const SOFT_FEED_MAX_MESSAGE_BYTES = 2 * 1024 * 1024;
/**
 * GossipSub inbound stream / yamux headroom above `SOFT_FEED_MAX_MESSAGE_BYTES`
 * for StrictSign protobuf envelope metadata on a full 2 MiB batch.
 */
export const SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES =
  SOFT_FEED_MAX_MESSAGE_BYTES + 65_536;
/** Hard ceiling (in bytes) on decompressed inner `txs` CBOR (decompression-bomb guard). */
export const SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES = 8 * 1024 * 1024;
export const SOFT_FEED_MAX_TXS_PER_BATCH = 2_048;
export const SOFT_FEED_MAX_INPUTS_PER_TX = 1_024;
export const SOFT_FEED_MAX_OUTPUTS_PER_TX = 1_024;
/** Rejections one notice carries, and the bytes of code and detail each may use. */
export const SOFT_FEED_MAX_REJECTIONS_PER_NOTICE = 1_024;
export const SOFT_FEED_MAX_REJECT_CODE_BYTES = 128;
export const SOFT_FEED_MAX_REJECT_DETAIL_BYTES = 256;
export const SOFT_FEED_DEFAULT_ZSTD_LEVEL = 3;
export const SOFT_FEED_DEFAULT_MIN_COMPRESS_BYTES = 512;

export const SoftFeedContentEncoding = {
  identity: 0,
  zstd: 1,
} as const;

export type SoftFeedContentEncodingValue =
  (typeof SoftFeedContentEncoding)[keyof typeof SoftFeedContentEncoding];

export type SoftFeedCompressionMode = "auto" | "zstd" | "identity";

export class SoftFeedMessageTooLargeError extends Error {
  constructor(message = "soft-feed message exceeds max bytes") {
    super(message);
    this.name = "SoftFeedMessageTooLargeError";
  }
}

export class SoftFeedDecompressionLimitError extends Error {
  constructor(maxOutputLength: number) {
    super(
      `soft-feed zstd payload exceeded maxOutputLength (${maxOutputLength.toString()} bytes)`,
    );
    this.name = "SoftFeedDecompressionLimitError";
  }
}

export class SoftFeedDecompressionError extends Error {
  constructor(message: string, options?: { cause?: unknown }) {
    super(message, options);
    this.name = "SoftFeedDecompressionError";
  }
}

export type SoftFeedProducedOutput = Readonly<{
  /** Canonical 38-byte ledger outref CBOR. */
  outRef: Buffer;
  /** Canonical Midgard tx output CBOR. */
  outputCbor: Buffer;
}>;

export type SoftFeedTxDelta = Readonly<{
  /** 32-byte L2 transaction id. */
  txId: Buffer;
  /** Canonical L2 transaction CBOR bytes. */
  txCbor: Buffer;
  /** Canonical 38-byte ledger outrefs spent by this tx. */
  spentOutRefs: readonly Buffer[];
  /** Outputs produced by this tx. */
  producedOutputs: readonly SoftFeedProducedOutput[];
}>;

/** The operator's claim that it refused a transaction. */
export type SoftFeedRejection = Readonly<{
  /** 32-byte L2 transaction id. */
  txId: Buffer;
  code: string;
  detail: string | null;
}>;

export type SoftFeedBatchUnsigned = Readonly<{
  version: SoftFeedSchemaVersion;
  /** 28-byte hub-oracle policy id binding this message to one deployment. */
  hubOraclePolicyId: Buffer;
  /** 28-byte landed tip header hash this soft delta builds on. */
  parentHeaderHash: Buffer;
  /** Strictly increasing sequence number under `(parentHeaderHash, operatorVkey)`. */
  seq: bigint;
  /** Publisher wall-clock POSIX ms (informational). */
  publishedAtMs: bigint;
  /** 32-byte Ed25519 verification key of the active operator. */
  operatorVkey: Buffer;
  /** Non-empty list of soft-accepted tx deltas in execution order. */
  txs: readonly SoftFeedTxDelta[];
}>;

export type SoftFeedBatch = SoftFeedBatchUnsigned &
  Readonly<{
    /** 64-byte Ed25519 signature over the canonical wire signing digest. */
    signature: Buffer;
  }>;

export type SoftFeedSigner = Readonly<{
  /** 32-byte Ed25519 verification key hex (64 lowercase hex chars). */
  verificationKeyHex: string;
  /** Signs `message` with Ed25519, returning 64-byte signature hex (128 hex chars). */
  sign: (message: Uint8Array) => string;
}>;

export type SoftFeedBatchSignInput = Omit<
  SoftFeedBatchUnsigned,
  "version" | "operatorVkey"
>;

export type SoftFeedHeaderSignInput = Omit<SoftFeedBatchSignInput, "txs">;

export type SoftFeedEncodeOptions = Readonly<{
  /** Compression mode for v2 wire framing (`"auto"` compresses only when smaller). */
  compression?: SoftFeedCompressionMode;
  /** Native zstd compression level in `[1, 19]` (default `3`). */
  zstdLevel?: number;
  /** Minimum uncompressed CBOR bytes before `"auto"` attempts zstd (default `512`). */
  minCompressBytes?: number;
}>;

export type SoftFeedEncodedPayload = Readonly<{
  contentEncoding: SoftFeedContentEncodingValue;
  txsPayloadBytes: Buffer;
  uncompressedBytes: number;
}>;

export type SoftFeedEncodedBatch = Readonly<{
  wire: Buffer;
  contentEncoding: SoftFeedContentEncodingValue;
  uncompressedBytes: number;
  wireBytes: number;
}>;

export type SoftFeedDecodeOptions = Readonly<{
  /**
   * Maximum allowed uncompressed inner `txs` CBOR bytes.
   * Clamped to `[1, SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES]`.
   */
  maxUncompressedBytes?: number;
}>;

export type SoftFeedEnvelope = Readonly<{
  version: SoftFeedSchemaVersion;
  hubOraclePolicyId: Buffer;
  parentHeaderHash: Buffer;
  seq: bigint;
  publishedAtMs: bigint;
  operatorVkey: Buffer;
  signature: Buffer;
  contentEncoding: SoftFeedContentEncodingValue;
  /** V1: raw CBOR slice of `txs`; V2: exact signed payload bytes (identity or zstd). */
  txsPayloadBytes: Buffer;
  wireBytes: number;
}>;

export type VerifyAndDecodeSoftFeedOptions = Readonly<{
  expectedHubOraclePolicyId: string;
  expectedActiveOperatorKey?: string;
  expectedParentHeaderHash?: string;
  maxUncompressedBytes?: number;
}>;

export type SoftFeedWireRejectReason =
  | "message_too_large"
  | "malformed_envelope"
  | "invalid_signature_or_deployment"
  | "not_active_operator"
  | "parent_header_mismatch"
  | "decompression_limit_exceeded"
  | "decompression_failed"
  | "invalid_tx_delta";

export type VerifiedSoftFeedBatch = Readonly<{
  ok: true;
  batch: SoftFeedBatch;
  signerKeyHash: string;
  hubOraclePolicyId: string;
  contentEncoding: SoftFeedContentEncodingValue;
  wireBytes: number;
  uncompressedBytes: number;
}>;

export type VerifyAndDecodeSoftFeedResult =
  | VerifiedSoftFeedBatch
  | Readonly<{ ok: false; reason: SoftFeedWireRejectReason }>;
