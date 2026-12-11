/**
 * Canonical wire format, Ed25519 signing, and pre-decompression verification
 * for the push-only Midgard sequencer soft-confirmation feed
 * (`/midgard/<hubOraclePolicyId>/soft-feed/v1`).
 *
 * Wire v2 signs the framed payload (identity or zstd-compressed `txs` CBOR)
 * so relays and `mg-node` subscribers verify deployment binding, Ed25519
 * signature, active operator, and parent header BEFORE decompressing untrusted
 * bytes. Legacy wire v1 (uncompressed 8-element CBOR) remains readable.
 */
import { verify } from "node:crypto";

import { encodeCbor, encodeCborArrayRaw } from "./codec/cbor.js";
import {
  decodeSoftFeedTxsCbor,
  decompressSoftFeedPayload,
  decompressSoftFeedPayloadSync,
  encodeSoftFeedTxsCbor,
  normalizeMaxUncompressedBytes,
  prepareSoftFeedTxsPayload,
  prepareSoftFeedTxsPayloadSync,
  requireLength,
} from "./soft-feed.codec.js";
import {
  type BatchSigningHeader,
  decodeSoftFeedEnvelope,
  getCachedEd25519Key,
  parseSignerVkey,
  signDigest,
  signingDigestV1,
  signingDigestV2,
  signPreEncodedSoftFeedBatch,
  verifySoftFeedEnvelope,
} from "./soft-feed.envelope.js";
import {
  SOFT_FEED_SCHEMA_VERSION_V1,
  SOFT_FEED_SCHEMA_VERSION_V2,
  type SoftFeedBatch,
  type SoftFeedBatchSignInput,
  SoftFeedContentEncoding,
  type SoftFeedContentEncodingValue,
  type SoftFeedDecodeOptions,
  SoftFeedDecompressionError,
  SoftFeedDecompressionLimitError,
  type SoftFeedEncodedBatch,
  type SoftFeedEncodeOptions,
  type SoftFeedEnvelope,
  SoftFeedMessageTooLargeError,
  type SoftFeedSigner,
  type SoftFeedWireRejectReason,
  type VerifyAndDecodeSoftFeedOptions,
  type VerifyAndDecodeSoftFeedResult,
} from "./soft-feed.types.js";

export {
  prepareSoftFeedTxsPayload,
  prepareSoftFeedTxsPayloadSync,
} from "./soft-feed.codec.js";
export {
  decodeSoftFeedEnvelope,
  signPreEncodedSoftFeedBatch,
  softFeedOperatorKeyHash,
  verifySoftFeedEnvelope,
} from "./soft-feed.envelope.js";
export * from "./soft-feed.types.js";

export const softFeedGossipTopic = (hubOraclePolicyIdHex: string): string => {
  const normalized = hubOraclePolicyIdHex.trim().toLowerCase();
  if (!/^[0-9a-f]{56}$/u.test(normalized)) {
    throw new Error("hubOraclePolicyId must be 28-byte lowercase hex");
  }
  return `/midgard/${normalized}/soft-feed/v1`;
};

/**
 * Asynchronously encodes, optionally zstd-compresses, and signs a v2 soft-feed
 * batch (default `compression: "auto"`). Signature covers the compressed frame.
 */
export const signAndEncodeSoftFeedBatch = async (
  batch: SoftFeedBatchSignInput,
  signer: SoftFeedSigner,
  options: SoftFeedEncodeOptions = {},
): Promise<SoftFeedEncodedBatch> => {
  const encodedPayload = await prepareSoftFeedTxsPayload(batch.txs, options);
  return signPreEncodedSoftFeedBatch(batch, encodedPayload, signer);
};

/** Synchronous v2 variant of `signAndEncodeSoftFeedBatch`. */
export const signAndEncodeSoftFeedBatchSync = (
  batch: SoftFeedBatchSignInput,
  signer: SoftFeedSigner,
  options: SoftFeedEncodeOptions = {},
): SoftFeedEncodedBatch => {
  const encodedPayload = prepareSoftFeedTxsPayloadSync(batch.txs, options);
  return signPreEncodedSoftFeedBatch(batch, encodedPayload, signer);
};

/**
 * Signs and encodes a soft-feed batch in one CBOR pass over `txs`.
 * Emits v2 framed CBOR when `options?.compression` is supplied, or legacy v1
 * uncompressed CBOR when omitted.
 */
export const signAndEncodeSoftFeedBatchCbor = (
  batch: SoftFeedBatchSignInput,
  signer: SoftFeedSigner,
  options?: SoftFeedEncodeOptions,
): Buffer => {
  if (options?.compression !== undefined) {
    return signAndEncodeSoftFeedBatchSync(batch, signer, options).wire;
  }
  const operatorVkey = parseSignerVkey(signer);
  const header: BatchSigningHeader = {
    hubOraclePolicyId: requireLength(
      batch.hubOraclePolicyId,
      28,
      "soft_feed.policy_id",
    ),
    parentHeaderHash: requireLength(
      batch.parentHeaderHash,
      28,
      "soft_feed.parent_header",
    ),
    seq: batch.seq,
    publishedAtMs: batch.publishedAtMs,
    operatorVkey,
  };
  const txsCbor = encodeSoftFeedTxsCbor(batch.txs);
  const signature = signDigest(signer, signingDigestV1(header, txsCbor));
  return encodeCborArrayRaw([
    encodeCbor(SOFT_FEED_SCHEMA_VERSION_V1),
    encodeCbor(header.hubOraclePolicyId),
    encodeCbor(header.parentHeaderHash),
    encodeCbor(header.seq),
    encodeCbor(header.publishedAtMs),
    encodeCbor(header.operatorVkey),
    encodeCbor(signature),
    txsCbor,
  ]);
};

type CachedDecodedFrame = Readonly<{
  version: 1 | 2;
  contentEncoding: SoftFeedContentEncodingValue;
  txsPayloadBytes: Buffer;
}>;
const decodedFrameCache = new WeakMap<SoftFeedBatch, CachedDecodedFrame>();

const finalizeBatchFromTxsCbor = (
  envelope: SoftFeedEnvelope,
  txsCbor: Uint8Array,
): Readonly<{ batch: SoftFeedBatch; uncompressedBytes: number }> => {
  const txs = decodeSoftFeedTxsCbor(txsCbor);
  const batch: SoftFeedBatch = {
    version: envelope.version,
    hubOraclePolicyId: envelope.hubOraclePolicyId,
    parentHeaderHash: envelope.parentHeaderHash,
    seq: envelope.seq,
    publishedAtMs: envelope.publishedAtMs,
    operatorVkey: envelope.operatorVkey,
    signature: envelope.signature,
    txs,
  };
  decodedFrameCache.set(batch, {
    version: envelope.version,
    contentEncoding: envelope.contentEncoding,
    txsPayloadBytes: envelope.txsPayloadBytes,
  });
  return { batch, uncompressedBytes: txsCbor.byteLength };
};

/** Asynchronously decompresses (bounded by `maxUncompressedBytes`) and decodes `envelope`. */
export const decodeSoftFeedBatchFromEnvelope = async (
  envelope: SoftFeedEnvelope,
  options: SoftFeedDecodeOptions = {},
): Promise<Readonly<{ batch: SoftFeedBatch; uncompressedBytes: number }>> => {
  const maxOutputLength = normalizeMaxUncompressedBytes(
    options.maxUncompressedBytes,
  );
  let txsCbor: Uint8Array;
  if (envelope.contentEncoding === SoftFeedContentEncoding.zstd) {
    txsCbor = await decompressSoftFeedPayload(
      envelope.txsPayloadBytes,
      maxOutputLength,
    );
  } else {
    if (envelope.txsPayloadBytes.length > maxOutputLength) {
      throw new SoftFeedDecompressionLimitError(maxOutputLength);
    }
    txsCbor = envelope.txsPayloadBytes;
  }
  return finalizeBatchFromTxsCbor(envelope, txsCbor);
};

/** Synchronous variant of `decodeSoftFeedBatchFromEnvelope`. */
export const decodeSoftFeedBatchFromEnvelopeSync = (
  envelope: SoftFeedEnvelope,
  options: SoftFeedDecodeOptions = {},
): Readonly<{ batch: SoftFeedBatch; uncompressedBytes: number }> => {
  const maxOutputLength = normalizeMaxUncompressedBytes(
    options.maxUncompressedBytes,
  );
  let txsCbor: Uint8Array;
  if (envelope.contentEncoding === SoftFeedContentEncoding.zstd) {
    txsCbor = decompressSoftFeedPayloadSync(
      envelope.txsPayloadBytes,
      maxOutputLength,
    );
  } else {
    if (envelope.txsPayloadBytes.length > maxOutputLength) {
      throw new SoftFeedDecompressionLimitError(maxOutputLength);
    }
    txsCbor = envelope.txsPayloadBytes;
  }
  return finalizeBatchFromTxsCbor(envelope, txsCbor);
};

const preVerifyEnvelope = (
  bytes: Uint8Array,
  options: VerifyAndDecodeSoftFeedOptions,
):
  | Readonly<{ ok: true; envelope: SoftFeedEnvelope; signerKeyHash: string }>
  | Readonly<{ ok: false; reason: SoftFeedWireRejectReason }> => {
  let envelope: SoftFeedEnvelope;
  try {
    envelope = decodeSoftFeedEnvelope(bytes);
  } catch (error) {
    return {
      ok: false,
      reason:
        error instanceof SoftFeedMessageTooLargeError
          ? "message_too_large"
          : "malformed_envelope",
    };
  }
  const signerKeyHash = verifySoftFeedEnvelope(
    envelope,
    options.expectedHubOraclePolicyId,
  );
  if (signerKeyHash === null) {
    return { ok: false, reason: "invalid_signature_or_deployment" };
  }
  if (options.expectedActiveOperatorKey !== undefined) {
    if (
      signerKeyHash !== options.expectedActiveOperatorKey.trim().toLowerCase()
    ) {
      return { ok: false, reason: "not_active_operator" };
    }
  }
  if (options.expectedParentHeaderHash !== undefined) {
    if (
      envelope.parentHeaderHash.toString("hex") !==
      options.expectedParentHeaderHash.trim().toLowerCase()
    ) {
      return { ok: false, reason: "parent_header_mismatch" };
    }
  }
  return { ok: true, envelope, signerKeyHash };
};

const classifyDecodeFailure = (error: unknown): SoftFeedWireRejectReason => {
  if (error instanceof SoftFeedDecompressionLimitError) {
    return "decompression_limit_exceeded";
  }
  if (error instanceof SoftFeedDecompressionError) {
    return "decompression_failed";
  }
  return "invalid_tx_delta";
};

/**
 * Verifies deployment binding, Ed25519 signature over the wire frame, optional
 * active operator, and optional parent header BEFORE running bounded async zstd
 * decompression and CBOR tx decoding.
 */
export const verifyAndDecodeSoftFeedBatch = async (
  bytes: Uint8Array,
  options: VerifyAndDecodeSoftFeedOptions,
): Promise<VerifyAndDecodeSoftFeedResult> => {
  const checked = preVerifyEnvelope(bytes, options);
  if (!checked.ok) return checked;
  try {
    const decoded = await decodeSoftFeedBatchFromEnvelope(checked.envelope, {
      maxUncompressedBytes: options.maxUncompressedBytes,
    });
    return {
      ok: true,
      batch: decoded.batch,
      signerKeyHash: checked.signerKeyHash,
      hubOraclePolicyId: checked.envelope.hubOraclePolicyId.toString("hex"),
      contentEncoding: checked.envelope.contentEncoding,
      wireBytes: checked.envelope.wireBytes,
      uncompressedBytes: decoded.uncompressedBytes,
    };
  } catch (error) {
    return { ok: false, reason: classifyDecodeFailure(error) };
  }
};

/** Synchronous variant of `verifyAndDecodeSoftFeedBatch`. */
export const verifyAndDecodeSoftFeedBatchSync = (
  bytes: Uint8Array,
  options: VerifyAndDecodeSoftFeedOptions,
): VerifyAndDecodeSoftFeedResult => {
  const checked = preVerifyEnvelope(bytes, options);
  if (!checked.ok) return checked;
  try {
    const decoded = decodeSoftFeedBatchFromEnvelopeSync(checked.envelope, {
      maxUncompressedBytes: options.maxUncompressedBytes,
    });
    return {
      ok: true,
      batch: decoded.batch,
      signerKeyHash: checked.signerKeyHash,
      hubOraclePolicyId: checked.envelope.hubOraclePolicyId.toString("hex"),
      contentEncoding: checked.envelope.contentEncoding,
      wireBytes: checked.envelope.wireBytes,
      uncompressedBytes: decoded.uncompressedBytes,
    };
  } catch (error) {
    return { ok: false, reason: classifyDecodeFailure(error) };
  }
};

/** Strictly decodes a canonical CBOR `SoftFeedBatch` (v1 or v2, identity or zstd). */
export const decodeSoftFeedBatchCbor = (
  bytes: Uint8Array,
  options?: SoftFeedDecodeOptions,
): SoftFeedBatch => {
  const envelope = decodeSoftFeedEnvelope(bytes);
  return decodeSoftFeedBatchFromEnvelopeSync(envelope, options).batch;
};

/**
 * Verifies deployment binding (`hubOraclePolicyId`) and the Ed25519 signature
 * of `batch`. Returns the signer's Blake2b-224 operator key hash (lowercase hex)
 * on success, or `null` if invalid.
 */
export const verifySoftFeedBatch = (
  batch: SoftFeedBatch,
  expectedHubOraclePolicyIdHex: string,
): string | null => {
  if (
    batch.hubOraclePolicyId.toString("hex") !==
    expectedHubOraclePolicyIdHex.trim().toLowerCase()
  ) {
    return null;
  }
  try {
    const { keyObject, keyHashHex } = getCachedEd25519Key(batch.operatorVkey);
    const cached = decodedFrameCache.get(batch);
    let digest: Buffer;
    if (cached !== undefined) {
      digest =
        cached.version === SOFT_FEED_SCHEMA_VERSION_V2
          ? signingDigestV2(
              batch,
              cached.contentEncoding,
              cached.txsPayloadBytes,
            )
          : signingDigestV1(batch, cached.txsPayloadBytes);
    } else if (batch.version === SOFT_FEED_SCHEMA_VERSION_V2) {
      digest = signingDigestV2(
        batch,
        SoftFeedContentEncoding.identity,
        encodeSoftFeedTxsCbor(batch.txs),
      );
    } else {
      digest = signingDigestV1(batch, encodeSoftFeedTxsCbor(batch.txs));
    }
    const ok = verify(null, digest, keyObject, batch.signature);
    return ok ? keyHashHex : null;
  } catch {
    return null;
  }
};
