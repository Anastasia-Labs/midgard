/**
 * Envelope parsing, Ed25519 key caching, signing digests, and pre-decompression
 * envelope verification for the Midgard soft-confirmation feed.
 */
import {
  createHash,
  createPublicKey,
  type KeyObject,
  verify,
} from "node:crypto";

import {
  encodeCbor,
  encodeCborArrayRaw,
  readCborArrayHeader,
  readCborBytes,
  readCborUnsigned,
} from "./codec/cbor.js";
import { computeHash28 } from "./codec/hash.js";
import { requireLength } from "./soft-feed.codec.js";
import {
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SOFT_FEED_SCHEMA_VERSION_V1,
  SOFT_FEED_SCHEMA_VERSION_V2,
  SoftFeedContentEncoding,
  type SoftFeedContentEncodingValue,
  type SoftFeedEncodedBatch,
  type SoftFeedEncodedPayload,
  type SoftFeedEnvelope,
  type SoftFeedHeaderSignInput,
  SoftFeedMessageTooLargeError,
  type SoftFeedSigner,
} from "./soft-feed.types.js";

const SOFT_FEED_SIGNING_DOMAIN_V1 = Buffer.from(
  "midgard/soft-feed/v1\0",
  "utf8",
);
const SOFT_FEED_SIGNING_DOMAIN_V2 = Buffer.from(
  "midgard/soft-feed/v2\0",
  "utf8",
);
const ED25519_SPKI_PREFIX = Buffer.from("302a300506032b6570032100", "hex");
const VKEY_CACHE_MAX = 64;

const verifiedKeyCache = new Map<
  string,
  Readonly<{ keyObject: KeyObject; keyHashHex: string }>
>();

export const getCachedEd25519Key = (
  rawVkey: Uint8Array,
): Readonly<{ keyObject: KeyObject; keyHashHex: string }> => {
  const hex = (
    Buffer.isBuffer(rawVkey)
      ? rawVkey
      : Buffer.from(rawVkey.buffer, rawVkey.byteOffset, rawVkey.byteLength)
  ).toString("hex");
  const cached = verifiedKeyCache.get(hex);
  if (cached !== undefined) return cached;
  const keyObject = createPublicKey({
    key: Buffer.concat([ED25519_SPKI_PREFIX, rawVkey]),
    format: "der",
    type: "spki",
  });
  const entry = {
    keyObject,
    keyHashHex: computeHash28(rawVkey).toString("hex"),
  };
  if (verifiedKeyCache.size >= VKEY_CACHE_MAX) {
    const oldest = verifiedKeyCache.keys().next().value;
    if (oldest !== undefined) verifiedKeyCache.delete(oldest);
  }
  verifiedKeyCache.set(hex, entry);
  return entry;
};

export type BatchSigningHeader = Readonly<{
  hubOraclePolicyId: Buffer;
  parentHeaderHash: Buffer;
  seq: bigint;
  publishedAtMs: bigint;
  operatorVkey: Buffer;
}>;

export const signingDigestV1 = (
  header: BatchSigningHeader,
  txsCbor: Buffer,
): Buffer =>
  createHash("sha256")
    .update(SOFT_FEED_SIGNING_DOMAIN_V1)
    .update(
      encodeCborArrayRaw([
        encodeCbor(SOFT_FEED_SCHEMA_VERSION_V1),
        encodeCbor(header.hubOraclePolicyId),
        encodeCbor(header.parentHeaderHash),
        encodeCbor(header.seq),
        encodeCbor(header.publishedAtMs),
        encodeCbor(header.operatorVkey),
        txsCbor,
      ]),
    )
    .digest();

export const signingDigestV2 = (
  header: BatchSigningHeader,
  contentEncoding: SoftFeedContentEncodingValue,
  txsPayloadBytes: Buffer,
): Buffer =>
  createHash("sha256")
    .update(SOFT_FEED_SIGNING_DOMAIN_V2)
    .update(
      encodeCborArrayRaw([
        encodeCbor(SOFT_FEED_SCHEMA_VERSION_V2),
        encodeCbor(header.hubOraclePolicyId),
        encodeCbor(header.parentHeaderHash),
        encodeCbor(header.seq),
        encodeCbor(header.publishedAtMs),
        encodeCbor(header.operatorVkey),
        encodeCbor(contentEncoding),
        encodeCbor(txsPayloadBytes),
      ]),
    )
    .digest();

const parseSignerVkey = (signer: SoftFeedSigner): Buffer => {
  const operatorVkey = Buffer.from(signer.verificationKeyHex, "hex");
  if (operatorVkey.length !== 32) {
    throw new Error("SoftFeedSigner verificationKeyHex must be 32 bytes");
  }
  return operatorVkey;
};

export const signDigest = (signer: SoftFeedSigner, digest: Buffer): Buffer => {
  const signature = Buffer.from(signer.sign(digest), "hex");
  if (signature.length !== 64) {
    throw new Error("SoftFeedSigner signature must be 64 bytes");
  }
  return signature;
};

export const buildBatchSigningHeader = (
  header: SoftFeedHeaderSignInput,
  signer: SoftFeedSigner,
): BatchSigningHeader => {
  const operatorVkey = parseSignerVkey(signer);
  return {
    hubOraclePolicyId: requireLength(
      header.hubOraclePolicyId,
      28,
      "soft_feed.policy_id",
    ),
    parentHeaderHash: requireLength(
      header.parentHeaderHash,
      28,
      "soft_feed.parent_header",
    ),
    seq: header.seq,
    publishedAtMs: header.publishedAtMs,
    operatorVkey,
  };
};

/**
 * Signs a pre-encoded / pre-compressed v2 payload into a canonical wire frame.
 * Enables pipelining async zstd compression off the event loop while assigning
 * strictly monotonic `(parentHeaderHash, seq)` numbers in order at publish time.
 */
export const signPreEncodedSoftFeedBatch = (
  header: SoftFeedHeaderSignInput,
  encodedPayload: SoftFeedEncodedPayload,
  signer: SoftFeedSigner,
): SoftFeedEncodedBatch => {
  const wire = signSoftFeedWire(header, encodedPayload, signer);
  return {
    wire,
    contentEncoding: encodedPayload.contentEncoding,
    uncompressedBytes: encodedPayload.uncompressedBytes,
    wireBytes: wire.length,
  };
};

export const signSoftFeedWire = (
  header: SoftFeedHeaderSignInput,
  encodedPayload: Pick<
    SoftFeedEncodedPayload,
    "contentEncoding" | "txsPayloadBytes"
  >,
  signer: SoftFeedSigner,
): Buffer => {
  const fullHeader = buildBatchSigningHeader(header, signer);
  const signature = signDigest(
    signer,
    signingDigestV2(
      fullHeader,
      encodedPayload.contentEncoding,
      encodedPayload.txsPayloadBytes,
    ),
  );
  return encodeCborArrayRaw([
    encodeCbor(SOFT_FEED_SCHEMA_VERSION_V2),
    encodeCbor(fullHeader.hubOraclePolicyId),
    encodeCbor(fullHeader.parentHeaderHash),
    encodeCbor(fullHeader.seq),
    encodeCbor(fullHeader.publishedAtMs),
    encodeCbor(fullHeader.operatorVkey),
    encodeCbor(signature),
    encodeCbor(encodedPayload.contentEncoding),
    encodeCbor(encodedPayload.txsPayloadBytes),
  ]);
};

/**
 * Parses only the outer wire envelope (v1 or v2) WITHOUT decompressing zstd or
 * decoding inner tx deltas. Use with `verifySoftFeedEnvelope` before touching
 * decompression so untrusted/forged payloads can never trigger zstd work.
 */
export const decodeSoftFeedEnvelope = (bytes: Uint8Array): SoftFeedEnvelope => {
  if (bytes.length > SOFT_FEED_MAX_MESSAGE_BYTES) {
    throw new SoftFeedMessageTooLargeError();
  }
  const top = readCborArrayHeader(bytes, 0, "soft_feed");
  if (top.length !== 8 && top.length !== 9) {
    throw new Error("soft_feed must be an 8- or 9-element CBOR array");
  }
  let offset = top.nextOffset;
  const versionField = readCborUnsigned(bytes, offset, "soft_feed.version");
  const version =
    versionField.value === BigInt(SOFT_FEED_SCHEMA_VERSION_V1)
      ? SOFT_FEED_SCHEMA_VERSION_V1
      : versionField.value === BigInt(SOFT_FEED_SCHEMA_VERSION_V2)
        ? SOFT_FEED_SCHEMA_VERSION_V2
        : null;
  if (
    version === null ||
    (version === SOFT_FEED_SCHEMA_VERSION_V1 && top.length !== 8) ||
    (version === SOFT_FEED_SCHEMA_VERSION_V2 && top.length !== 9)
  ) {
    throw new Error(
      `unsupported soft_feed version ${versionField.value.toString()}`,
    );
  }
  offset = versionField.nextOffset;

  const policyField = readCborBytes(bytes, offset, "soft_feed.policy_id");
  const hubOraclePolicyId = requireLength(
    policyField.value,
    28,
    "soft_feed.policy_id",
  );
  offset = policyField.nextOffset;

  const parentField = readCborBytes(bytes, offset, "soft_feed.parent_header");
  const parentHeaderHash = requireLength(
    parentField.value,
    28,
    "soft_feed.parent_header",
  );
  offset = parentField.nextOffset;

  const seqField = readCborUnsigned(bytes, offset, "soft_feed.seq");
  if (seqField.value <= 0n) throw new Error("soft_feed.seq must be positive");
  offset = seqField.nextOffset;

  const timeField = readCborUnsigned(
    bytes,
    offset,
    "soft_feed.published_at_ms",
  );
  offset = timeField.nextOffset;

  const vkeyField = readCborBytes(bytes, offset, "soft_feed.operator_vkey");
  const operatorVkey = requireLength(
    vkeyField.value,
    32,
    "soft_feed.operator_vkey",
  );
  offset = vkeyField.nextOffset;

  const sigField = readCborBytes(bytes, offset, "soft_feed.signature");
  const signature = requireLength(sigField.value, 64, "soft_feed.signature");
  offset = sigField.nextOffset;

  if (version === SOFT_FEED_SCHEMA_VERSION_V1) {
    if (offset >= bytes.length) {
      throw new Error("soft_feed v1 missing txs payload");
    }
    const txsPayloadBytes = Buffer.from(
      bytes.buffer,
      bytes.byteOffset + offset,
      bytes.byteLength - offset,
    );
    return {
      version,
      hubOraclePolicyId,
      parentHeaderHash,
      seq: seqField.value,
      publishedAtMs: timeField.value,
      operatorVkey,
      signature,
      contentEncoding: SoftFeedContentEncoding.identity,
      txsPayloadBytes,
      wireBytes: bytes.length,
    };
  }

  const encField = readCborUnsigned(
    bytes,
    offset,
    "soft_feed.content_encoding",
  );
  const contentEncoding =
    encField.value === BigInt(SoftFeedContentEncoding.identity)
      ? SoftFeedContentEncoding.identity
      : encField.value === BigInt(SoftFeedContentEncoding.zstd)
        ? SoftFeedContentEncoding.zstd
        : null;
  if (contentEncoding === null) {
    throw new Error(
      `unsupported soft_feed content_encoding ${encField.value.toString()}`,
    );
  }
  offset = encField.nextOffset;

  const payloadField = readCborBytes(bytes, offset, "soft_feed.txs_payload");
  if (payloadField.value.length === 0) {
    throw new Error("soft_feed.txs_payload must be non-empty");
  }
  offset = payloadField.nextOffset;
  if (offset !== bytes.length) {
    throw new Error("soft_feed has trailing bytes");
  }

  return {
    version,
    hubOraclePolicyId,
    parentHeaderHash,
    seq: seqField.value,
    publishedAtMs: timeField.value,
    operatorVkey,
    signature,
    contentEncoding,
    txsPayloadBytes: payloadField.value,
    wireBytes: bytes.length,
  };
};

/**
 * Verifies deployment binding (`hubOraclePolicyId`) and the Ed25519 signature
 * directly over the wire envelope BEFORE any zstd decompression occurs.
 * Returns the signer's Blake2b-224 operator key hash (lowercase hex) or `null`.
 */
export const verifySoftFeedEnvelope = (
  envelope: SoftFeedEnvelope,
  expectedHubOraclePolicyIdHex: string,
): string | null => {
  if (
    envelope.hubOraclePolicyId.toString("hex") !==
    expectedHubOraclePolicyIdHex.trim().toLowerCase()
  ) {
    return null;
  }
  try {
    const { keyObject, keyHashHex } = getCachedEd25519Key(
      envelope.operatorVkey,
    );
    const digest =
      envelope.version === SOFT_FEED_SCHEMA_VERSION_V2
        ? signingDigestV2(
            envelope,
            envelope.contentEncoding,
            envelope.txsPayloadBytes,
          )
        : signingDigestV1(envelope, envelope.txsPayloadBytes);
    const ok = verify(null, digest, keyObject, envelope.signature);
    return ok ? keyHashHex : null;
  } catch {
    return null;
  }
};
