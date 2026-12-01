/**
 * Canonical wire format, Ed25519 signing, and verification for the push-only
 * Midgard sequencer soft-confirmation feed (`/midgard/<hubOraclePolicyId>/soft-feed/v1`).
 *
 * `mg-sequencer` publishes batched (50-100 ms) signed soft-accepted tx deltas;
 * `mg-node` verifies signature, deployment binding, scheduled active operator,
 * and `parentHeaderHash === landedTipHeaderHash`, applying them strictly in an
 * ephemeral in-memory overlay. `mg-challenger` never imports or consumes this.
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

export const SOFT_FEED_SCHEMA_VERSION = 1;
export const SOFT_FEED_MAX_MESSAGE_BYTES = 1_048_576;
export const SOFT_FEED_MAX_TXS_PER_BATCH = 512;
export const SOFT_FEED_MAX_INPUTS_PER_TX = 1_024;
export const SOFT_FEED_MAX_OUTPUTS_PER_TX = 1_024;

const SOFT_FEED_SIGNING_DOMAIN = Buffer.from("midgard/soft-feed/v1\0", "utf8");
const ED25519_SPKI_PREFIX = Buffer.from("302a300506032b6570032100", "hex");
const VKEY_CACHE_MAX = 64;
const verifiedKeyCache = new Map<
  string,
  Readonly<{ keyObject: KeyObject; keyHashHex: string }>
>();

const getCachedEd25519Key = (
  rawVkey: Uint8Array,
): Readonly<{ keyObject: KeyObject; keyHashHex: string }> => {
  const hex = Buffer.from(rawVkey).toString("hex");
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

export const softFeedGossipTopic = (hubOraclePolicyIdHex: string): string => {
  const normalized = hubOraclePolicyIdHex.trim().toLowerCase();
  if (!/^[0-9a-f]{56}$/u.test(normalized)) {
    throw new Error("hubOraclePolicyId must be 28-byte lowercase hex");
  }
  return `/midgard/${normalized}/soft-feed/v1`;
};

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

export type SoftFeedBatchUnsigned = Readonly<{
  version: typeof SOFT_FEED_SCHEMA_VERSION;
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
    /** 64-byte Ed25519 signature over `softFeedSigningDigest(batch)`. */
    signature: Buffer;
  }>;

export type SoftFeedSigner = Readonly<{
  /** 32-byte Ed25519 verification key hex (64 lowercase hex chars). */
  verificationKeyHex: string;
  /** Signs `message` with Ed25519, returning 64-byte signature hex (128 hex chars). */
  sign: (message: Uint8Array) => string;
}>;

const encodeTxDeltaTuple = (tx: SoftFeedTxDelta): readonly unknown[] => [
  tx.txId,
  tx.txCbor,
  tx.spentOutRefs,
  tx.producedOutputs.map((out) => [out.outRef, out.outputCbor]),
];

const encodeTxsCbor = (txs: readonly SoftFeedTxDelta[]): Buffer =>
  encodeCbor(txs.map(encodeTxDeltaTuple));

const unsignedPayloadCborWithEncodedTxs = (
  batch: SoftFeedBatchUnsigned,
  txsCbor: Buffer,
): Buffer =>
  encodeCborArrayRaw([
    encodeCbor(batch.version),
    encodeCbor(batch.hubOraclePolicyId),
    encodeCbor(batch.parentHeaderHash),
    encodeCbor(batch.seq),
    encodeCbor(batch.publishedAtMs),
    encodeCbor(batch.operatorVkey),
    txsCbor,
  ]);

const signingDigestFromEncodedTxs = (
  batch: SoftFeedBatchUnsigned,
  txsCbor: Buffer,
): Buffer =>
  createHash("sha256")
    .update(SOFT_FEED_SIGNING_DOMAIN)
    .update(unsignedPayloadCborWithEncodedTxs(batch, txsCbor))
    .digest();

/** SHA-256 domain-separated digest signed by the operator's Ed25519 key. */
export const softFeedSigningDigest = (batch: SoftFeedBatchUnsigned): Buffer =>
  signingDigestFromEncodedTxs(batch, encodeTxsCbor(batch.txs));

/** Signs a soft-feed batch with `signer` and returns the signed batch. */
export const signSoftFeedBatch = (
  batch: Omit<SoftFeedBatchUnsigned, "version" | "operatorVkey">,
  signer: SoftFeedSigner,
): SoftFeedBatch => {
  const operatorVkey = Buffer.from(signer.verificationKeyHex, "hex");
  if (operatorVkey.length !== 32) {
    throw new Error("SoftFeedSigner verificationKeyHex must be 32 bytes");
  }
  const unsigned: SoftFeedBatchUnsigned = {
    version: SOFT_FEED_SCHEMA_VERSION,
    hubOraclePolicyId: batch.hubOraclePolicyId,
    parentHeaderHash: batch.parentHeaderHash,
    seq: batch.seq,
    publishedAtMs: batch.publishedAtMs,
    operatorVkey,
    txs: batch.txs,
  };
  const signature = Buffer.from(
    signer.sign(softFeedSigningDigest(unsigned)),
    "hex",
  );
  if (signature.length !== 64) {
    throw new Error("SoftFeedSigner signature must be 64 bytes");
  }
  return { ...unsigned, signature };
};

/**
 * Signs and encodes a soft-feed batch in one CBOR pass over `txs` (avoids
 * serializing large tx payloads twice on the sequencer hot path).
 */
export const signAndEncodeSoftFeedBatchCbor = (
  batch: Omit<SoftFeedBatchUnsigned, "version" | "operatorVkey">,
  signer: SoftFeedSigner,
): Buffer => {
  const operatorVkey = Buffer.from(signer.verificationKeyHex, "hex");
  if (operatorVkey.length !== 32) {
    throw new Error("SoftFeedSigner verificationKeyHex must be 32 bytes");
  }
  const unsigned: SoftFeedBatchUnsigned = {
    version: SOFT_FEED_SCHEMA_VERSION,
    hubOraclePolicyId: batch.hubOraclePolicyId,
    parentHeaderHash: batch.parentHeaderHash,
    seq: batch.seq,
    publishedAtMs: batch.publishedAtMs,
    operatorVkey,
    txs: batch.txs,
  };
  const txsCbor = encodeTxsCbor(batch.txs);
  const signature = Buffer.from(
    signer.sign(signingDigestFromEncodedTxs(unsigned, txsCbor)),
    "hex",
  );
  if (signature.length !== 64) {
    throw new Error("SoftFeedSigner signature must be 64 bytes");
  }
  return encodeCborArrayRaw([
    encodeCbor(unsigned.version),
    encodeCbor(unsigned.hubOraclePolicyId),
    encodeCbor(unsigned.parentHeaderHash),
    encodeCbor(unsigned.seq),
    encodeCbor(unsigned.publishedAtMs),
    encodeCbor(unsigned.operatorVkey),
    encodeCbor(signature),
    txsCbor,
  ]);
};

/** Encodes a signed `SoftFeedBatch` into canonical CBOR bytes. */
export const encodeSoftFeedBatchCbor = (batch: SoftFeedBatch): Buffer =>
  encodeCbor([
    batch.version,
    batch.hubOraclePolicyId,
    batch.parentHeaderHash,
    batch.seq,
    batch.publishedAtMs,
    batch.operatorVkey,
    batch.signature,
    batch.txs.map(encodeTxDeltaTuple),
  ]);

const requireLength = (
  bytes: Buffer,
  expected: number,
  field: string,
): Buffer => {
  if (bytes.length !== expected) {
    throw new Error(`${field} must be ${expected.toString()} bytes`);
  }
  return bytes;
};

const decodedTxsCborCache = new WeakMap<SoftFeedBatch, Buffer>();

/** Strictly decodes a canonical CBOR `SoftFeedBatch`. Throws on malformed input. */
export const decodeSoftFeedBatchCbor = (bytes: Uint8Array): SoftFeedBatch => {
  if (bytes.length > SOFT_FEED_MAX_MESSAGE_BYTES) {
    throw new Error("soft-feed message exceeds max bytes");
  }
  const top = readCborArrayHeader(bytes, 0, "soft_feed");
  if (top.length !== 8) {
    throw new Error("soft_feed must be an 8-element CBOR array");
  }
  let offset = top.nextOffset;
  const versionField = readCborUnsigned(bytes, offset, "soft_feed.version");
  if (versionField.value !== BigInt(SOFT_FEED_SCHEMA_VERSION)) {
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

  const txsStartOffset = offset;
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

  const batch: SoftFeedBatch = {
    version: SOFT_FEED_SCHEMA_VERSION,
    hubOraclePolicyId,
    parentHeaderHash,
    seq: seqField.value,
    publishedAtMs: timeField.value,
    operatorVkey,
    signature,
    txs,
  };
  decodedTxsCborCache.set(
    batch,
    Buffer.from(
      bytes.buffer,
      bytes.byteOffset + txsStartOffset,
      bytes.byteLength - txsStartOffset,
    ),
  );
  return batch;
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
  if (batch.operatorVkey.length !== 32 || batch.signature.length !== 64) {
    return null;
  }
  try {
    const { keyObject, keyHashHex } = getCachedEd25519Key(batch.operatorVkey);
    const cachedTxsCbor = decodedTxsCborCache.get(batch);
    const digest =
      cachedTxsCbor !== undefined
        ? signingDigestFromEncodedTxs(batch, cachedTxsCbor)
        : softFeedSigningDigest(batch);
    const ok = verify(null, digest, keyObject, batch.signature);
    return ok ? keyHashHex : null;
  } catch {
    return null;
  }
};
