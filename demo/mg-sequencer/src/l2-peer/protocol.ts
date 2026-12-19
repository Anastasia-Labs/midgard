/**
 * Canonical libp2p wire format operators use to share pending L2 transactions.
 *
 * All operator mempool gossip runs over libp2p (`Noise` + `Yamux`, length-framed
 * streams) on two deployment-scoped protocols:
 * - `/midgard/<hubOraclePolicyId>/l2-peer/txs/v1`
 * - `/midgard/<hubOraclePolicyId>/l2-peer/inventory/v1`
 *
 * Each request frame is a canonical CBOR 4-tuple:
 *   `[encoding (0=identity|1=zstd), operatorVkey (32B), signature (64B), body]`
 * signed over {@link peerRequestDigest} BEFORE decompression.
 * Each response frame is a canonical CBOR 5-tuple:
 *   `[status (uint), retryAfterSec (uint), body, operatorVkey (0B|32B), signature (0B|64B)]`
 * A signed inventory answer attests that every offered id absent from the
 * missing list is pending in PostgreSQL. {@link peerAnswerDigest} binds the
 * answer to the request and deployment. Unsigned answers only guide resends.
 */
import {
  createHash,
  createPublicKey,
  type KeyObject,
  verify,
} from "node:crypto";

import {
  encodeCbor,
  readCborArrayHeader,
  readCborBytes,
  readCborUnsigned,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { blake2b } from "@noble/hashes/blake2.js";

export const PEER_TXS_PROTOCOL_SUFFIX = "l2-peer/txs/v1";
export const PEER_INVENTORY_PROTOCOL_SUFFIX = "l2-peer/inventory/v1";

export const PEER_ENCODING_IDENTITY = 0;
export const PEER_ENCODING_ZSTD = 1;
export type PeerBodyEncoding =
  | typeof PEER_ENCODING_IDENTITY
  | typeof PEER_ENCODING_ZSTD;

const normalizePolicyId = (deploymentPolicyIdHex: string): string => {
  const normalized = deploymentPolicyIdHex.trim().toLowerCase();
  if (!/^[0-9a-f]{56}$/u.test(normalized)) {
    throw new Error("deploymentPolicyIdHex must be 28-byte lowercase hex");
  }
  return normalized;
};

export const l2PeerTxsProtocolId = (deploymentPolicyIdHex: string): string =>
  `/midgard/${normalizePolicyId(deploymentPolicyIdHex)}/${PEER_TXS_PROTOCOL_SUFFIX}`;

export const l2PeerInventoryProtocolId = (
  deploymentPolicyIdHex: string,
): string =>
  `/midgard/${normalizePolicyId(deploymentPolicyIdHex)}/${PEER_INVENTORY_PROTOCOL_SUFFIX}`;

/**
 * Most ids one inventory request may carry. The answer lists at most as many
 * 34-byte CBOR items, staying well under the 1 MiB stream frame bound.
 */
export const PEER_INVENTORY_MAX_IDS = 20_000;

/** Largest inventory request body: the array header plus every id item. */
export const PEER_INVENTORY_MAX_BODY_BYTES = 5 + PEER_INVENTORY_MAX_IDS * 34;

/** CBOR head bytes counted per list and per item: the largest head used. */
export const PEER_CBOR_HEAD_BYTES = 5;

/**
 * Largest `l2-peer/txs/v1` body: one largest transaction with its list and item
 * heads. A sender packs several smaller ones up to the same size.
 */
export const PEER_TXS_MAX_BODY_BYTES =
  MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes + 2 * PEER_CBOR_HEAD_BYTES;

/** Largest body either peer protocol takes. */
export const PEER_MAX_BODY_BYTES = Math.max(
  PEER_TXS_MAX_BODY_BYTES,
  PEER_INVENTORY_MAX_BODY_BYTES,
);

/** Overhead for CBOR envelope framing (encoding + 32B vkey + 64B sig + headers). */
export const PEER_ENVELOPE_OVERHEAD_BYTES = 256;

export const PEER_TXS_MAX_FRAME_BYTES =
  PEER_TXS_MAX_BODY_BYTES + PEER_ENVELOPE_OVERHEAD_BYTES;

export const PEER_INVENTORY_MAX_FRAME_BYTES =
  PEER_INVENTORY_MAX_BODY_BYTES + PEER_ENVELOPE_OVERHEAD_BYTES;

export const PEER_MAX_FRAME_BYTES =
  PEER_MAX_BODY_BYTES + PEER_ENVELOPE_OVERHEAD_BYTES;

const DOMAIN = Buffer.from("midgard/l2-peer/v1\0", "utf8");
const ANSWER_DOMAIN = Buffer.from("midgard/l2-peer-answer/v1\0", "utf8");
const ED25519_SPKI_PREFIX = Buffer.from("302a300506032b6570032100", "hex");
const PEER_VKEY_CACHE_MAX = 64;
const peerVkeyCache = new Map<
  string,
  Readonly<{ keyObject: KeyObject; keyHashHex: string }>
>();

const getCachedPeerKey = (
  operatorVkey: Uint8Array,
): Readonly<{ keyObject: KeyObject; keyHashHex: string }> => {
  const hex = Buffer.from(operatorVkey).toString("hex");
  const cached = peerVkeyCache.get(hex);
  if (cached !== undefined) return cached;
  const keyObject = createPublicKey({
    key: Buffer.concat([ED25519_SPKI_PREFIX, operatorVkey]),
    format: "der",
    type: "spki",
  });
  const entry = {
    keyObject,
    keyHashHex: Buffer.from(blake2b(operatorVkey, { dkLen: 28 })).toString(
      "hex",
    ),
  };
  if (peerVkeyCache.size >= PEER_VKEY_CACHE_MAX) {
    const oldest = peerVkeyCache.keys().next().value;
    if (oldest !== undefined) peerVkeyCache.delete(oldest);
  }
  peerVkeyCache.set(hex, entry);
  return entry;
};

/**
 * What the operator key signs: SHA-256 over the domain tag, the protocol id,
 * the deployment's hub-oracle policy id, and the exact wire body bytes.
 */
export const peerRequestDigest = (
  protocolId: string,
  deploymentPolicyIdHex: string,
  body: Uint8Array,
): Buffer =>
  createHash("sha256")
    .update(DOMAIN)
    .update(protocolId, "utf8")
    .update("\0", "utf8")
    .update(deploymentPolicyIdHex, "hex")
    .update(body)
    .digest();

/**
 * What the answering operator's key signs: SHA-256 over the answer domain tag,
 * the protocol id, the deployment, the SHA-256 of the request wire body, and
 * the answer body.
 */
export const peerAnswerDigest = (
  protocolId: string,
  deploymentPolicyIdHex: string,
  requestBody: Uint8Array,
  answerBody: Uint8Array,
): Buffer =>
  createHash("sha256")
    .update(ANSWER_DOMAIN)
    .update(protocolId, "utf8")
    .update("\0", "utf8")
    .update(deploymentPolicyIdHex, "hex")
    .update(createHash("sha256").update(requestBody).digest())
    .update(answerBody)
    .digest();

export type PeerSigner = {
  readonly verificationKeyHex: string;
  readonly sign: (message: Uint8Array) => string;
};

const verifySignedDigestBytes = (
  operatorVkey: Uint8Array,
  signature: Uint8Array,
  digest: Buffer,
): string | null => {
  try {
    const { keyObject, keyHashHex } = getCachedPeerKey(operatorVkey);
    const valid = verify(null, digest, keyObject, signature);
    return valid ? keyHashHex : null;
  } catch {
    return null;
  }
};

export type PeerRequestEnvelope = Readonly<{
  encoding: number;
  operatorVkey: Buffer;
  signature: Buffer;
  body: Buffer;
}>;

/** Signs `body` for `protocolId` and encodes the canonical CBOR request frame. */
export const encodeSignedPeerRequest = (
  signer: PeerSigner,
  protocolId: string,
  deploymentPolicyIdHex: string,
  body: Uint8Array,
  encoding: PeerBodyEncoding = PEER_ENCODING_IDENTITY,
): Buffer => {
  const operatorVkey = Buffer.from(signer.verificationKeyHex, "hex");
  const signature = Buffer.from(
    signer.sign(peerRequestDigest(protocolId, deploymentPolicyIdHex, body)),
    "hex",
  );
  return encodeCbor([encoding, operatorVkey, signature, Buffer.from(body)]);
};

/** Encodes a raw request envelope (also useful for testing malformed/unsigned frames). */
export const encodePeerRequestEnvelope = (
  envelope: PeerRequestEnvelope,
): Buffer =>
  encodeCbor([
    envelope.encoding,
    envelope.operatorVkey,
    envelope.signature,
    envelope.body,
  ]);

/** Strictly decodes a canonical CBOR request frame. Throws on malformed input. */
export const decodePeerRequestEnvelope = (
  bytes: Uint8Array,
): PeerRequestEnvelope => {
  const header = readCborArrayHeader(bytes, 0, "peer_request");
  if (header.length !== 4) {
    throw new Error("peer_request must be a 4-element CBOR array");
  }
  let offset = header.nextOffset;
  const encField = readCborUnsigned(bytes, offset, "peer_request.encoding");
  offset = encField.nextOffset;
  const vkeyField = readCborBytes(bytes, offset, "peer_request.operator_vkey");
  offset = vkeyField.nextOffset;
  const sigField = readCborBytes(bytes, offset, "peer_request.signature");
  offset = sigField.nextOffset;
  const bodyField = readCborBytes(bytes, offset, "peer_request.body");
  offset = bodyField.nextOffset;
  if (offset !== bytes.length) {
    throw new Error("peer_request has trailing bytes");
  }
  return {
    encoding: Number(encField.value),
    operatorVkey: vkeyField.value,
    signature: sigField.value,
    body: bodyField.value,
  };
};

/** Verifies an already-decoded request envelope; returns signer Blake2b-224 hex or null. */
export const verifyPeerRequestEnvelope = (
  envelope: PeerRequestEnvelope,
  protocolId: string,
  deploymentPolicyIdHex: string,
): string | null => {
  if (envelope.operatorVkey.length !== 32 || envelope.signature.length !== 64) {
    return null;
  }
  return verifySignedDigestBytes(
    envelope.operatorVkey,
    envelope.signature,
    peerRequestDigest(protocolId, deploymentPolicyIdHex, envelope.body),
  );
};

export type PeerResponseEnvelope = Readonly<{
  status: number;
  retryAfterSec: number;
  body: Buffer;
  operatorVkey: Buffer;
  signature: Buffer;
}>;

/** Encodes a canonical CBOR response frame with an optional signature. */
export const encodePeerResponse = (
  response: Readonly<{
    status: number;
    retryAfterSec?: number;
    body: Uint8Array;
    operatorVkey?: Uint8Array;
    signature?: Uint8Array;
  }>,
): Buffer =>
  encodeCbor([
    response.status,
    response.retryAfterSec ?? 0,
    Buffer.from(response.body),
    Buffer.from(response.operatorVkey ?? []),
    Buffer.from(response.signature ?? []),
  ]);

/** Encodes a signed `200` inventory answer frame bound to `requestBody`. */
export const encodeSignedPeerAnswer = (
  signer: PeerSigner,
  protocolId: string,
  deploymentPolicyIdHex: string,
  requestBody: Uint8Array,
  answerBody: Uint8Array,
): Buffer => {
  const operatorVkey = Buffer.from(signer.verificationKeyHex, "hex");
  const signature = Buffer.from(
    signer.sign(
      peerAnswerDigest(
        protocolId,
        deploymentPolicyIdHex,
        requestBody,
        answerBody,
      ),
    ),
    "hex",
  );
  return encodePeerResponse({
    status: 200,
    body: answerBody,
    operatorVkey,
    signature,
  });
};

/** Strictly decodes a canonical CBOR response frame. Throws on malformed input. */
export const decodePeerResponse = (bytes: Uint8Array): PeerResponseEnvelope => {
  const header = readCborArrayHeader(bytes, 0, "peer_response");
  if (header.length !== 5) {
    throw new Error("peer_response must be a 5-element CBOR array");
  }
  let offset = header.nextOffset;
  const statusField = readCborUnsigned(bytes, offset, "peer_response.status");
  offset = statusField.nextOffset;
  const retryField = readCborUnsigned(
    bytes,
    offset,
    "peer_response.retry_after",
  );
  offset = retryField.nextOffset;
  const bodyField = readCborBytes(bytes, offset, "peer_response.body");
  offset = bodyField.nextOffset;
  const vkeyField = readCborBytes(bytes, offset, "peer_response.operator_vkey");
  offset = vkeyField.nextOffset;
  const sigField = readCborBytes(bytes, offset, "peer_response.signature");
  offset = sigField.nextOffset;
  if (offset !== bytes.length) {
    throw new Error("peer_response has trailing bytes");
  }
  return {
    status: Number(statusField.value),
    retryAfterSec: Number(retryField.value),
    body: bodyField.value,
    operatorVkey: vkeyField.value,
    signature: sigField.value,
  };
};

/** Verifies a signed answer envelope; returns answering operator Blake2b-224 hex or null. */
export const verifyPeerAnswerEnvelope = (
  response: PeerResponseEnvelope,
  protocolId: string,
  deploymentPolicyIdHex: string,
  requestBody: Uint8Array,
): string | null => {
  if (response.operatorVkey.length !== 32 || response.signature.length !== 64) {
    return null;
  }
  return verifySignedDigestBytes(
    response.operatorVkey,
    response.signature,
    peerAnswerDigest(
      protocolId,
      deploymentPolicyIdHex,
      requestBody,
      response.body,
    ),
  );
};

export const encodePeerList = (items: readonly Uint8Array[]): Buffer =>
  encodeCbor(items);

/**
 * Decodes a canonical CBOR array of at most `maxItems` byte strings. Throws
 * on anything else, including a non-canonical encoding.
 */
export const decodePeerList = (
  bytes: Uint8Array,
  maxItems: number,
): readonly Buffer[] => {
  const header = readCborArrayHeader(bytes, 0, "peer_list");
  if (header.length > maxItems)
    throw new Error(`peer list holds more than ${maxItems.toString()} items`);
  const items: Buffer[] = [];
  let offset = header.nextOffset;
  for (let index = 0; index < header.length; index++) {
    const item = readCborBytes(bytes, offset, "peer_list.item");
    items.push(item.value);
    offset = item.nextOffset;
  }
  if (offset !== bytes.length) throw new Error("peer list has trailing bytes");
  return items;
};
