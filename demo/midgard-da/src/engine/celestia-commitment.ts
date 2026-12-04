import { createHash } from "node:crypto";

import { DaError } from "../errors.js";
import { hexBytes, plutusConstr, serialisePlutusData } from "./plutus-data.js";

/** Size of one Celestia sparse share in bytes. */
const CELESTIA_SHARE_SIZE = 512;
/** Size of a Celestia namespace: 1 version byte + 28-byte id. */
export const CELESTIA_NAMESPACE_SIZE = 29;
/** Leading zero bytes required in a v0 namespace id. */
const CELESTIA_NAMESPACE_V0_PREFIX_ZEROS = 18;
/** User-controlled trailing bytes in a v0 namespace id. */
const CELESTIA_NAMESPACE_V0_USER_BYTES = 10;
/** ADR-013 subtree root threshold. */
const CELESTIA_SUBTREE_ROOT_THRESHOLD = 64;
/** Size of a share-version-1 blob signer. */
const CELESTIA_SIGNER_SIZE = 20;
/** On-chain Celestia DA commitment width: 8B big-endian height || 32B share commitment. */
export const CELESTIA_DA_COMMITMENT_BYTES = 40;

const INFO_BYTES = 1;
const SEQUENCE_LEN_BYTES = 4;
const NMT_NODE_SIZE = 2 * CELESTIA_NAMESPACE_SIZE + 32;

const sha256 = (...parts: readonly Uint8Array[]): Buffer => {
  const hash = createHash("sha256");
  for (const part of parts) hash.update(part);
  return hash.digest();
};

const LEAF_PREFIX = Buffer.from([0x00]);
const INNER_PREFIX = Buffer.from([0x01]);

/**
 * Validate a 29-byte Celestia v0 user namespace: version 0, 18 leading zero
 * bytes in the id, and outside the primary reserved range (`0x00..00ff`).
 */
export const validateUserNamespace = (ns: Uint8Array): Buffer => {
  if (ns.length !== CELESTIA_NAMESPACE_SIZE) {
    throw new DaError(
      "config",
      `Celestia namespace must be ${CELESTIA_NAMESPACE_SIZE.toString()} bytes, got ${ns.length.toString()}`,
    );
  }
  if (ns[0] !== 0) {
    throw new DaError(
      "config",
      `Unsupported Celestia namespace version ${String(ns[0])}`,
    );
  }
  for (let i = 1; i < 1 + CELESTIA_NAMESPACE_V0_PREFIX_ZEROS; i++) {
    if (ns[i] !== 0) {
      throw new DaError(
        "config",
        `Celestia v0 namespace id must start with ${CELESTIA_NAMESPACE_V0_PREFIX_ZEROS.toString()} zero bytes`,
      );
    }
  }
  let allPrefixIdZero = true;
  for (let i = 1; i < CELESTIA_NAMESPACE_SIZE - 1; i++) {
    if (ns[i] !== 0) {
      allPrefixIdZero = false;
      break;
    }
  }
  if (allPrefixIdZero) {
    throw new DaError(
      "config",
      "Celestia namespace falls in the primary reserved range",
    );
  }
  return Buffer.from(ns);
};

/**
 * Build a 29-byte Celestia v0 namespace from a 1..10 byte user id (right-aligned,
 * zero-padded on the left) and validate that it is not reserved.
 */
export const userNamespaceV0 = (id: Uint8Array): Buffer => {
  if (id.length === 0 || id.length > CELESTIA_NAMESPACE_V0_USER_BYTES) {
    throw new DaError(
      "config",
      `Celestia user namespace id must be 1..${CELESTIA_NAMESPACE_V0_USER_BYTES.toString()} bytes, got ${id.length.toString()}`,
    );
  }
  const ns = Buffer.alloc(CELESTIA_NAMESPACE_SIZE);
  Buffer.from(id).copy(ns, CELESTIA_NAMESPACE_SIZE - id.length);
  return validateUserNamespace(ns);
};

/**
 * Parse a 58-hex Celestia v0 namespace or a 1..10-byte UTF-8 id into its
 * canonical 58 lowercase hex representation.
 */
export const parseUserNamespaceV0Hex = (raw: string): string => {
  const trimmed = raw.trim();
  if (/^[0-9a-fA-F]{58}$/u.test(trimmed)) {
    return validateUserNamespace(Buffer.from(trimmed, "hex")).toString("hex");
  }
  const utf8Bytes = Buffer.from(trimmed, "utf8");
  if (
    utf8Bytes.length >= 1 &&
    utf8Bytes.length <= CELESTIA_NAMESPACE_V0_USER_BYTES
  ) {
    return userNamespaceV0(utf8Bytes).toString("hex");
  }
  throw new DaError(
    "config",
    `Celestia namespace must be a 58-hex v0 namespace or 1..${CELESTIA_NAMESPACE_V0_USER_BYTES.toString()}-byte UTF-8 id`,
  );
};

/** Number of 512-byte sparse shares occupied by a blob of `dataLen` bytes. */
export const sharesForBlob = (dataLen: number, hasSigner = false): number => {
  const firstCapacity =
    CELESTIA_SHARE_SIZE -
    CELESTIA_NAMESPACE_SIZE -
    INFO_BYTES -
    SEQUENCE_LEN_BYTES -
    (hasSigner ? CELESTIA_SIGNER_SIZE : 0);
  if (dataLen <= firstCapacity) return 1;
  const continuationCapacity =
    CELESTIA_SHARE_SIZE - CELESTIA_NAMESPACE_SIZE - INFO_BYTES;
  return 1 + Math.ceil((dataLen - firstCapacity) / continuationCapacity);
};

const nextPowerOfTwo = (n: number): number => {
  let p = 1;
  while (p < n) p *= 2;
  return p;
};

const roundDownPow2 = (n: number): number => {
  let p = 1;
  while (p * 2 <= n) p *= 2;
  return p;
};

const minSquareSize = (shareCount: number): number => {
  let side = 1;
  while (side * side < shareCount) side += 1;
  return nextPowerOfTwo(side);
};

/** ADR-013 maximum leaves per subtree for a blob of `shareCount` shares. */
export const subtreeWidth = (shareCount: number): number => {
  const s = nextPowerOfTwo(
    Math.ceil(shareCount / CELESTIA_SUBTREE_ROOT_THRESHOLD),
  );
  return Math.min(s, minSquareSize(shareCount));
};

const nmtNode = (nsBuf: Buffer, digest: Buffer): Buffer => {
  const node = Buffer.allocUnsafe(NMT_NODE_SIZE);
  nsBuf.copy(node, 0);
  nsBuf.copy(node, CELESTIA_NAMESPACE_SIZE);
  digest.copy(node, 2 * CELESTIA_NAMESPACE_SIZE);
  return node;
};

const nmtDigest = (
  nsBuf: Buffer,
  leaves: readonly Buffer[],
  start: number,
  end: number,
): Buffer => {
  const len = end - start;
  if (len === 1) return leaves[start]!;
  const mid = start + (len >> 1);
  const left = nmtDigest(nsBuf, leaves, start, mid);
  const right = nmtDigest(nsBuf, leaves, mid, end);
  return sha256(INNER_PREFIX, nsBuf, nsBuf, left, nsBuf, nsBuf, right);
};

const rfc6962Root = (
  items: readonly Buffer[],
  start = 0,
  end = items.length,
): Buffer => {
  const len = end - start;
  if (len === 0) return sha256();
  if (len === 1) return sha256(LEAF_PREFIX, items[start]!);
  const k = roundDownPow2(len - 1);
  const left = rfc6962Root(items, start, start + k);
  const right = rfc6962Root(items, start + k, end);
  return sha256(INNER_PREFIX, left, right);
};

/**
 * Compute the 32-byte Celestia blob share commitment (share version 0 or 1)
 * per the Celestia Data Square Layout, ADR-013, NMT, and RFC 6962 specs.
 */
export const shareCommitment = (
  namespace: Uint8Array,
  data: Uint8Array,
  shareVersion: 0 | 1 = 0,
  signer?: Uint8Array,
): Buffer => {
  if (namespace.length !== CELESTIA_NAMESPACE_SIZE) {
    throw new DaError(
      "invalid_input",
      `Celestia namespace must be ${CELESTIA_NAMESPACE_SIZE.toString()} bytes`,
    );
  }
  if (shareVersion === 0 && signer !== undefined) {
    throw new DaError(
      "invalid_input",
      "Share version 0 blobs must not carry a signer",
    );
  }
  if (
    shareVersion === 1 &&
    (signer === undefined || signer.length !== CELESTIA_SIGNER_SIZE)
  ) {
    throw new DaError(
      "invalid_input",
      `Share version 1 blobs require a ${CELESTIA_SIGNER_SIZE.toString()}-byte signer`,
    );
  }
  if (data.length === 0) {
    throw new DaError("invalid_input", "Celestia blob data must be non-empty");
  }
  if (data.length > 0xffff_ffff) {
    throw new DaError(
      "payload_too_large",
      "Celestia blob exceeds uint32 sequence length",
    );
  }

  const shareCount = sharesForBlob(data.length, signer !== undefined);
  const leaves: Buffer[] = [];
  const share = Buffer.alloc(CELESTIA_SHARE_SIZE);
  const nsBuf = Buffer.isBuffer(namespace)
    ? namespace
    : Buffer.from(namespace.buffer, namespace.byteOffset, namespace.byteLength);
  const dataBuf = Buffer.isBuffer(data)
    ? data
    : Buffer.from(data.buffer, data.byteOffset, data.byteLength);
  const signerBuf =
    signer === undefined
      ? undefined
      : Buffer.isBuffer(signer)
        ? signer
        : Buffer.from(signer.buffer, signer.byteOffset, signer.byteLength);
  let dataOffset = 0;

  for (let i = 0; i < shareCount; i++) {
    share.fill(0);
    nsBuf.copy(share, 0);
    const isFirst = i === 0;
    share[CELESTIA_NAMESPACE_SIZE] = (shareVersion << 1) | (isFirst ? 1 : 0);
    let pos = CELESTIA_NAMESPACE_SIZE + INFO_BYTES;
    if (isFirst) {
      share.writeUInt32BE(dataBuf.length, pos);
      pos += SEQUENCE_LEN_BYTES;
      if (signerBuf !== undefined) {
        signerBuf.copy(share, pos);
        pos += CELESTIA_SIGNER_SIZE;
      }
    }
    const take = Math.min(
      dataBuf.length - dataOffset,
      CELESTIA_SHARE_SIZE - pos,
    );
    dataBuf.copy(share, pos, dataOffset, dataOffset + take);
    dataOffset += take;
    leaves.push(sha256(LEAF_PREFIX, nsBuf, share));
  }

  const width = subtreeWidth(shareCount);
  const subtreeRoots: Buffer[] = [];
  let cursor = 0;
  while (cursor < leaves.length) {
    const remaining = leaves.length - cursor;
    const size = remaining >= width ? width : roundDownPow2(remaining);
    const digest = nmtDigest(nsBuf, leaves, cursor, cursor + size);
    subtreeRoots.push(nmtNode(nsBuf, digest));
    cursor += size;
  }

  return rfc6962Root(subtreeRoots);
};

/** Compute the 32-byte Celestia share commitment for a share-version-0 blob. */
export const shareCommitmentV0 = (
  namespace: Uint8Array,
  data: Uint8Array,
): Buffer => shareCommitment(namespace, data, 0);

/** Encode 40-byte on-chain Celestia DA commitment: `height (8B BE > 0) || share_commitment (32B)`. */
export const encodeCelestiaDaCommitment = (
  height: bigint,
  commitment32: Uint8Array,
): Buffer => {
  if (height <= 0n || height > 0xffff_ffff_ffff_ffffn) {
    throw new DaError(
      "invalid_input",
      `Celestia height must fit in positive uint64: ${height.toString()}`,
    );
  }
  if (commitment32.length !== 32) {
    throw new DaError(
      "invalid_input",
      `Celestia share commitment must be 32 bytes, got ${commitment32.length.toString()}`,
    );
  }
  const out = Buffer.alloc(CELESTIA_DA_COMMITMENT_BYTES);
  out.writeBigUInt64BE(height, 0);
  Buffer.from(commitment32).copy(out, 8);
  return out;
};

/** Decode 40-byte on-chain Celestia DA commitment into `{ height, shareCommitment }`. */
export const decodeCelestiaDaCommitment = (
  bytes: Uint8Array,
): { readonly height: bigint; readonly shareCommitment: Buffer } => {
  if (bytes.length !== CELESTIA_DA_COMMITMENT_BYTES) {
    throw new DaError(
      "commitment_mismatch",
      `Celestia DA commitment must be ${CELESTIA_DA_COMMITMENT_BYTES.toString()} bytes, got ${bytes.length.toString()}`,
    );
  }
  const buf = Buffer.from(bytes);
  const height = buf.readBigUInt64BE(0);
  if (height <= 0n) {
    throw new DaError(
      "commitment_mismatch",
      "Celestia DA commitment height must be positive",
    );
  }
  return {
    height,
    shareCommitment: Buffer.from(buf.subarray(8, 40)),
  };
};

/** Encode Phase-1 `DaVerifierRedeemer { header_hash, da_commitment, proof: 0 }` as CBOR hex. */
export const encodeCelestiaDaVerifierRedeemerHex = (input: {
  readonly headerHash: string;
  readonly daCommitment: Uint8Array;
}): string =>
  serialisePlutusData(
    plutusConstr(0, [
      hexBytes(input.headerHash.toLowerCase()),
      Buffer.from(input.daCommitment),
      0n,
    ]),
  ).toString("hex");
