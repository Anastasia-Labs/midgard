import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";

import { readSafeU64, toBufferView } from "./codec.js";
import {
  encodeTrustedStoredNodeRecord,
  parsePromotionRecords,
} from "./node-codec.js";
import {
  assertBufferLength,
  assertNativeMpfHashHex,
  HASH_BYTES,
  NativeMpfMutationRefused,
  NativeMpfRootNotRetained,
  type NativeMpfWitnessMode,
  type NativeMpfWitnessResult,
} from "./protocol.js";
import type { NodeHash, StoredNode } from "./types.js";

const KEY_EXISTS_PREFIX = "Architecture F key already exists: ";
const KEY_ABSENT_PREFIX = "Architecture F key is absent: ";
const ROOT_NOT_RETAINED_PREFIX = "RootNotRetained:";
const RECOVERY_ID_DOMAIN = Buffer.from("MIDGARD-MPF-RECOVERY-ID-V1");

export type PromoteEpochResult = {
  readonly candidateRoot: NodeHash;
  readonly epoch: number;
  readonly writtenNodes: number;
  readonly retiredNodes: number;
  readonly durationNs: number;
};

export type RewindToRootOptions = {
  readonly targetRoot: NodeHash;
  readonly expectedRoot?: NodeHash;
  readonly recovery?: {
    readonly recoveryIdHash: Uint8Array;
    readonly receipt: Uint8Array;
  };
};

export type RewindToRootResult = {
  readonly targetRoot: NodeHash;
  readonly tipEpoch: number;
};

export type PruneBeforeEpochResult = {
  readonly deletedNodes: number;
  readonly skippedResurrected: number;
  readonly droppedEpochs: number;
};

export type RetainRootsResult = {
  readonly notRetained: readonly NodeHash[];
  readonly deletedNodes: number;
};

export type AdoptRootOptions = {
  readonly root: NodeHash;
  readonly nodes: ReadonlyMap<NodeHash, StoredNode>;
  readonly utxos?: readonly (readonly [Uint8Array, Uint8Array])[];
  readonly moveMarker?: boolean;
  /** Store a verified snapshot page without publishing its root. */
  readonly staging?: boolean;
};

export type AdoptRootResult = {
  readonly root: NodeHash;
  readonly epoch: number;
};

export {
  decodeMetaBool,
  decodeMetaGet,
  decodeMetaListRetainedRoots,
  decodeMetaStoreStats,
  decodeUtxoCountResult,
  decodeUtxoGetMany,
  encodeMetaGet,
  encodeMetaHasRoot,
  encodeMetaListRetainedRoots,
  encodeMetaSet,
  encodeMetaStoreStats,
  encodeUtxoDeleteMany,
  encodeUtxoGetMany,
  encodeUtxoPutMany,
  type NativeKvStoreStats,
} from "./kv-store-payloads.js";

export const hashRecoveryId = (recoveryId: string): Buffer =>
  midgardBlake2b256([RECOVERY_ID_DOMAIN, Buffer.from(recoveryId, "utf8")]);

export const classifyNativeMpfError = (
  error: unknown,
  targetRoot?: string,
): unknown => {
  if (!(error instanceof Error)) return error;
  if (error.message.startsWith(KEY_EXISTS_PREFIX)) {
    return new NativeMpfMutationRefused(
      "present",
      error.message.slice(KEY_EXISTS_PREFIX.length).trim(),
      { cause: error },
    );
  }
  if (error.message.startsWith(KEY_ABSENT_PREFIX)) {
    return new NativeMpfMutationRefused(
      "absent",
      error.message.slice(KEY_ABSENT_PREFIX.length).trim(),
      { cause: error },
    );
  }
  if (error.message.startsWith(ROOT_NOT_RETAINED_PREFIX)) {
    const matched = /[0-9a-f]{64}/.exec(error.message)?.[0];
    return new NativeMpfRootNotRetained(targetRoot ?? matched ?? "", {
      cause: error,
    });
  }
  return error;
};

export const encodePromoteEpoch = (
  generationId: Uint8Array,
  requestedEpoch = 0,
  blockCount?: number,
): Buffer => {
  const id = assertBufferLength(generationId, 16, "generationId");
  if (!Number.isSafeInteger(requestedEpoch) || requestedEpoch < 0) {
    throw new Error("requestedEpoch must be a non-negative safe integer");
  }
  if (blockCount !== undefined && !Number.isInteger(blockCount))
    throw new Error("blockCount must be an integer");
  const payload = Buffer.allocUnsafe(blockCount === undefined ? 24 : 25);
  if (blockCount !== undefined) payload.writeUInt8(blockCount, 24);
  id.copy(payload, 0);
  payload.writeBigUInt64LE(BigInt(requestedEpoch), 16);
  return payload;
};

export const decodeEpochPromoted = (
  response: Uint8Array,
): PromoteEpochResult => {
  const payload = toBufferView(response);
  if (payload.byteLength !== HASH_BYTES + 24) {
    throw new Error("Native MPF EpochPromoted payload length is invalid");
  }
  return {
    candidateRoot: payload.subarray(0, HASH_BYTES).toString("hex"),
    epoch: readSafeU64(payload, 32, "promoted epoch"),
    writtenNodes: payload.readUInt32LE(40),
    retiredNodes: payload.readUInt32LE(44),
    durationNs: readSafeU64(payload, 48, "promoted duration ns"),
  };
};

export const encodeRewindToRoot = (options: RewindToRootOptions): Buffer => {
  assertNativeMpfHashHex(options.targetRoot, "targetRoot");
  if (options.expectedRoot !== undefined) {
    assertNativeMpfHashHex(options.expectedRoot, "expectedRoot");
  }
  let flags = 0;
  let totalBytes = HASH_BYTES + 1;
  if (options.expectedRoot !== undefined) {
    flags |= 1;
    totalBytes += HASH_BYTES;
  }
  let recoveryIdHash: Buffer | undefined;
  let receiptBuf: Buffer | undefined;
  if (options.recovery !== undefined) {
    flags |= 2;
    recoveryIdHash = assertBufferLength(
      options.recovery.recoveryIdHash,
      HASH_BYTES,
      "recoveryIdHash",
    );
    receiptBuf = toBufferView(options.recovery.receipt);
    totalBytes += HASH_BYTES + 4 + receiptBuf.byteLength;
  }
  const payload = Buffer.allocUnsafe(totalBytes);
  let offset = 0;
  payload.write(options.targetRoot, offset, HASH_BYTES, "hex");
  offset += HASH_BYTES;
  payload[offset++] = flags;
  if (options.expectedRoot !== undefined) {
    payload.write(options.expectedRoot, offset, HASH_BYTES, "hex");
    offset += HASH_BYTES;
  }
  if (recoveryIdHash !== undefined && receiptBuf !== undefined) {
    recoveryIdHash.copy(payload, offset);
    offset += HASH_BYTES;
    payload.writeUInt32LE(receiptBuf.byteLength, offset);
    offset += 4;
    receiptBuf.copy(payload, offset);
  }
  return payload;
};

export const decodeRootRewound = (response: Uint8Array): RewindToRootResult => {
  const payload = toBufferView(response);
  if (payload.byteLength !== HASH_BYTES + 8) {
    throw new Error("Native MPF RootRewound payload length is invalid");
  }
  return {
    targetRoot: payload.subarray(0, HASH_BYTES).toString("hex"),
    tipEpoch: readSafeU64(payload, HASH_BYTES, "rewound tip epoch"),
  };
};

export const encodePruneBeforeEpoch = (minRetainedEpoch: number): Buffer => {
  if (!Number.isSafeInteger(minRetainedEpoch) || minRetainedEpoch < 0) {
    throw new Error("minRetainedEpoch must be a non-negative safe integer");
  }
  const payload = Buffer.allocUnsafe(8);
  payload.writeBigUInt64LE(BigInt(minRetainedEpoch), 0);
  return payload;
};

export const decodeEpochPruned = (
  response: Uint8Array,
): PruneBeforeEpochResult => {
  const payload = toBufferView(response);
  if (payload.byteLength !== 24) {
    throw new Error("Native MPF EpochPruned payload length is invalid");
  }
  return {
    deletedNodes: readSafeU64(payload, 0, "pruned deleted nodes"),
    skippedResurrected: readSafeU64(payload, 8, "pruned skipped resurrected"),
    droppedEpochs: readSafeU64(payload, 16, "pruned dropped epochs"),
  };
};

export const encodeRetainRoots = (roots: Iterable<string>): Buffer => {
  const list = [...new Set(roots)];
  for (const root of list) {
    assertNativeMpfHashHex(root, "retainRoot");
  }
  const payload = Buffer.allocUnsafe(4 + list.length * HASH_BYTES);
  payload.writeUInt32LE(list.length, 0);
  let offset = 4;
  for (const root of list) {
    payload.write(root, offset, HASH_BYTES, "hex");
    offset += HASH_BYTES;
  }
  return payload;
};

export const decodeRootsRetained = (
  response: Uint8Array,
): RetainRootsResult => {
  const payload = toBufferView(response);
  if (payload.byteLength < 12) {
    throw new Error("Native MPF RootsRetained payload is truncated");
  }
  const count = payload.readUInt32LE(0);
  const expectedBytes = 4 + count * HASH_BYTES + 8;
  if (payload.byteLength !== expectedBytes) {
    throw new Error("Native MPF RootsRetained payload length is invalid");
  }
  const notRetained: NodeHash[] = new Array(count);
  let offset = 4;
  for (let i = 0; i < count; i += 1) {
    notRetained[i] = payload
      .subarray(offset, offset + HASH_BYTES)
      .toString("hex");
    offset += HASH_BYTES;
  }
  const deletedNodes = readSafeU64(payload, offset, "retained deleted nodes");
  return { notRetained, deletedNodes };
};

export const encodeProveWitness = (
  root: NodeHash,
  key: Uint8Array,
  mode: NativeMpfWitnessMode = "auto",
): Buffer => {
  assertNativeMpfHashHex(root, "witness root");
  const modeByte = mode === "auto" ? 0 : mode === "membership" ? 1 : 2;
  const keyBuf = toBufferView(key);
  const payload = Buffer.allocUnsafe(HASH_BYTES + 1 + 4 + keyBuf.byteLength);
  payload.write(root, 0, HASH_BYTES, "hex");
  payload[HASH_BYTES] = modeByte;
  payload.writeUInt32LE(keyBuf.byteLength, HASH_BYTES + 1);
  keyBuf.copy(payload, HASH_BYTES + 5);
  return payload;
};

export const decodeWitnessProof = (
  response: Uint8Array,
): NativeMpfWitnessResult => {
  const payload = toBufferView(response);
  if (payload.byteLength < 9) {
    throw new Error("Native MPF WitnessProof payload is truncated");
  }
  const found = payload[0] !== 0;
  let offset = 1;
  const valLen = payload.readUInt32LE(offset);
  offset += 4;
  if (offset + valLen + 4 > payload.byteLength) {
    throw new Error("Native MPF WitnessProof value is truncated");
  }
  const value = found
    ? Buffer.from(payload.subarray(offset, offset + valLen))
    : undefined;
  offset += valLen;
  const proofLen = payload.readUInt32LE(offset);
  offset += 4;
  if (offset + proofLen !== payload.byteLength) {
    throw new Error("Native MPF WitnessProof proof bytes length mismatch");
  }
  const proofCbor = Buffer.from(payload.subarray(offset, offset + proofLen));
  return value === undefined
    ? { found, proofCbor }
    : { found, value, proofCbor };
};

export const encodeReadNodes = (hashes: readonly NodeHash[]): Buffer => {
  const payload = Buffer.allocUnsafe(4 + hashes.length * HASH_BYTES);
  payload.writeUInt32LE(hashes.length, 0);
  let offset = 4;
  for (const hash of hashes) {
    assertNativeMpfHashHex(hash, "readNode hash");
    payload.write(hash, offset, HASH_BYTES, "hex");
    offset += HASH_BYTES;
  }
  return payload;
};

export const decodeNodesRead = (
  response: Uint8Array,
  expectedHashes: readonly NodeHash[],
): (StoredNode | undefined)[] => {
  const payload = toBufferView(response);
  if (payload.byteLength < 4) {
    throw new Error("Native MPF NodesRead payload is truncated");
  }
  const count = payload.readUInt32LE(0);
  if (count !== expectedHashes.length) {
    throw new Error("Native MPF NodesRead count mismatch");
  }
  const results: (StoredNode | undefined)[] = new Array(count);
  let offset = 4;
  for (let i = 0; i < count; i += 1) {
    if (offset >= payload.byteLength) {
      throw new Error("Native MPF NodesRead entry is truncated");
    }
    const present = payload[offset++];
    if (present === 0) {
      results[i] = undefined;
      continue;
    }
    if (present !== 1 || offset + 4 > payload.byteLength) {
      throw new Error("Native MPF NodesRead record header is invalid");
    }
    const len = payload.readUInt32LE(offset);
    offset += 4;
    if (offset + len > payload.byteLength) {
      throw new Error("Native MPF NodesRead record payload is truncated");
    }
    const records = parsePromotionRecords(
      payload.subarray(offset, offset + len),
    );
    offset += len;
    if (records.length !== 1 || records[0]!.hashHex !== expectedHashes[i]) {
      throw new Error("Native MPF NodesRead decoded hash mismatch");
    }
    results[i] = records[0]!.stored;
  }
  if (offset !== payload.byteLength) {
    throw new Error("Native MPF NodesRead has trailing bytes");
  }
  return results;
};

export const encodeAdoptRoot = (options: AdoptRootOptions): Buffer => {
  assertNativeMpfHashHex(options.root, "adoptRoot");
  const encodedNodes: Buffer[] = [];
  let nodesBytes = 0;
  for (const [hash, node] of options.nodes) {
    const rec = encodeTrustedStoredNodeRecord(hash, node);
    encodedNodes.push(rec);
    nodesBytes += rec.byteLength;
  }
  const utxos = options.utxos ?? [];
  const hasUtxos = utxos.length > 0;
  let utxosBytes = hasUtxos ? 4 : 0;
  for (const [k, v] of utxos) {
    utxosBytes += 8 + k.byteLength + v.byteLength;
  }
  const flags =
    (options.moveMarker ? 1 : 0) |
    (hasUtxos ? 2 : 0) |
    (options.staging ? 4 : 0);
  const payload = Buffer.allocUnsafe(
    HASH_BYTES + 1 + 4 + nodesBytes + utxosBytes,
  );
  let offset = 0;
  payload.write(options.root, offset, HASH_BYTES, "hex");
  offset += HASH_BYTES;
  payload[offset++] = flags;
  payload.writeUInt32LE(encodedNodes.length, offset);
  offset += 4;
  for (const rec of encodedNodes) {
    rec.copy(payload, offset);
    offset += rec.byteLength;
  }
  if (hasUtxos) {
    payload.writeUInt32LE(utxos.length, offset);
    offset += 4;
    for (const [k, v] of utxos) {
      const kb = toBufferView(k);
      const vb = toBufferView(v);
      payload.writeUInt32LE(kb.byteLength, offset);
      offset += 4;
      kb.copy(payload, offset);
      offset += kb.byteLength;
      payload.writeUInt32LE(vb.byteLength, offset);
      offset += 4;
      vb.copy(payload, offset);
      offset += vb.byteLength;
    }
  }
  return payload;
};

export const decodeRootAdopted = (response: Uint8Array): AdoptRootResult => {
  const payload = toBufferView(response);
  if (payload.byteLength !== HASH_BYTES + 8) {
    throw new Error("Native MPF RootAdopted payload length is invalid");
  }
  return {
    root: payload.subarray(0, HASH_BYTES).toString("hex"),
    epoch: readSafeU64(payload, HASH_BYTES, "adopted epoch"),
  };
};
