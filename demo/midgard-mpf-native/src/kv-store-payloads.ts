import { toBufferView } from "./codec.js";
import { assertNativeMpfHashHex, HASH_BYTES } from "./protocol.js";
import type { NodeHash } from "./types.js";

const readSafeU64 = (
  payload: Buffer,
  offset: number,
  field: string,
): number => {
  const value = payload.readBigUInt64LE(offset);
  if (value > BigInt(Number.MAX_SAFE_INTEGER)) {
    throw new Error(`Native MPF ${field} exceeds safe integer`);
  }
  return Number(value);
};

const toKeyBuffer = (key: Uint8Array | string): Buffer =>
  typeof key === "string" ? Buffer.from(key, "utf8") : toBufferView(key);

export type NativeKvStoreStats = {
  readonly durableRoot: NodeHash | undefined;
  readonly tipEpoch: number;
  readonly nextEpoch: number;
  readonly minRetainedEpoch: number;
  readonly retainedRootCount: number;
  readonly diskSpaceBytes: number;
  readonly nodeCount: number;
};

export const encodeUtxoGetMany = (keys: readonly Uint8Array[]): Buffer => {
  let total = 5;
  for (const k of keys) total += 4 + k.byteLength;
  const payload = Buffer.allocUnsafe(total);
  payload[0] = 1;
  payload.writeUInt32LE(keys.length, 1);
  let offset = 5;
  for (const k of keys) {
    const kb = toBufferView(k);
    payload.writeUInt32LE(kb.byteLength, offset);
    offset += 4;
    kb.copy(payload, offset);
    offset += kb.byteLength;
  }
  return payload;
};

export const decodeUtxoGetMany = (
  response: Uint8Array,
  expectedCount: number,
): (Buffer | undefined)[] => {
  const payload = toBufferView(response);
  if (payload.byteLength < 4) {
    throw new Error("Native MPF UtxoResult GetMany payload is truncated");
  }
  const count = payload.readUInt32LE(0);
  if (count !== expectedCount) {
    throw new Error("Native MPF UtxoResult GetMany count mismatch");
  }
  const results: (Buffer | undefined)[] = new Array(count);
  let offset = 4;
  for (let i = 0; i < count; i += 1) {
    if (offset >= payload.byteLength) {
      throw new Error("Native MPF UtxoResult GetMany entry truncated");
    }
    const present = payload[offset++];
    if (present === 0) {
      results[i] = undefined;
      continue;
    }
    if (present !== 1 || offset + 4 > payload.byteLength) {
      throw new Error("Native MPF UtxoResult GetMany header invalid");
    }
    const len = payload.readUInt32LE(offset);
    offset += 4;
    if (offset + len > payload.byteLength) {
      throw new Error("Native MPF UtxoResult GetMany value truncated");
    }
    results[i] = Buffer.from(payload.subarray(offset, offset + len));
    offset += len;
  }
  if (offset !== payload.byteLength) {
    throw new Error("Native MPF UtxoResult GetMany has trailing bytes");
  }
  return results;
};

export const encodeUtxoPutMany = (
  entries: readonly (readonly [Uint8Array, Uint8Array])[],
): Buffer => {
  let total = 5;
  for (const [k, v] of entries) total += 8 + k.byteLength + v.byteLength;
  const payload = Buffer.allocUnsafe(total);
  payload[0] = 2;
  payload.writeUInt32LE(entries.length, 1);
  let offset = 5;
  for (const [k, v] of entries) {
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
  return payload;
};

export const encodeUtxoDeleteMany = (keys: readonly Uint8Array[]): Buffer => {
  let total = 5;
  for (const k of keys) total += 4 + k.byteLength;
  const payload = Buffer.allocUnsafe(total);
  payload[0] = 3;
  payload.writeUInt32LE(keys.length, 1);
  let offset = 5;
  for (const k of keys) {
    const kb = toBufferView(k);
    payload.writeUInt32LE(kb.byteLength, offset);
    offset += 4;
    kb.copy(payload, offset);
    offset += kb.byteLength;
  }
  return payload;
};

export const decodeUtxoCountResult = (response: Uint8Array): number => {
  const payload = toBufferView(response);
  if (payload.byteLength !== 4) {
    throw new Error("Native MPF UtxoResult count payload length is invalid");
  }
  return payload.readUInt32LE(0);
};

export const encodeMetaGet = (key: Uint8Array | string): Buffer => {
  const kb = toKeyBuffer(key);
  const payload = Buffer.allocUnsafe(5 + kb.byteLength);
  payload[0] = 1;
  payload.writeUInt32LE(kb.byteLength, 1);
  kb.copy(payload, 5);
  return payload;
};

export const decodeMetaGet = (response: Uint8Array): Buffer | undefined => {
  const payload = toBufferView(response);
  if (payload.byteLength === 1 && payload[0] === 0) return undefined;
  if (payload.byteLength < 5 || payload[0] !== 1) {
    throw new Error("Native MPF MetaResult GetMeta payload is invalid");
  }
  const len = payload.readUInt32LE(1);
  if (5 + len !== payload.byteLength) {
    throw new Error("Native MPF MetaResult GetMeta length mismatch");
  }
  return Buffer.from(payload.subarray(5, 5 + len));
};

export const encodeMetaSet = (
  key: Uint8Array | string,
  value: Uint8Array,
): Buffer => {
  const kb = toKeyBuffer(key);
  const vb = toBufferView(value);
  const payload = Buffer.allocUnsafe(9 + kb.byteLength + vb.byteLength);
  payload[0] = 2;
  payload.writeUInt32LE(kb.byteLength, 1);
  kb.copy(payload, 5);
  payload.writeUInt32LE(vb.byteLength, 5 + kb.byteLength);
  vb.copy(payload, 9 + kb.byteLength);
  return payload;
};

export const encodeMetaHasRoot = (root: NodeHash): Buffer => {
  assertNativeMpfHashHex(root, "hasRoot");
  const payload = Buffer.allocUnsafe(1 + HASH_BYTES);
  payload[0] = 3;
  payload.write(root, 1, HASH_BYTES, "hex");
  return payload;
};

export const decodeMetaBool = (response: Uint8Array): boolean => {
  const payload = toBufferView(response);
  if (payload.byteLength !== 1) {
    throw new Error("Native MPF MetaResult boolean payload length is invalid");
  }
  return payload[0] !== 0;
};

export const encodeMetaListRetainedRoots = (): Buffer => Buffer.from([4]);

export const decodeMetaListRetainedRoots = (
  response: Uint8Array,
): NodeHash[] => {
  const payload = toBufferView(response);
  if (payload.byteLength < 4) {
    throw new Error("Native MPF MetaResult ListRetainedRoots truncated");
  }
  const count = payload.readUInt32LE(0);
  if (payload.byteLength !== 4 + count * HASH_BYTES) {
    throw new Error("Native MPF MetaResult ListRetainedRoots length invalid");
  }
  const roots: NodeHash[] = new Array(count);
  for (let i = 0; i < count; i += 1) {
    const start = 4 + i * HASH_BYTES;
    roots[i] = payload.subarray(start, start + HASH_BYTES).toString("hex");
  }
  return roots;
};

export const encodeMetaStoreStats = (): Buffer => Buffer.from([5]);

export const decodeMetaStoreStats = (
  response: Uint8Array,
): NativeKvStoreStats => {
  const payload = toBufferView(response);
  if (payload.byteLength !== 1 + HASH_BYTES + 6 * 8) {
    throw new Error("Native MPF MetaResult StoreStats length invalid");
  }
  const hasRoot = payload[0] !== 0;
  const durableRoot = hasRoot
    ? payload.subarray(1, 1 + HASH_BYTES).toString("hex")
    : undefined;
  return {
    durableRoot,
    tipEpoch: readSafeU64(payload, 33, "stats tipEpoch"),
    nextEpoch: readSafeU64(payload, 41, "stats nextEpoch"),
    minRetainedEpoch: readSafeU64(payload, 49, "stats minRetainedEpoch"),
    retainedRootCount: readSafeU64(payload, 57, "stats retainedRootCount"),
    diskSpaceBytes: readSafeU64(payload, 65, "stats diskSpaceBytes"),
    nodeCount: readSafeU64(payload, 73, "stats nodeCount"),
  };
};
