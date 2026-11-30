import { timingSafeEqual } from "node:crypto";

import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";

import { toBufferView } from "./codec.js";
import {
  HASH_BYTES,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_RPC_SCHEMA,
} from "./protocol.js";

export const SELF_TEST_DOMAIN = Buffer.from(
  "MIDGARD-MPF-OWNER-BLAKE2B-SELFTEST-V1",
);

const GENERATION_ID_BYTES = 16;

const readSafeU64 = (payload: Buffer, offset: number, field: string) => {
  const value = payload.readBigUInt64LE(offset);
  if (value > BigInt(Number.MAX_SAFE_INTEGER)) {
    throw new Error(`Native MPF ${field} exceeds safe integer`);
  }
  return Number(value);
};

export const encodeHello = (binarySha256: string, cacheBytes: number) => {
  const payload = Buffer.allocUnsafe(HASH_BYTES + 8);
  payload.write(binarySha256, 0, HASH_BYTES, "hex");
  payload.writeBigUInt64LE(BigInt(cacheBytes), HASH_BYTES);
  return payload;
};

export const assertHelloAck = (
  response: Uint8Array,
  binarySha256: string,
  cacheBytes: number,
): void => {
  const payload = toBufferView(response);
  if (payload.byteLength !== 86) {
    throw new Error("Native MPF HelloAck payload length is invalid");
  }
  if (
    payload.readUInt16LE(0) !== NATIVE_MPF_RPC_SCHEMA ||
    payload.subarray(2, 34).toString("hex") !== binarySha256 ||
    payload.readBigUInt64LE(34) !== BigInt(cacheBytes) ||
    payload.readUInt32LE(42) !== NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents ||
    payload.readUInt32LE(46) !== NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps ||
    payload.readUInt32LE(50) !==
      NATIVE_MPF_OWNER_DEFAULT_CAPS.maxActiveGenerations ||
    !timingSafeEqual(
      payload.subarray(54),
      midgardBlake2b256([SELF_TEST_DOMAIN]),
    )
  ) {
    throw new Error("Native MPF HelloAck capability/self-test mismatch");
  }
};

export const encodeSetRoot = (root: string) => Buffer.from(root, "hex");

export const assertReady = (response: Uint8Array, root: string): void => {
  if (toBufferView(response).toString("hex") !== root) {
    throw new Error("Native MPF Ready root is invalid");
  }
};

export const decodeNeedNodes = (
  response: Uint8Array,
  generationId: Uint8Array,
): string[] => {
  const payload = toBufferView(response);
  const headerBytes = GENERATION_ID_BYTES + 4;
  if (
    payload.byteLength < headerBytes ||
    generationId.byteLength !== GENERATION_ID_BYTES ||
    !timingSafeEqual(payload.subarray(0, GENERATION_ID_BYTES), generationId)
  ) {
    throw new Error("Native MPF NeedNodes handle is invalid");
  }
  const count = payload.readUInt32LE(GENERATION_ID_BYTES);
  if (count === 0 || payload.byteLength !== headerBytes + count * HASH_BYTES) {
    throw new Error("Native MPF NeedNodes count is invalid");
  }
  const hashes: string[] = [];
  for (let index = 0; index < count; index += 1) {
    const start = headerBytes + index * HASH_BYTES;
    if (
      index > 0 &&
      Buffer.compare(
        payload.subarray(start - HASH_BYTES, start),
        payload.subarray(start, start + HASH_BYTES),
      ) >= 0
    ) {
      throw new Error("Native MPF NeedNodes hashes are not uniquely sorted");
    }
    hashes.push(payload.subarray(start, start + HASH_BYTES).toString("hex"));
  }
  return hashes;
};

export const encodeProvideNodes = (
  records: readonly Buffer[],
  maxChunkBytes: number,
): { readonly payload: Buffer; readonly count: number }[] => {
  const frames: { payload: Buffer; count: number }[] = [];
  let pending: Buffer[] = [];
  let pendingBytes = 0;
  const flush = () => {
    if (pending.length === 0) return;
    frames.push({
      payload:
        pending.length === 1
          ? pending[0]!
          : Buffer.concat(pending, pendingBytes),
      count: pending.length,
    });
    pending = [];
    pendingBytes = 0;
  };
  for (const record of records) {
    if (record.byteLength > maxChunkBytes) {
      throw new Error(
        `Native MPF node record of ${record.byteLength.toString()} bytes exceeds the chunk cap ${maxChunkBytes.toString()}`,
      );
    }
    if (pendingBytes + record.byteLength > maxChunkBytes) flush();
    pending.push(record);
    pendingBytes += record.byteLength;
  }
  flush();
  return frames;
};

export const decodeNodesProvided = (response: Uint8Array): number => {
  const payload = toBufferView(response);
  if (payload.byteLength !== 4) {
    throw new Error("Native MPF NodesProvided payload length is invalid");
  }
  return payload.readUInt32LE(0);
};

export const decodeDiagnostics = (response: Uint8Array) => {
  const payload = toBufferView(response);
  if (payload.byteLength !== HASH_BYTES + 7 * 8) {
    throw new Error("Native MPF diagnostics payload length is invalid");
  }
  return {
    durableRoot: payload.subarray(0, HASH_BYTES).toString("hex"),
    cachedNodes: readSafeU64(payload, 32, "diagnostic cached nodes"),
    cachedBytes: readSafeU64(payload, 40, "diagnostic cached bytes"),
    activeGenerations: readSafeU64(payload, 48, "diagnostic generations"),
    generatedNodes: readSafeU64(payload, 56, "diagnostic generated nodes"),
    generatedBytes: readSafeU64(payload, 64, "diagnostic generated bytes"),
    rssBytes: readSafeU64(payload, 72, "diagnostic VmRSS") * 1024,
    peakRssBytes: readSafeU64(payload, 80, "diagnostic VmHWM") * 1024,
  };
};
