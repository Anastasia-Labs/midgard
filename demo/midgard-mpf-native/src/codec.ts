import { timingSafeEqual } from "node:crypto";

import {
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_RPC_DIGEST_DOMAIN,
  NATIVE_MPF_RPC_MAGIC,
  NATIVE_MPF_RPC_SCHEMA,
  NativeMpfRequestRefused,
  type NativeMpfRpcFrame,
  NativeMpfRpcKind,
} from "./protocol.js";

const LENGTH_BYTES = 4;
const HEADER_BYTES = 36;
const DIGEST_BYTES = 32;
export const MIN_FRAME_BYTES = HEADER_BYTES + DIGEST_BYTES;
const RPC_DIGEST_DOMAIN_BYTES = Buffer.from(NATIVE_MPF_RPC_DIGEST_DOMAIN);

export type NativeMpfRpcDigest = (chunks: readonly Uint8Array[]) => Uint8Array;

export const toBufferView = (value: Uint8Array): Buffer =>
  Buffer.isBuffer(value)
    ? value
    : Buffer.from(value.buffer, value.byteOffset, value.byteLength);

export const readSafeU64 = (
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

const assertDigest = (value: Uint8Array): Buffer => {
  const digest = toBufferView(value);
  if (digest.byteLength !== DIGEST_BYTES) {
    throw new Error("Native MPF RPC digest must contain exactly 32 bytes");
  }
  return digest;
};

// Kinds 4 and 5 were schema 1's load messages and are not reused; kind 38 is unused.
const isKnownKind = (value: number): boolean =>
  Number.isSafeInteger(value) &&
  ((value >= Number(NativeMpfRpcKind.Hello) &&
    value <= Number(NativeMpfRpcKind.SetRoot)) ||
    (value >= Number(NativeMpfRpcKind.Ready) &&
      value <= Number(NativeMpfRpcKind.ApplyIncremental)) ||
    (value >= Number(NativeMpfRpcKind.ProveWitness) &&
      value <= Number(NativeMpfRpcKind.AdoptRootChunk)));

const assertKind: (value: number) => asserts value is NativeMpfRpcKind = (
  value,
) => {
  if (!isKnownKind(value)) {
    throw new Error(`Unknown native MPF RPC message kind ${value.toString()}`);
  }
};

const assertEpoch = (value: Uint8Array): Buffer => {
  const epoch = toBufferView(value);
  if (epoch.byteLength !== 16) {
    throw new Error("Native MPF RPC owner epoch must contain exactly 16 bytes");
  }
  return epoch;
};

export const encodeNativeMpfRpcFrame = (
  frame: NativeMpfRpcFrame,
  digest: NativeMpfRpcDigest,
  maxFrameBytes = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
): Buffer => {
  assertKind(frame.kind);
  const epoch = assertEpoch(frame.ownerEpoch);
  const payload = toBufferView(frame.payload);
  const frameBytes = HEADER_BYTES + payload.byteLength + DIGEST_BYTES;
  if (frameBytes > maxFrameBytes) {
    throw new NativeMpfRequestRefused(
      `Native MPF RPC frame exceeds cap: bytes=${frameBytes.toString()},cap=${maxFrameBytes.toString()}`,
    );
  }
  const output = Buffer.allocUnsafe(LENGTH_BYTES + frameBytes);
  output.writeUInt32LE(frameBytes, 0);
  output.write(NATIVE_MPF_RPC_MAGIC, 4, "ascii");
  output.writeUInt16LE(NATIVE_MPF_RPC_SCHEMA, 8);
  output.writeUInt16LE(frame.kind, 10);
  output.writeBigUInt64LE(frame.requestId, 12);
  epoch.copy(output, 20);
  output.writeUInt32LE(payload.byteLength, 36);
  payload.copy(output, 40);
  const bodyEnd = LENGTH_BYTES + HEADER_BYTES + payload.byteLength;
  assertDigest(
    digest([RPC_DIGEST_DOMAIN_BYTES, output.subarray(LENGTH_BYTES, bodyEnd)]),
  ).copy(output, bodyEnd);
  return output;
};

export class NativeMpfRpcFrameDecoder {
  private pendingChunks: Buffer[] = [];
  private pendingBytes = 0;

  public constructor(
    private readonly digest: NativeMpfRpcDigest,
    private readonly maxFrameBytes = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
  ) {}

  public push(chunk: Uint8Array): readonly NativeMpfRpcFrame[] {
    if (chunk.byteLength === 0) return [];
    const chunkView = toBufferView(chunk);
    const totalBytes = this.pendingBytes + chunkView.byteLength;
    if (totalBytes > this.maxFrameBytes + LENGTH_BYTES) {
      throw new Error("Native MPF RPC buffered partial frame exceeds cap");
    }
    if (this.pendingChunks.length === 0) {
      if (chunkView.byteLength < LENGTH_BYTES) {
        this.pendingChunks.push(Buffer.from(chunkView));
        this.pendingBytes = chunkView.byteLength;
        return [];
      }
      const firstFrameBytes = chunkView.readUInt32LE(0);
      if (
        firstFrameBytes < MIN_FRAME_BYTES ||
        firstFrameBytes > this.maxFrameBytes
      ) {
        throw new Error(
          `Invalid native MPF RPC frame length ${firstFrameBytes.toString()}`,
        );
      }
      if (LENGTH_BYTES + firstFrameBytes > chunkView.byteLength) {
        this.pendingChunks.push(Buffer.from(chunkView));
        this.pendingBytes = chunkView.byteLength;
        return [];
      }
    } else {
      this.pendingChunks.push(Buffer.from(chunkView));
      this.pendingBytes = totalBytes;
      if (totalBytes < LENGTH_BYTES) return [];
      const head =
        this.pendingChunks[0]!.byteLength >= LENGTH_BYTES
          ? this.pendingChunks[0]!
          : Buffer.concat(this.pendingChunks, totalBytes);
      const firstFrameBytes = head.readUInt32LE(0);
      if (
        firstFrameBytes < MIN_FRAME_BYTES ||
        firstFrameBytes > this.maxFrameBytes
      ) {
        throw new Error(
          `Invalid native MPF RPC frame length ${firstFrameBytes.toString()}`,
        );
      }
      if (LENGTH_BYTES + firstFrameBytes > totalBytes) return [];
    }
    const active =
      this.pendingChunks.length === 0
        ? chunkView
        : Buffer.concat(this.pendingChunks, this.pendingBytes);
    this.pendingChunks = [];
    this.pendingBytes = 0;
    const frames: NativeMpfRpcFrame[] = [];
    let offset = 0;
    while (active.byteLength - offset >= LENGTH_BYTES) {
      const frameBytes = active.readUInt32LE(offset);
      if (frameBytes < MIN_FRAME_BYTES || frameBytes > this.maxFrameBytes) {
        throw new Error(
          `Invalid native MPF RPC frame length ${frameBytes.toString()}`,
        );
      }
      const end = offset + LENGTH_BYTES + frameBytes;
      if (end > active.byteLength) break;
      const body = active.subarray(offset + LENGTH_BYTES, end);
      if (body.subarray(0, 4).toString("ascii") !== NATIVE_MPF_RPC_MAGIC) {
        throw new Error("Invalid native MPF RPC frame magic");
      }
      if (body.readUInt16LE(4) !== NATIVE_MPF_RPC_SCHEMA) {
        throw new Error("Unsupported native MPF RPC schema");
      }
      const kind = body.readUInt16LE(6);
      assertKind(kind);
      const payloadBytes = body.readUInt32LE(32);
      if (HEADER_BYTES + payloadBytes + DIGEST_BYTES !== frameBytes) {
        throw new Error("Native MPF RPC payload length does not match frame");
      }
      const digestOffset = HEADER_BYTES + payloadBytes;
      const expected = assertDigest(
        this.digest([RPC_DIGEST_DOMAIN_BYTES, body.subarray(0, digestOffset)]),
      );
      const actual = body.subarray(digestOffset);
      if (!timingSafeEqual(actual, expected)) {
        throw new Error("Native MPF RPC frame digest mismatch");
      }
      frames.push({
        schema: NATIVE_MPF_RPC_SCHEMA,
        kind,
        requestId: body.readBigUInt64LE(8),
        ownerEpoch: Buffer.from(body.subarray(16, 32)),
        payload: Buffer.from(body.subarray(HEADER_BYTES, digestOffset)),
      });
      offset = end;
    }
    if (offset < active.byteLength) {
      const tail = Buffer.from(active.subarray(offset));
      this.pendingChunks = [tail];
      this.pendingBytes = tail.byteLength;
    }
    return frames;
  }

  public finish(): void {
    if (this.pendingBytes !== 0) {
      throw new Error("Native MPF RPC stream ended with a truncated frame");
    }
  }
}
