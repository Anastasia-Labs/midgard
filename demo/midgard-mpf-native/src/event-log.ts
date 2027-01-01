import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";

import {
  assertNativeMpfHashHex,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
} from "./protocol.js";
import type { NativeMpfEventOp } from "./types.js";

export const EVENT_LOG_HEADER_BYTES = 92;
export const EVENT_LOG_MAX_BYTES = 512 * 1024 * 1024;

export const EVENT_LOG_DIGEST_DOMAIN = Buffer.from(
  "MIDGARD-MPF-ARCH-G-EVENT-LOG-V1",
);
export const EVENT_STREAM_DIGEST_DOMAIN = Buffer.from(
  "MIDGARD-MPF-ARCH-G-EVENTS-V1",
);
export const PROMOTION_DIGEST_DOMAIN = Buffer.from(
  "MIDGARD-MPF-OWNER-PROMOTION-V1",
);

export const encodeNativeMpfEventLog = (
  baseRoot: string,
  events: readonly (readonly NativeMpfEventOp[])[],
  prefix?: Uint8Array,
): Buffer => {
  assertNativeMpfHashHex(baseRoot, "baseRoot");
  if (events.length > NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents) {
    throw new Error("Native MPF event count exceeds cap");
  }
  let opCount = 0;
  let bodyBytes = 0;
  for (const event of events) {
    opCount += event.length;
    bodyBytes += 4;
    for (const op of event) {
      bodyBytes +=
        7 +
        op.key.byteLength +
        (op.type === "insert" ? op.value.byteLength : 0);
    }
  }
  if (opCount > NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps) {
    throw new Error("Native MPF operation count exceeds cap");
  }
  const prefixBytes = prefix?.byteLength ?? 0;
  const output = Buffer.allocUnsafe(
    prefixBytes + EVENT_LOG_HEADER_BYTES + bodyBytes,
  );
  if (prefix !== undefined && prefixBytes > 0) {
    output.set(prefix, 0);
  }
  const headerStart = prefixBytes;
  output.write("MEGO", headerStart, "ascii");
  output.writeUInt16LE(1, headerStart + 4);
  output.writeUInt16LE(0, headerStart + 6);
  output.writeUInt32LE(events.length, headerStart + 8);
  output.writeUInt32LE(opCount, headerStart + 12);
  output.writeUInt32LE(
    NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents,
    headerStart + 16,
  );
  output.writeUInt32LE(NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps, headerStart + 20);
  output.writeUInt32LE(EVENT_LOG_MAX_BYTES, headerStart + 24);
  output.write(baseRoot, headerStart + 28, 32, "hex");
  let offset = headerStart + EVENT_LOG_HEADER_BYTES;
  for (const event of events) {
    output.writeUInt32LE(event.length, offset);
    offset += 4;
    for (const op of event) {
      const valueBytes = op.type === "insert" ? op.value.byteLength : 0;
      output[offset++] = op.type === "insert" ? 1 : 2;
      output.writeUInt16LE(op.key.byteLength, offset);
      offset += 2;
      output.writeUInt32LE(valueBytes, offset);
      offset += 4;
      output.set(op.key, offset);
      offset += op.key.byteLength;
      if (op.type === "insert" && valueBytes > 0) {
        output.set(op.value, offset);
        offset += valueBytes;
      }
    }
  }
  midgardBlake2b256([
    EVENT_STREAM_DIGEST_DOMAIN,
    output.subarray(headerStart + 8, headerStart + 28),
    output.subarray(headerStart + 28, headerStart + 60),
    output.subarray(headerStart + EVENT_LOG_HEADER_BYTES),
  ]).copy(output, headerStart + 60);
  return output;
};
