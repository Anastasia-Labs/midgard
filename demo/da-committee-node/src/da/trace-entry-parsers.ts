import {
  readCborBytesHeader,
  readCborInteger,
} from "@al-ft/midgard-core/codec/cbor";

const RECORD = Buffer.from("d8799f", "hex");
const L2_PHASE = Buffer.from("d87b80", "hex");
// Constructor 2, indefinite list, canonical 32-byte transaction id, break.
const L2_EVENT_PREFIX = Buffer.from("d87b9f5820", "hex");
const L2_EVENT_BYTES = L2_EVENT_PREFIX.length + 32 + 1;

const startsAt = (bytes: Buffer, offset: number, prefix: Buffer): boolean => {
  for (let i = 0; i < prefix.length; i++) {
    if (bytes[offset + i] !== prefix[i]) return false;
  }
  return true;
};

const l2EventAt = (bytes: Buffer, offset: number): boolean =>
  startsAt(bytes, offset, L2_EVENT_PREFIX) &&
  bytes[offset + L2_EVENT_BYTES - 1] === 0xff;

/** Validate directly on the leaf buffers. Other phases and encodings go
 * through the full schema decoder and canonical round trip. */
export const parseCanonicalL2TransitionStep = (
  key: Buffer,
  bytes: Buffer,
):
  | { readonly stepIndex: bigint; readonly schemaVersion: bigint }
  | undefined => {
  if (!startsAt(bytes, 0, RECORD)) return undefined;
  try {
    const index = readCborInteger(key, 0, "transition integer");
    if (index.nextOffset !== key.length) return undefined;
    const schema = readCborInteger(
      bytes,
      RECORD.length,
      "transition schema_version",
    );
    const step = readCborInteger(
      bytes,
      schema.nextOffset,
      "transition step_index",
    );
    if (index.value !== step.value || !l2EventAt(bytes, step.nextOffset)) {
      return undefined;
    }
    let offset = step.nextOffset + L2_EVENT_BYTES;
    if (!startsAt(bytes, offset, L2_PHASE)) return undefined;
    offset += L2_PHASE.length;
    // Only the root lengths are needed. The next field must start after
    // all 32 bytes, so a truncated root also fails the following read.
    const preRoot = readCborBytesHeader(bytes, offset, "transition pre root");
    if (preRoot.length !== 32) return undefined;
    const postRoot = readCborBytesHeader(
      bytes,
      preRoot.nextOffset + preRoot.length,
      "transition post root",
    );
    if (postRoot.length !== 32) return undefined;
    const preFees = readCborInteger(
      bytes,
      postRoot.nextOffset + postRoot.length,
      "transition pre_fees_collected",
    );
    const postFees = readCborInteger(
      bytes,
      preFees.nextOffset,
      "transition post_fees_collected",
    );
    if (
      bytes[postFees.nextOffset] !== 0xff ||
      postFees.nextOffset + 1 !== bytes.length
    ) {
      return undefined;
    }
    return { stepIndex: step.value, schemaVersion: schema.value };
  } catch {
    return undefined;
  }
};

export const isCanonicalL2EventToStep = (
  key: Buffer,
  bytes: Buffer,
): boolean => {
  if (
    key.length !== L2_EVENT_BYTES ||
    !l2EventAt(key, 0) ||
    !startsAt(bytes, 0, RECORD)
  ) {
    return false;
  }
  try {
    const step = readCborInteger(
      bytes,
      RECORD.length,
      "event_to_step step_index",
    );
    const end = step.nextOffset + L2_PHASE.length;
    return (
      startsAt(bytes, step.nextOffset, L2_PHASE) &&
      bytes[end] === 0xff &&
      end + 1 === bytes.length
    );
  } catch {
    return false;
  }
};
