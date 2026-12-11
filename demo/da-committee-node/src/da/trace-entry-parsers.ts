import { readCborBytes, readCborInteger } from "@al-ft/midgard-core/codec/cbor";
import type * as SDK from "@al-ft/midgard-sdk/core";

export const L2_EVENT_KEY_PREFIX = "d87b9f5820";

export const L2_EVENT_KEY_SUFFIX = "ff";

export const L2_PHASE_CBOR = Buffer.from("d87b80", "hex");

const parseCanonicalL2EventKey = (
  keyHex: string,
):
  | { readonly fingerprint: string; readonly phase: SDK.TransitionPhase }
  | undefined =>
  keyHex.length === 76 &&
  keyHex.startsWith(L2_EVENT_KEY_PREFIX) &&
  keyHex.endsWith(L2_EVENT_KEY_SUFFIX)
    ? { fingerprint: keyHex, phase: "L2Transaction" }
    : undefined;

const bufferStartsWith = (
  bytes: Buffer,
  offset: number,
  expected: Uint8Array,
): boolean =>
  offset + expected.length <= bytes.length &&
  expected.every((value, index) => bytes[offset + index] === value);

const parseCanonicalInteger = (bytes: Buffer): bigint | undefined => {
  try {
    const decoded = readCborInteger(bytes, 0, "transition integer");
    return decoded.nextOffset === bytes.length ? decoded.value : undefined;
  } catch {
    return undefined;
  }
};

export const parseCanonicalL2TransitionStep = (
  keyHex: string,
  valueHex: string,
):
  | {
      readonly stepIndex: bigint;
      readonly schemaVersion: bigint;
      readonly eventKey: string;
      readonly phase: SDK.TransitionPhase;
      readonly preFeesCollected: bigint;
      readonly postFeesCollected: bigint;
    }
  | undefined => {
  const key = parseCanonicalInteger(Buffer.from(keyHex, "hex"));
  if (key === undefined) return undefined;
  try {
    const bytes = Buffer.from(valueHex, "hex");
    if (!bufferStartsWith(bytes, 0, Buffer.from("d8799f", "hex"))) {
      return undefined;
    }
    let offset = 3;
    const schema = readCborInteger(bytes, offset, "transition schema_version");
    offset = schema.nextOffset;
    const step = readCborInteger(bytes, offset, "transition step_index");
    offset = step.nextOffset;
    const eventStart = offset;
    if (!bufferStartsWith(bytes, offset, Buffer.from("d87b9f", "hex"))) {
      return undefined;
    }
    offset += 3;
    const txId = readCborBytes(bytes, offset, "transition event tx_id");
    if (txId.value.length !== 32) return undefined;
    offset = txId.nextOffset;
    if (bytes[offset] !== 0xff) return undefined;
    offset += 1;
    const eventKey = bytes.toString("hex", eventStart, offset);
    if (parseCanonicalL2EventKey(eventKey) === undefined) return undefined;
    if (!bufferStartsWith(bytes, offset, L2_PHASE_CBOR)) return undefined;
    offset += L2_PHASE_CBOR.length;
    const preRoot = readCborBytes(bytes, offset, "transition pre root");
    if (preRoot.value.length !== 32) return undefined;
    offset = preRoot.nextOffset;
    const postRoot = readCborBytes(bytes, offset, "transition post root");
    if (postRoot.value.length !== 32) return undefined;
    offset = postRoot.nextOffset;
    const preFees = readCborInteger(
      bytes,
      offset,
      "transition pre_fees_collected",
    );
    offset = preFees.nextOffset;
    const postFees = readCborInteger(
      bytes,
      offset,
      "transition post_fees_collected",
    );
    offset = postFees.nextOffset;
    if (bytes[offset] !== 0xff || offset + 1 !== bytes.length) {
      return undefined;
    }
    if (key !== step.value) return undefined;
    return {
      stepIndex: step.value,
      schemaVersion: schema.value,
      eventKey,
      phase: "L2Transaction",
      preFeesCollected: preFees.value,
      postFeesCollected: postFees.value,
    };
  } catch {
    return undefined;
  }
};

export const parseCanonicalL2EventToStep = (
  keyHex: string,
  valueHex: string,
):
  | {
      readonly eventKey: string;
      readonly stepIndex: bigint;
      readonly phase: SDK.TransitionPhase;
    }
  | undefined => {
  const event = parseCanonicalL2EventKey(keyHex);
  if (event === undefined) return undefined;
  try {
    const bytes = Buffer.from(valueHex, "hex");
    if (!bufferStartsWith(bytes, 0, Buffer.from("d8799f", "hex"))) {
      return undefined;
    }
    const step = readCborInteger(bytes, 3, "event_to_step step_index");
    if (!bufferStartsWith(bytes, step.nextOffset, L2_PHASE_CBOR)) {
      return undefined;
    }
    const end = step.nextOffset + L2_PHASE_CBOR.length;
    if (bytes[end] !== 0xff || end + 1 !== bytes.length) return undefined;
    return {
      eventKey: event.fingerprint,
      stepIndex: step.value,
      phase: event.phase,
    };
  } catch {
    return undefined;
  }
};
