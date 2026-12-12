import { readCborArrayHeader } from "./codec/cbor.js";
import { DA_GOSSIP_MESSAGE_MAX_BYTES } from "./da-blob.constants.js";
import { failDaWire } from "./da-blob.errors.js";

export const checkFieldLength = (
  bytes: Uint8Array,
  length: number,
  field: string,
): void => {
  if (bytes.length !== length) {
    failDaWire(
      "field_length",
      `${field} is ${bytes.length.toString()} bytes, expected ${length.toString()}`,
    );
  }
};

/** A fixed-length field as a copy that does not hold the frame it came in. */
export const fixedField = (
  bytes: Uint8Array,
  length: number,
  field: string,
): Buffer => {
  checkFieldLength(bytes, length, field);
  return Buffer.from(bytes);
};

export const checkGossipSize = (bytes: Uint8Array, what: string): void => {
  if (bytes.length > DA_GOSSIP_MESSAGE_MAX_BYTES) {
    failDaWire(
      "gossip_message_too_large",
      `${what} is ${bytes.length.toString()} bytes, more than ${DA_GOSSIP_MESSAGE_MAX_BYTES.toString()}`,
    );
  }
};

/** Reads an array head that must have exactly `count` items. */
export const readTuple = (
  bytes: Uint8Array,
  offset: number,
  count: number,
  what: string,
): number => {
  const head = readCborArrayHeader(bytes, offset, what);
  if (head.length !== count) {
    failDaWire(
      "wrong_item_count",
      `${what} has ${head.length.toString()} items, expected ${count.toString()}`,
    );
  }
  return head.nextOffset;
};

export const expectEnd = (
  bytes: Uint8Array,
  offset: number,
  what: string,
): void => {
  if (offset !== bytes.length) {
    failDaWire(
      "trailing_bytes",
      `${what} ends at ${offset.toString()} of ${bytes.length.toString()} bytes`,
    );
  }
};
