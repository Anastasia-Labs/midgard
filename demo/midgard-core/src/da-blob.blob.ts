import { createHash } from "node:crypto";

import {
  DA_BLOB_MAX_BYTES,
  DA_BLOB_MAX_INNER_BYTES,
  DA_BLOB_ZSTD_LEVEL,
} from "./da-blob.constants.js";
import { type DaEntry, decodeDaEntryList } from "./da-blob.entries.js";
import { DaWireError, failDaWire } from "./da-blob.errors.js";
import {
  DaPayloadEnvelopeError,
  unwrapDaPayload,
  wrapDaPayload,
} from "./da-payload-envelope.js";

const checkBlobSize = (blob: Uint8Array): void => {
  if (blob.length > DA_BLOB_MAX_BYTES) {
    failDaWire(
      "blob_too_large",
      `blob is ${blob.length.toString()} bytes, more than ${DA_BLOB_MAX_BYTES.toString()}`,
    );
  }
};

/**
 * Wraps an encoded entry list (the cutter's output, or `encodeDaEntryList`)
 * in the payload envelope at the sequencer's zstd level. The list itself is
 * not decoded again.
 */
export const encodeDaBlob = async (inner: Uint8Array): Promise<Buffer> => {
  if (inner.length > DA_BLOB_MAX_INNER_BYTES) {
    return failDaWire(
      "blob_inner_too_large",
      `entry list is ${inner.length.toString()} bytes, more than ${DA_BLOB_MAX_INNER_BYTES.toString()}`,
    );
  }
  const blob = await wrapDaPayload(inner, {
    mode: "zstd",
    zstdLevel: DA_BLOB_ZSTD_LEVEL,
  });
  checkBlobSize(blob);
  return blob;
};

/**
 * Decodes a blob into its entries. The encoded size is checked before
 * anything is read, and decompression stops at the inner limit.
 */
export const decodeDaBlob = async (blob: Uint8Array): Promise<DaEntry[]> => {
  checkBlobSize(blob);
  let inner: Buffer;
  try {
    ({ innerBytes: inner } = await unwrapDaPayload(blob, {
      maxPayloadBytes: DA_BLOB_MAX_INNER_BYTES,
    }));
  } catch (cause) {
    if (!(cause instanceof DaPayloadEnvelopeError)) {
      throw cause;
    }
    throw new DaWireError(
      cause.reasonCode === "declared_inner_too_large"
        ? "blob_inner_too_large"
        : "blob_envelope",
      cause.message,
      { cause },
    );
  }
  return decodeDaEntryList(inner);
};

/** A blob's id: the SHA-256 of its encoded bytes. */
export const daBlobId = (blob: Uint8Array): Buffer =>
  createHash("sha256").update(blob).digest();
