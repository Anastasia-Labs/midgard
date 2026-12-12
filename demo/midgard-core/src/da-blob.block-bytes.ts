import { skipCborItem } from "./codec/cbor.js";
import { encodeDaBlob } from "./da-blob.blob.js";
import {
  DA_BLOB_MAX_BYTES,
  DA_BLOCK_MAX_BLOBS,
  DA_BLOCK_MAX_BYTES,
} from "./da-blob.constants.js";
import { DaBlobCutter } from "./da-blob.cutter.js";
import { type DaEntry, encodeDaEntry } from "./da-blob.entries.js";
import { failDaWire, readDaWire } from "./da-blob.errors.js";

const checkBlockBytes = (length: number): void => {
  if (length > DA_BLOCK_MAX_BYTES) {
    failDaWire(
      "block_too_large",
      `block bytes ${length.toString()} exceed ${DA_BLOCK_MAX_BYTES.toString()}`,
    );
  }
};

const checkBlobCount = (count: number): void => {
  if (count < 1 || count > DA_BLOCK_MAX_BLOBS) {
    failDaWire(
      "blob_count",
      `a block lists 1 to ${DA_BLOCK_MAX_BLOBS.toString()} blobs, not ${count.toString()}`,
    );
  }
};

/** End of the one CBOR item that starts at `offset`, which must be a blob no
 * larger than DA_BLOB_MAX_BYTES. The item is walked, not decompressed. */
const blobEnd = (bytes: Uint8Array, offset: number): number => {
  const { end } = readDaWire(() => skipCborItem(bytes, offset));
  if (end - offset > DA_BLOB_MAX_BYTES) {
    failDaWire(
      "blob_too_large",
      `blob at offset ${offset.toString()} is ${(end - offset).toString()} bytes, more than ${DA_BLOB_MAX_BYTES.toString()}`,
    );
  }
  return end;
};

/** A block's committed bytes: its blobs, concatenated in order. */
export const concatDaBlobs = (blobs: readonly Uint8Array[]): Buffer => {
  checkBlobCount(blobs.length);
  let total = 0;
  for (const blob of blobs) {
    if (blobEnd(blob, 0) !== blob.length) {
      failDaWire("trailing_bytes", "a blob must be exactly one CBOR item");
    }
    total += blob.length;
  }
  checkBlockBytes(total);
  return Buffer.concat(blobs, total);
};

/**
 * Splits a block's committed bytes back into its blobs, one CBOR item at a
 * time. The blobs are views into `blockBytes`.
 */
export const splitDaBlockBytes = (blockBytes: Uint8Array): Buffer[] => {
  checkBlockBytes(blockBytes.length);
  const bytes = Buffer.isBuffer(blockBytes)
    ? blockBytes
    : Buffer.from(
        blockBytes.buffer,
        blockBytes.byteOffset,
        blockBytes.byteLength,
      );
  const blobs: Buffer[] = [];
  let offset = 0;
  while (offset < bytes.length) {
    checkBlobCount(blobs.length + 1);
    const end = blobEnd(bytes, offset);
    blobs.push(bytes.subarray(offset, end));
    offset = end;
  }
  checkBlobCount(blobs.length);
  return blobs;
};

/** Cut a complete block before publication. Empty blocks carry one empty list. */
export function* cutDaEntryLists(
  entries: Iterable<DaEntry>,
): Generator<Buffer> {
  const cutter = new DaBlobCutter();
  for (const entry of entries) {
    const closed = cutter.append(encodeDaEntry(entry));
    if (closed !== undefined) yield closed.inner;
  }
  yield cutter.closeOrEmpty().inner;
}

/** The block bytes for backends that publish a complete block at seal. */
export const encodeDaBlockBytes = async (
  entries: Iterable<DaEntry>,
): Promise<Buffer> => {
  const lists = Array.from(cutDaEntryLists(entries));
  return concatDaBlobs(await Promise.all(lists.map(encodeDaBlob)));
};
