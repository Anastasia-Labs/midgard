import { describe, expect, it } from "vitest";

import { encodeCborBytes } from "../src/codec/cbor.js";
import { decodeDaBlob, encodeDaBlob } from "../src/da-blob.blob.js";
import {
  concatDaBlobs,
  encodeDaBlockBytes,
  splitDaBlockBytes,
} from "../src/da-blob.block-bytes.js";
import {
  DA_BLOB_MAX_BYTES,
  DA_BLOCK_MAX_BLOBS,
  DA_BLOCK_MAX_BYTES,
} from "../src/da-blob.constants.js";
import { encodeDaEntryList } from "../src/da-blob.entries.js";
import {
  expectWireReason,
  prng,
  randomBytes,
  randomEntry,
} from "./da-blob.fixtures.js";

/** One CBOR item of exactly `size` bytes (at least 65,541): a byte string
 * with a five-byte head. Splitting walks items and never decompresses, so
 * this stands in for a blob of that size. */
const itemOfSize = (size: number): Buffer => {
  const item = encodeCborBytes(Buffer.alloc(size - 5));
  expect(item.length).toBe(size);
  return item;
};
const tiny = Buffer.from([0x00]);

/** Buffer.equals per blob: deep equality walks bytes one at a time. */
const sameBlobs = (left: readonly Buffer[], right: readonly Buffer[]) =>
  left.length === right.length &&
  left.every((blob, i) => blob.equals(right[i]!));

describe("DA block bytes", () => {
  it("publishes a single empty list for a block without entries", async () => {
    const blobs = splitDaBlockBytes(await encodeDaBlockBytes([]));
    expect(blobs).toHaveLength(1);
    expect(await decodeDaBlob(blobs[0]!)).toEqual([]);
  });

  it("cuts a complete block before compression and preserves every entry in order", async () => {
    const entries = [1, 2, 3].map((byte) => ({
      kind: "transaction" as const,
      tx: Buffer.alloc(DA_BLOB_MAX_BYTES / 2, byte),
    }));
    const blobs = splitDaBlockBytes(await encodeDaBlockBytes(entries));
    expect(blobs).toHaveLength(3);
    for (const [index, blob] of blobs.entries()) {
      expect(blob.length).toBeLessThan(entries[index]!.tx.length);
      expect(
        encodeDaEntryList(await decodeDaBlob(blob)).equals(
          encodeDaEntryList([entries[index]!]),
        ),
      ).toBe(true);
    }
  });

  it("splits real blobs back out of their concatenation", async () => {
    const next = prng(42);
    const blobs = await Promise.all(
      Array.from({ length: 5 }, () =>
        encodeDaBlob(
          encodeDaEntryList(
            Array.from({ length: next() % 20 }, () => randomEntry(next, 500)),
          ),
        ),
      ),
    );
    const block = concatDaBlobs(blobs);
    expect(block.equals(Buffer.concat(blobs))).toBe(true);
    expect(sameBlobs(splitDaBlockBytes(block), blobs)).toBe(true);
  });

  it("returns split(concat(blobs)) = blobs over seeded random blob lists", () => {
    const next = prng(9);
    for (let round = 0; round < 200; round += 1) {
      const blobs = Array.from({ length: 1 + (next() % 40) }, () =>
        encodeCborBytes(randomBytes(next, next() % 3_000)),
      );
      expect(sameBlobs(splitDaBlockBytes(concatDaBlobs(blobs)), blobs)).toBe(
        true,
      );
    }
  });

  it("returns views into the block bytes, not copies", () => {
    const block = concatDaBlobs([tiny, itemOfSize(70_000)]);
    const [, second] = splitDaBlockBytes(block);
    expect(second?.buffer).toBe(block.buffer);
  });

  describe("blob count", () => {
    it("takes exactly the limit", () => {
      const blobs = Array.from({ length: DA_BLOCK_MAX_BLOBS }, () => tiny);
      expect(splitDaBlockBytes(concatDaBlobs(blobs))).toHaveLength(
        DA_BLOCK_MAX_BLOBS,
      );
    });

    it("refuses one more", async () => {
      const blobs = Array.from({ length: DA_BLOCK_MAX_BLOBS + 1 }, () => tiny);
      await expectWireReason(() => concatDaBlobs(blobs), "blob_count");
      await expectWireReason(
        () => splitDaBlockBytes(Buffer.concat(blobs)),
        "blob_count",
      );
    });

    it("refuses none", async () => {
      await expectWireReason(() => concatDaBlobs([]), "blob_count");
      await expectWireReason(
        () => splitDaBlockBytes(Buffer.alloc(0)),
        "blob_count",
      );
    });
  });

  describe("blob size", () => {
    it("takes a blob of exactly the limit", () => {
      const blob = itemOfSize(DA_BLOB_MAX_BYTES);
      expect(
        sameBlobs(splitDaBlockBytes(concatDaBlobs([tiny, blob])), [tiny, blob]),
      ).toBe(true);
    });

    it("refuses one byte more", async () => {
      const blob = itemOfSize(DA_BLOB_MAX_BYTES + 1);
      await expectWireReason(() => concatDaBlobs([blob]), "blob_too_large");
      await expectWireReason(
        () => splitDaBlockBytes(Buffer.concat([tiny, blob])),
        "blob_too_large",
      );
    });
  });

  describe("block size", () => {
    const fullBlob = itemOfSize(DA_BLOB_MAX_BYTES);
    const fullBlock = Array.from(
      { length: DA_BLOCK_MAX_BYTES / DA_BLOB_MAX_BYTES },
      () => fullBlob,
    );

    it("is 64 MiB", () => {
      expect(DA_BLOCK_MAX_BYTES).toBe(67_108_864);
    });

    it("takes exactly the limit", () => {
      const block = concatDaBlobs(fullBlock);
      expect(block.length).toBe(DA_BLOCK_MAX_BYTES);
      expect(splitDaBlockBytes(block)).toHaveLength(fullBlock.length);
    });

    it("refuses one byte more", async () => {
      await expectWireReason(
        () => concatDaBlobs([...fullBlock, tiny]),
        "block_too_large",
      );
      await expectWireReason(
        () => splitDaBlockBytes(Buffer.alloc(DA_BLOCK_MAX_BYTES + 1)),
        "block_too_large",
      );
    });
  });

  describe("refuses bytes that are not whole items", () => {
    it.each([
      [
        "a truncated last blob",
        Buffer.concat([tiny, Buffer.from([0x42, 0x01])]),
      ],
      ["an indefinite item", Buffer.from([0x5f, 0x41, 0x01, 0xff])],
      ["a non-minimal head", Buffer.from([0x18, 0x01])],
    ])("in the block: %s", async (_name, bytes) => {
      await expectWireReason(() => splitDaBlockBytes(bytes), "malformed_cbor");
    });

    it("in a blob given to concat", async () => {
      await expectWireReason(
        () => concatDaBlobs([Buffer.from([0x00, 0x00])]),
        "trailing_bytes",
      );
      await expectWireReason(
        () => concatDaBlobs([Buffer.from([0x42, 0x01])]),
        "malformed_cbor",
      );
      await expectWireReason(
        () => concatDaBlobs([Buffer.alloc(0)]),
        "malformed_cbor",
      );
    });
  });
});
