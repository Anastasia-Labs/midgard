import { describe, expect, it } from "vitest";

import { daBlobId, decodeDaBlob, encodeDaBlob } from "../src/da-blob.blob.js";
import {
  DA_BLOB_CLOSE_INNER_BYTES,
  DA_BLOB_MAX_BYTES,
  DA_BLOB_MAX_INNER_BYTES,
} from "../src/da-blob.constants.js";
import { encodeDaEntryList } from "../src/da-blob.entries.js";
import {
  DaPayloadEnvelopeError,
  decodeDaPayloadEnvelope,
  wrapDaPayload,
} from "../src/da-payload-envelope.js";
import { projectDaPayloadSizes } from "../src/da-payload-sizing.js";
import {
  expectEntriesEqual,
  expectWireReason,
  prng,
  randomBytes,
  randomEntry,
  sameBytes,
} from "./da-blob.fixtures.js";

/** An entry list of exactly `size` bytes: one transaction of `size - 8`
 * bytes (list head, entry head, kind and a five-byte length head). */
const innerOfSize = (size: number, fill: (length: number) => Buffer) => {
  const inner = encodeDaEntryList([
    { kind: "transaction", tx: fill(size - 8) },
  ]);
  expect(inner.length).toBe(size);
  return inner;
};
const zeros = (length: number) => Buffer.alloc(length);

describe("DA blob", () => {
  it("decodes every blob it encodes back to the same entries", async () => {
    const next = prng(0x5eed);
    for (let round = 0; round < 40; round += 1) {
      const entries = Array.from({ length: next() % 40 }, () =>
        randomEntry(next, 2_000),
      );
      const blob = await encodeDaBlob(encodeDaEntryList(entries));
      expectEntriesEqual(await decodeDaBlob(blob), entries);
    }
  });

  it("writes a zstd envelope at level 1", async () => {
    const next = prng(3);
    const words = ["alpha", "beta", "gamma", "delta", "epsilon"];
    const inner = innerOfSize(200_000, (length) =>
      Buffer.from(
        Array.from({ length }, () => words[next() % words.length]!)
          .join(" ")
          .slice(0, length),
      ),
    );
    const blob = await encodeDaBlob(inner);
    expect(decodeDaPayloadEnvelope(blob).contentEncoding).toBe(1);
    expect(
      sameBytes(
        blob,
        await wrapDaPayload(inner, { mode: "zstd", zstdLevel: 1 }),
      ),
    ).toBe(true);
    expect(
      sameBytes(
        blob,
        await wrapDaPayload(inner, { mode: "zstd", zstdLevel: 3 }),
      ),
    ).toBe(false);
  });

  it("makes a valid blob of the empty entry list", async () => {
    const blob = await encodeDaBlob(encodeDaEntryList([]));
    expect(await decodeDaBlob(blob)).toEqual([]);
  });

  it("names a blob by the SHA-256 of its encoded bytes", () => {
    expect(daBlobId(Buffer.from("abc")).toString("hex")).toBe(
      "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
    );
  });

  describe("the close point", () => {
    it("is the most inner bytes whose zstd envelope is certain to fit", () => {
      expect(
        projectDaPayloadSizes(DA_BLOB_CLOSE_INNER_BYTES, "zstd")
          .storedBytesUpperBound,
      ).toBe(DA_BLOB_MAX_BYTES);
      expect(
        projectDaPayloadSizes(DA_BLOB_CLOSE_INNER_BYTES + 1, "zstd")
          .storedBytesUpperBound,
      ).toBe(DA_BLOB_MAX_BYTES + 1);
    });

    it("wraps incompressible entries at the close point inside the limit", async () => {
      const next = prng(7);
      const inner = innerOfSize(DA_BLOB_CLOSE_INNER_BYTES, (length) =>
        randomBytes(next, length),
      );
      const blob = await encodeDaBlob(inner);
      expect(blob.length).toBeLessThanOrEqual(DA_BLOB_MAX_BYTES);
      expect(blob.length).toBeGreaterThan(DA_BLOB_CLOSE_INNER_BYTES);
      expect(await decodeDaBlob(blob)).toHaveLength(1);
    });
  });

  describe("inner limit", () => {
    it("encodes and decodes an entry list of exactly the limit", async () => {
      const blob = await encodeDaBlob(
        innerOfSize(DA_BLOB_MAX_INNER_BYTES, zeros),
      );
      expect(await decodeDaBlob(blob)).toHaveLength(1);
    });

    it("refuses to encode one byte more", async () => {
      await expectWireReason(
        encodeDaBlob(innerOfSize(DA_BLOB_MAX_INNER_BYTES + 1, zeros)),
        "blob_inner_too_large",
      );
    });

    it("refuses to decode a blob that declares one byte more", async () => {
      const blob = await wrapDaPayload(
        innerOfSize(DA_BLOB_MAX_INNER_BYTES + 1, zeros),
        { mode: "zstd", zstdLevel: 1 },
      );
      expect(blob.length).toBeLessThan(DA_BLOB_MAX_BYTES);
      const error = await expectWireReason(
        decodeDaBlob(blob),
        "blob_inner_too_large",
      );
      expect(error.cause).toBeInstanceOf(DaPayloadEnvelopeError);
    });
  });

  describe("encoded limit", () => {
    // An identity envelope adds 47 bytes to an inner list this large.
    const identityBlob = (size: number) =>
      wrapDaPayload(innerOfSize(size - 47, zeros), { mode: "identity" });

    it("decodes a blob of exactly the limit", async () => {
      const blob = await identityBlob(DA_BLOB_MAX_BYTES);
      expect(blob.length).toBe(DA_BLOB_MAX_BYTES);
      expect(await decodeDaBlob(blob)).toHaveLength(1);
    });

    it("refuses to decode one byte more", async () => {
      const blob = await identityBlob(DA_BLOB_MAX_BYTES + 1);
      expect(blob.length).toBe(DA_BLOB_MAX_BYTES + 1);
      await expectWireReason(decodeDaBlob(blob), "blob_too_large");
    });

    it("refuses to encode incompressible entries that do not fit", async () => {
      const next = prng(11);
      const inner = innerOfSize(DA_BLOB_MAX_INNER_BYTES, (length) =>
        randomBytes(next, length),
      );
      await expectWireReason(encodeDaBlob(inner), "blob_too_large");
    });
  });

  it("reports an envelope refusal with the envelope's error as its cause", async () => {
    const blob = await encodeDaBlob(encodeDaEntryList([]));
    const tampered = Buffer.from(blob);
    // The inner SHA-256 sits after the array, version, encoding and length
    // heads and its own two-byte head.
    tampered[6] = (tampered[6] ?? 0) ^ 1;
    const error = await expectWireReason(
      decodeDaBlob(tampered),
      "blob_envelope",
    );
    expect((error.cause as DaPayloadEnvelopeError).reasonCode).toBe(
      "inner_hash_mismatch",
    );
    await expectWireReason(decodeDaBlob(Buffer.alloc(0)), "blob_envelope");
  });

  it("refuses a blob whose inner bytes are not an entry list", async () => {
    const blob = await wrapDaPayload(Buffer.from([0]), { mode: "zstd" });
    await expectWireReason(decodeDaBlob(blob), "malformed_cbor");
  });
});
