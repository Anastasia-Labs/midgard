import { describe, expect, it } from "vitest";

import {
  encodeCborArrayRaw,
  encodeCborBytes,
  encodeCborUnsigned,
} from "../src/codec/cbor.js";
import {
  DA_BLOB_MAX_BYTES,
  DA_BLOB_OFFER_MAX_BLOBS,
  DA_BLOCK_MAX_BLOBS,
  DA_BLOCK_MAX_BYTES,
  DA_GOSSIP_MESSAGE_MAX_BYTES,
} from "../src/da-blob.constants.js";
import {
  type DaBlobOffer,
  type DaBlobRef,
  type DaBlockAttestation,
  type DaBlockManifest,
  decodeDaBlobOffer,
  decodeDaBlockAttestation,
  decodeDaBlockManifest,
  encodeDaBlobOffer,
  encodeDaBlockAttestation,
  encodeDaBlockManifest,
} from "../src/da-messages.gossip.js";
import { expectWireReason, prng, randomBytes } from "./da-blob.fixtures.js";

const fingerprint = Buffer.alloc(28, 0xfa);
const id = (n: number) => {
  const blobId = Buffer.alloc(32);
  blobId.writeUInt32BE(n, 0);
  return blobId;
};
const refs = (count: number, byteLength = 1_000): DaBlobRef[] =>
  Array.from({ length: count }, (_, n) => ({ blobId: id(n), byteLength }));
const offer = (blobs: DaBlobRef[]): DaBlobOffer => ({
  deploymentFingerprint: fingerprint,
  blobs,
});
const manifest = (
  blobs: DaBlobRef[],
  header: Uint8Array = Buffer.alloc(300, 0x11),
): DaBlockManifest => ({ deploymentFingerprint: fingerprint, header, blobs });
const attestation = (
  overrides: Partial<DaBlockAttestation> = {},
): DaBlockAttestation => ({
  headerHash: Buffer.alloc(28, 0x22),
  signerIndex: 3,
  signature: Buffer.alloc(64, 0x33),
  ...overrides,
});

/** Encodes `[version, fingerprint, ...fields]` by hand, for bytes the
 * encoders refuse to write. */
const raw = (...items: Buffer[]) => encodeCborArrayRaw(items);
const uint = (n: number) => encodeCborUnsigned(BigInt(n));
const bytes = (value: Uint8Array) => encodeCborBytes(value);
const rawRefs = (list: readonly DaBlobRef[]) =>
  raw(...list.map((ref) => raw(bytes(ref.blobId), uint(ref.byteLength))));

describe("DA gossip messages", () => {
  it("pins the offer's wire layout", () => {
    const encoded = encodeDaBlobOffer(offer(refs(1, 5)));
    expect(encoded.toString("hex")).toBe(
      "83" +
        "01" +
        "581c" +
        "fa".repeat(28) +
        "81" +
        "82" +
        "5820" +
        "00".repeat(32) +
        "05",
    );
  });

  it("round-trips offers, manifests and attestations over seeded inputs", () => {
    const next = prng(77);
    for (let round = 0; round < 100; round += 1) {
      const blobs = Array.from({ length: 1 + (next() % 50) }, () => ({
        blobId: randomBytes(next, 32),
        byteLength: 1 + (next() % DA_BLOB_MAX_BYTES),
      }));
      const o = offer(blobs);
      expect(decodeDaBlobOffer(encodeDaBlobOffer(o))).toEqual(o);
      const m = manifest(blobs, randomBytes(next, next() % 2_000));
      expect(decodeDaBlockManifest(encodeDaBlockManifest(m))).toEqual(m);
      const a = attestation({
        headerHash: randomBytes(next, 28),
        signerIndex: next() % 256,
        signature: randomBytes(next, 64),
      });
      expect(decodeDaBlockAttestation(encodeDaBlockAttestation(a))).toEqual(a);
    }
  });

  describe("offer", () => {
    it("takes the most blobs at the largest lengths inside one gossip message", () => {
      const largest = offer(refs(DA_BLOB_OFFER_MAX_BLOBS, DA_BLOB_MAX_BYTES));
      const encoded = encodeDaBlobOffer(largest);
      expect(encoded.length).toBeLessThanOrEqual(DA_GOSSIP_MESSAGE_MAX_BYTES);
      expect(decodeDaBlobOffer(encoded)).toEqual(largest);
    });

    it("refuses one blob more, and none", async () => {
      const over = offer(refs(DA_BLOB_OFFER_MAX_BLOBS + 1));
      await expectWireReason(() => encodeDaBlobOffer(over), "blob_count");
      const overBytes = raw(uint(1), bytes(fingerprint), rawRefs(over.blobs));
      await expectWireReason(() => decodeDaBlobOffer(overBytes), "blob_count");
      await expectWireReason(() => encodeDaBlobOffer(offer([])), "blob_count");
    });

    it("refuses a message over the gossip limit before reading it", async () => {
      await expectWireReason(
        () => decodeDaBlobOffer(Buffer.alloc(DA_GOSSIP_MESSAGE_MAX_BYTES + 1)),
        "gossip_message_too_large",
      );
    });
  });

  describe("manifest", () => {
    it("takes exactly the most blobs", () => {
      const m = manifest(refs(DA_BLOCK_MAX_BLOBS));
      expect(decodeDaBlockManifest(encodeDaBlockManifest(m))).toEqual(m);
    });

    it("refuses one blob more, and none", async () => {
      const over = manifest(refs(DA_BLOCK_MAX_BLOBS + 1));
      await expectWireReason(() => encodeDaBlockManifest(over), "blob_count");
      const overBytes = raw(
        uint(1),
        bytes(fingerprint),
        bytes(over.header),
        rawRefs(over.blobs),
      );
      await expectWireReason(
        () => decodeDaBlockManifest(overBytes),
        "blob_count",
      );
      await expectWireReason(
        () => encodeDaBlockManifest(manifest([])),
        "blob_count",
      );
    });

    it("refuses a blob named twice", async () => {
      const twice = manifest([...refs(3), refs(1)[0]!]);
      await expectWireReason(
        () => encodeDaBlockManifest(twice),
        "duplicate_blob",
      );
      const twiceBytes = raw(
        uint(1),
        bytes(fingerprint),
        bytes(twice.header),
        rawRefs(twice.blobs),
      );
      await expectWireReason(
        () => decodeDaBlockManifest(twiceBytes),
        "duplicate_blob",
      );
    });

    it("takes blob lengths 1 and the blob limit, and refuses 0 and one more", async () => {
      const m = manifest([
        { blobId: id(0), byteLength: 1 },
        { blobId: id(1), byteLength: DA_BLOB_MAX_BYTES },
      ]);
      expect(decodeDaBlockManifest(encodeDaBlockManifest(m))).toEqual(m);
      for (const byteLength of [0, DA_BLOB_MAX_BYTES + 1]) {
        const bad = manifest([{ blobId: id(0), byteLength }]);
        await expectWireReason(() => encodeDaBlockManifest(bad), "blob_length");
        await expectWireReason(
          () => encodeDaBlobOffer(offer([...bad.blobs])),
          "blob_length",
        );
        const badBytes = raw(
          uint(1),
          bytes(fingerprint),
          bytes(bad.header),
          rawRefs(bad.blobs),
        );
        await expectWireReason(
          () => decodeDaBlockManifest(badBytes),
          "blob_length",
        );
      }
    });

    it("takes blobs totalling exactly the block limit and refuses one byte more", async () => {
      const count = DA_BLOCK_MAX_BYTES / DA_BLOB_MAX_BYTES;
      const full = manifest(refs(count, DA_BLOB_MAX_BYTES));
      expect(decodeDaBlockManifest(encodeDaBlockManifest(full))).toEqual(full);
      const over = manifest([
        ...full.blobs,
        { blobId: id(count), byteLength: 1 },
      ]);
      await expectWireReason(
        () => encodeDaBlockManifest(over),
        "block_too_large",
      );
      const overBytes = raw(
        uint(1),
        bytes(fingerprint),
        bytes(over.header),
        rawRefs(over.blobs),
      );
      await expectWireReason(
        () => decodeDaBlockManifest(overBytes),
        "block_too_large",
      );
    });

    it("fits one gossip message exactly at the limit and refuses one byte more, on encode and on decode", async () => {
      const blobs = refs(DA_BLOCK_MAX_BLOBS, DA_BLOB_MAX_BYTES / 4);
      const withoutHeader = encodeDaBlockManifest(
        manifest(blobs, Buffer.alloc(0)),
      );
      // A header of 256 to 65,535 bytes takes a three-byte head where the
      // empty header took one.
      const header = Buffer.alloc(
        DA_GOSSIP_MESSAGE_MAX_BYTES - withoutHeader.length - 2,
      );
      const atLimit = encodeDaBlockManifest(manifest(blobs, header));
      expect(atLimit.length).toBe(DA_GOSSIP_MESSAGE_MAX_BYTES);
      expect(decodeDaBlockManifest(atLimit).header).toEqual(header);

      const longer = manifest(blobs, Buffer.alloc(header.length + 1));
      await expectWireReason(
        () => encodeDaBlockManifest(longer),
        "gossip_message_too_large",
      );
      const longerBytes = raw(
        uint(1),
        bytes(fingerprint),
        bytes(longer.header),
        rawRefs(blobs),
      );
      expect(longerBytes.length).toBe(DA_GOSSIP_MESSAGE_MAX_BYTES + 1);
      await expectWireReason(
        () => decodeDaBlockManifest(longerBytes),
        "gossip_message_too_large",
      );
    });
  });

  describe("attestation", () => {
    it("takes signer index 255 and refuses 256", async () => {
      const top = attestation({ signerIndex: 255 });
      expect(decodeDaBlockAttestation(encodeDaBlockAttestation(top))).toEqual(
        top,
      );
      await expectWireReason(
        () => encodeDaBlockAttestation(attestation({ signerIndex: 256 })),
        "signer_index",
      );
      const overBytes = raw(
        bytes(Buffer.alloc(28)),
        uint(256),
        bytes(Buffer.alloc(64)),
      );
      await expectWireReason(
        () => decodeDaBlockAttestation(overBytes),
        "signer_index",
      );
    });

    it.each([
      ["a 63-byte signature", { signature: Buffer.alloc(63) }],
      ["a 65-byte signature", { signature: Buffer.alloc(65) }],
      ["a 27-byte header hash", { headerHash: Buffer.alloc(27) }],
      ["a 29-byte header hash", { headerHash: Buffer.alloc(29) }],
    ])("refuses %s", async (_name, overrides) => {
      const bad = attestation(overrides);
      await expectWireReason(
        () => encodeDaBlockAttestation(bad),
        "field_length",
      );
      const badBytes = raw(
        bytes(bad.headerHash),
        uint(bad.signerIndex),
        bytes(bad.signature),
      );
      await expectWireReason(
        () => decodeDaBlockAttestation(badBytes),
        "field_length",
      );
    });
  });

  describe("refuses malformed messages", () => {
    const valid = encodeDaBlobOffer(offer(refs(2)));
    const blobList = rawRefs(refs(2));

    it.each([
      [
        "version 0",
        raw(uint(0), bytes(fingerprint), blobList),
        "wrong_version",
      ],
      [
        "version 2",
        raw(uint(2), bytes(fingerprint), blobList),
        "wrong_version",
      ],
      ["two items", raw(uint(1), bytes(fingerprint)), "wrong_item_count"],
      [
        "a blob reference of three items",
        raw(
          uint(1),
          bytes(fingerprint),
          raw(raw(bytes(id(0)), uint(5), uint(5))),
        ),
        "wrong_item_count",
      ],
      [
        "a 27-byte fingerprint",
        raw(uint(1), bytes(Buffer.alloc(27)), blobList),
        "field_length",
      ],
      [
        "a 31-byte blob id",
        raw(
          uint(1),
          bytes(fingerprint),
          raw(raw(bytes(Buffer.alloc(31)), uint(5))),
        ),
        "field_length",
      ],
      [
        "trailing bytes",
        Buffer.concat([valid, Buffer.from([0])]),
        "trailing_bytes",
      ],
      [
        "a truncated message",
        valid.subarray(0, valid.length - 1),
        "malformed_cbor",
      ],
      [
        "a non-minimal version",
        Buffer.concat([Buffer.from([0x83, 0x18, 0x01]), valid.subarray(2)]),
        "malformed_cbor",
      ],
      [
        "an indefinite array",
        Buffer.from([0x9f, 0x01, 0xff]),
        "malformed_cbor",
      ],
    ] as const)("an offer with %s", async (_name, encoded, reason) => {
      await expectWireReason(() => decodeDaBlobOffer(encoded), reason);
    });

    it("accepts the valid offer these cases are cut from", () => {
      expect(decodeDaBlobOffer(valid).blobs).toHaveLength(2);
    });
  });
});
