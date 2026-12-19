import { randomBytes } from "node:crypto";

import { describe, expect, it } from "vitest";

import {
  DA_BLOB_CLOSE_INNER_BYTES,
  DA_BLOCK_MAX_BLOBS,
  DA_BLOCK_MAX_BYTES,
} from "../src/da-blob.constants.js";
import { compressDaPayloadZstd } from "../src/da-compression.js";
import { wrapDaPayload } from "../src/da-payload-envelope.js";
import {
  canonicalCborArgumentSize,
  canonicalCborByteStringSize,
  daPayloadEnvelopeEncodedSize,
  daPayloadFramePressureStage,
  maxDaBlockEntryBytes,
  zstdCompressBound,
} from "../src/da-payload-sizing.js";

describe("DA V1 payload sizing", () => {
  it("stages measured entry bytes at each pressure boundary", () => {
    const limit = maxDaBlockEntryBytes();
    for (const [stage, previous] of [
      [50, 0],
      [75, 50],
      [90, 75],
    ] as const) {
      const boundary = Math.ceil((limit * stage) / 100);
      expect(daPayloadFramePressureStage(boundary - 1, limit)).toBe(previous);
      expect(daPayloadFramePressureStage(boundary, limit)).toBe(stage);
    }
    expect(daPayloadFramePressureStage(limit, limit)).toBe(90);
    expect(daPayloadFramePressureStage(limit + 1, limit)).toBe(90);
  });

  it("matches canonical CBOR argument and byte-string boundaries", () => {
    const cases = [
      [0, 1],
      [23, 1],
      [24, 2],
      [0xff, 2],
      [0x100, 3],
      [0xffff, 3],
      [0x1_0000, 5],
      [0xffff_ffff, 5],
      [0x1_0000_0000, 9],
    ] as const;
    for (const [value, expected] of cases) {
      expect(canonicalCborArgumentSize(value)).toBe(expected);
      expect(canonicalCborByteStringSize(value)).toBe(value + expected);
    }
  });

  it("matches actual envelope encoding", async () => {
    for (const innerLength of [1, 23, 24, 255, 256, 65_535, 65_536]) {
      const inner = Buffer.alloc(innerLength, 0x5a);
      const identity = await wrapDaPayload(inner, { mode: "identity" });
      expect(identity.length).toBe(
        daPayloadEnvelopeEncodedSize({
          innerBytes: innerLength,
          bodyBytes: innerLength,
        }),
      );
    }
  });

  it("uses the standard zstd worst-case bound", async () => {
    for (const length of [1, 1024, 128 * 1024, 1024 * 1024]) {
      const input = randomBytes(length);
      const compressed = await compressDaPayloadZstd(input, 3);
      expect(compressed.length).toBeLessThanOrEqual(zstdCompressBound(length));
    }
  });

  it("keeps the sum of worst-case marked and full blobs within the available bytes", () => {
    for (const [limit, count] of [
      [DA_BLOCK_MAX_BYTES, DA_BLOCK_MAX_BLOBS],
      [512 * 1024, 1],
    ] as const) {
      let remaining = maxDaBlockEntryBytes(limit);
      expect(remaining).toBeGreaterThan(limit * 0.99);
      let wireBytes = 0;
      for (let index = 0; index < count; index++) {
        const bytes = Math.min(
          remaining - (count - index - 1),
          DA_BLOB_CLOSE_INNER_BYTES - 5,
        );
        remaining -= bytes;
        const innerBytes = bytes + 5;
        wireBytes += daPayloadEnvelopeEncodedSize({
          innerBytes,
          bodyBytes: zstdCompressBound(innerBytes),
        });
      }
      expect(remaining).toBe(0);
      expect(wireBytes).toBeLessThanOrEqual(limit);
    }
  });
});
