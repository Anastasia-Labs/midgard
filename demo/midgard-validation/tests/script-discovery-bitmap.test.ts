import { decodeSingleCbor } from "@al-ft/midgard-core/codec/cbor";
import { describe, expect, it } from "vitest";

import {
  encodeScriptDiscoveryBitmap,
  encodeScriptDiscoveryControlCbor,
} from "../src/validation-machine/control-encoding.js";

describe("script discovery bitmap wire", () => {
  it.each([
    0n,
    6n,
    (1n << 64n) - 1n,
    1n << 64n,
    (1n << 1092n) - 1n,
    (1n << 16384n) - 1n,
  ])("round trips the canonical bounded bitmap %s", (bitmap) => {
    const encoded = encodeScriptDiscoveryBitmap(bitmap);
    expect(
      encoded.length === 0 ? 0n : BigInt(`0x${encoded.toString("hex")}`),
    ).toBe(bitmap);
    const wire = encodeScriptDiscoveryControlCbor({
      purposeCursor: 0,
      sourceCursor: 0,
      redeemerCursor: 0,
      currentPurposeKind: -1,
      currentPurposeIndex: -1n,
      currentScriptHash: Buffer.alloc(0),
      currentSubject: Buffer.alloc(0),
      matchedSourceIndex: -1,
      matchedLanguageTag: -1,
      matchedSourceLeaf: Buffer.alloc(0),
      usedInlineBitmap: bitmap,
      usedRedeemerBitmap: bitmap,
      redeemerItemControlHash: Buffer.alloc(0),
      executionFrontier: { count: 0, peaks: [] },
    });
    const fields = decodeSingleCbor(wire);
    expect(Array.isArray(fields)).toBe(true);
    if (!Array.isArray(fields)) throw new Error("expected control list");
    expect(Buffer.from(fields[10] as Uint8Array).equals(encoded)).toBe(true);
    expect(Buffer.from(fields[11] as Uint8Array).equals(encoded)).toBe(true);
    expect(encoded.length).toBeLessThanOrEqual(2048);
  });
  it("pins zero and byte order", () => {
    expect(encodeScriptDiscoveryBitmap(0n).toString("hex")).toBe("");
    expect(encodeScriptDiscoveryBitmap(256n).toString("hex")).toBe("0100");
  });
  it.each([-1n, 1n << 16384n])("refuses out-of-domain integers", (value) => {
    expect(() => encodeScriptDiscoveryBitmap(value)).toThrow();
  });
});
