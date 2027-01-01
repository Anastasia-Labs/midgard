import { describe, expect, it } from "vitest";

import {
  compressSubmitBatchZstd,
  decodeProxySubmitBatch,
  decodeSubmitBatch,
  decompressSubmitBatchZstd,
  encodeProxySubmitBatch,
  encodeSubmitBatch,
  formatHttpAddressBytes,
  parseSubmitBatchContentEncoding,
  SUBMIT_BATCH_MAX_TXS,
  SubmitBatchCodecError,
} from "../src/submit-batch.js";

describe("canonical submit-batch wire codec and zstd guard", () => {
  it("round-trips public client batches canonically and enforces bounds", () => {
    const txs = [Buffer.from([0x82, 0x01, 0x02]), Buffer.from([0xde, 0xad])];
    const encoded = encodeSubmitBatch(txs);
    const decoded = decodeSubmitBatch(encoded);
    expect(decoded.version).toBe(1n);
    expect(decoded.transactions).toEqual(txs);

    // Trailing bytes rejected.
    expect(() =>
      decodeSubmitBatch(Buffer.concat([encoded, Buffer.from([0x00])])),
    ).toThrow(SubmitBatchCodecError);

    // Non-minimal CBOR integer encoding (version 1 encoded with 1-byte argument 0x18 0x01) rejected.
    const nonMinimal = Buffer.from([0x82, 0x18, 0x01, 0x81, 0x41, 0xaa]);
    expect(() => decodeSubmitBatch(nonMinimal)).toThrow(SubmitBatchCodecError);

    // Indefinite-length array rejected.
    const indefinite = Buffer.from([0x9f, 0x01, 0x81, 0x41, 0xaa, 0xff]);
    expect(() => decodeSubmitBatch(indefinite)).toThrow(SubmitBatchCodecError);

    // Empty batch rejected.
    expect(() => encodeSubmitBatch([])).toThrow(/at least one/u);
    expect(() => decodeSubmitBatch(Buffer.from([0x82, 0x01, 0x80]))).toThrow(
      /at least one/u,
    );

    // Exceeding maxTxs rejected.
    const tooMany = Array.from({ length: SUBMIT_BATCH_MAX_TXS + 1 }, () =>
      Buffer.from([0x01]),
    );
    expect(() => encodeSubmitBatch(tooMany)).toThrow(
      /maximum transaction count/u,
    );

    // Exceeding maxBytes rejected with 413.
    expect(() =>
      decodeSubmitBatch(encoded, { maxBytes: encoded.byteLength - 1 }),
    ).toThrow(
      expect.objectContaining({ status: 413, code: "batch_too_large" }),
    );
  });

  it("round-trips trusted-proxy attributed batches for IPv4 and IPv6 and rejects invalid/mapped IPs", () => {
    const entries = [
      { clientIp: "198.51.100.42", txCbor: Buffer.from([0xaa, 0xbb]) },
      { clientIp: "::ffff:203.0.113.7", txCbor: Buffer.from([0xcc]) },
      { clientIp: "2001:db8::1", txCbor: Buffer.from([0xdd, 0xee]) },
      { clientIp: "::1", txCbor: Buffer.from([0xff]) },
    ];
    const encoded = encodeProxySubmitBatch(entries);
    const decoded = decodeProxySubmitBatch(encoded);
    expect(decoded.entries).toEqual([
      { clientIp: "198.51.100.42", txCbor: Buffer.from([0xaa, 0xbb]) },
      { clientIp: "203.0.113.7", txCbor: Buffer.from([0xcc]) },
      { clientIp: "2001:db8::1", txCbor: Buffer.from([0xdd, 0xee]) },
      { clientIp: "::1", txCbor: Buffer.from([0xff]) },
    ]);

    expect(() =>
      encodeProxySubmitBatch([
        { clientIp: "not-an-ip", txCbor: Buffer.from([0x01]) },
      ]),
    ).toThrow(expect.objectContaining({ code: "invalid_client_ip" }));

    // IPv4-mapped IPv6 raw bytes must be rejected in canonical wire format (must use 4-byte IPv4).
    const mappedV6 = Buffer.from([
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, 192, 0, 2, 1,
    ]);
    expect(() => formatHttpAddressBytes(mappedV6)).toThrow(
      expect.objectContaining({ code: "invalid_client_ip" }),
    );
  });

  it("compresses and decompresses zstd batches while blocking decompression bombs and bad encodings", async () => {
    const payload = encodeSubmitBatch(
      Array.from({ length: 64 }, (_, i) => Buffer.alloc(512, (i & 0xff) | 1)),
    );
    const compressed = await compressSubmitBatchZstd(payload, 1);
    expect(compressed.byteLength).toBeLessThan(payload.byteLength);
    const decompressed = await decompressSubmitBatchZstd(
      compressed,
      payload.byteLength,
    );
    expect(decompressed.equals(payload)).toBe(true);

    // Decompression bomb (4 MiB zeros compressed to tiny frame, limit 64 KiB) fails with 413.
    const bomb = await compressSubmitBatchZstd(
      Buffer.alloc(4 * 1024 * 1024),
      3,
    );
    expect(bomb.byteLength).toBeLessThan(4096);
    await expect(
      decompressSubmitBatchZstd(bomb, 64 * 1024),
    ).rejects.toMatchObject({
      code: "decompression_limit_exceeded",
      status: 413,
    });

    // Corrupt frame fails with 400.
    await expect(
      decompressSubmitBatchZstd(Buffer.from([0xde, 0xad, 0xbe, 0xef]), 4096),
    ).rejects.toMatchObject({
      code: "invalid_compression",
      status: 400,
    });

    expect(parseSubmitBatchContentEncoding(undefined)).toBe("identity");
    expect(parseSubmitBatchContentEncoding("identity")).toBe("identity");
    expect(parseSubmitBatchContentEncoding("zstd")).toBe("zstd");
    expect(parseSubmitBatchContentEncoding(" ZSTD ")).toBe("zstd");
    expect(() => parseSubmitBatchContentEncoding("gzip")).toThrow(
      expect.objectContaining({ status: 415, code: "unsupported_encoding" }),
    );
  });
});
