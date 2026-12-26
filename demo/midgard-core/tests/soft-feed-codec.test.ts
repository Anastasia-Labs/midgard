import { generateKeyPairSync, randomBytes, sign } from "node:crypto";
import { zstdCompressSync } from "node:zlib";

import {
  computeHash28,
  encodeCbor,
  encodeCborArrayRaw,
} from "@al-ft/midgard-core/codec";
import {
  decodeSoftFeedBatchCbor,
  decodeSoftFeedEnvelope,
  signAndEncodeSoftFeedBatch,
  signAndEncodeSoftFeedBatchCbor,
  signPreEncodedSoftFeedBatch,
  signSoftFeedRejections,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SOFT_FEED_MAX_TXS_PER_BATCH,
  SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES,
  SOFT_FEED_SCHEMA_VERSION_V1,
  SOFT_FEED_SCHEMA_VERSION_V2,
  SoftFeedContentEncoding,
  SoftFeedDecompressionLimitError,
  SoftFeedMessageTooLargeError,
  type SoftFeedSigner,
  type SoftFeedTxDelta,
  verifyAndDecodeSoftFeedBatch,
  verifyAndDecodeSoftFeedMessage,
  verifySoftFeedBatch,
  verifySoftFeedEnvelope,
} from "@al-ft/midgard-core/soft-feed";
import { describe, expect, it } from "vitest";

const POLICY_ID = "5e".repeat(28);
const POLICY_BUF = Buffer.from(POLICY_ID, "hex");
const PARENT_HEX = "ab".repeat(28);
const PARENT_BUF = Buffer.from(PARENT_HEX, "hex");

const makeSigner = (): Readonly<{
  signer: SoftFeedSigner;
  operatorKeyHash: string;
}> => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const spki = publicKey.export({ format: "der", type: "spki" });
  const rawPub = Buffer.from(spki.subarray(spki.length - 32));
  return {
    operatorKeyHash: computeHash28(rawPub).toString("hex"),
    signer: {
      verificationKeyHex: rawPub.toString("hex"),
      sign: (msg) => Buffer.from(sign(null, msg, privateKey)).toString("hex"),
    },
  };
};

const makeRealisticTxDelta = (index: number): SoftFeedTxDelta => {
  const txId = Buffer.alloc(32);
  txId.writeUInt32BE(index + 1, 0);
  txId.fill(0x42, 4, 24);
  txId.writeUInt32BE((index ^ 0xa5a5_5a5a) >>> 0, 28);

  const spentRef = Buffer.alloc(38, 0x11);
  spentRef.writeUInt32BE(index, 2);

  const outRef0 = Buffer.alloc(38, 0x22);
  outRef0.writeUInt32BE(index + 1, 2);
  const outRef1 = Buffer.alloc(38, 0x22);
  outRef1.writeUInt32BE(index + 1, 2);
  outRef1[37] = 1;

  // Realistic structured CBOR-like tx & output payloads (~340 B tx + ~64 B outputs)
  const txCbor = Buffer.alloc(340, 0x80);
  txCbor.writeUInt32BE(index, 12);
  txCbor.fill(0x55, 40, 180);
  txCbor.writeUInt32BE(index * 7, 260);
  const outputCbor = Buffer.alloc(64, 0x33);
  outputCbor.writeUInt32BE(index, 8);

  return {
    txId,
    txCbor,
    spentOutRefs: [spentRef],
    producedOutputs: [
      { outRef: outRef0, outputCbor },
      { outRef: outRef1, outputCbor },
    ],
  };
};

describe("soft-feed wire v2 zstd codec & pre-decompression security", () => {
  it("supports zstd compression, identity fallback for small batches, legacy v1, and 2,048-tx batches", async () => {
    const { signer, operatorKeyHash } = makeSigner();

    // 1. Tiny batch in "auto" mode stays identity (no wasted zstd framing overhead)
    const tinyDelta: SoftFeedTxDelta = {
      txId: Buffer.alloc(32, 1),
      txCbor: Buffer.from([0xa1, 0x00, 0x80]),
      spentOutRefs: [Buffer.alloc(38, 2)],
      producedOutputs: [
        { outRef: Buffer.alloc(38, 3), outputCbor: Buffer.from([0xa0]) },
      ],
    };
    const tinyEncoded = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 1n,
        publishedAtMs: BigInt(Date.now()),
        txs: [tinyDelta],
      },
      signer,
      { compression: "auto" },
    );
    expect(tinyEncoded.contentEncoding).toBe(SoftFeedContentEncoding.identity);
    const tinyVerified = await verifyAndDecodeSoftFeedBatch(tinyEncoded.wire, {
      expectedHubOraclePolicyId: POLICY_ID,
      expectedActiveOperatorKey: operatorKeyHash,
      expectedParentHeaderHash: PARENT_HEX,
    });
    expect(tinyVerified.ok).toBe(true);
    if (tinyVerified.ok) {
      expect(tinyVerified.batch.version).toBe(SOFT_FEED_SCHEMA_VERSION_V2);
      expect(tinyVerified.batch.txs).toHaveLength(1);
    }

    // 2. Full 2,048-tx batch compresses cleanly with zstd well inside 2 MiB wire cap
    const maxBatchTxs = Array.from(
      { length: SOFT_FEED_MAX_TXS_PER_BATCH },
      (_, i) => makeRealisticTxDelta(i),
    );
    const largeEncoded = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 2n,
        publishedAtMs: BigInt(Date.now()),
        txs: maxBatchTxs,
      },
      signer,
      { compression: "auto" },
    );
    expect(largeEncoded.contentEncoding).toBe(SoftFeedContentEncoding.zstd);
    expect(largeEncoded.wireBytes).toBeLessThan(SOFT_FEED_MAX_MESSAGE_BYTES);
    expect(
      largeEncoded.uncompressedBytes / largeEncoded.wireBytes,
    ).toBeGreaterThan(3);

    const decoded = await verifyAndDecodeSoftFeedBatch(largeEncoded.wire, {
      expectedHubOraclePolicyId: POLICY_ID,
      expectedActiveOperatorKey: operatorKeyHash,
      expectedParentHeaderHash: PARENT_HEX,
    });
    expect(decoded.ok).toBe(true);
    if (decoded.ok) {
      expect(decoded.batch.txs).toHaveLength(SOFT_FEED_MAX_TXS_PER_BATCH);
      expect(decoded.signerKeyHash).toBe(operatorKeyHash);
      expect(verifySoftFeedBatch(decoded.batch, POLICY_ID)).toBe(
        operatorKeyHash,
      );
    }

    // 3. Legacy v1 uncompressed batches still verify and decode seamlessly
    const v1Wire = signAndEncodeSoftFeedBatchCbor(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 3n,
        publishedAtMs: BigInt(Date.now()),
        txs: [tinyDelta],
      },
      signer,
    );
    const v1Env = decodeSoftFeedEnvelope(v1Wire);
    expect(v1Env.version).toBe(SOFT_FEED_SCHEMA_VERSION_V1);
    expect(verifySoftFeedEnvelope(v1Env, POLICY_ID)).toBe(operatorKeyHash);
    const v1Batch = decodeSoftFeedBatchCbor(v1Wire);
    expect(verifySoftFeedBatch(v1Batch, POLICY_ID)).toBe(operatorKeyHash);

    // 4. High-entropy incompressible payload falls back to identity in "auto" mode
    const randTx: SoftFeedTxDelta = {
      txId: randomBytes(32),
      txCbor: randomBytes(1_024),
      spentOutRefs: [randomBytes(38)],
      producedOutputs: [
        { outRef: randomBytes(38), outputCbor: randomBytes(64) },
      ],
    };
    const autoRand = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 4n,
        publishedAtMs: BigInt(Date.now()),
        txs: [randTx],
      },
      signer,
      { compression: "auto", minCompressBytes: 64 },
    );
    expect(autoRand.contentEncoding).toBe(SoftFeedContentEncoding.identity);
  });

  it("carries signed refusals, cutting long reasons at a character boundary", async () => {
    const { signer, operatorKeyHash } = makeSigner();
    const wire = signSoftFeedRejections(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        publishedAtMs: BigInt(Date.now()),
      },
      [
        { txId: Buffer.alloc(32, 1), code: "E_FEE", detail: null },
        { txId: Buffer.alloc(32, 2), code: "E_LONG", detail: "é".repeat(999) },
        {
          txId: Buffer.alloc(32, 3),
          code: "E_ODD",
          detail: `x${"é".repeat(999)}`,
        },
      ],
      signer,
    );
    const context = {
      expectedHubOraclePolicyId: POLICY_ID,
      expectedActiveOperatorKey: operatorKeyHash,
      // A refusal holds whichever block the receiver has reached.
      expectedParentHeaderHash: "00".repeat(28),
    };
    const message = await verifyAndDecodeSoftFeedMessage(wire, context);
    expect(message).toMatchObject({
      ok: true,
      rejections: [
        { txId: Buffer.alloc(32, 1), code: "E_FEE", detail: null },
        { code: "E_LONG", detail: "é".repeat(128) },
        { code: "E_ODD", detail: `x${"é".repeat(127)}` },
      ],
    });

    const tampered = Buffer.from(wire);
    tampered[tampered.indexOf("E_FEE")] ^= 1;
    expect(
      await verifyAndDecodeSoftFeedMessage(tampered, context),
    ).toMatchObject({ ok: false });
  });

  it("rejects forged/unauthorized zstd decompression bombs BEFORE decompressing, and caps signed bombs via maxOutputLength", async () => {
    const activeOp = makeSigner();
    const attacker = makeSigner();

    // Build a real 12 MiB zstd bomb (> 8 MiB SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES)
    // that compresses down to < 2 KiB on the wire.
    const bombUncompressed = Buffer.alloc(
      SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES + 4 * 1024 * 1024,
      0x00,
    );
    const bombCompressed = zstdCompressSync(bombUncompressed);
    expect(bombCompressed.length).toBeLessThan(8_192);

    // A. Forged signature over a zstd bomb: rejected BEFORE zstd runs!
    const forgedBombWire = encodeCborArrayRaw([
      encodeCbor(SOFT_FEED_SCHEMA_VERSION_V2),
      encodeCbor(POLICY_BUF),
      encodeCbor(PARENT_BUF),
      encodeCbor(1n),
      encodeCbor(BigInt(Date.now())),
      encodeCbor(Buffer.from(activeOp.signer.verificationKeyHex, "hex")),
      encodeCbor(Buffer.alloc(64, 0xff)), // bad signature
      encodeCbor(SoftFeedContentEncoding.zstd),
      encodeCbor(bombCompressed),
    ]);
    const forgedResult = await verifyAndDecodeSoftFeedBatch(forgedBombWire, {
      expectedHubOraclePolicyId: POLICY_ID,
      expectedActiveOperatorKey: activeOp.operatorKeyHash,
      expectedParentHeaderHash: PARENT_HEX,
    });
    expect(forgedResult).toEqual({
      ok: false,
      reason: "invalid_signature_or_deployment",
    });

    // B. Valid signature from non-active attacker over a zstd bomb: rejected BEFORE zstd runs!
    const attackerBomb = signPreEncodedSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 1n,
        publishedAtMs: BigInt(Date.now()),
      },
      {
        contentEncoding: SoftFeedContentEncoding.zstd,
        txsPayloadBytes: bombCompressed,
        uncompressedBytes: bombUncompressed.length,
      },
      attacker.signer,
    );
    const wrongOpResult = await verifyAndDecodeSoftFeedBatch(
      attackerBomb.wire,
      {
        expectedHubOraclePolicyId: POLICY_ID,
        expectedActiveOperatorKey: activeOp.operatorKeyHash,
        expectedParentHeaderHash: PARENT_HEX,
      },
    );
    expect(wrongOpResult).toEqual({ ok: false, reason: "not_active_operator" });

    // C. Valid signature from active operator over a zstd bomb: stopped by maxOutputLength!
    const signedBomb = signPreEncodedSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 2n,
        publishedAtMs: BigInt(Date.now()),
      },
      {
        contentEncoding: SoftFeedContentEncoding.zstd,
        txsPayloadBytes: bombCompressed,
        uncompressedBytes: bombUncompressed.length,
      },
      activeOp.signer,
    );
    const bombAsync = await verifyAndDecodeSoftFeedBatch(signedBomb.wire, {
      expectedHubOraclePolicyId: POLICY_ID,
      expectedActiveOperatorKey: activeOp.operatorKeyHash,
      expectedParentHeaderHash: PARENT_HEX,
    });
    expect(bombAsync).toEqual({
      ok: false,
      reason: "decompression_limit_exceeded",
    });
    expect(() => decodeSoftFeedBatchCbor(signedBomb.wire)).toThrow(
      SoftFeedDecompressionLimitError,
    );

    // D. Corrupt zstd payload with valid signature -> decompression_failed
    const corruptZstd = signPreEncodedSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: PARENT_BUF,
        seq: 3n,
        publishedAtMs: BigInt(Date.now()),
      },
      {
        contentEncoding: SoftFeedContentEncoding.zstd,
        txsPayloadBytes: Buffer.from("not-valid-zstd-frame"),
        uncompressedBytes: 20,
      },
      activeOp.signer,
    );
    expect(
      await verifyAndDecodeSoftFeedBatch(corruptZstd.wire, {
        expectedHubOraclePolicyId: POLICY_ID,
        expectedActiveOperatorKey: activeOp.operatorKeyHash,
      }),
    ).toEqual({ ok: false, reason: "decompression_failed" });

    // E. Trailing bytes & oversized wire message rejected pre-decompression
    const trailingWire = Buffer.concat([signedBomb.wire, Buffer.from([0x00])]);
    expect(
      await verifyAndDecodeSoftFeedBatch(trailingWire, {
        expectedHubOraclePolicyId: POLICY_ID,
      }),
    ).toEqual({ ok: false, reason: "malformed_envelope" });

    const oversized = Buffer.alloc(SOFT_FEED_MAX_MESSAGE_BYTES + 1, 0);
    expect(() => decodeSoftFeedEnvelope(oversized)).toThrow(
      SoftFeedMessageTooLargeError,
    );
    expect(
      await verifyAndDecodeSoftFeedBatch(oversized, {
        expectedHubOraclePolicyId: POLICY_ID,
      }),
    ).toEqual({ ok: false, reason: "message_too_large" });
  });
});
