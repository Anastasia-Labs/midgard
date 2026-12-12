import { performance } from "node:perf_hooks";

import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import {
  signAndEncodeSoftFeedBatch,
  SoftFeedContentEncoding,
  type SoftFeedTxDelta,
  verifyAndDecodeSoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { describe, expect, it } from "vitest";

import {
  DEFAULT_MAX_SOFT_BYTES,
  DEFAULT_MAX_SOFT_OUTPUTS,
  DEFAULT_MAX_SOFT_TXS,
  MgNodeSoftOverlay,
} from "../src/soft-feed/overlay.js";
import {
  BOB_ADDR_BYTES,
  HUB_ORACLE_POLICY_ID,
} from "../tests/support/chain-fixture.js";
import {
  makeOperatorSigner,
  makeOutRef,
} from "../tests/support/soft-feed-fixture.js";

const POLICY_BUF = Buffer.from(HUB_ORACLE_POLICY_ID, "hex");
const PARENT_1_HEX = "11".repeat(28);
const PARENT_2_HEX = "22".repeat(28);
const PARENT_3_HEX = "33".repeat(28);

const fillDeterministicRandom = (
  buf: Buffer,
  start: number,
  end: number,
  seed: number,
): void => {
  let x = (seed ^ 0x9e3779b9) >>> 0 || 1;
  for (let i = start; i + 4 <= end; i += 4) {
    x ^= x << 13;
    x ^= x >>> 17;
    x ^= x << 5;
    buf.writeUInt32BE(x >>> 0, i);
  }
};

const makeTxId = (index: number): Buffer => {
  const buf = Buffer.alloc(32);
  fillDeterministicRandom(buf, 0, 32, index + 1);
  return buf;
};

describe("mg-node 60s slot-gap stress benchmark", () => {
  it("sustains 300,000 unconfirmed soft txs (5,000 TPS x 60s) with 0 drops, zstd compression, partial prefix rebase, and instant O(1) clear", async () => {
    const op = makeOperatorSigner();
    const overlay = new MgNodeSoftOverlay();
    expect(overlay.stats().maxSoftTxs).toBe(DEFAULT_MAX_SOFT_TXS);
    expect(overlay.stats().maxSoftOutputs).toBe(DEFAULT_MAX_SOFT_OUTPUTS);
    expect(overlay.stats().maxSoftBytes).toBe(DEFAULT_MAX_SOFT_BYTES);

    const TOTAL_TXS = 300_000;
    const BATCH_SIZE = 1_000;
    const BATCH_COUNT = TOTAL_TXS / BATCH_SIZE;

    const aliceOut = encodeMidgardTxOutput({
      address: ALICE_ADDR_BYTES,
      value: { lovelace: 2_500_000n, assets: new Map() },
    });
    const bobOut = encodeMidgardTxOutput({
      address: BOB_ADDR_BYTES,
      value: { lovelace: 1_500_000n, assets: new Map() },
    });
    const baseTxCbor = Buffer.alloc(330, 0x84);
    aliceOut.copy(baseTxCbor, 40);
    bobOut.copy(baseTxCbor, 110);
    const parent1Buf = Buffer.from(PARENT_1_HEX, "hex");

    const ctx = {
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      landedTipHeaderHash: PARENT_1_HEX,
      activeOperatorKey: op.operatorKeyHash,
    };

    let totalWireBytes = 0;
    let totalUncompressedBytes = 0;
    let encodeMs = 0;
    let verifyApplyMs = 0;

    const prefixTxIds: string[] = [];
    const prefixSpent: string[] = [];
    const prefixProduced = new Set<string>();
    let crossBoundaryOutRefHex = "";
    let prefixLiveOutRefHex = "";
    let suffixTxIdHex = "";
    let suffixOutRefHex = "";
    let prevChainedOutRef: Buffer | undefined;

    for (let b = 0; b < BATCH_COUNT; b += 1) {
      const txs: SoftFeedTxDelta[] = new Array(BATCH_SIZE);
      for (let j = 0; j < BATCH_SIZE; j += 1) {
        const idx = b * BATCH_SIZE + j;
        const txId = makeTxId(idx);
        const txIdHex = txId.toString("hex");
        const txCbor = Buffer.from(baseTxCbor);
        txCbor.writeUInt32BE(idx, 16);
        fillDeterministicRandom(txCbor, 220, 316, idx * 17 + 3);

        const spentRef =
          idx === 100_000 && prevChainedOutRef !== undefined
            ? prevChainedOutRef
            : makeOutRef(makeTxId(TOTAL_TXS + idx + 10).toString("hex"), 0);
        const outRef0 = makeOutRef(txIdHex, 0);
        const outRef1 = makeOutRef(txIdHex, 1);

        if (idx === 99_999) {
          prevChainedOutRef = outRef0;
          crossBoundaryOutRefHex = outRef0.toString("hex");
          prefixLiveOutRefHex = outRef1.toString("hex");
        }
        if (idx < 100_000) {
          prefixTxIds.push(txIdHex);
          prefixSpent.push(spentRef.toString("hex"));
          prefixProduced.add(outRef0.toString("hex"));
          prefixProduced.add(outRef1.toString("hex"));
        }
        if (idx === 100_000) {
          suffixTxIdHex = txIdHex;
          suffixOutRefHex = outRef0.toString("hex");
        }

        txs[j] = {
          txId,
          txCbor,
          spentOutRefs: [spentRef],
          producedOutputs: [
            { outRef: outRef0, outputCbor: aliceOut },
            { outRef: outRef1, outputCbor: bobOut },
          ],
        };
      }

      const t0 = performance.now();
      const encoded = await signAndEncodeSoftFeedBatch(
        {
          hubOraclePolicyId: POLICY_BUF,
          parentHeaderHash: parent1Buf,
          seq: BigInt(b + 1),
          publishedAtMs: BigInt(Date.now()),
          txs,
        },
        op.signer,
        { compression: "auto" },
      );
      encodeMs += performance.now() - t0;
      totalWireBytes += encoded.wireBytes;
      totalUncompressedBytes += encoded.uncompressedBytes;
      expect(encoded.contentEncoding).toBe(SoftFeedContentEncoding.zstd);

      const t1 = performance.now();
      const verified = await verifyAndDecodeSoftFeedBatch(encoded.wire, {
        expectedHubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        expectedActiveOperatorKey: op.operatorKeyHash,
        expectedParentHeaderHash: PARENT_1_HEX,
      });
      expect(verified.ok).toBe(true);
      if (!verified.ok) throw new Error(verified.reason);
      const res = overlay.applyVerifiedBatch(verified, ctx);
      verifyApplyMs += performance.now() - t1;
      expect(res.accepted).toBe(true);
    }

    const peakStats = overlay.stats();
    expect(peakStats.overlayTxs).toBe(TOTAL_TXS);
    expect(peakStats.overlayOutputs).toBe(TOTAL_TXS * 2 - 1);
    expect(peakStats.droppedBatches).toBe(0);
    expect(peakStats.overlayBytes).toBeGreaterThan(0);
    expect(peakStats.overlayBytes).toBeLessThanOrEqual(DEFAULT_MAX_SOFT_BYTES);
    expect(overlay.getSoftTx(suffixTxIdHex)?.parentHeaderHash).toBe(
      PARENT_1_HEX,
    );
    expect(overlay.getProduced(suffixOutRefHex)).toBeDefined();
    expect(overlay.getProduced(crossBoundaryOutRefHex)).toBeUndefined();
    expect(overlay.isSpent(crossBoundaryOutRefHex)).toBe(false);

    const compressionRatio = totalUncompressedBytes / totalWireBytes;
    expect(compressionRatio).toBeGreaterThan(1.8);

    const partialStart = performance.now();
    const partialRes = overlay.rebaseOnLandedBlock({
      headerHash: PARENT_2_HEX,
      prevHeaderHash: PARENT_1_HEX,
      txIds: prefixTxIds,
      spent: prefixSpent,
      producedOutRefs: prefixProduced,
    });
    const partialMs = performance.now() - partialStart;

    expect(partialRes).toEqual({
      action: "rebased_partial",
      evictedTxs: 100_000,
      remainingTxs: 200_000,
    });
    expect(overlay.stats().overlayTxs).toBe(200_000);
    expect(overlay.getSoftTx(prefixTxIds[0]!)).toBeUndefined();
    expect(overlay.getSoftTx(suffixTxIdHex)?.parentHeaderHash).toBe(
      PARENT_2_HEX,
    );
    expect(overlay.getProduced(prefixLiveOutRefHex)).toBeUndefined();
    expect(overlay.isSpent(crossBoundaryOutRefHex)).toBe(true);
    expect(overlay.getProduced(suffixOutRefHex)).toBeDefined();

    const followTxId = makeTxId(TOTAL_TXS + 1);
    const followEncoded = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: Buffer.from(PARENT_2_HEX, "hex"),
        seq: 1n,
        publishedAtMs: BigInt(Date.now()),
        txs: [
          {
            txId: followTxId,
            txCbor: baseTxCbor,
            spentOutRefs: [
              makeOutRef(makeTxId(TOTAL_TXS * 3).toString("hex"), 0),
            ],
            producedOutputs: [
              {
                outRef: makeOutRef(followTxId.toString("hex"), 0),
                outputCbor: bobOut,
              },
            ],
          },
        ],
      },
      op.signer,
    );
    const followVerified = await verifyAndDecodeSoftFeedBatch(
      followEncoded.wire,
      {
        expectedHubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        expectedActiveOperatorKey: op.operatorKeyHash,
        expectedParentHeaderHash: PARENT_2_HEX,
      },
    );
    expect(followVerified.ok).toBe(true);
    if (followVerified.ok) {
      expect(
        overlay.applyVerifiedBatch(followVerified, {
          hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
          landedTipHeaderHash: PARENT_2_HEX,
          activeOperatorKey: op.operatorKeyHash,
        }).accepted,
      ).toBe(true);
    }
    expect(overlay.stats().overlayTxs).toBe(200_001);

    const clearStart = performance.now();
    overlay.onLandedTipChanged(PARENT_3_HEX);
    const clearMs = performance.now() - clearStart;

    expect(overlay.active).toBe(false);
    expect(overlay.stats().overlayTxs).toBe(0);
    expect(overlay.stats().overlayOutputs).toBe(0);
    expect(overlay.stats().overlayBytes).toBe(0);
    expect(clearMs).toBeLessThan(100);

    console.info(
      `[300k-slot-gap] txs=${TOTAL_TXS} batches=${BATCH_COUNT} wire=${(totalWireBytes / (1024 * 1024)).toFixed(2)}MiB raw=${(totalUncompressedBytes / (1024 * 1024)).toFixed(2)}MiB ratio=${compressionRatio.toFixed(2)}x encode=${encodeMs.toFixed(0)}ms verify+apply=${verifyApplyMs.toFixed(0)}ms overlayMem=${(peakStats.overlayBytes / (1024 * 1024)).toFixed(1)}MiB partialRebase100k=${partialMs.toFixed(1)}ms fullClear=${clearMs.toFixed(2)}ms`,
    );
  }, 60_000);
});
