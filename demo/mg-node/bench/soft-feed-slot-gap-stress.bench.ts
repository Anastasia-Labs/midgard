import { performance } from "node:perf_hooks";
import { setImmediate } from "node:timers/promises";

import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import {
  signAndEncodeSoftFeedBatch,
  type SoftFeedTxDelta,
  verifyAndDecodeSoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { describe, expect, it } from "vitest";

import { MgNodeSoftOverlay } from "../src/soft-feed/overlay.js";
import {
  ALICE_ADDR,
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

describe("mg-node multi-commit soft backlog", () => {
  it("retains a full commit and its unlanded suffix across a prefix rebase", async () => {
    const op = makeOperatorSigner();
    const overlay = new MgNodeSoftOverlay();
    const HEADER_TXS = 150_000;
    const COMMITTED = 20 * HEADER_TXS;
    const TOTAL_TXS = COMMITTED + 1_000_000;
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
    const lastLanded = makeTxId(HEADER_TXS - 1).toString("hex");
    const crossBoundaryOutRef = makeOutRef(lastLanded, 0);
    const prefixLiveOutRef = makeOutRef(lastLanded, 1);
    const suffixTxId = makeTxId(HEADER_TXS);
    const suffixOutRef = makeOutRef(suffixTxId.toString("hex"), 0);

    const makeBatch = (b: number, size = BATCH_SIZE) => {
      const txs: SoftFeedTxDelta[] = new Array(size);
      for (let j = 0; j < size; j += 1) {
        const idx = b * BATCH_SIZE + j;
        const txId = makeTxId(idx);
        const txIdHex = txId.toString("hex");
        const txCbor = Buffer.from(baseTxCbor);
        txCbor.writeUInt32BE(idx, 16);
        fillDeterministicRandom(txCbor, 220, 316, idx * 17 + 3);

        const spentRef =
          idx === HEADER_TXS
            ? crossBoundaryOutRef
            : makeOutRef(makeTxId(TOTAL_TXS + idx + 10).toString("hex"), 0);
        const outRef0 = makeOutRef(txIdHex, 0);
        const outRef1 = makeOutRef(txIdHex, 1);

        if (idx < HEADER_TXS) {
          prefixTxIds.push(txIdHex);
          prefixSpent.push(spentRef.toString("hex"));
          prefixProduced.add(outRef0.toString("hex"));
          prefixProduced.add(outRef1.toString("hex"));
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

      return txs;
    };
    for (let b = 0; b < BATCH_COUNT; b += 1) {
      const txs = makeBatch(b);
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

      const t1 = performance.now();
      const verified = await verifyAndDecodeSoftFeedBatch(encoded.wire, {
        expectedHubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        expectedActiveOperatorKey: op.operatorKeyHash,
        expectedParentHeaderHash: PARENT_1_HEX,
      });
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
    expect(peakStats.overlayBytes).toBeLessThanOrEqual(peakStats.maxSoftBytes);
    expect(overlay.getSoftTx(suffixTxId)?.parentHeaderHash).toBe(PARENT_1_HEX);
    expect(overlay.getProduced(suffixOutRef)).toBeDefined();
    expect(overlay.getProduced(crossBoundaryOutRef)).toBeUndefined();
    expect(overlay.isSpent(crossBoundaryOutRef)).toBe(false);

    const compressionRatio = totalUncompressedBytes / totalWireBytes;

    const pageStart = performance.now();
    const page = overlay.overlayAddressUtxos(ALICE_ADDR, [], { limit: 50 });
    expect(page).toHaveLength(51);
    const pageMs = performance.now() - pageStart;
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
      evictedTxs: HEADER_TXS,
      remainingTxs: TOTAL_TXS - HEADER_TXS,
    });
    expect(overlay.stats().overlayTxs).toBe(TOTAL_TXS - HEADER_TXS);
    expect(overlay.getSoftTx(makeTxId(0))).toBeUndefined();
    expect(overlay.getSoftTx(suffixTxId)?.parentHeaderHash).toBe(PARENT_2_HEX);
    expect(overlay.getProduced(prefixLiveOutRef)).toBeUndefined();
    expect(overlay.isSpent(crossBoundaryOutRef)).toBe(true);
    expect(overlay.getProduced(suffixOutRef)).toBeDefined();

    const landingStart = performance.now();
    let parent = PARENT_2_HEX;
    let rebaseMs = partialMs;
    for (let start = HEADER_TXS; start < COMMITTED; start += HEADER_TXS) {
      const headerHash = makeTxId(start).subarray(0, 28).toString("hex");
      const txIds = Array.from({ length: HEADER_TXS }, (_, i) =>
        makeTxId(start + i).toString("hex"),
      );
      const spent = txIds.map((_, i) =>
        start + i === HEADER_TXS
          ? crossBoundaryOutRef.toString("hex")
          : makeOutRef(
              makeTxId(TOTAL_TXS + start + i + 10).toString("hex"),
              0,
            ).toString("hex"),
      );
      const t = performance.now();
      expect(
        overlay.rebaseOnLandedBlock({
          headerHash,
          prevHeaderHash: parent,
          txIds,
          spent,
          producedOutRefs: [],
        }).action,
      ).toBe("rebased_partial");
      rebaseMs += performance.now() - t;
      parent = headerHash;
      await setImmediate();
    }
    const landingMs = performance.now() - landingStart;
    expect(overlay.isSpent(crossBoundaryOutRef)).toBe(false);

    // A caught-up node receives the first new admission immediately. No
    // retransmission of the million retained transactions precedes it.
    const liveStart = performance.now();
    const seq = BigInt((TOTAL_TXS - COMMITTED) / BATCH_SIZE + 1);
    const encoded = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: Buffer.from(parent, "hex"),
        seq,
        publishedAtMs: BigInt(Date.now()),
        txs: makeBatch(BATCH_COUNT, 1),
      },
      op.signer,
    );
    const verified = await verifyAndDecodeSoftFeedBatch(encoded.wire, {
      expectedHubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      expectedActiveOperatorKey: op.operatorKeyHash,
      expectedParentHeaderHash: parent,
    });
    if (!verified.ok) throw new Error(verified.reason);
    expect(
      overlay.applyVerifiedBatch(verified, {
        ...ctx,
        landedTipHeaderHash: parent,
      }),
    ).toEqual({ accepted: true, appliedTxs: 1, seq });
    const liveMs = performance.now() - liveStart;
    expect(overlay.stats().overlayTxs).toBe(TOTAL_TXS - COMMITTED + 1);
    expect(overlay.getSoftTx(makeTxId(TOTAL_TXS))?.parentHeaderHash).toBe(
      parent,
    );
    const clearStart = performance.now();
    overlay.onLandedTipChanged(PARENT_3_HEX);
    const clearMs = performance.now() - clearStart;

    expect(overlay.active).toBe(false);
    expect(overlay.stats().overlayTxs).toBe(0);
    expect(overlay.stats().overlayOutputs).toBe(0);
    expect(overlay.stats().overlayBytes).toBe(0);

    process.stdout.write(
      `[multi-commit] peakRSS=${Math.round(process.resourceUsage().maxRSS / 1024)}MiB txs=${TOTAL_TXS} batches=${BATCH_COUNT} wire=${(totalWireBytes / (1024 * 1024)).toFixed(2)}MiB raw=${(totalUncompressedBytes / (1024 * 1024)).toFixed(2)}MiB ratio=${compressionRatio.toFixed(2)}x encode=${encodeMs.toFixed(0)}ms verify+apply=${verifyApplyMs.toFixed(0)}ms overlayData=${(peakStats.overlayBytes / (1024 * 1024)).toFixed(1)}MiB page=${pageMs.toFixed(1)}ms rebase20=${rebaseMs.toFixed(1)}ms landingWithFixture=${landingMs.toFixed(1)}ms firstLiveWithFixture=${liveMs.toFixed(1)}ms fullClear=${clearMs.toFixed(2)}ms\n`,
    );
  }, 900_000);
});
