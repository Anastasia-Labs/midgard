import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import {
  signAndEncodeSoftFeedBatch,
  SOFT_FEED_SEQUENCE_RANGE,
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
} from "./support/chain-fixture.js";
import { makeOperatorSigner, makeOutRef } from "./support/soft-feed-fixture.js";

const POLICY_BUF = Buffer.from(HUB_ORACLE_POLICY_ID, "hex");
const PARENT_1_HEX = "11".repeat(28);
const PARENT_2_HEX = "22".repeat(28);
const PARENT_3_HEX = "33".repeat(28);

const makeTxId = (index: number): Buffer => {
  const buf = Buffer.alloc(32);
  buf.writeUInt32BE(index + 1, 0);
  buf.fill(0x5a, 4, 28);
  buf.writeUInt32BE((index * 2654435761) >>> 0, 28);
  return buf;
};

describe("mg-node soft-feed partial prefix rebase, memory budget, and conflict clear", () => {
  it("rebases partial landed prefixes while preserving cross-boundary spends, appends follow-on batches, and clears cleanly", async () => {
    const op = makeOperatorSigner();
    const overlay = new MgNodeSoftOverlay();
    expect(overlay.stats().maxSoftTxs).toBe(DEFAULT_MAX_SOFT_TXS);
    expect(overlay.stats().maxSoftOutputs).toBe(DEFAULT_MAX_SOFT_OUTPUTS);
    expect(overlay.stats().maxSoftBytes).toBe(DEFAULT_MAX_SOFT_BYTES);

    const aliceOut = encodeMidgardTxOutput({
      address: ALICE_ADDR_BYTES,
      value: { lovelace: 2_500_000n, assets: new Map() },
    });
    const bobOut = encodeMidgardTxOutput({
      address: BOB_ADDR_BYTES,
      value: { lovelace: 1_500_000n, assets: new Map() },
    });
    const baseTxCbor = Buffer.alloc(320, 0x84);
    const parent1Buf = Buffer.from(PARENT_1_HEX, "hex");
    const ctx = {
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      landedTipHeaderHash: PARENT_1_HEX,
      activeOperatorKey: op.operatorKeyHash,
    };

    const TOTAL_TXS = 24;
    const PREFIX_TXS = 10;
    const prefixTxIds: string[] = [];
    const prefixSpent: string[] = [];
    const prefixProduced = new Set<string>();
    const lastLanded = makeTxId(PREFIX_TXS - 1).toString("hex");
    const crossBoundaryOutRef = makeOutRef(lastLanded, 0);
    const prefixLiveOutRef = makeOutRef(lastLanded, 1);
    const suffixTxId = makeTxId(PREFIX_TXS);
    const suffixOutRef = makeOutRef(suffixTxId.toString("hex"), 0);

    const txs: SoftFeedTxDelta[] = [];
    for (let idx = 0; idx < TOTAL_TXS; idx += 1) {
      const txId = makeTxId(idx);
      const txIdHex = txId.toString("hex");
      const txCbor = Buffer.from(baseTxCbor);
      txCbor.writeUInt32BE(idx, 16);
      const spentRef =
        idx === PREFIX_TXS
          ? crossBoundaryOutRef
          : makeOutRef(makeTxId(1_000 + idx).toString("hex"), 0);
      const outRef0 = makeOutRef(txIdHex, 0);
      const outRef1 = makeOutRef(txIdHex, 1);

      if (idx < PREFIX_TXS) {
        prefixTxIds.push(txIdHex);
        prefixSpent.push(spentRef.toString("hex"));
        prefixProduced.add(outRef0.toString("hex"));
        prefixProduced.add(outRef1.toString("hex"));
      }
      txs.push({
        txId,
        txCbor,
        spentOutRefs: [spentRef],
        producedOutputs: [
          { outRef: outRef0, outputCbor: aliceOut },
          { outRef: outRef1, outputCbor: bobOut },
        ],
      });
    }

    const encoded = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: parent1Buf,
        seq: 1n,
        publishedAtMs: BigInt(Date.now()),
        txs,
      },
      op.signer,
      { compression: "auto" },
    );
    expect(encoded.contentEncoding).toBe(SoftFeedContentEncoding.zstd);
    const verified = await verifyAndDecodeSoftFeedBatch(encoded.wire, {
      expectedHubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      expectedActiveOperatorKey: op.operatorKeyHash,
      expectedParentHeaderHash: PARENT_1_HEX,
    });
    expect(verified.ok).toBe(true);
    if (!verified.ok) throw new Error(verified.reason);
    expect(overlay.applyVerifiedBatch(verified, ctx).accepted).toBe(true);

    expect(overlay.stats().overlayTxs).toBe(TOTAL_TXS);
    expect(overlay.stats().overlayOutputs).toBe(TOTAL_TXS * 2 - 1);
    expect(overlay.getProduced(crossBoundaryOutRef)).toBeUndefined();
    expect(overlay.isSpent(crossBoundaryOutRef)).toBe(false);

    const partialRes = overlay.rebaseOnLandedBlock({
      headerHash: PARENT_2_HEX,
      prevHeaderHash: PARENT_1_HEX,
      txIds: prefixTxIds,
      spent: prefixSpent,
      producedOutRefs: prefixProduced,
    });
    expect(partialRes).toEqual({
      action: "rebased_partial",
      evictedTxs: PREFIX_TXS,
      remainingTxs: TOTAL_TXS - PREFIX_TXS,
    });
    expect(overlay.getSoftTx(makeTxId(0))).toBeUndefined();
    expect(overlay.getSoftTx(suffixTxId)?.parentHeaderHash).toBe(PARENT_2_HEX);
    expect(overlay.getProduced(prefixLiveOutRef)).toBeUndefined();
    expect(overlay.isSpent(crossBoundaryOutRef)).toBe(true);
    expect(overlay.getProduced(suffixOutRef)).toBeDefined();

    const followTxId = makeTxId(TOTAL_TXS + 1);
    const followEncoded = await signAndEncodeSoftFeedBatch(
      {
        hubOraclePolicyId: POLICY_BUF,
        parentHeaderHash: Buffer.from(PARENT_2_HEX, "hex"),
        seq: SOFT_FEED_SEQUENCE_RANGE + 1n,
        publishedAtMs: BigInt(Date.now()),
        txs: [
          ...txs.slice(PREFIX_TXS),
          {
            txId: followTxId,
            txCbor: baseTxCbor,
            spentOutRefs: [makeOutRef(makeTxId(5_000).toString("hex"), 0)],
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
    expect(overlay.stats().overlayTxs).toBe(TOTAL_TXS - PREFIX_TXS + 1);

    overlay.onLandedTipChanged(PARENT_3_HEX);
    expect(overlay.active).toBe(false);
    expect(overlay.stats().overlayTxs).toBe(0);
    expect(overlay.stats().overlayOutputs).toBe(0);
    expect(overlay.stats().overlayBytes).toBe(0);

    const prom = overlay.formatPrometheusMetrics();
    expect(prom).toContain("soft_feed_overlay_txs 0");
    expect(prom).toContain("soft_feed_dropped_batches_total 0");
    expect(prom).toContain("soft_feed_lag_ms ");
  });

  const fixture = () => {
    const op = makeOperatorSigner();
    const out = encodeMidgardTxOutput({
      address: BOB_ADDR_BYTES,
      value: { lovelace: 2_000_000n, assets: new Map() },
    });
    const mkTx = (n: number, spent?: Buffer): SoftFeedTxDelta => {
      const txId = makeTxId(n);
      return {
        txId,
        txCbor: Buffer.alloc(1_024, n & 0xff),
        spentOutRefs: [
          spent ?? makeOutRef(makeTxId(10_000 + n).toString("hex"), 0),
        ],
        producedOutputs: [
          { outRef: makeOutRef(txId.toString("hex"), 0), outputCbor: out },
        ],
      };
    };

    const ctx = {
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      landedTipHeaderHash: PARENT_1_HEX,
      activeOperatorKey: op.operatorKeyHash,
    };
    const apply = async (
      overlay: MgNodeSoftOverlay,
      seq: bigint,
      txs: SoftFeedTxDelta[],
    ) => {
      const { wire } = await signAndEncodeSoftFeedBatch(
        {
          hubOraclePolicyId: POLICY_BUF,
          parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
          seq,
          publishedAtMs: BigInt(Date.now()),
          txs,
        },
        op.signer,
      );
      const batch = await verifyAndDecodeSoftFeedBatch(wire, {
        expectedHubOraclePolicyId: ctx.hubOraclePolicyId,
        expectedActiveOperatorKey: ctx.activeOperatorKey,
        expectedParentHeaderHash: ctx.landedTipHeaderHash,
      });
      if (!batch.ok) throw new Error(batch.reason);
      return overlay.applyVerifiedBatch(batch, ctx);
    };
    return { apply, mkTx };
  };

  it.each([
    [{ maxSoftBytes: 2_500 }, "overlay_memory_budget_exceeded"],
    [{ maxSoftTxs: 2 }, "overlay_capacity_exceeded"],
  ] as const)(
    "refuses a whole batch at %o and keeps the gap",
    async (limits, reason) => {
      const { apply, mkTx } = fixture();
      const overlay = new MgNodeSoftOverlay(limits);
      expect((await apply(overlay, 1n, [mkTx(1)])).accepted).toBe(true);
      expect(await apply(overlay, 2n, [mkTx(2), mkTx(3)])).toEqual({
        accepted: false,
        reason,
      });
      expect(overlay.stats()).toMatchObject({
        overlayTxs: 1,
        droppedBatches: 1,
      });
      // A small later batch still cannot skip the missing spends.
      expect(await apply(overlay, 3n, [mkTx(4)])).toEqual({
        accepted: false,
        reason: "sequence_gap",
      });
    },
  );

  it("preserves only a complete prefix with no conflicting spend and a live output for the suffix", async () => {
    const { apply, mkTx } = fixture();
    const first = mkTx(10);
    const child = mkTx(11, first.producedOutputs[0]!.outRef);
    const other = mkTx(12);
    const cross = child.producedOutputs[0]!.outRef;
    const suffix = mkTx(13, cross);
    const conflict = makeOutRef(makeTxId(99_999).toString("hex"), 0);
    const txs = [
      first,
      child,
      other,
      { ...suffix, spentOutRefs: [cross, conflict] },
    ];
    const id = (tx: SoftFeedTxDelta) => tx.txId.toString("hex");
    const block = {
      headerHash: PARENT_2_HEX,
      prevHeaderHash: PARENT_1_HEX,
      txIds: [first, other, child].map(id),
      spent: [first, other].map((tx) => tx.spentOutRefs[0]!.toString("hex")),
      producedOutRefs: [other, child].map((tx) =>
        tx.producedOutputs[0]!.outRef.toString("hex"),
      ),
    };
    const rebase = async (changes: Partial<typeof block>) => {
      const overlay = new MgNodeSoftOverlay();
      expect((await apply(overlay, 1n, txs)).accepted).toBe(true);
      const result = overlay.rebaseOnLandedBlock({ ...block, ...changes });
      return { overlay, result };
    };
    const { overlay, result } = await rebase({});
    expect(result).toEqual({
      action: "rebased_partial",
      evictedTxs: 3,
      remainingTxs: 1,
    });
    expect(overlay.isSpent(cross)).toBe(true);
    expect(overlay.stats().overlaySpentOutRefs).toBe(2);
    for (const changes of [
      { txIds: [first, other, other].map(id) },
      { txIds: [first, suffix, child].map(id) },
      { producedOutRefs: [block.producedOutRefs[0]!] },
      { spent: [...block.spent, conflict.toString("hex")] },
    ]) {
      const cleared = await rebase(changes);
      expect(cleared.result).toEqual({
        action: "cleared",
        evictedTxs: 4,
        remainingTxs: 0,
      });
      expect(cleared.overlay.active).toBe(false);
    }
  });
});
