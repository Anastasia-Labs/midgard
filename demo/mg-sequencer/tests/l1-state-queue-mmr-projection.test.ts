import type { FactStore, OutRef } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { stateQueueTrackedSet } from "../src/l1-state-queue/config.js";
import {
  readConfirmedMmrLeafByHeaderIn,
  readConfirmedMmrLeavesIn,
  readConfirmedMmrPeaksIn,
} from "../src/l1-state-queue/landed.js";
import { stateQueueProjection } from "../src/l1-state-queue/projection.js";
import { CONFIRMED_MMR_PEAKS_TABLE } from "../src/l1-state-queue/schema.js";
import {
  ChainDriver,
  storeOpener,
  testDatabases,
} from "./helpers/l1-events-store.js";
import {
  nodeDatum,
  queueOutput,
  rootDatum,
  SIM_QUEUE_CONFIG,
  simHeader,
} from "./helpers/state-queue-sim.fixtures.js";

const databases = testDatabases();
const opened: FactStore[] = [];
afterEach(async () => {
  await Promise.all(opened.splice(0).map((store) => store.close()));
});
afterAll(async () => {
  await databases.dropAll();
});

const GENESIS = "00".repeat(28);
const ROOT = SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME;
const PREFIX = SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX;

describe.each(["sqlite", "postgres"] as const)(
  "state-queue confirmed MMR leaf projection (%s)",
  (dialect) => {
    const open = storeOpener(dialect, databases);

    it("appends event-bearing merges, skips no-op merges, supports header lookup, and rewinds on rollback", async () => {
      const store = await open([stateQueueProjection(SIM_QUEUE_CONFIG)], 10);
      opened.push(store);
      const chain = new ChainDriver(
        store,
        stateQueueTrackedSet(SIM_QUEUE_CONFIG),
      );
      await chain.init();
      const outside = () => chain.chain.outsideInput();
      const nonce = () => chain.chain.nonce();

      const h1: SDK.Header = {
        ...simHeader(1, GENESIS),
        withdrawalsRoot: "11".repeat(32),
        forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      };
      const h1Hash = SDKStateQueue.stateQueueHeaderHash(h1);
      const h2: SDK.Header = {
        ...simHeader(2, h1Hash),
        depositsRoot: "22".repeat(32),
        withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      };
      const h2Hash = SDKStateQueue.stateQueueHeaderHash(h2);
      const h3: SDK.Header = {
        ...simHeader(3, h2Hash),
        withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        forcedTransactionsRoot: "33".repeat(32),
      };
      const h3Hash = SDKStateQueue.stateQueueHeaderHash(h3);

      const [initTx] = await chain.forward([
        {
          inputs: [outside()],
          outputs: [
            queueOutput(ROOT, rootDatum(GENESIS, h1Hash)),
            queueOutput(PREFIX + h1Hash, nodeDatum(h1, null, h2Hash)),
            queueOutput(PREFIX + h2Hash, nodeDatum(h2, null, h3Hash)),
            queueOutput(PREFIX + h3Hash, nodeDatum(h3, null, null)),
          ],
          nonce: nonce(),
        },
      ]);
      let rootRef: OutRef = { txHash: initTx!, index: 0 };
      const ref1: OutRef = { txHash: initTx!, index: 1 };
      const ref2: OutRef = { txHash: initTx!, index: 2 };
      const ref3: OutRef = { txHash: initTx!, index: 3 };

      const leaf1 = {
        withdrawalsRoot: h1.withdrawalsRoot,
        forcedTransactionsRoot: h1.forcedTransactionsRoot,
      };
      const leaf3 = {
        withdrawalsRoot: h3.withdrawalsRoot,
        forcedTransactionsRoot: h3.forcedTransactionsRoot,
      };

      // 1. Merge event-bearing block h1 -> appends leaf_index 0.
      const [merge1] = await chain.forward([
        {
          inputs: [rootRef, ref1],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(h1Hash, h2Hash, h1.endTime, {
                eventBlocksCount: 1n,
                mmrRoot: SDK.computeMmrRoot([leaf1]),
              }),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      rootRef = { txHash: merge1!, index: 0 };

      // 2. Merge deposit-only block h2 -> event_blocks_count stays 1, no leaf appended.
      const [merge2] = await chain.forward([
        {
          inputs: [rootRef, ref2],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(h2Hash, h3Hash, h2.endTime, {
                eventBlocksCount: 1n,
                mmrRoot: SDK.computeMmrRoot([leaf1]),
              }),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      rootRef = { txHash: merge2!, index: 0 };

      // 3. Merge forced-tx block h3 -> appends leaf_index 1.
      await chain.forward([
        {
          inputs: [rootRef, ref3],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(h3Hash, null, h3.endTime, {
                eventBlocksCount: 2n,
                mmrRoot: SDK.computeMmrRoot([leaf1, leaf3]),
              }),
            ),
          ],
          nonce: nonce(),
        },
      ]);

      const leaves = await store.transaction("read", (tx) =>
        readConfirmedMmrLeavesIn(tx),
      );
      expect(leaves.map((l) => [l.leafIndex, l.headerHash])).toEqual([
        [0, h1Hash],
        [1, h3Hash],
      ]);
      const peaks = await store.transaction("read", (tx) =>
        readConfirmedMmrPeaksIn(tx),
      );
      expect(peaks.eventBlocksCount).toBe(2n);
      expect(SDK.buildMmrAppendWitnessFromPeaks(peaks)).toEqual(
        SDK.buildMmrAppendWitnessWithRoot(leaves),
      );
      expect(
        await store.transaction("read", (tx) =>
          readConfirmedMmrLeafByHeaderIn(tx, h3Hash),
        ),
      ).toMatchObject({
        leafIndex: 1,
        headerHash: h3Hash,
        forcedTransactionsRoot: h3.forcedTransactionsRoot,
      });
      expect(
        await store.transaction("read", (tx) =>
          readConfirmedMmrLeafByHeaderIn(tx, h2Hash),
        ),
      ).toBeUndefined();

      // 4. Roll back merge of h3 -> leaf_index 1 disappears via from_slot rewind,
      // and peaks rewind cleanly back to the single height-0 peak for leaf1.
      await chain.backward(1);
      const afterRollback = await store.transaction("read", (tx) =>
        readConfirmedMmrLeavesIn(tx),
      );
      expect(afterRollback.map((l) => [l.leafIndex, l.headerHash])).toEqual([
        [0, h1Hash],
      ]);
      const peaksAfterRollback = await store.transaction("read", (tx) =>
        readConfirmedMmrPeaksIn(tx),
      );
      expect(peaksAfterRollback.eventBlocksCount).toBe(1n);
      expect(SDK.buildMmrAppendWitnessFromPeaks(peaksAfterRollback)).toEqual(
        SDK.buildMmrAppendWitnessWithRoot(afterRollback),
      );
      expect(
        await store.transaction("read", (tx) =>
          readConfirmedMmrLeafByHeaderIn(tx, h3Hash),
        ),
      ).toBeUndefined();
    });

    it("maintains exact O(log N) peak parity across power-of-2 merges, same-block multi-merges, rollbacks, re-forks, and k-deep pruning", async () => {
      const k = 4;
      const store = await open([stateQueueProjection(SIM_QUEUE_CONFIG)], k);
      opened.push(store);
      const chain = new ChainDriver(
        store,
        stateQueueTrackedSet(SIM_QUEUE_CONFIG),
      );
      await chain.init();
      const outside = () => chain.chain.outsideInput();
      const nonce = () => chain.chain.nonce();

      const totalBlocks = 10;
      const headers: SDK.Header[] = [];
      const hashes: string[] = [];
      for (let i = 1; i <= totalBlocks; i += 1) {
        const prev = i === 1 ? GENESIS : hashes[i - 2]!;
        const header: SDK.Header = {
          ...simHeader(i, prev),
          withdrawalsRoot: i.toString(16).padStart(2, "0").repeat(32),
          forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        };
        headers.push(header);
        hashes.push(SDKStateQueue.stateQueueHeaderHash(header));
      }

      const [initTx] = await chain.forward([
        {
          inputs: [outside()],
          outputs: [
            queueOutput(ROOT, rootDatum(GENESIS, hashes[0]!)),
            ...headers.map((header, idx) =>
              queueOutput(
                PREFIX + hashes[idx]!,
                nodeDatum(header, null, hashes[idx + 1] ?? null),
              ),
            ),
          ],
          nonce: nonce(),
        },
      ]);

      let rootRef: OutRef = { txHash: initTx!, index: 0 };
      const nodeRefs: OutRef[] = headers.map((_, idx) => ({
        txHash: initTx!,
        index: idx + 1,
      }));
      let expectedLeaves: SDK.MmrLeafInput[] = [];

      const assertParity = async () => {
        const [leaves, peaks] = await store.transaction("read", async (tx) => [
          await readConfirmedMmrLeavesIn(tx),
          await readConfirmedMmrPeaksIn(tx),
        ]);
        expect(leaves).toHaveLength(expectedLeaves.length);
        expect(peaks.eventBlocksCount).toBe(BigInt(expectedLeaves.length));
        expect(SDK.buildMmrAppendWitnessFromPeaks(peaks)).toEqual(
          SDK.buildMmrAppendWitnessWithRoot(expectedLeaves),
        );
      };

      const mergeTx = (idx: number, inputRoot: OutRef) => {
        const header = headers[idx]!;
        const hash = hashes[idx]!;
        const nextLeaf = {
          withdrawalsRoot: header.withdrawalsRoot,
          forcedTransactionsRoot: header.forcedTransactionsRoot,
        };
        const nextLeaves = [...expectedLeaves, nextLeaf];
        const nextRoot = SDK.computeMmrRoot(nextLeaves);
        expectedLeaves = nextLeaves;
        return {
          inputs: [inputRoot, nodeRefs[idx]!],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(hash, hashes[idx + 1] ?? null, header.endTime, {
                eventBlocksCount: BigInt(nextLeaves.length),
                mmrRoot: nextRoot,
              }),
            ),
          ],
          nonce: nonce(),
        };
      };

      // Merge blocks 0..5 one per L1 block (crosses 1, 2, 3, 4, 5, 6).
      for (let i = 0; i < 6; i += 1) {
        const [txHash] = await chain.forward([mergeTx(i, rootRef)]);
        rootRef = { txHash: txHash!, index: 0 };
        await assertParity();
      }

      // Prune k-deep closed peak rows; live peaks and rollback-window peaks stay intact.
      const pruned = await store.prune();
      expect("kind" in pruned).toBe(false);
      await assertParity();

      // Merge blocks 6 and 7 in a SINGLE L1 block (crosses 6 -> 7 -> 8, full 3-peak carry!).
      const preMultiRootRef = rootRef;
      const preMultiLeaves = [...expectedLeaves];
      const tx6 = mergeTx(6, rootRef);
      const [m6Hash] = await chain.forward([tx6]);
      rootRef = { txHash: m6Hash!, index: 0 };
      await assertParity();

      // Merge blocks 7 and 8 in one L1 block (count 7 -> 8 -> 9: collapses 3 peaks into height-3 peak, then opens height-0 peak in the same slot).
      const preDoubleSlotRootRef = rootRef;
      const preDoubleSlotLeaves = [...expectedLeaves];
      const tx7 = mergeTx(7, rootRef);
      const [m7Hash] = await chain.forward([tx7]);
      const midRootRef: OutRef = { txHash: m7Hash!, index: 0 };
      await assertParity();

      // Roll back block 7 merge, then replay both 7 and 8 in the same L1 block.
      await chain.backward(1);
      rootRef = preDoubleSlotRootRef;
      expectedLeaves = [...preDoubleSlotLeaves];
      await assertParity();

      const header7 = headers[7]!;
      const header8 = headers[8]!;
      const leaf7 = {
        withdrawalsRoot: header7.withdrawalsRoot,
        forcedTransactionsRoot: header7.forcedTransactionsRoot,
      };
      const leaf8 = {
        withdrawalsRoot: header8.withdrawalsRoot,
        forcedTransactionsRoot: header8.forcedTransactionsRoot,
      };
      const leavesAfter7 = [...expectedLeaves, leaf7];
      const leavesAfter8 = [...leavesAfter7, leaf8];
      const sameBlockRoot7Tx = {
        inputs: [rootRef, nodeRefs[7]!],
        outputs: [
          queueOutput(
            ROOT,
            rootDatum(hashes[7]!, hashes[8]!, header7.endTime, {
              eventBlocksCount: BigInt(leavesAfter7.length),
              mmrRoot: SDK.computeMmrRoot(leavesAfter7),
            }),
          ),
        ],
        nonce: nonce(),
      };
      const [sameBlockTx0] = await chain.forward([sameBlockRoot7Tx]);
      // Now merge block 8 on a second block, then roll back 2 blocks to preMultiLeaves (depth 3 <= k).
      const [sameBlockTx1] = await chain.forward([
        {
          inputs: [{ txHash: sameBlockTx0!, index: 0 }, nodeRefs[8]!],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(hashes[8]!, hashes[9]!, header8.endTime, {
                eventBlocksCount: BigInt(leavesAfter8.length),
                mmrRoot: SDK.computeMmrRoot(leavesAfter8),
              }),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      void midRootRef;
      rootRef = { txHash: sameBlockTx1!, index: 0 };
      expectedLeaves = leavesAfter8;
      await assertParity();

      // Roll back 3 blocks (back to count = 6, preMultiLeaves).
      await chain.backward(3);
      rootRef = preMultiRootRef;
      expectedLeaves = [...preMultiLeaves];
      await assertParity();

      // Re-fork at count = 6 with a different withdrawalsRoot on block 6.
      const altHeader6: SDK.Header = {
        ...headers[6]!,
        withdrawalsRoot: "fe".repeat(32),
      };
      const altHash6 = SDKStateQueue.stateQueueHeaderHash(altHeader6);
      const altLeaf6 = {
        withdrawalsRoot: altHeader6.withdrawalsRoot,
        forcedTransactionsRoot: altHeader6.forcedTransactionsRoot,
      };
      const [altNodeTx] = await chain.forward([
        {
          inputs: [outside()],
          outputs: [
            queueOutput(PREFIX + altHash6, nodeDatum(altHeader6, null, null)),
          ],
          nonce: nonce(),
        },
      ]);
      expectedLeaves = [...expectedLeaves, altLeaf6];
      await chain.forward([
        {
          inputs: [rootRef, { txHash: altNodeTx!, index: 0 }],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(altHash6, null, altHeader6.endTime, {
                eventBlocksCount: BigInt(expectedLeaves.length),
                mmrRoot: SDK.computeMmrRoot(expectedLeaves),
              }),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      await assertParity();

      // Verify closed historical peaks were bounded and pruned by k-deep retention.
      for (let pad = 0; pad < k + 2; pad += 1) {
        await chain.forward([]);
      }
      await store.prune();
      const totalPeakRows = await store.transaction("read", async (tx) => {
        const rows = await tx.query(
          `SELECT COUNT(*) AS count FROM ${CONFIRMED_MMR_PEAKS_TABLE}`,
        );
        return Number(rows[0]?.count ?? 0);
      });
      // Count is 7 = 0b111 -> exactly 3 live peaks and 0 unpruned closed peaks.
      expect(totalPeakRows).toBe(3);
      await assertParity();
    });
  },
);
