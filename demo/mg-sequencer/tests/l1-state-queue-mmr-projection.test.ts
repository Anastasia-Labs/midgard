import type { FactStore, OutRef } from "@al-ft/midgard-l1-follower";
import { simTxHash } from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { queueTerminalProjection } from "../src/l1-queue-terminals/projection.js";
import { QUEUE_TERMINALS_TABLE } from "../src/l1-queue-terminals/schema.js";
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
      const store = await open(
        [
          stateQueueProjection(SIM_QUEUE_CONFIG),
          queueTerminalProjection(SIM_QUEUE_CONFIG),
        ],
        10,
      );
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

      // A single transaction spends the three nodes in ledger order. Only
      // withdrawal and forced-transaction leaves enter the MMR, in queue order.
      await chain.forward([
        {
          inputs: [ref3, rootRef, ref2, ref1],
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
      const terminals = await store.transaction("read", (tx) =>
        tx.query(
          `SELECT header_hash, terminal_outcome FROM ${QUEUE_TERMINALS_TABLE}`,
          [],
        ),
      );
      expect(
        new Map(
          terminals.map((row) => [
            Buffer.from(row.header_hash as Uint8Array).toString("hex"),
            row.terminal_outcome,
          ]),
        ),
      ).toEqual(
        new Map([
          [h1Hash, "merged_prefix"],
          [h2Hash, "merged_prefix"],
          [h3Hash, "merged"],
        ]),
      );
      const batchLeaves = await store.transaction(
        "read",
        readConfirmedMmrLeavesIn,
      );
      expect(batchLeaves.map((l) => l.headerHash)).toEqual([h1Hash, h3Hash]);
      const batchPeaks = await store.transaction(
        "read",
        readConfirmedMmrPeaksIn,
      );
      expect(SDK.buildMmrAppendWitnessFromPeaks(batchPeaks).currentRoot).toBe(
        SDK.computeMmrRoot([leaf1, leaf3]),
      );
      await chain.backward(1);
      expect(await store.transaction("read", readConfirmedMmrLeavesIn)).toEqual(
        [],
      );
      expect(await store.transaction("read", readConfirmedMmrPeaksIn)).toEqual(
        SDK.EMPTY_MMR_PEAK_STATE,
      );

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
      expect(SDK.buildMmrAppendWitnessFromPeaks(peaks)).toEqual({
        witness: SDK.buildMmrAppendWitness(leaves),
        currentRoot: SDK.computeMmrRoot(leaves),
      });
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
      expect(SDK.buildMmrAppendWitnessFromPeaks(peaksAfterRollback)).toEqual({
        witness: SDK.buildMmrAppendWitness(afterRollback),
        currentRoot: SDK.computeMmrRoot(afterRollback),
      });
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
        expect(SDK.buildMmrAppendWitnessFromPeaks(peaks)).toEqual({
          witness: SDK.buildMmrAppendWitness(expectedLeaves),
          currentRoot: SDK.computeMmrRoot(expectedLeaves),
        });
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

      // 1. Merge blocks 6 and 7 in ONE SINGLE L1 block (6 -> 7 -> 8: opens
      //    height-0 peak and immediately collapses heights 0..2 into height-3
      //    peak inside the same slot), then verify rollback rewinds both cleanly.
      const preMultiRootRef = rootRef;
      const preMultiLeaves = [...expectedLeaves];
      const tx6InBlock = mergeTx(6, rootRef);
      const tx6Hash = simTxHash(tx6InBlock);
      const tx7InBlock = mergeTx(7, { txHash: tx6Hash, index: 0 });
      const [m6Hash, m7Hash] = await chain.forward([tx6InBlock, tx7InBlock]);
      expect(m6Hash).toEqual(tx6Hash);
      expect(m7Hash).toBeDefined();
      await assertParity();

      await chain.backward(1);
      rootRef = preMultiRootRef;
      expectedLeaves = [...preMultiLeaves];
      await assertParity();

      // 2. Merge block 6 alone (count = 7), then merge blocks 7 and 8 inside ONE
      //    SINGLE L1 block (count 7 -> 8 -> 9: collapses 3 peaks into height-3
      //    peak and opens a new height-0 peak in the same slot).
      const [single6Hash] = await chain.forward([mergeTx(6, rootRef)]);
      rootRef = { txHash: single6Hash!, index: 0 };
      await assertParity();

      const tx7SameSlot = mergeTx(7, rootRef);
      const tx7SameSlotHash = simTxHash(tx7SameSlot);
      const tx8SameSlot = mergeTx(8, { txHash: tx7SameSlotHash, index: 0 });
      const [sameBlockTx0, sameBlockTx1] = await chain.forward([
        tx7SameSlot,
        tx8SameSlot,
      ]);
      expect(sameBlockTx0).toEqual(tx7SameSlotHash);
      rootRef = { txHash: sameBlockTx1!, index: 0 };
      await assertParity();

      // Roll back both the same-block (7, 8) merge and block 6 merge (depth 2 <= k)
      // back to count = 6 (preMultiLeaves).
      await chain.backward(2);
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
          inputs: [rootRef, ...nodeRefs.slice(6)],
          outputs: [
            queueOutput(
              ROOT,
              rootDatum(hashes[5]!, altHash6, headers[5]!.endTime, {
                eventBlocksCount: BigInt(expectedLeaves.length),
                mmrRoot: SDK.computeMmrRoot(expectedLeaves),
              }),
            ),
            queueOutput(PREFIX + altHash6, nodeDatum(altHeader6, null, null)),
          ],
          nonce: nonce(),
        },
      ]);
      expectedLeaves = [...expectedLeaves, altLeaf6];
      await chain.forward([
        {
          inputs: [
            { txHash: altNodeTx!, index: 0 },
            { txHash: altNodeTx!, index: 1 },
          ],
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
