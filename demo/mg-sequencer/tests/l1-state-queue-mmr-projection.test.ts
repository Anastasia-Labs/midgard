import type { FactStore, OutRef } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { stateQueueTrackedSet } from "../src/l1-state-queue/config.js";
import {
  readConfirmedMmrLeafByHeaderIn,
  readConfirmedMmrLeavesIn,
} from "../src/l1-state-queue/landed.js";
import { stateQueueProjection } from "../src/l1-state-queue/projection.js";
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

      // 4. Roll back merge of h3 -> leaf_index 1 disappears via from_slot rewind.
      await chain.backward(1);
      const afterRollback = await store.transaction("read", (tx) =>
        readConfirmedMmrLeavesIn(tx),
      );
      expect(afterRollback.map((l) => [l.leafIndex, l.headerHash])).toEqual([
        [0, h1Hash],
      ]);
      expect(
        await store.transaction("read", (tx) =>
          readConfirmedMmrLeafByHeaderIn(tx, h3Hash),
        ),
      ).toBeUndefined();
    });
  },
);
