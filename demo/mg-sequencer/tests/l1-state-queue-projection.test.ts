import type { FactStore, OutRef } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { stateQueueTrackedSet } from "../src/l1-state-queue/config.js";
import { tryIncrementalHealthIn } from "../src/l1-state-queue/derive.health.js";
import {
  landedStateQueueIn,
  readStateQueueBoundaryIn,
  readStateQueueCommitPacingIn,
  readStateQueueHeaderOutRefIn,
  readStateQueuePageIn,
  retainedQueueLedgerRootsIn,
} from "../src/l1-state-queue/landed.js";
import { stateQueueProjection } from "../src/l1-state-queue/projection.js";
import {
  ChainDriver,
  storeOpener,
  testDatabases,
} from "./helpers/l1-events-store.js";
import {
  nodeDatum,
  QUEUE_ADDRESS,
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
  "O(1)/O(Δ) state-queue projection (%s)",
  (dialect) => {
    const open = storeOpener(dialect, databases);

    it("indexes the four new children without walking the prior chain", async () => {
      const store = await open([stateQueueProjection(SIM_QUEUE_CONFIG)], 10);
      opened.push(store);
      const node = (nodeKey: string, nextKey: string | null) => ({
        kind: "node" as const,
        nodeKey,
        nextKey,
      });
      const before = {
        healthy: true,
        reason: null,
        detail: null,
        nodeCount: 1,
        policyOutputCount: 2,
      };
      const tail = node("a", null);
      const children = [
        node("b", "c"),
        node("c", "d"),
        node("d", "e"),
        node("e", null),
      ];
      const append = (first: string) =>
        store.transaction("read", (tx) =>
          tryIncrementalHealthIn(
            tx,
            before,
            [tail],
            [...children, node("a", first)],
          ),
        );
      expect(await append("b")).toEqual({
        ...before,
        nodeCount: 5,
        policyOutputCount: 6,
      });
      expect(await append("c")).toBeNull();
    });

    it("tracks incremental append, update, merge, middle removal, cursor pagination, and rollbacks", async () => {
      const store = await open([stateQueueProjection(SIM_QUEUE_CONFIG)], 10);
      opened.push(store);
      const chain = new ChainDriver(
        store,
        stateQueueTrackedSet(SIM_QUEUE_CONFIG),
      );
      await chain.init();
      const outside = () => chain.chain.outsideInput();
      const nonce = () => chain.chain.nonce();

      const [rootTx] = await chain.forward([
        {
          inputs: [outside()],
          outputs: [queueOutput(ROOT, rootDatum(GENESIS, null))],
          nonce: nonce(),
        },
      ]);
      let rootRef: OutRef = { txHash: rootTx!, index: 0 };
      let tailRef: OutRef = rootRef;
      let tailIsRoot = true;

      const headers: SDK.Header[] = [];
      const hashes: string[] = [];
      const refs: OutRef[] = [];

      // Append 10 blocks one by one.
      for (let i = 1; i <= 10; i += 1) {
        const prevHash = i === 1 ? GENESIS : hashes[i - 2]!;
        const header = simHeader(i, prevHash);
        const hash = SDKStateQueue.stateQueueHeaderHash(header);
        const [tx] = await chain.forward([
          {
            inputs: [tailRef],
            outputs: [
              tailIsRoot
                ? queueOutput(ROOT, rootDatum(GENESIS, hash))
                : queueOutput(
                    PREFIX + hashes[i - 2]!,
                    nodeDatum(headers[i - 2]!, null, hash),
                  ),
              queueOutput(PREFIX + hash, nodeDatum(header, null, null)),
            ],
            nonce: nonce(),
          },
        ]);
        if (tailIsRoot) {
          rootRef = { txHash: tx!, index: 0 };
          tailIsRoot = false;
        } else {
          refs[i - 2] = { txHash: tx!, index: 0 };
        }
        headers.push(header);
        hashes.push(hash);
        const newRef: OutRef = { txHash: tx!, index: 1 };
        refs.push(newRef);
        tailRef = newRef;
      }

      const readTx = <A>(
        targetStore: FactStore,
        fn: Parameters<FactStore["transaction"]>[1] extends (
          tx: infer T,
        ) => Promise<unknown>
          ? (tx: T) => Promise<A>
          : never,
      ) => targetStore.transaction("read", fn);

      // Check O(1) boundary matches full walk.
      const boundary = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(boundary.kind).toBe("ok");
      if (boundary.kind !== "ok") return;
      expect(boundary.queue.healthy).toBe(true);
      expect(boundary.queue.blockCount).toBe(10);
      expect(boundary.queue.hasProvenFraud).toBe(false);
      expect(boundary.queue.head?.headerHash).toBe(hashes[0]);
      expect(boundary.queue.tail?.headerHash).toBe(hashes[9]);

      // Check O(1) live-header probe.
      const liveHit = await readTx(store, (tx) =>
        readStateQueueHeaderOutRefIn(tx, store.dialect, hashes[5]!),
      );
      const liveMiss = await readTx(store, (tx) =>
        readStateQueueHeaderOutRefIn(tx, store.dialect, "ff".repeat(28)),
      );
      expect(liveHit.kind === "ok" && liveHit.outRef !== null).toBe(true);
      expect(liveMiss.kind === "ok" && liveMiss.outRef === null).toBe(true);

      // Walk all 10 blocks via O(pageSize) cursor pagination (page size 4 -> 4, 4, 2).
      const paged: string[] = [];
      let cursor: string | undefined;
      for (;;) {
        const page = await readTx(store, (tx) =>
          readStateQueuePageIn(tx, store.dialect, {
            limit: 4,
            ...(cursor === undefined ? {} : { cursorHeaderHex: cursor }),
          }),
        );
        expect(page.kind).toBe("ok");
        if (page.kind !== "ok") return;
        expect(page.healthy).toBe(true);
        expect(page.headerCount).toBe(10);
        paged.push(...page.headers);
        if (!page.hasMore) break;
        cursor = page.headers.at(-1);
        expect(cursor).toBeDefined();
      }
      expect(paged).toEqual(hashes);

      // Unknown cursor reports cursor_stale cleanly.
      const missingCursor = await readTx(store, (tx) =>
        readStateQueuePageIn(tx, store.dialect, {
          limit: 4,
          cursorHeaderHex: "ee".repeat(28),
        }),
      );
      expect(missingCursor).toEqual({ kind: "cursor_stale" });

      // In-place update on node 3 (e.g., DA challenge published).
      const [updTx] = await chain.forward([
        {
          inputs: [refs[2]!],
          outputs: [
            queueOutput(
              PREFIX + hashes[2]!,
              nodeDatum(
                headers[2]!,
                { Published: { terminal_commitment: "22".repeat(32) } },
                hashes[3]!,
              ),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      refs[2] = { txHash: updTx!, index: 0 };
      const afterUpdateFull = await readTx(store, (tx) =>
        landedStateQueueIn(tx, store.dialect),
      );
      expect(afterUpdateFull.kind).toBe("ok");
      if (afterUpdateFull.kind !== "ok") return;
      expect(afterUpdateFull.queue.nodes[2]?.daStatus).toBe(
        `Published:${"00".repeat(32)}:${"22".repeat(32)}`,
      );

      // Merge head (node 0): root advances to hashes[1], node 0 burned.
      const preMergeRootRef = rootRef;
      const [mergeTx] = await chain.forward([
        {
          inputs: [rootRef, refs[0]!],
          outputs: [queueOutput(ROOT, rootDatum(hashes[0]!, hashes[1]!))],
          nonce: nonce(),
        },
      ]);
      rootRef = { txHash: mergeTx!, index: 0 };

      // Splice out a middle node (node 3): node 2 now points to node 4.
      await chain.forward([
        {
          inputs: [refs[2]!, refs[3]!],
          outputs: [
            queueOutput(
              PREFIX + hashes[2]!,
              nodeDatum(headers[2]!, null, hashes[4]!),
            ),
          ],
          nonce: nonce(),
        },
      ]);

      const afterEdits = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(afterEdits.kind).toBe("ok");
      if (afterEdits.kind !== "ok") return;
      expect(afterEdits.queue.healthy).toBe(true);
      expect(afterEdits.queue.blockCount).toBe(8);
      expect(afterEdits.queue.root?.headerHash).toBe(hashes[0]);
      expect(afterEdits.queue.head?.headerHash).toBe(hashes[1]);
      expect(afterEdits.queue.tail?.headerHash).toBe(hashes[9]);

      // Full walk agrees with boundary.
      const full = await readTx(store, (tx) =>
        landedStateQueueIn(tx, store.dialect),
      );
      expect(full.kind).toBe("ok");
      if (full.kind !== "ok") return;
      expect(full.queue.healthy).toBe(true);
      expect(full.queue.nodes.map((n) => n.headerHash)).toEqual([
        hashes[1],
        hashes[2],
        hashes[4],
        hashes[5],
        hashes[6],
        hashes[7],
        hashes[8],
        hashes[9],
      ]);

      // Roll back the middle removal and merge -> blockCount returns to 10, head is hashes[0].
      await chain.backward(2);
      rootRef = preMergeRootRef;
      const afterRollback = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(afterRollback.kind).toBe("ok");
      if (afterRollback.kind !== "ok") return;
      expect(afterRollback.queue.healthy).toBe(true);
      expect(afterRollback.queue.blockCount).toBe(10);
      expect(afterRollback.queue.hasProvenFraud).toBe(false);
      expect(afterRollback.queue.root?.headerHash).toBe(GENESIS);
      expect(afterRollback.queue.head?.headerHash).toBe(hashes[0]);
      expect(afterRollback.queue.tail?.headerHash).toBe(hashes[9]);

      // In-place proven_fraud update on an interior node flips hasProvenFraud in O(1); rollback clears it.
      await chain.forward([
        {
          inputs: [refs[5]!],
          outputs: [
            queueOutput(
              PREFIX + hashes[5]!,
              nodeDatum(headers[5]!, null, hashes[6]!, "f0".repeat(32)),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      const withFraud = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(withFraud.kind === "ok" && withFraud.queue.hasProvenFraud).toBe(
        true,
      );
      const pacingFraud = await readTx(store, (tx) =>
        readStateQueueCommitPacingIn(tx, store.dialect),
      );
      expect(pacingFraud.kind).toBe("ok");
      if (pacingFraud.kind === "ok") {
        expect(pacingFraud.healthy).toBe(true);
        expect(pacingFraud.hasProvenFraud).toBe(true);
        expect(pacingFraud.tail?.blockTimeMs).toBe(Number(headers[9]!.endTime));
      }
      await chain.backward(1);
      const afterFraudRollback = await readTx(store, (tx) =>
        readStateQueueCommitPacingIn(tx, store.dialect),
      );
      expect(
        afterFraudRollback.kind === "ok" && afterFraudRollback.hasProvenFraud,
      ).toBe(false);

      // retainedQueueLedgerRootsIn filters retained nodes by block_time_ms without joining l1_outputs.
      const viewNow = (await store.currentView())!;
      const rootsRead = await readTx(store, (tx) =>
        retainedQueueLedgerRootsIn(
          tx,
          store.dialect,
          viewNow,
          Number(headers[7]!.endTime),
        ),
      );
      expect(rootsRead.kind).toBe("ok");
      if (rootsRead.kind === "ok") {
        expect(rootsRead.roots).toContain(headers[8]!.utxosRoot);
        expect(rootsRead.roots).toContain(headers[9]!.utxosRoot);
        expect(rootsRead.roots).not.toContain(headers[0]!.utxosRoot);
      }

      // Same-block concurrent merge (root+head) + append (tail) + rollback.
      const h11 = simHeader(11, hashes[9]!);
      const h11Hash = SDKStateQueue.stateQueueHeaderHash(h11);
      await chain.forward([
        {
          inputs: [rootRef, refs[0]!],
          outputs: [queueOutput(ROOT, rootDatum(hashes[0]!, hashes[1]!))],
          nonce: nonce(),
        },
        {
          inputs: [tailRef],
          outputs: [
            queueOutput(
              PREFIX + hashes[9]!,
              nodeDatum(headers[9]!, null, h11Hash),
            ),
            queueOutput(PREFIX + h11Hash, nodeDatum(h11, null, null)),
          ],
          nonce: nonce(),
        },
      ]);
      const sameBlock = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(sameBlock.kind).toBe("ok");
      if (sameBlock.kind === "ok") {
        expect(sameBlock.queue.healthy).toBe(true);
        expect(sameBlock.queue.blockCount).toBe(10);
        expect(sameBlock.queue.root?.headerHash).toBe(hashes[0]);
        expect(sameBlock.queue.head?.headerHash).toBe(hashes[1]);
        expect(sameBlock.queue.tail?.headerHash).toBe(h11Hash);
      }
      await chain.backward(1);

      // Unhealthy orphan output flips health to unhealthy (orphan_node); rollback heals.
      const orphanHeader = simHeader(99, "ee".repeat(28));
      const orphanHash = SDKStateQueue.stateQueueHeaderHash(orphanHeader);
      await chain.forward([
        {
          inputs: [chain.chain.outsideInput()],
          outputs: [
            queueOutput(
              PREFIX + orphanHash,
              nodeDatum(orphanHeader, null, null),
            ),
          ],
          nonce: nonce(),
        },
      ]);
      const unhealthy = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(unhealthy.kind).toBe("ok");
      if (unhealthy.kind === "ok") {
        expect(unhealthy.queue.healthy).toBe(false);
        expect(unhealthy.queue.reason).toBe("orphan_node");
      }
      await chain.backward(1);
      const healed = await readTx(store, (tx) =>
        readStateQueueBoundaryIn(tx, store.dialect),
      );
      expect(healed.kind === "ok" && healed.queue.healthy).toBe(true);

      // Seeding a fresh store via insertSeedOutputs populates node_l1_state_queue_* via seed hook.
      const seededStore = await open(
        [stateQueueProjection(SIM_QUEUE_CONFIG)],
        10,
      );
      opened.push(seededStore);
      const seedPoint = { slot: 50, hash: Buffer.alloc(32, 0x50) };
      await seededStore.initialize({
        point: seedPoint,
        height: 5,
      });
      const seeded = await seededStore.insertSeedOutputs(seedPoint, [
        {
          outRef: { txHash: Buffer.alloc(32, 0xa1), index: 0 },
          output: {
            address: QUEUE_ADDRESS,
            paymentCredential: null,
            stakeCredential: null,
            lovelace: 2_000_000n,
            assets: new Map([
              [SIM_QUEUE_CONFIG.policyId, new Map([[ROOT, 1n]])],
            ]),
            datumHash: null,
            datum: rootDatum(GENESIS, hashes[0]!),
            scriptRef: null,
          },
        },
        {
          outRef: { txHash: Buffer.alloc(32, 0xa2), index: 0 },
          output: {
            address: QUEUE_ADDRESS,
            paymentCredential: null,
            stakeCredential: null,
            lovelace: 2_000_000n,
            assets: new Map([
              [SIM_QUEUE_CONFIG.policyId, new Map([[PREFIX + hashes[0]!, 1n]])],
            ]),
            datumHash: null,
            datum: nodeDatum(headers[0]!, null, null),
            scriptRef: null,
          },
        },
      ]);
      expect(seeded?.kind).toBe("seeded");
      const seededBoundary = await readTx(seededStore, (tx) =>
        readStateQueueBoundaryIn(tx, seededStore.dialect),
      );
      expect(seededBoundary.kind).toBe("ok");
      if (seededBoundary.kind !== "ok") return;
      expect(seededBoundary.queue.healthy).toBe(true);
      expect(seededBoundary.queue.blockCount).toBe(1);
      expect(seededBoundary.queue.head?.headerHash).toBe(hashes[0]);
    });
  },
);
