import {
  SIM_ORIGIN,
  SimChain,
  type SimTx,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import {
  readWatcherObservation,
  WATCHER_QUEUE_CHECKPOINTS_TABLE,
} from "@al-ft/midgard-replica/l1-follower";
import { describe, expect, it } from "vitest";

import {
  commitTx,
  initTx,
  mergeTx,
  queueState,
  SIM_HUB_ORACLE_ONE_SHOT,
} from "../support/l1-follower-state-queue-traffic.js";
import {
  applyAll,
  AUTHORITY,
  D,
  openStore,
  SOURCE_ID,
} from "../support/l1-follower-store-reset.js";

describe("O(1) watcher_queue_checkpoints and memoized readWatcherObservation", () => {
  it("keeps checkpoint JSON size O(1) as queue grows and records queueDelta without full queue arrays", async () => {
    const store = openStore(":memory:");
    await store.start();
    try {
      await store.initialize(SIM_ORIGIN);
      store.watchProtocolInit(SIM_HUB_ORACLE_ONE_SHOT);
      const chain = new SimChain(simUniverse(), SIM_ORIGIN);
      const forward = async (...txs: SimTx[]) =>
        applyAll(store, [chain.forward(txs).event]);

      await forward(initTx(D));
      const blockCount = 25;
      for (let i = 0; i < blockCount; i += 1) {
        const state = queueState(chain, D);
        expect(state).not.toBeNull();
        await forward(commitTx(state!, D));
      }
      const beforeMerge = queueState(chain, D);
      expect(beforeMerge?.length).toBe(blockCount + 1);
      await forward(mergeTx(beforeMerge!, D));

      const rows = await store.transaction("read", (tx) =>
        tx.query(
          `SELECT block_slot, transition, failure
           FROM ${WATCHER_QUEUE_CHECKPOINTS_TABLE}
           ORDER BY block_slot ASC, tx_index ASC`,
          [],
        ),
      );
      expect(rows).toHaveLength(1 + blockCount + 1);
      for (const row of rows) {
        expect(row.failure).toBeNull();
        const raw = row.transition as string;
        const parsed = JSON.parse(raw) as Record<string, unknown>;
        expect(parsed).toHaveProperty("queueDelta");
        expect(parsed).not.toHaveProperty("previousQueue");
        expect(parsed).not.toHaveProperty("nextQueue");
      }

      // Row 2 is the second append (node -> node, queue 2 -> 3);
      // row `blockCount` is the 25th append (node -> node, queue 25 -> 26).
      // O(1) delta checkpoints must stay constant size, not grow linearly with queue length.
      const secondAppendBytes = Buffer.byteLength(
        rows[2]!.transition as string,
        "utf8",
      );
      const lastAppendBytes = Buffer.byteLength(
        rows[blockCount]!.transition as string,
        "utf8",
      );
      expect(Math.abs(lastAppendBytes - secondAppendBytes)).toBeLessThan(16);

      const mergeParsed = JSON.parse(
        rows[rows.length - 1]!.transition as string,
      ) as {
        readonly queueDelta: {
          readonly previousLength: number;
          readonly nextLength: number;
          readonly consumedNodes: readonly unknown[];
          readonly producedNodes: readonly unknown[];
        };
      };
      expect(mergeParsed.queueDelta.previousLength).toBe(blockCount + 1);
      expect(mergeParsed.queueDelta.nextLength).toBe(blockCount);
      expect(mergeParsed.queueDelta.consumedNodes).toHaveLength(2);
      expect(mergeParsed.queueDelta.producedNodes).toHaveLength(1);
    } finally {
      await store.close();
    }
  });

  it("memoizes observations across unchanged blocks, recomputes on releaseDepth crossing, and invalidates on rollback", async () => {
    const store = openStore(":memory:");
    await store.start();
    try {
      await store.initialize(SIM_ORIGIN);
      store.watchProtocolInit(SIM_HUB_ORACLE_ONE_SHOT);
      const chain = new SimChain(simUniverse(), SIM_ORIGIN);
      const forward = async (...txs: SimTx[]) =>
        applyAll(store, [chain.forward(txs).event]);
      const observe = (depth = 1, releaseDepth = 4) =>
        readWatcherObservation(store, {
          authority: AUTHORITY,
          sourceId: SOURCE_ID,
          depth,
          releaseDepth,
        });

      await forward(initTx(D)); // height 1 (lock anchored at 1)
      await forward(); // height 2
      const state0 = queueState(chain, D);
      await forward(commitTx(state0!, D)); // height 3 (lock depth 3 = finalized; header anchored at 3)

      // Exact same tip returns the cached observation object.
      const obs3 = await observe(1, 3);
      const obs3Again = await observe(1, 3);
      expect(obs3.kind).toBe("ok");
      expect(obs3Again.kind).toBe("ok");
      if (obs3.kind !== "ok" || obs3Again.kind !== "ok") return;
      expect(obs3Again.observation).toBe(obs3.observation);
      expect(obs3.observation.finalizedCorrectionLock?.finalityDepth).toBe("3");
      expect(obs3.observation.finalizedHeaders[0]!.finalityDepth).toBe("1");

      // Advance 1 empty block (height 4: header depth is 2 < releaseDepth 3, lock already finalized):
      // finalizedHeaders & finalizedQueue must be reused by reference.
      await forward();
      const obs4 = await observe(1, 3);
      expect(obs4.kind).toBe("ok");
      if (obs4.kind !== "ok") return;
      expect(obs4.observation.finalizedHeaders).toBe(
        obs3.observation.finalizedHeaders,
      );
      expect(obs4.observation.finalizedQueue).toBe(
        obs3.observation.finalizedQueue,
      );
      expect(obs4.observation.observationDigest).not.toBe(
        obs3.observation.observationDigest,
      );

      // Advance 1 more empty block (height 5: header depth reaches releaseDepth = 3):
      // memo must recompute finalityDepth from "1" to "3".
      await forward();
      const obs5 = await observe(1, 3);
      expect(obs5.kind).toBe("ok");
      if (obs5.kind !== "ok") return;
      expect(obs5.observation.finalizedHeaders[0]!.finalityDepth).toBe("3");

      // Append a second block, then roll back 1 block: memo must invalidate and drop it.
      const state1 = queueState(chain, D);
      await forward(commitTx(state1!, D));
      const obs6 = await observe(1, 3);
      expect(obs6.kind).toBe("ok");
      if (obs6.kind !== "ok") return;
      expect(obs6.observation.finalizedHeaders).toHaveLength(2);

      chain.backward(1);
      expect((await store.rewind(chain.tip.point)).kind).toBe("rewound");
      const afterRollback = await observe(1, 3);
      expect(afterRollback.kind).toBe("ok");
      if (afterRollback.kind !== "ok") return;
      expect(afterRollback.observation.finalizedHeaders).toHaveLength(1);
      expect(afterRollback.observation.finalizedQueue).toHaveLength(2);
    } finally {
      await store.close();
    }
  });
});
