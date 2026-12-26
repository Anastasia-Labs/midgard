import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { expect, it } from "vitest";

import { MempoolDB } from "../src/database/index.js";
import { planCommitContinuations } from "../src/workers/commit-block-header.continuations.js";
import { DEFAULT_COMMIT_BATCH_BUDGET_LIMITS } from "../src/workers/utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  openNativeFrameFixture,
  runNativeFrameDatabase,
} from "./helpers/commit-additive-native-fixture.js";
import { deferAdmissions } from "./helpers/pending-pool.js";

it.each([
  [20, 15],
  [20, 20],
  [15, 15],
])(
  "recovers a deferred prefix across pages, builds %i headers and promotes only the signed %i",
  async (maxBlocks, count) => {
    const h = await openNativeFrameFixture({ timeMs: Date.now() + 300_000 });
    try {
      const output = h.output(50_000_000_000n);
      let input = h.inputRef;
      const chain = Array.from({ length: 21 }, () => {
        const tx = h.signed(input, [], [output]);
        input = encodeMidgardSpendInputItem({ txId: tx.txId, outputIndex: 0 });
        return tx;
      });
      const {
        processed: first,
        handle,
        config,
      } = await h.build(chain[0]!, h.initial, h.root);
      const { baseLedger, nativeMpf, forcedValidation } = config;
      const rest = await runNativeFrameDatabase(
        Effect.gen(function* () {
          const sql = yield* SqlClient.SqlClient;
          for (const tx of chain)
            yield* sql`INSERT INTO mempool ${sql.insert(h.entry(tx))}`;
          // The prefix left by a prior worker spans multiple pages. Continue
          // across the old queue boundary without dropping or replaying a spend.
          yield* deferAdmissions(chain.slice(0, 4).map((tx) => tx.txId));
          // Each continuation keeps the unselected row and reads the next.
          const page = yield* MempoolDB.retrievePage({ limit: 2 });
          const pages = planCommitContinuations({
            scope: yield* Effect.scope,
            config: { baseLedger, nativeMpf, forcedValidation },
            candidates: [
              ...first.processedMempoolTxs,
              ...page.entries.slice(1),
            ],
            cursor: page.nextCursor,
            pageLimit: 2,
            upTo: new Date(h.time),
            time: new Date(h.time),
            maxBlocks,
            limits: { ...DEFAULT_COMMIT_BATCH_BUDGET_LIMITS, maxL2TxCount: 1 },
            daFrameLimitBytes: 64 * 1024 * 1024,
            seal: undefined,
            notifyParent: undefined,
          });
          yield* pages.onMempoolPrefix(first.processedMempoolTxs);
          return yield* pages.build(first);
        }).pipe(Effect.scoped),
      );
      expect(rest).toHaveLength(maxBlocks - 1);
      let base = h.root;
      for (const [index, child] of [first, ...rest].entries()) {
        expect(child.processedMempoolTxs.map((tx) => tx.tx_id)).toEqual([
          chain[index]!.txId,
        ]);
        expect(child.nativeMpfReplay.baseRoot.toString("hex")).toBe(base);
        expect(child.transitionTraceMembers[0]!.value).toMatchObject({
          step_index: 0n,
          pre_utxos_root: base,
          post_utxos_root: child.utxoRoot,
          pre_fees_collected: 0n,
        });
        base = child.utxoRoot;
      }
      expect(h.native.currentDurableRoot()).toBe(h.root);
      await expect(h.native.promote(handle, maxBlocks + 1)).rejects.toThrow(
        /Invalid commit prefix/,
      );
      expect(h.native.currentDurableRoot()).toBe(h.root);
      const signed = [first, ...rest].slice(0, count);
      await h.native.promote(handle, count);
      expect(h.native.currentDurableRoot()).toBe(signed.at(-1)!.utxoRoot);
      // Every intermediate spend must be provable when the append lands.
      for (const child of signed) {
        const proof = await h.native.proveWitness(
          child.utxoRoot,
          child.ledgerDelta.produced[0]!.outref,
          "membership",
        );
        expect(proof.found).toBe(true);
      }
    } finally {
      await h.close();
    }
  },
);
