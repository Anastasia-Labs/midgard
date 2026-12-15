import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import {
  daBlobId,
  type DaEntry,
  encodeDaBlob,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import { maxDaBlockEntryBytes } from "@al-ft/midgard-core/da-payload-sizing";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { expect, it } from "vitest";

import { MempoolDB } from "../src/database/index.js";
import {
  Columns as LedgerColumns,
  type MinimalEntry,
} from "../src/database/utils/ledger.js";
import { fitNormalDa } from "../src/mpf/fit-normal-transactions.js";
import { planCommitContinuations } from "../src/workers/commit-block-header.continuations.js";
import { commitDaSourceContributions } from "../src/workers/commit-block-header.plan-additive-da.js";
import { verifyAdditiveCommitDaFrame } from "../src/workers/commit-block-header.verify-additive-da.js";
import { selectAdditiveCommitFrame } from "../src/workers/utils/commit-block-planner.additive-frame.js";
import { DEFAULT_COMMIT_BATCH_BUDGET_LIMITS } from "../src/workers/utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  commitDaEntries,
  pairedTraceEntries,
} from "../src/workers/utils/commit-da-entries.js";
import { L2_EVENT_TRACE_BYTES } from "../src/workers/utils/commit-da-material.encoding.js";
import {
  delayProgram,
  openNativeFrameFixture,
  runNativeFrameDatabase,
} from "./helpers/commit-additive-native-fixture.js";

/** This drives real signatures, production Phase A/B and native MPF. The
 * ConfirmedState parent is a model authority; no L1 deployment receipt is
 * claimed by these boundary controls. */
it("streams the selected supplier and exact paired trace before the native build returns", async () => {
  const h = await openNativeFrameFixture();
  try {
    const program = delayProgram(32);
    const outputs = [
      h.output(2_000_000n, 0, program),
      h.output(49_998_000_000n),
    ];
    const supplier = h.signed(h.inputRef, [], outputs);
    await h.validate(supplier, h.initial);
    const offered: DaEntry[] = [];
    const stages: string[] = [];
    const built = await h.build(supplier, h.initial, h.root, {
      selected: (rows, final) => {
        expect(rows).toEqual([h.entry(supplier)]);
        if (final) stages.push("selected");
      },
      trace: (steps, events, final) => {
        offered.push(...pairedTraceEntries(steps, events));
        if (final) stages.push("trace");
      },
    });
    expect(stages).toEqual(["selected", "trace"]);
    expect(offered.map((entry) => entry.kind)).toEqual([
      "transitionStep",
      "eventToStep",
    ]);
    expect(offered).toEqual(
      (await Effect.runPromise(commitDaEntries(built.processed))).entries,
    );
    expect(built.processed.processedMempoolTxs).toHaveLength(1);
    expect(built.builds).toBe(1);
    expect(await h.exact(built.processed)).toBeLessThanOrEqual(
      maxDaBlockEntryBytes(),
    );
    await h.native.discard(built.handle);
  } finally {
    await h.close();
  }
}, 180_000);

it("accounts for repeated script references without republishing their program bytes", async () => {
  const h = await openNativeFrameFixture();
  try {
    const program = delayProgram(32);
    const references: Buffer[] = [];
    let base: readonly MinimalEntry[] = h.initial;
    let spend = h.inputRef;
    let root = h.root;
    let balance = 50_000_000_000n;
    // Each supplier is independently signed, admitted by Phase A/B, and built
    // by the real native owner. Their model parent remains explicit. Each source
    // is below the actual canonical field cap and carries the same Flat bytes.
    for (let round = 0; round < 4; round += 1) {
      balance -= 195n * 2_000_000n;
      const outputs = [
        ...Array.from({ length: 195 }, () => h.output(2_000_000n, 0, program)),
        h.output(balance),
      ];
      const supplier = h.signed(spend, [], outputs);
      await h.validate(supplier, base);
      const supplied = await h.build(supplier, base, root);
      expect(supplied.processed.processedMempoolTxs).toHaveLength(1);
      expect(supplied.builds).toBe(1);
      await h.exact(supplied.processed);
      await h.native.promote(supplied.handle);
      const created = outputs.map((output, outputIndex) => ({
        [LedgerColumns.OUTREF]: encodeMidgardSpendInputItem({
          txId: supplier.txId,
          outputIndex,
        }),
        [LedgerColumns.OUTPUT]: output,
      }));
      references.push(
        ...created.slice(0, 195).map((row) => row[LedgerColumns.OUTREF]),
      );
      base = [
        ...base.filter((row) => !row[LedgerColumns.OUTREF].equals(spend)),
        ...created,
      ];
      spend = created[195]![LedgerColumns.OUTREF];
      root = supplied.processed.utxoRoot;
    }
    const consumer = h.signed(spend, references, [h.output(balance)]);
    await h.validate(consumer, base);
    const maxInnerBytes = maxDaBlockEntryBytes();
    const contributions = commitDaSourceContributions({
      deposits: [],
      withdrawals: [],
      forced: [],
      candidates: [h.entry(consumer)],
    });
    const plan = selectAdditiveCommitFrame({
      ...contributions,
      maxInnerBytes,
      initialWindow: {
        mode: "normal",
        endTimeMs: h.time,
        includedInstantCount: 0,
        counts: { deposits: 0, withdrawals: 0, forcedTransactions: 0 },
      },
    });
    expect(plan).toMatchObject({
      kind: "selected",
      candidateCount: 1,
    });
    if (plan.kind !== "selected")
      throw new Error("real consumer was not selected");
    expect(plan.rescue).toBeUndefined();
    expect(plan.upperBoundBytes).toBeLessThanOrEqual(BigInt(maxInnerBytes));
    const built = await h.build(consumer, base, root);
    expect(built.processed.processedMempoolTxs).toHaveLength(1);
    expect(built.builds).toBe(1);
    const notices: unknown[] = [];
    await runNativeFrameDatabase(
      verifyAdditiveCommitDaFrame({
        processed: built.processed,
        additivePlan: plan,
        daFrameInnerLimit: maxInnerBytes,
        notifyParent: (notice) =>
          Effect.sync(() => {
            notices.push(notice);
          }),
      }),
    );
    expect(notices).toEqual([
      expect.objectContaining({
        type: "CommitDaFrameNotice",
        status: "fits",
      }),
    ]);
    expect(await h.exact(built.processed)).toBeLessThanOrEqual(maxInnerBytes);
    await h.native.discard(built.handle);
  } finally {
    await h.close();
  }
}, 180_000);

it("commits one dependency prefix for the measured cut and the same prefix at the ledger cap", async () => {
  const h = await openNativeFrameFixture();
  try {
    const output = h.output(50_000_000_000n);
    const first = h.signed(h.inputRef, [], [output]);
    const second = h.signed(
      encodeMidgardSpendInputItem({ txId: first.txId, outputIndex: 0 }),
      [],
      [output],
    );
    const third = h.signed(
      encodeMidgardSpendInputItem({ txId: second.txId, outputIndex: 0 }),
      [],
      [output],
    );
    const chain = [first, second, third];
    const rows = chain.map(h.entry);
    const inner = encodeDaEntryList(
      [first, second].map(({ txCbor }) => ({
        kind: "transaction",
        tx: txCbor,
      })),
    );
    const cut = {
      count: 2,
      digest: daBlobId(inner),
      byteLength: (await encodeDaBlob(inner)).length,
    };
    const limit = cut.byteLength + 2 * Number(L2_EVENT_TRACE_BYTES);
    const config = {
      ...commitDaSourceContributions({
        deposits: [],
        withdrawals: [],
        forced: [],
        candidates: rows,
      }),
      initialWindow: {
        mode: "normal",
        endTimeMs: 100,
        includedInstantCount: 0,
        counts: { deposits: 0, withdrawals: 0, forcedTransactions: 0 },
      },
      maxInnerBytes: limit,
    } as const;
    expect(selectAdditiveCommitFrame(config)).toMatchObject({
      candidateCount: 1,
    });
    const plan = selectAdditiveCommitFrame({
      ...config,
      streamedTraceBytes: L2_EVENT_TRACE_BYTES,
    });
    if (plan.kind !== "selected") throw new Error(plan.reason);
    expect(plan.candidateCount).toBe(3);
    const stale = [
      { ...rows[0]!, tx: Buffer.from(rows[0]!.tx) },
      ...rows.slice(1),
    ];
    stale[0]!.tx.fill(0);
    expect(fitNormalDa(stale, limit, [cut])).toEqual({ count: 1, saved: 0 });
    expect(fitNormalDa(rows, limit - 1, [cut])).toEqual({ count: 1, saved: 0 });
    const prefixes: Buffer[][] = [];
    const built = await h.build(
      chain,
      h.initial,
      h.root,
      {
        selected: () => {},
        trace: () => {},
        transactionCuts: async () => [cut],
      },
      {
        normalDaBudget: plan.normalBudget,
        onMempoolPrefix: (prefix) =>
          Effect.sync(() => {
            prefixes.push(prefix.map((tx) => tx.tx_id));
          }),
      },
    );
    expect(prefixes).toEqual([[first.txId, second.txId]]);
    const measured = await runNativeFrameDatabase(
      verifyAdditiveCommitDaFrame({
        processed: built.processed,
        additivePlan: plan,
        daFrameInnerLimit: limit,
        notifyParent: undefined,
      }),
    );
    expect(measured.bytes).toBeLessThanOrEqual(limit);
    expect(built.processed.mempoolTxHashes).toEqual([first.txId, second.txId]);
    expect(built.processed.rejectedMempoolTxHashes).toEqual([]);
    expect(built.processed.sizeOfProcessedTxs).toBe(
      first.txCbor.length + second.txCbor.length,
    );
    expect(built.builds).toBe(1);
    await h.native.discard(built.handle);
    const capped = await h.build(chain, h.initial, h.root, undefined, {
      maxLedgerOps: 4,
    });
    const {
      utxoRoot,
      txRoot,
      transitionTraceRoot,
      eventToStepRoot,
      ledgerDelta,
      totalFees,
    } = built.processed;
    expect(capped.processed).toMatchObject({
      utxoRoot,
      txRoot,
      transitionTraceRoot,
      eventToStepRoot,
      ledgerDelta,
      totalFees,
      processedMempoolTxs: rows.slice(0, 2),
    });
    await h.native.discard(capped.handle);
  } finally {
    await h.close();
  }
}, 180_000);

it.each([15, 20])(
  "chains twenty spends, promotes only the signed %i and leaves the next spend queued",
  async (count) => {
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
            limits: { ...DEFAULT_COMMIT_BATCH_BUDGET_LIMITS, maxL2TxCount: 1 },
            daFrameLimitBytes: 64 * 1024 * 1024,
            seal: undefined,
            notifyParent: undefined,
          });
          yield* pages.onMempoolPrefix(first.processedMempoolTxs);
          return yield* pages.build(first);
        }).pipe(Effect.scoped),
      );
      expect(rest).toHaveLength(19);
      let base = h.root;
      for (const [index, child] of [first, ...rest].entries()) {
        expect(child.mempoolTxHashes).toEqual([chain[index]!.txId]);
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
      await expect(h.native.promote(handle, 21)).rejects.toThrow(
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
