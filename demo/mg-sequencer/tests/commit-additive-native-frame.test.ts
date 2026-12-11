import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import type { DaEntry } from "@al-ft/midgard-core/da-blob";
import { maxDaBlockEntryBytes } from "@al-ft/midgard-core/da-payload-sizing";
import { Effect } from "effect";
import { expect, it } from "vitest";

import {
  Columns as LedgerColumns,
  type MinimalEntry,
} from "../src/database/utils/ledger.js";
import { commitDaSourceContributions } from "../src/workers/commit-block-header.plan-additive-da.js";
import { verifyAdditiveCommitDaFrame } from "../src/workers/commit-block-header.verify-additive-da.js";
import { selectAdditiveCommitFrame } from "../src/workers/utils/commit-block-planner.additive-frame.js";
import {
  commitDaEntries,
  pairedTraceEntries,
} from "../src/workers/utils/commit-da-entries.js";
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
      material: new Map(),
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
