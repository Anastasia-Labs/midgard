/**
 * Inclusion marks on the pending tables, on
 * the node database through the production writes and the production
 * working-ledger rebase (the follower-change driver's `rebaseIfDue`, with
 * the modelled native MPF owner of `landed-blocks-rebase.fixture.ts`):
 *
 * - the processing insert of a landed block, own or foreign, keeps the
 *   block's rows in the pending tables, marked by the block; the rollback
 *   of the block clears the marks, so a later rebuild reads its members as
 *   pending again;
 * - an own block that folds leaves its rows marked until its fold is final
 *   (`final-folds.ts`), so a later rebase neither re-applies nor rejects
 *   them;
 * - commit selection reads no marked row;
 * - a skipped submission moves its selected mempool rows to the processed
 *   mempool with the marks they hold at the move, not at the selection.
 */

import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  ConfirmedLedgerDB,
  MempoolDB,
  MempoolTxDeltasDB,
  ProcessedMempoolDB,
  TxUtils,
} from "../src/database/index.js";
import { foldToRoot } from "../src/landed-blocks/fold.js";
import { LANDED_BLOCK_REBASE_FAILED } from "../src/landed-blocks/holds.js";
import { ledgerRows } from "../src/landed-blocks/ledger.js";
import { REBASE_REJECTIONS } from "../src/landed-blocks/rebase.js";
import { processRow, rollBackRows } from "../src/landed-blocks/settlements.js";
import {
  Frontier,
  type LandedBlockRow,
  retrieveHeads,
  retrieveRows,
  rowsOf,
} from "../src/landed-blocks/store.js";
import { selectCommitTxCandidates } from "../src/workers/utils/commit-block-planner.select-commit-tx-candidates.js";
import { skippedSubmissionProgram } from "../src/workers/utils/commit-submission.js";
import { testWrite } from "./helpers/driver-recompute.js";
import { foldPorts } from "./helpers/fold-ports.js";
import {
  admitPending,
  type SimPendingTx,
} from "./helpers/landed-blocks-sim.mempool.js";
import { simOutput } from "./helpers/landed-blocks-sim.universe.js";
import {
  attempt,
  E0,
  E1,
  entry,
  freshNative,
  FRONTIER,
  hex,
  landedRow,
  type Native,
  processOf,
  R0,
  R1,
  rejections,
  root,
  run,
  sqlRun,
} from "./landed-blocks-rebase.fixture.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";
import { buildNativeTx } from "./native-transaction-integration.build-native-tx.js";
import { resetApplicationTables } from "./utils.js";

type Globals = Awaited<ReturnType<typeof processOf>>;

const OWN = "0a".repeat(28);
const FOREIGN = "c1".repeat(28);
const REPLACEMENT = "c3".repeat(28);
const NEXT = "c2".repeat(28);
const E2 = entry("e2", 4_000_000n);
const E3 = entry("e3", 5_000_000n);
const R2 = root(0x12);
const R3 = root(0x13);

/**
 * A pending transaction whose id is its Midgard-native payload's (the
 * immutable store checks it); its ledger effect is the delta `spent` →
 * one output.
 */
const nativeTx = (
  label: number,
  spent: readonly Buffer[],
  at: number,
): SimPendingTx => {
  const output = simOutput(6_000_000n + BigInt(label));
  const { txId: id, txCbor: cbor } = buildNativeTx({
    spendInputOutRefs: spent,
    referenceInputOutRefs: [],
    outputCbors: [output],
  });
  return {
    id,
    spent,
    produced: [{ outref: makeOutRefCbor(id, 0), output }],
    at: new Date(Date.parse("2026-10-01T00:00:00.000Z") + at * 1_000),
    cbor,
  };
};

/** `confirmed_ledger` at the frontier holds `E0`; no landed block yet. */
const seedFrontier = async (globals: Globals) => {
  // The reset leaves the gate unapplied, so the seed runs as a fixture.
  await run(globals, resetApplicationTables);
  await run(
    globals,
    testWrite(
      Effect.gen(function* () {
        yield* ConfirmedLedgerDB.insertMultiple([
          ...(yield* ledgerRows([E0], new Map())),
        ]);
        yield* Frontier.upsert({ headerHash: FRONTIER, utxosRoot: R0 });
      }),
    ),
  );
};

/** The pending mempool rows, in the order commit selection reads them. */
const pendingPage = (globals: Globals) =>
  run(globals, MempoolDB.retrievePage({ limit: 100 })).then((page) =>
    page.entries.map((row) => hex(row[TxUtils.Columns.TX_ID])),
  );

/** Every marked row of the pending tables: table, transaction id, marking header. */
const markedRows = (globals: Globals) =>
  run(
    globals,
    Effect.flatMap(
      SqlClient.SqlClient,
      (sql) => sql<{ table: string; tx_id: Buffer; included_by: Buffer }>`
        SELECT 'mempool' AS table, tx_id, included_by FROM mempool
        WHERE included_by IS NOT NULL
        UNION ALL SELECT 'processed', tx_id, included_by FROM processed_mempool
        WHERE included_by IS NOT NULL
        ORDER BY tx_id`,
    ),
  ).then((rows) =>
    rows.map((row) => [row.table, hex(row.tx_id), hex(row.included_by)]),
  );

/** The processing insert of the landed block `row`. */
const processLanded = (globals: Globals, row: Partial<LandedBlockRow>) =>
  sqlRun(globals, () => processRow(landedRow(row)));

const sortedRejections = (pairs: (readonly [Buffer, string])[]) =>
  pairs
    .map(([id, code]) => [hex(id), code])
    .sort(([x], [y]) => (x! < y! ? -1 : 1));

describe("inclusion marks on the pending tables", { concurrent: false }, () => {
  it("returns landed spends, outputs and members in ordinal order across empty blocks", async () => {
    const globals = await processOf(freshNative());
    await seedFrontier(globals);
    const first = landedRow({
      headerHash: FOREIGN,
      spent: [E2.outref, E0.outref],
      produced: [E3, E1],
      txIds: [Buffer.alloc(32, 0xff), Buffer.alloc(32, 0x2c)],
    });
    const empty = landedRow({
      headerHash: NEXT,
      parentHeaderHash: first.headerHash,
      parentUtxosRoot: first.utxosRoot,
      spent: [],
      produced: [],
      txIds: [],
    });
    await processLanded(globals, first);
    await processLanded(globals, empty);
    const heads = await run(globals, retrieveHeads);
    expect(await run(globals, rowsOf(heads.reverse()))).toEqual([empty, first]);
  });

  it("removes an admitted output spent inside a foreign block and restores it on rollback", async () => {
    const native = freshNative();
    const globals = await processOf(native);
    await seedFrontier(globals);
    const parent = nativeTx(51, [E0.outref], 1);
    const transient = parent.produced[0]!.outref;
    const child = nativeTx(52, [transient], 2);
    await run(globals, admitPending([parent]));
    await processLanded(globals, {
      headerHash: FOREIGN,
      txIds: [parent.id, child.id],
      transientOutrefs: [transient],
      produced: child.produced,
    });
    const [block] = await run(globals, retrieveRows);
    expect(block!.transientOutrefs).toEqual([transient]);
    expect(await run(globals, MempoolTxDeltasDB.deleteOrphans)).toBe(1);
    const applied = await attempt(globals);
    expect(applied.hold).toBeUndefined();
    expect(applied.working).toEqual([hex(child.produced[0]!.outref)]);
    const left = await run(globals, retrieveRows);
    await sqlRun(globals, () => rollBackRows(left, []));
    const reopened = await attempt(globals);
    expect(reopened.hold).toBeUndefined();
    expect(reopened.working).toEqual([hex(transient)]);
    expect(await pendingPage(globals)).toEqual([hex(parent.id)]);
  });

  it("rebuilds rolled-back transactions from their bytes after a delta sweep", async () => {
    // frontier (E0) -> own block O (E0 -> E1, includes b and d); a spends
    // E1. O is rolled back; foreign Z (E0 -> E3) lands on the frontier
    // instead.
    const b = nativeTx(1, [], 1);
    const d = nativeTx(2, [b.produced[0]!.outref], 2);
    const a = nativeTx(3, [E1.outref], 3);
    const native: Native = freshNative();
    const globals = await processOf(native);
    await seedFrontier(globals);
    await run(globals, admitPending([b, d, a]));
    await processLanded(globals, {
      headerHash: OWN,
      kind: "own",
      txIds: [b.id, d.id],
    });
    // O's members are not pending while O holds them.
    expect(await pendingPage(globals)).toEqual([hex(a.id)]);
    const first = await attempt(globals);
    expect(first.failure).toBeUndefined();
    expect(await rejections(globals)).toEqual([]);

    expect(await run(globals, MempoolTxDeltasDB.deleteOrphans)).toBe(2);
    // A skipped submission moves a to processed_mempool. It is still pending.
    await sqlRun(globals, () => ProcessedMempoolDB.moveFromMempool([a.id]));
    expect(await run(globals, MempoolTxDeltasDB.deleteOrphans)).toBe(0);
    const cached = await run(
      globals,
      MempoolTxDeltasDB.retrieveByTxIds([a.id, b.id, d.id]),
    );
    expect([...cached.keys()]).toEqual([hex(a.id)]);

    // The production rollback of O, then the processing insert of Z.
    const left = await run(globals, retrieveRows);
    await sqlRun(globals, () => rollBackRows(left, []));
    await processLanded(globals, {
      headerHash: REPLACEMENT,
      utxosRoot: R3,
      produced: [E3],
    });
    native.reaches = R3;
    const shown = await attempt(globals);
    expect(shown.hold).toBeUndefined();
    expect(shown.reasons).not.toContain(LANDED_BLOCK_REBASE_FAILED);
    expect(shown.due).toBe("none");
    expect(shown.applied).toEqual([true]);
    expect(await rejections(globals)).toEqual(
      sortedRejections([[a.id, REBASE_REJECTIONS.direct.code]]),
    );
    // Both reopen on Z. Replaying d consumes b's output.
    expect((await pendingPage(globals)).sort()).toEqual(
      [hex(b.id), hex(d.id)].sort(),
    );
    expect(shown.working.sort()).toEqual(
      [hex(E3.outref), hex(d.produced[0]!.outref)].sort(),
    );
  });

  it("rebuilds the members of a rolled-back foreign block as pending", async () => {
    // frontier (E0) -> foreign X (E0 -> E1, includes b and d); a spends E1.
    // X is rolled back; foreign Z (E0 -> E3) lands on the frontier instead.
    const b = nativeTx(11, [], 1);
    const d = nativeTx(12, [], 2);
    const a = nativeTx(13, [E1.outref], 3);
    const native: Native = freshNative();
    const globals = await processOf(native);
    await seedFrontier(globals);
    await run(globals, admitPending([b, d, a]));
    await processLanded(globals, { headerHash: FOREIGN, txIds: [b.id, d.id] });
    const first = await attempt(globals);
    expect(first.failure).toBeUndefined();
    expect(first.applied).toEqual([true]);
    expect(await rejections(globals)).toEqual([]);
    // X's members are not pending while X holds them.
    expect(await pendingPage(globals)).toEqual([hex(a.id)]);

    const left = await run(globals, retrieveRows);
    await sqlRun(globals, () => rollBackRows(left, []));
    await processLanded(globals, {
      headerHash: REPLACEMENT,
      utxosRoot: R3,
      produced: [E3],
    });
    native.reaches = R3;
    const shown = await attempt(globals);
    expect(shown.hold).toBeUndefined();
    expect(shown.reasons).not.toContain(LANDED_BLOCK_REBASE_FAILED);
    expect(shown.due).toBe("none");
    expect(shown.applied).toEqual([true]);
    expect(await rejections(globals)).toEqual(
      sortedRejections([[a.id, REBASE_REJECTIONS.direct.code]]),
    );
    expect((await pendingPage(globals)).sort()).toEqual(
      [hex(b.id), hex(d.id)].sort(),
    );
    expect(shown.working.sort()).toEqual(
      [
        hex(E3.outref),
        hex(b.produced[0]!.outref),
        hex(d.produced[0]!.outref),
      ].sort(),
    );
  });

  it("keeps the members of a folded own block out of a later rebuild that rejects another", async () => {
    // frontier (E0) -> own block O (E0 -> E1, includes b); a spends E1. O
    // lands, applied, and folds; foreign Y (E1 -> E2) on O then rejects a.
    // b is O's whole delta: it spends E0 and produces E1.
    const b = { ...nativeTx(21, [E0.outref], 1), produced: [E1] };
    const a = nativeTx(22, [E1.outref], 2);
    const native: Native = freshNative();
    const globals = await processOf(native);
    await seedFrontier(globals);
    await run(globals, admitPending([b, a]));
    await processLanded(globals, {
      headerHash: OWN,
      kind: "own",
      txIds: [b.id],
    });

    // The production fold past O: its members stay marked until it is final.
    await sqlRun(globals, () =>
      foldToRoot(
        foldPorts,
        {} as never,
        { headerHash: OWN, utxosRoot: R1 },
        () => Effect.succeed(null),
      ),
    );
    expect(await markedRows(globals)).toEqual([["mempool", hex(b.id), OWN]]);
    expect(await run(globals, retrieveRows)).toEqual([]);

    await processLanded(globals, {
      headerHash: NEXT,
      parentHeaderHash: OWN,
      parentUtxosRoot: R1,
      utxosRoot: R2,
      spent: [E1.outref],
      produced: [E2],
    });
    native.reaches = R2;
    const shown = await attempt(globals);
    expect(shown.hold).toBeUndefined();
    expect(shown.reasons).not.toContain(LANDED_BLOCK_REBASE_FAILED);
    expect(shown.due).toBe("none");
    expect(shown.applied).toEqual([true]);
    expect(shown.working).toEqual([hex(E2.outref)]);
    // a is rejected; b stays marked by O, neither re-applied nor rejected.
    expect(await rejections(globals)).toEqual([
      [hex(a.id), REBASE_REJECTIONS.direct.code],
    ]);
    expect(await pendingPage(globals)).toEqual([]);
    expect(await markedRows(globals)).toEqual([["mempool", hex(b.id), OWN]]);
  });

  it("selects no row a block marked for a new block", async () => {
    // Foreign X includes m1 and the processed-mempool row p1; m2 is in
    // this node's own block on X.
    const [m1, m2, m3] = [31, 32, 33].map((label, at) =>
      nativeTx(label, [], at + 1),
    );
    const [p1, p2] = [34, 35].map((label, at) => nativeTx(label, [], at + 4));
    const globals = await processOf(freshNative());
    await seedFrontier(globals);
    await run(globals, admitPending([m1!, m2!, m3!]));
    await sqlRun(globals, () =>
      Effect.flatMap(
        SqlClient.SqlClient,
        (sql) =>
          sql`INSERT INTO ${sql(ProcessedMempoolDB.tableName)} ${sql.insert(
            [p1!, p2!].map((tx) => ({
              [TxUtils.Columns.TX_ID]: tx.id,
              [TxUtils.Columns.TX]: tx.cbor!,
            })),
          )}`,
      ),
    );
    await processLanded(globals, {
      headerHash: FOREIGN,
      txIds: [m1!.id, p1!.id],
    });
    await processLanded(globals, {
      headerHash: OWN,
      kind: "own",
      parentHeaderHash: FOREIGN,
      parentUtxosRoot: R1,
      utxosRoot: R2,
      spent: [],
      produced: [],
      txIds: [m2!.id],
    });

    // The commit worker's selection reads.
    const select = async () => {
      const page = await run(globals, MempoolDB.retrievePage({ limit: 100 }));
      const processed = await run(globals, ProcessedMempoolDB.retrieve);
      return selectCommitTxCandidates({
        mempoolTxs: page.entries,
        processedMempoolTxs: processed,
      }).candidateTxs.map((row) => hex(row.tx_id));
    };
    expect(await select()).toEqual([hex(p2!.id)]);
    await sqlRun(globals, () => ProcessedMempoolDB.clearTxs([p2!.id]));
    expect(await select()).toEqual([hex(m3!.id)]);
    expect(await run(globals, MempoolDB.retrieveTxCount)).toBe(1n);
    expect(
      await run(globals, MempoolDB.retrieveTxCborsByHashes([m1!.id, m2!.id])),
    ).toEqual([]);
    // The rows stay in their tables until their blocks fold.
    const kept = await run(
      globals,
      Effect.flatMap(
        SqlClient.SqlClient,
        (sql) => sql<{ tx_id: Buffer }>`SELECT tx_id FROM mempool
          UNION ALL SELECT tx_id FROM processed_mempool`,
      ),
    );
    expect(kept.map((row) => hex(row.tx_id)).sort()).toEqual(
      [m1!, m2!, m3!, p1!].map((tx) => hex(tx.id)).sort(),
    );
  });

  it("moves a mark set between a skipped submission's selection and its transfer with the row", async () => {
    const [x, y] = [41, 42].map((label, at) => nativeTx(label, [], at + 1));
    const globals = await processOf(freshNative());
    await seedFrontier(globals);
    await run(globals, admitPending([x!, y!]));
    const selected = (
      await run(globals, MempoolDB.retrievePage({ limit: 100 }))
    ).entries;
    expect(
      selected.map((row) => hex(row[TxUtils.Columns.TX_ID])).sort(),
    ).toEqual([x!, y!].map((tx) => hex(tx.id)).sort());
    // A block includes x after the selection.
    await processLanded(globals, {
      headerHash: OWN,
      kind: "own",
      txIds: [x!.id],
    });
    await run(
      globals,
      skippedSubmissionProgram(
        selected,
        selected.map((row) => row[TxUtils.Columns.TX_ID]),
      ),
    );
    const tables = await run(
      globals,
      Effect.flatMap(
        SqlClient.SqlClient,
        (sql) => sql<{
          table: string;
          tx_id: Buffer;
          included_by: Buffer | null;
        }>`
          SELECT 'mempool' AS table, tx_id, included_by FROM mempool
          UNION ALL SELECT 'processed', tx_id, included_by FROM processed_mempool
          ORDER BY tx_id`,
      ),
    );
    expect(
      tables.map((row) => [
        row.table,
        hex(row.tx_id),
        row.included_by === null ? null : hex(row.included_by),
      ]),
    ).toEqual(
      [
        ["processed", hex(x!.id), OWN],
        ["processed", hex(y!.id), null],
      ].sort(([, left], [, right]) => (left! < right! ? -1 : 1)),
    );
  });
});
