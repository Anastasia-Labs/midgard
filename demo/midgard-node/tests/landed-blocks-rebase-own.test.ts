/**
 * This node's own landed block, applied by the working-ledger rebase (the
 * follower-change driver's `rebaseIfDue`, with the modelled native MPF
 * owner of `landed-blocks-rebase.fixture.ts`) as a foreign block is:
 *
 * - before the rebase the processed row is unapplied, its journal derives
 *   landed, its transaction is in neither `immutable` nor `blocks`, no DA
 *   payload is stored and its withdrawal is unassigned; the rebase moves the
 *   working ledger and the native root onto it, writes its transaction to
 *   `immutable` and `blocks` once and its DA payload, but no publication
 *   outbox row (the DA publication reconciler seeds those from the payload),
 *   and its journal derives applied; applying it again writes nothing new;
 * - its withdrawal is `projected` to the block from that rebase, as a
 *   foreign block's is, so it is not yet payout-eligible and refuses a new
 *   classification, and `finalized` only once the block folds;
 * - a rebase that fails after the block's transaction is written leaves
 *   nothing of it, and its retry applies the block as one clean rebase;
 * - applying it deletes the rejections recorded for its transaction while
 *   its journal was dead, and every rejection traced only to deleted ones;
 * - a merge of it on L1 while the rebase is held defers its fold, and folds
 *   it once the rebase has applied it.
 */
import { createHash } from "node:crypto";

import type { View } from "@al-ft/midgard-l1-follower";
import { SqlClient } from "@effect/sql";
import { Effect, Either, Option } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import {
  DaPayloadsDB,
  PendingBlockFinalizationsDB,
  TxRejectionsDB,
  WithdrawalsDB,
} from "../src/database/index.js";
import { setSettlementInfoForEventIds } from "../src/database/withdrawals.set-settlement-info-for-event-ids.js";
import { foldToRoot } from "../src/landed-blocks/fold.js";
import { applyOwnBlocks } from "../src/landed-blocks/own-blocks.js";
import {
  Frontier,
  type LandedBlockRow,
  retrieveRows,
} from "../src/landed-blocks/store.js";
import type { Globals } from "../src/services/globals.js";
import { MPF_CLOSURE_MISSING } from "../src/services/liveness-halt.js";
import { makeHistoryWithdrawalEntry } from "./database.test/fixtures.events.js";
import { testWrite } from "./helpers/driver-recompute.js";
import { insertWithdrawals } from "./helpers/event-rows.js";
import { foldPorts } from "./helpers/fold-ports.js";
import { prepareUnderTestLease } from "./helpers/mutation-lease.js";
import { ownJournal } from "./landed-blocks-own-journal.fixture.js";
import {
  attempt,
  E0,
  E1,
  expectHeld,
  expectRebased,
  freshNative,
  type Native,
  processOf,
  R1,
  root,
  run,
  seed,
  sqlRun,
} from "./landed-blocks-rebase.fixture.js";

const Journals = PendingBlockFinalizationsDB;
/** The own block's journal, with one transaction `TX` (built before the tests). */
let journal: PendingBlockFinalizationsDB.PrepareInput;
let TX: Awaited<ReturnType<typeof ownJournal>>["tx"];
let HEADER: Buffer;
let OWN: string;
const WITHDRAWAL = makeHistoryWithdrawalEntry();
const WITHDRAWAL_ID = WITHDRAWAL[WithdrawalsDB.Columns.ID];
const SETTLEMENT = Buffer.from("d87980", "hex");
const ADMISSION_KEY = Buffer.alloc(32, 0x5a);
const ADMISSION_ORIGIN = Buffer.concat([
  Buffer.alloc(32, 0x5b),
  Buffer.alloc(2),
]);

beforeAll(async () => {
  ({ journal, tx: TX } = await ownJournal());
  HEADER = journal.headerHash;
  OWN = HEADER.toString("hex");
});

/**
 * The processed own block `OWN` (the seeded block's place, spending E0 for
 * E1, withdrawing `WITHDRAWAL`) and its journal `own`, with the landed
 * row's fields `row`.
 */
const landOwn = async (
  native: Native,
  {
    own = journal,
    row = {},
  }: {
    readonly own?: PendingBlockFinalizationsDB.PrepareInput;
    readonly row?: Partial<LandedBlockRow>;
  } = {},
) => {
  const globals = await processOf(native);
  await seed(globals, {
    ...row,
    headerHash: OWN,
    kind: "own",
    applied: false,
    txIds: [TX.id],
    withdrawals: [
      {
        id: WITHDRAWAL_ID.toString("hex"),
        validity: WithdrawalsDB.Validity.WithdrawalIsValid,
        detail: null,
        settlement: SETTLEMENT.toString("hex"),
      },
    ],
  });
  await run(
    globals,
    testWrite(
      Effect.gen(function* () {
        yield* insertWithdrawals([WITHDRAWAL]);
        // Backed by its canonical admission, as the follower ingests it.
        const sql = yield* SqlClient.SqlClient;
        yield* sql`INSERT INTO l1_event_keys
          (kind, key, origin_outref, first_canonical_slot)
          VALUES ('withdrawal', ${ADMISSION_KEY}, ${ADMISSION_ORIGIN}, 1)`;
        yield* sql`UPDATE withdrawal_utxos SET l1_event_key = ${ADMISSION_KEY},
            l1_origin_outref = ${ADMISSION_ORIGIN}
          WHERE event_id = ${WITHDRAWAL_ID}`;
        yield* prepareUnderTestLease(own);
      }),
    ),
  );
  return globals;
};

/**
 * The block's derived status, its transaction's `immutable` and `blocks`
 * rows, DA payload, publication outbox rows and withdrawal as stored.
 */
const shownOwn = (globals: Globals) =>
  run(
    globals,
    Effect.gen(function* () {
      const status = yield* Journals.retrieveStatusByHeaderHash(HEADER);
      const withdrawal = Option.getOrThrow(
        yield* WithdrawalsDB.retrieveByEventId(WITHDRAWAL_ID),
      );
      const sql = yield* SqlClient.SqlClient;
      const immutable = yield* sql<{ tx: Buffer }>`
        SELECT tx FROM immutable WHERE tx_id = ${TX.id}`;
      const blocks = yield* sql<{ header_hash: Buffer }>`
        SELECT header_hash FROM blocks WHERE tx_id = ${TX.id}`;
      const [outbox] = yield* sql<{ peers: number; announcements: number }>`
        SELECT
          (SELECT COUNT(*)::int FROM da_payload_publications
            WHERE header_hash = ${HEADER}) AS peers,
          (SELECT COUNT(*)::int FROM da_payload_announcements
            WHERE header_hash = ${HEADER}) AS announcements`;
      return {
        status,
        immutable: immutable.map((row) => row.tx.toString("hex")),
        blocks: blocks.map((row) => row.header_hash.toString("hex")),
        da: Option.isSome(yield* DaPayloadsDB.retrieveByHeaderHash(HEADER)),
        outbox,
        withdrawal: {
          status: withdrawal[WithdrawalsDB.Columns.STATUS],
          header:
            withdrawal[WithdrawalsDB.Columns.PROJECTED_HEADER_HASH]?.toString(
              "hex",
            ) ?? null,
        },
      };
    }),
  );

/** What one clean application of the block stores. */
const appliedOwn = () => ({
  status: Journals.OwnBlockStatus.Applied,
  immutable: [TX.cbor.toString("hex")],
  blocks: [OWN],
  da: true,
  outbox: { peers: 0, announcements: 0 },
  withdrawal: { status: WithdrawalsDB.Status.Projected, header: OWN },
});

/**
 * A classification of the withdrawal at its current revision, as the
 * follower writes one.
 */
const reclassify = (globals: Globals) =>
  run(
    globals,
    testWrite(
      Effect.gen(function* () {
        const current = Option.getOrThrow(
          yield* WithdrawalsDB.retrieveByEventId(WITHDRAWAL_ID),
        );
        return yield* Effect.either(
          setSettlementInfoForEventIds([
            {
              eventId: WITHDRAWAL_ID,
              settlementEventInfo: SETTLEMENT,
              validity: WithdrawalsDB.Validity.WithdrawalIsValid,
              expectedClassificationRevision:
                current[WithdrawalsDB.Columns.CLASSIFICATION_REVISION],
            },
          ]),
        );
      }),
    ),
  );

describe(
  "an own landed block is applied by the rebase",
  { concurrent: false },
  () => {
    it("writes nothing before the rebase, applies the block at it, and nothing again after", async () => {
      const native = freshNative();
      const globals = await landOwn(native);
      expect(
        (await run(globals, retrieveRows)).map((row) => row.applied),
      ).toEqual([false]);
      expect(await shownOwn(globals)).toEqual({
        status: Journals.OwnBlockStatus.Landed,
        immutable: [],
        blocks: [],
        da: false,
        outbox: { peers: 0, announcements: 0 },
        withdrawal: { status: WithdrawalsDB.Status.Awaiting, header: null },
      });

      expectRebased(await attempt(globals));
      expect(native.durableRoot).toBe(R1);
      const applied = await shownOwn(globals);
      expect(applied).toEqual(appliedOwn());

      // Applying the block again writes nothing new.
      const [row] = await run(globals, retrieveRows);
      await run(
        globals,
        testWrite(applyOwnBlocks([{ ...row!, applied: false }])),
      );
      expectRebased(await attempt(globals));
      expect(await shownOwn(globals)).toEqual(applied);
    });

    it("leaves nothing of a rebase that fails after the block's transaction is written, and applies it once at the retry", async () => {
      const globals = await landOwn(freshNative());
      const landed = await shownOwn(globals);
      // The DA payload write, after the `immutable` and `blocks` writes and
      // before the journal's mark, fails.
      await sqlRun(globals, (sql) =>
        sql.unsafe(`CREATE FUNCTION refuse_da_payload() RETURNS trigger
          LANGUAGE plpgsql AS $refuse$
          BEGIN RAISE EXCEPTION 'injected DA payload write failure'; END
          $refuse$`),
      );
      await sqlRun(
        globals,
        (sql) => sql`CREATE TRIGGER refuse_da_payload BEFORE INSERT
          ON da_payloads FOR EACH ROW EXECUTE FUNCTION refuse_da_payload()`,
      );
      try {
        expectHeld(await attempt(globals), /injected DA payload write failure/);
      } finally {
        await sqlRun(
          globals,
          (sql) => sql`DROP TRIGGER refuse_da_payload ON da_payloads`,
        );
        await sqlRun(globals, (sql) =>
          sql.unsafe(`DROP FUNCTION refuse_da_payload()`),
        );
      }
      expect(await shownOwn(globals)).toEqual(landed);

      expectRebased(await attempt(globals));
      expect(await shownOwn(globals)).toEqual(appliedOwn());
    });

    it("stores the DA payload the block's commit prepared as it is, under the journal's commitments, and holds it once", async () => {
      const prepared = Buffer.from("the payload the commit built");
      const globals = await landOwn(freshNative(), {
        own: { ...journal, daPayloadCbor: prepared },
      });
      expectRebased(await attempt(globals));
      expect(await shownOwn(globals)).toEqual(appliedOwn());
      const { payload, kept } = await run(
        globals,
        Effect.gen(function* () {
          const sql = yield* SqlClient.SqlClient;
          const rows = yield* sql<{ kept: number }>`SELECT COUNT(*)::int AS kept
            FROM pending_block_finalization_da_payloads`;
          return {
            payload: Option.getOrThrow(
              yield* DaPayloadsDB.retrieveByHeaderHash(HEADER),
            ),
            kept: rows[0]!.kept,
          };
        }),
      );
      // Not the payload the journal's members rebuild: the prepared bytes.
      expect(payload.payload_cbor.toString()).toBe(prepared.toString());
      expect(payload.payload_sha256.toString("hex")).toBe(
        createHash("sha256").update(prepared).digest("hex"),
      );
      const { expectedRoots, expectedCounts } = journal.metadata;
      expect({
        utxosRoot: payload.utxos_root,
        forcedTransactionsRoot: payload.forced_transactions_root,
        transactionsRoot: payload.transactions_root,
        depositsRoot: payload.deposits_root,
        withdrawalsRoot: payload.withdrawals_root,
        transitionTraceRoot: payload.transition_trace_root,
        eventToStepRoot: payload.event_to_step_root,
        validationTracesRoot: payload.validation_traces_root,
      }).toEqual(expectedRoots);
      expect({
        withdrawalCount: payload.withdrawal_count,
        forcedTransactionCount: payload.forced_transaction_count,
        l2TransactionCount: payload.l2_transaction_count,
        depositCount: payload.deposit_count,
        totalEventCount: payload.total_event_count,
        transitionStepCount: payload.transition_step_count,
        validationTraceCount: payload.validation_trace_count,
      }).toEqual(expectedCounts);
      expect({
        start: payload.block_start_time,
        end: payload.block_end_time,
        time: payload.block_time,
      }).toEqual({
        start: journal.metadata.blockStartTime,
        end: journal.blockEndTime,
        time: journal.blockTime,
      });
      expect(kept).toBe(0);
    });

    it("leaves its withdrawal projected, not payout-eligible, until the block folds, then finalized", async () => {
      const globals = await landOwn(freshNative());
      // Unassigned before the rebase: a classification is taken.
      expect(Either.isRight(await reclassify(globals))).toBe(true);
      expectRebased(await attempt(globals));
      const projected = await shownOwn(globals);
      expect(projected.withdrawal).toEqual({
        status: WithdrawalsDB.Status.Projected,
        header: OWN,
      });
      expect(projected.withdrawal.status).not.toBe(
        WithdrawalsDB.Status.Finalized,
      );
      // Assigned to the landed block: no new classification is taken.
      const refused = await reclassify(globals);
      expect(Either.isLeft(refused) ? refused.left.message : "").toMatch(
        /classification of an assigned withdrawal/,
      );

      await run(
        globals,
        testWrite(
          foldToRoot(
            foldPorts,
            {} as View,
            { headerHash: OWN, utxosRoot: R1 },
            () => Effect.succeed(null),
          ),
        ),
      );
      expect(await run(globals, retrieveRows)).toEqual([]);
      expect((await shownOwn(globals)).withdrawal).toEqual({
        status: WithdrawalsDB.Status.Finalized,
        header: OWN,
      });
    });

    it("deletes the rejections of its transaction and those traced only to them when it applies the block, and keeps the rest", async () => {
      const globals = await landOwn(freshNative());
      const tx = (label: string) =>
        createHash("sha256").update(`rebase-own:rejected:${label}`).digest();
      const other = tx("other");
      const dependent = tx("dependent");
      const transitive = tx("transitive");
      const mixed = tx("mixed");
      const unrelated = tx("unrelated");
      // Recorded while its journal was dead (an included transaction's
      // rejection, and the rejections traced to it).
      await run(
        globals,
        testWrite(
          Effect.forEach(
            [
              [TX.id, []],
              [other, []],
              [dependent, [TX.id]],
              [transitive, [dependent]],
              [mixed, [TX.id, other]],
              [unrelated, []],
            ] as const,
            ([txId, causes]) =>
              Effect.zipRight(
                TxRejectionsDB.insertMany([
                  {
                    [TxRejectionsDB.Columns.TX_ID]: txId,
                    [TxRejectionsDB.Columns.REJECT_CODE]: "test",
                    [TxRejectionsDB.Columns.REJECT_DETAIL]: null,
                  },
                ]),
                TxRejectionsDB.insertCauses(
                  causes.map((causeTxId) => ({ txId, causeTxId })),
                ),
              ),
            { discard: true },
          ),
        ),
      );
      expectRebased(await attempt(globals));
      expect(await shownOwn(globals)).toEqual(appliedOwn());
      const rejected = await run(
        globals,
        Effect.flatMap(
          SqlClient.SqlClient,
          (sql) => sql<{ tx_id: Buffer }>`SELECT tx_id FROM tx_rejections`,
        ),
      );
      expect(new Set(rejected.map((row) => row.tx_id.toString("hex")))).toEqual(
        new Set([other, mixed, unrelated].map((id) => id.toString("hex"))),
      );
    });

    it("defers the fold of a merge of it while the rebase is held, and folds it once the rebase applies it", async () => {
      // The block on its journal's base and root, its journal's delta the
      // landed row's.
      const base = {
        headerHash: journal.metadata.baseTailHeaderHash.toString("hex"),
        utxosRoot: journal.metadata.baseRoots.utxosRoot,
      };
      const reached = journal.metadata.expectedRoots.utxosRoot;
      const native: Native = {
        ...freshNative(),
        durableRoot: root(0x99),
        retainsNothing: true,
      };
      const globals = await landOwn(native, {
        own: {
          ...journal,
          ledgerDelta: { spent: [E0.outref], produced: [E1] },
        },
        row: {
          parentHeaderHash: base.headerHash,
          parentUtxosRoot: base.utxosRoot,
          utxosRoot: reached,
        },
      });
      await run(globals, testWrite(Frontier.upsert(base)));
      expectHeld(
        await attempt(globals),
        /retains no root of the processed landed chain/,
        MPF_CLOSURE_MISSING,
      );
      // Landed-block processing's fold once the merged root is the block.
      const merge = () =>
        run(
          globals,
          testWrite(
            foldToRoot(
              foldPorts,
              {} as View,
              { headerHash: OWN, utxosRoot: reached },
              () => Effect.succeed(null),
            ),
          ),
        );
      const folded = () =>
        run(
          globals,
          Effect.all({
            rows: Effect.map(retrieveRows, (rows) =>
              rows.map((row) => [row.headerHash, row.applied]),
            ),
            frontier: Frontier.retrieve,
          }),
        );

      expect(await merge()).toEqual({ kind: "awaiting_rebase" });
      expect(await folded()).toEqual({ rows: [[OWN, false]], frontier: base });

      native.retainsNothing = false;
      expectRebased(await attempt(globals));
      expect(await merge()).toEqual({ kind: "at_root" });
      expect(await folded()).toEqual({
        rows: [],
        frontier: { headerHash: OWN, utxosRoot: reached },
      });
    });
  },
);
