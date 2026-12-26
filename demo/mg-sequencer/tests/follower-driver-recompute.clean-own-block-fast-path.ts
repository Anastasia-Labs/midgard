/**
 * The follower-change driver's clean own-block fast path
 * (`tryCleanOwnBlockFastPath`, invoked by `rebaseIfDue`):
 *
 * - takes the fast path without retiring the validation cache or bumping the
 *   write-gate epoch when a mid-batch split shares `time_stamp_tz` across
 *   included/unincluded mempool txs (ordered by `accept_seq`) and an
 *   already-disposed dead journal (`dead.length > 0`, `dispose.length === 0`)
 *   is retained;
 * - falls back cleanly to full recompute when an unincluded mempool tx
 *   precedes the block's last included tx by `accept_seq`, an extra row
 *   is marked by the block, or a dependent rejection needs cleanup.
 */
import { createHash } from "node:crypto";

import { SqlClient } from "@effect/sql";
import { Effect, Ref } from "effect";
import { describe, expect, it } from "vitest";

import { MempoolInclusionsDB } from "../src/database/index.js";
import { insertPendingTxMembers } from "../src/database/pendingBlockFinalizations.insert-members.js";
import { rebasePlan, targetRoot } from "../src/landed-blocks/rebase-target.js";
import { Frontier } from "../src/landed-blocks/store.js";
import { readFollowerWriteGate } from "../src/services/follower-write-gate.js";
import { mempoolLedgerCacheLayer } from "../src/services/mempool-ledger-cache.make-mempool-ledger-cache.js";
import { MempoolLedgerCache } from "../src/services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { pendingSoftPage } from "../src/soft-feed/pending.js";
import {
  DRIVER_TEST_SLOT,
  testDriverRecomputeOverCache,
  testWrite,
} from "./helpers/driver-recompute.js";
import { writeFollowerView } from "./helpers/follower-view.js";
import {
  insertOwnJournal,
  simCommitAnchor,
  simJournalRow,
} from "./helpers/landed-blocks-sim.own.js";
import {
  insertCommitIntent,
  land,
  ownLandedRow,
} from "./helpers/own-block-facts.js";
import { seedTxDeltas } from "./helpers/tx-deltas.js";
import {
  E1,
  freshNative,
  FRONTIER,
  processOf,
  R0,
  R1,
  root,
  run,
} from "./landed-blocks-rebase.fixture.js";
import { resetApplicationTables } from "./utils.js";

describe("clean own-block fast path", () => {
  const OWN_TIP = "e1".repeat(28);
  const LIVE_CHILD = "e3".repeat(28);
  const OLD_DEAD = "e2".repeat(28);
  const R2 = root(0x12);
  const txHash = (label: string) =>
    createHash("sha256").update(`fast-path:${label}`).digest();

  const arrangeOwnTip = async (
    scenario: "clean" | "skipped" | "stray" | "traced",
  ) => {
    const globals = await processOf({
      ...freshNative(),
      durableRoot: R1,
    });
    const plan = writeFollowerView(DRIVER_TEST_SLOT, []);
    const txIncluded = txHash("included");
    const txUnincluded = txHash("unincluded");
    const dependent = txHash("dependent");
    const sharedTimestamp = new Date("2026-12-10T12:00:00.000Z");

    await run(
      globals,
      Effect.gen(function* () {
        yield* resetApplicationTables;
        const recompute = yield* testDriverRecomputeOverCache({ plan });
        // Initial recompute establishes prepared=true, gate epoch, and loaded cache.
        expect((yield* recompute.run("first view")).published).toBe(true);
        const sql = yield* SqlClient.SqlClient;
        const cache = yield* MempoolLedgerCache;
        const beforeGate = yield* readFollowerWriteGate;
        // Register a sequence to verify whether the cache epoch was retired.
        const seqBefore = yield* cache.withClaimLock(
          cache.registerPhaseBSequence,
        );
        yield* seqBefore.cancel;

        yield* testWrite(
          Effect.gen(function* () {
            yield* Frontier.upsert({ headerHash: FRONTIER, utxosRoot: R0 });
            if (scenario === "clean") {
              // A dead journal whose effects are already disposed (`dead.length > 0`, `dispose.length === 0`).
              yield* insertOwnJournal({
                headerHash: OLD_DEAD,
                baseHeaderHash: "ff".repeat(28),
                baseUtxosRoot: root(0xee),
                expectedUtxosRoot: root(0xef),
                spent: [],
                produced: [],
                txIds: [],
                at: new Date(500),
              });
            }
            yield* insertOwnJournal({
              headerHash: OWN_TIP,
              baseHeaderHash: FRONTIER,
              baseUtxosRoot: R0,
              expectedUtxosRoot: R1,
              spent: [],
              produced: [],
              txIds: [txIncluded],
              at: new Date(1_000),
            });
            // Insert both txs with the EXACT SAME `time_stamp_tz` (simulating a
            // single validation batch split across a block boundary), ordered by `accept_seq`.
            const [first, second] =
              scenario === "skipped"
                ? [txUnincluded, txIncluded]
                : [txIncluded, txUnincluded];
            yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
              VALUES (${first}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
            yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
              VALUES (${second}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
            yield* seedTxDeltas([
              { txId: first, spent: [], produced: [] },
              { txId: second, spent: [], produced: [] },
            ]);
            yield* land({
              ...ownLandedRow(OWN_TIP, FRONTIER, { applied: false }),
              parentUtxosRoot: R0,
              utxosRoot: R1,
              txIds: [txIncluded],
            });
            yield* MempoolInclusionsDB.markIncluded(OWN_TIP);
            if (scenario === "stray")
              yield* sql`UPDATE mempool SET included_by = ${Buffer.from(OWN_TIP, "hex")}
                         WHERE tx_id = ${txUnincluded}`;
            if (scenario === "traced") {
              // The included tx's rejection expired before this dependent's.
              yield* sql`INSERT INTO tx_rejections (tx_id, reject_code) VALUES (${dependent}, 'test')`;
              yield* sql`INSERT INTO tx_rejection_causes (tx_id, cause_tx_id)
                         VALUES (${dependent}, ${txIncluded})`;
            }
          }),
        );

        const hold = yield* recompute.rebaseIfDue("own block landed");
        expect(hold).toBeUndefined();
        const afterGate = yield* readFollowerWriteGate;
        const seqAfter = yield* cache.withClaimLock(
          cache.registerPhaseBSequence,
        );
        yield* seqAfter.cancel;
        const [landedRow] = yield* sql<{ applied: boolean }>`
          SELECT applied FROM node_landed_blocks
          WHERE header_hash = ${Buffer.from(OWN_TIP, "hex")}`;
        expect(landedRow?.applied).toBe(true);
        if (scenario === "traced") {
          expect(
            yield* sql`SELECT 1 FROM tx_rejections WHERE tx_id = ${dependent}`,
          ).toEqual([]);
          expect(
            yield* sql`SELECT 1 FROM tx_rejection_causes WHERE tx_id = ${dependent}`,
          ).toEqual([]);
        }
        if (scenario !== "clean") {
          expect(afterGate.epoch).not.toBe(beforeGate.epoch);
          expect(seqAfter.epoch).toBeGreaterThan(seqBefore.epoch);
        } else {
          // Mid-batch same-timestamp split + already-disposed dead journal must take fast path!
          expect(afterGate.epoch).toBe(beforeGate.epoch);
          expect(seqAfter.epoch).toBe(seqBefore.epoch);
        }
      }).pipe(Effect.provide(mempoolLedgerCacheLayer)),
    );
  };

  it("takes the fast path without retiring the cache epoch when a mid-batch split shares time_stamp_tz and a disposed dead journal exists", async () => {
    await arrangeOwnTip("clean");
  });

  it("falls back when an unincluded mempool tx precedes the block's last included tx by accept_seq", async () => {
    await arrangeOwnTip("skipped");
  });

  it("falls back when the block marks a transaction it did not include", async () => {
    await arrangeOwnTip("stray");
  });

  it("clears a dependent rejection even when the included transaction's rejection expired", async () => {
    await arrangeOwnTip("traced");
  });

  it.each(["clean", "wrong sibling"])(
    "checks every header in a four-child append with a live suffix (%s)",
    async (scenario) => {
      const headers = ["f4", "f3", "f2", "f1"].map((byte) => byte.repeat(28));
      const roots = [R0, R1, R2, root(0x13), root(0x14)];
      const globals = await processOf({
        ...freshNative(),
        durableRoot: roots[4]!,
        ledgers: { [R0]: [] },
      });
      await run(
        globals,
        Effect.gen(function* () {
          yield* resetApplicationTables;
          const plan = writeFollowerView(DRIVER_TEST_SLOT, []);
          const recompute = yield* testDriverRecomputeOverCache({ plan });
          expect((yield* recompute.run("first view")).published).toBe(true);
          const sql = yield* SqlClient.SqlClient;
          const before = yield* readFollowerWriteGate;
          const at = new Date(1_000);
          const hash = txHash("shared-submit");
          const members = headers.map(txHash);

          yield* testWrite(
            Effect.gen(function* () {
              yield* Frontier.upsert({ headerHash: FRONTIER, utxosRoot: R0 });
              const anchor = yield* simCommitAnchor;
              yield* insertCommitIntent(
                Buffer.from(headers[3]!, "hex"),
                hash,
                Buffer.from("80", "hex"),
              );
              for (const [index, headerHash] of headers.entries()) {
                const baseHeaderHash = headers[index - 1] ?? FRONTIER;
                const txId = members[index]!;
                const row = simJournalRow(
                  {
                    headerHash,
                    baseHeaderHash,
                    baseUtxosRoot: roots[index]!,
                    expectedUtxosRoot: roots[index + 1]!,
                    spent: [],
                    produced: [],
                    txIds: [txId],
                    at,
                  },
                  anchor,
                );
                yield* sql`INSERT INTO pending_block_finalizations ${sql.insert(
                  {
                    ...row,
                    prepared_tx_hash: hash,
                    intended_tx_hash: hash,
                    append_index: index,
                    state_queue_lease_token: "shared-token",
                  },
                )}`;
                yield* insertPendingTxMembers(
                  sql,
                  row.header_hash,
                  [{ tx_id: txId, time_stamp_tz: at }],
                  new Set(),
                );
                yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
                  VALUES (${txId}, ${Buffer.from("80", "hex")}, ${at}, 'native')`;
                if (index < 2) {
                  yield* land({
                    ...ownLandedRow(headerHash, baseHeaderHash),
                    parentUtxosRoot: roots[index]!,
                    utxosRoot: roots[index + 1]!,
                    txIds: [txId],
                  });
                  yield* MempoolInclusionsDB.markIncluded(headerHash);
                }
              }
              yield* seedTxDeltas(
                members.map((txId) => ({ txId, spent: [], produced: [] })),
              );
              if (scenario === "wrong sibling")
                yield* sql`UPDATE mempool SET included_by = ${Buffer.from(headers[1]!, "hex")} WHERE tx_id = ${members[0]!}`;
            }),
          );
          const placed = yield* rebasePlan();
          if (placed.kind !== "ready")
            throw new Error("live suffix could not be placed");
          expect(placed.target.live.map((row) => row.headerHash)).toEqual(
            headers.slice(2),
          );
          expect(targetRoot(placed.target)).toBe(roots[4]);
          expect(
            yield* recompute.rebaseIfDue("first two children landed"),
          ).toBeUndefined();
          const after = yield* readFollowerWriteGate;
          expect(after.epoch === before.epoch).toBe(scenario === "clean");
          // Reconnects replay the unlanded suffix on the last landed parent,
          // even when the promoted native root is two headers ahead.
          expect(yield* Ref.get(globals.LATEST_LANDED_HEADER_HASH)).toBe(
            headers[1],
          );
          const page = yield* pendingSoftPage();
          expect(page.txs.map((tx) => tx.txId)).toEqual(members.slice(2));
          expect((yield* pendingSoftPage(page.lastCursor)).txs).toHaveLength(0);
          const rows = yield* sql<{
            applied: boolean;
            observed: boolean;
          }>`SELECT b.applied, p.observed_confirmed_at_ms IS NOT NULL AS observed
            FROM node_landed_blocks b JOIN pending_block_finalizations p USING (header_hash)`;
          expect(rows).toEqual(
            Array(2).fill({ applied: true, observed: true }),
          );
          const [stamped] = yield* sql<{
            root_hex: string;
          }>`SELECT root_hex FROM mpf_engine_state WHERE store_name = 'ledger'`;
          expect(stamped?.root_hex).toBe(roots[4]);
        }).pipe(Effect.provide(mempoolLedgerCacheLayer)),
      );
    },
  );

  const arrangePipelinedLiveChild = async (opts: {
    readonly durableRoot: string;
    readonly liveSigned: boolean;
    readonly gapBetweenBlockAndLive?: boolean;
    readonly liveHasSyntheticDelta?: boolean;
    readonly liveInProcessedMempool?: boolean;
    readonly expectFastPath: boolean;
  }) => {
    const globals = await processOf({
      ...freshNative(),
      durableRoot: opts.durableRoot,
      next: { [R1]: R2 },
      ledgers: { [R0]: [], [R1]: [] },
    });
    const plan = writeFollowerView(DRIVER_TEST_SLOT, []);
    const txB1 = txHash("pipelined-b1");
    const txGap = txHash("pipelined-gap");
    const txB2 = txHash("pipelined-b2");
    const txAfterB2 = txHash("pipelined-after-b2");
    const sharedTimestamp = new Date("2026-12-10T12:00:00.000Z");

    await run(
      globals,
      Effect.gen(function* () {
        yield* resetApplicationTables;
        const recompute = yield* testDriverRecomputeOverCache({ plan });
        expect((yield* recompute.run("first view")).published).toBe(true);
        const sql = yield* SqlClient.SqlClient;
        const cache = yield* MempoolLedgerCache;
        const beforeGate = yield* readFollowerWriteGate;
        const seqBefore = yield* cache.withClaimLock(
          cache.registerPhaseBSequence,
        );
        yield* seqBefore.cancel;

        yield* testWrite(
          Effect.gen(function* () {
            yield* Frontier.upsert({ headerHash: FRONTIER, utxosRoot: R0 });
            yield* insertOwnJournal({
              headerHash: OWN_TIP,
              baseHeaderHash: FRONTIER,
              baseUtxosRoot: R0,
              expectedUtxosRoot: R1,
              spent: [],
              produced: [],
              txIds: [txB1],
              at: new Date(1_000),
            });
            yield* insertOwnJournal({
              headerHash: LIVE_CHILD,
              baseHeaderHash: OWN_TIP,
              baseUtxosRoot: R1,
              expectedUtxosRoot: R2,
              spent: [],
              produced: [E1],
              txIds: opts.liveHasSyntheticDelta ? [] : [txB2],
              at: new Date(2_000),
              signed: opts.liveSigned,
            });
            yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
              VALUES (${txB1}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
            if (opts.gapBetweenBlockAndLive) {
              yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
                VALUES (${txGap}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
            }
            if (!opts.liveHasSyntheticDelta) {
              if (opts.liveInProcessedMempool) {
                yield* sql`INSERT INTO processed_mempool (tx_id, tx, time_stamp_tz, submit_source)
                  VALUES (${txB2}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
              } else {
                yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
                  VALUES (${txB2}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
              }
            }
            yield* sql`INSERT INTO mempool (tx_id, tx, time_stamp_tz, submit_source)
              VALUES (${txAfterB2}, ${Buffer.from("80", "hex")}, ${sharedTimestamp}, 'native')`;
            yield* seedTxDeltas([
              { txId: txB1, spent: [], produced: [] },
              ...(opts.gapBetweenBlockAndLive
                ? [{ txId: txGap, spent: [], produced: [] }]
                : []),
              ...(opts.liveHasSyntheticDelta
                ? []
                : [{ txId: txB2, spent: [], produced: [E1] }]),
              { txId: txAfterB2, spent: [], produced: [] },
            ]);
            yield* land({
              ...ownLandedRow(OWN_TIP, FRONTIER, { applied: false }),
              parentUtxosRoot: R0,
              utxosRoot: R1,
              txIds: [txB1],
            });
            yield* MempoolInclusionsDB.markIncluded(OWN_TIP);
          }),
        );

        const hold = yield* recompute.rebaseIfDue("pipelined own block landed");
        expect(hold).toBeUndefined();
        const afterGate = yield* readFollowerWriteGate;
        const seqAfter = yield* cache.withClaimLock(
          cache.registerPhaseBSequence,
        );
        yield* seqAfter.cancel;
        const [landedRow] = yield* sql<{ applied: boolean }>`
          SELECT applied FROM node_landed_blocks
          WHERE header_hash = ${Buffer.from(OWN_TIP, "hex")}`;
        expect(landedRow?.applied).toBe(true);
        const [stamped] = yield* sql<{ root_hex: string }>`
          SELECT root_hex FROM mpf_engine_state WHERE store_name = 'ledger'`;
        expect(stamped?.root_hex).toBe(R2);
        if (opts.expectFastPath) {
          expect(afterGate.epoch).toBe(beforeGate.epoch);
          expect(seqAfter.epoch).toBe(seqBefore.epoch);
        } else {
          expect(afterGate.epoch).not.toBe(beforeGate.epoch);
          expect(seqAfter.epoch).toBeGreaterThan(seqBefore.epoch);
        }
      }).pipe(Effect.provide(mempoolLedgerCacheLayer)),
    );
  };

  it("takes the fast path when a clean signed pipelined live child commit is already promoted on top of the landing own block", async () => {
    await arrangePipelinedLiveChild({
      durableRoot: R2,
      liveSigned: true,
      liveInProcessedMempool: true,
      expectFastPath: true,
    });
  });

  it("falls back when the pipelined live child is unsigned, unpromoted, has a skipped earlier mempool tx, or carries a synthetic empty-tx delta", async () => {
    await arrangePipelinedLiveChild({
      durableRoot: R2,
      liveSigned: false,
      expectFastPath: false,
    });
    await arrangePipelinedLiveChild({
      durableRoot: R1,
      liveSigned: true,
      expectFastPath: false,
    });
    await arrangePipelinedLiveChild({
      durableRoot: R2,
      liveSigned: true,
      gapBetweenBlockAndLive: true,
      expectFastPath: false,
    });
    await arrangePipelinedLiveChild({
      durableRoot: R2,
      liveSigned: true,
      liveHasSyntheticDelta: true,
      expectFastPath: false,
    });
  });
});
