/**
 * The repair transaction of the follower-change driver's recompute
 * (`l1-follower.recompute.ts`, its step 5): over the dead own journals read
 * once in it, the events at the view are ingested, the rebase SQL runs on
 * the target, unheld orphans are deleted and, when any were, the events
 * are ingested again and the working ledger recomputed again.
 *
 * The validation cache then reads again what the transaction changed. A
 * keyed repair (`keyed`) that found no orphan names the working-ledger keys
 * it changed, with their spendable outputs as it left them: each rebase's
 * keys and the deposits whose working-ledger row the ingestion restored.
 * Any other repair names none, and the cache reloads in full.
 */
import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import type { Network } from "@lucid-evolution/lucid";
import { Effect, Ref } from "effect";

import { reconcileFollowerEvents } from "../database/follower-events.js";
import {
  countOrphansAwaitingRecovery,
  deleteUnheldOrphans,
  describeOrphansAwaitingRecovery,
} from "../database/follower-orphan-repair.js";
import {
  MempoolLedgerDB,
  MpfEngineStateDB,
  PendingBlockFinalizationsDB,
} from "../database/index.js";
import { txsTableName } from "../database/pendingBlockFinalizations.columns.js";
import { byteaArray } from "../database/utils/statement-size.js";
import type { EventRefusal, IngestionPlan } from "../l1-events/driver.js";
import { stampOwnLanding } from "../landed-blocks/own-blocks.js";
import { rebaseSql } from "../landed-blocks/rebase.js";
import {
  deadJournalsFor,
  type RebaseHeads,
  rebasePlan,
  type RebaseTarget,
  rebaseTargetOf,
  targetRoot,
} from "../landed-blocks/rebase-target.js";
import { markApplied, retrieveHeads } from "../landed-blocks/store.js";
import type { SoftFeedRestart } from "../soft-feed/pending.js";
import { withDriverView } from "./follower-write-gate.driver.js";
import {
  FOLLOWER_VIEW_STALE,
  followerWriteHeld,
  readFollowerWriteGate,
  withFollowerWrite,
} from "./follower-write-gate.js";
import { Globals } from "./globals.globals.js";
import type { FollowerPlanRead } from "./l1-follower.readiness.js";
import type { DurableChanges } from "./mempool-ledger-cache.mempool-ledger-cache-service.js";

/** What the repair found, read by the recompute once it ran. */
export type RepairFound = {
  inserted: number;
  refused: EventRefusal[];
  /** Held orphans: they keep the gate pending. */
  heldOrphans: number;
  heldOrphansDetail: string;
};

export const followerRepair =
  (input: {
    readonly plan: IngestionPlan;
    readonly network: Network;
    readonly slotToUnixTime: (slot: number) => number;
    readonly keyed: boolean;
    readonly found: RepairFound;
  }) =>
  (on: RebaseTarget | undefined) =>
    Effect.gen(function* () {
      const { plan, found } = input;
      const reread = new Set<string>();
      let keyed = input.keyed;
      const ingest = (dead: PendingBlockFinalizationsDB.DeadHeaders) =>
        Effect.gen(function* () {
          const outcome = yield* reconcileFollowerEvents(plan, {
            network: input.network,
            slotToUnixTime: input.slotToUnixTime,
            cutoffMs: input.slotToUnixTime(plan.view.point.slot),
            dead,
          });
          if (outcome.kind === "stale")
            return yield* Effect.fail(
              followerWriteHeld(
                FOLLOWER_VIEW_STALE,
                "the follower view moved during the recompute",
              ),
            );
          for (const outRef of outcome.ingestion.spendableRestored)
            reread.add(outRef.toString("hex"));
          if (outcome.ingestion.orphans > 0) keyed = false;
          return outcome.ingestion;
        });
      // Held orphans keep the gate pending. One a foreign landed block
      // holds is in a header that includes an event no longer on L1: the
      // header is fault-provable and a block built on it shares the fault,
      // so the node does not build on it until the header leaves the
      // landed queue. That waits on another actor (a fault proof or an L1
      // rollback), not on a retry here.
      const describeHeld = Effect.gen(function* () {
        if (found.heldOrphans > 0)
          found.heldOrphansDetail = yield* describeOrphansAwaitingRecovery(
            found.heldOrphans,
          );
      });
      const dead = yield* deadJournalsFor(on);
      const first = yield* ingest(dead);
      found.inserted = first.inserted;
      found.refused = [...first.refused];
      if (on === undefined) {
        found.heldOrphans = first.orphans;
        yield* describeHeld;
        return { outcome: undefined, changes: undefined };
      }
      const { ledger, keys, depositOutRefs, ...rebased } = yield* rebaseSql(on);
      let { rejected } = rebased;
      if ((yield* deleteUnheldOrphans(dead)) > 0) {
        keyed = false;
        yield* ingest(dead);
        const again = yield* rebaseTargetOf(yield* retrieveHeads, on.journals);
        if (again.kind !== "ready")
          return yield* Effect.fail(
            new Error(
              `the rebase target became unready after the orphan repair: ${again.detail}`,
            ),
          );
        rejected = rejected.concat((yield* rebaseSql(again.target)).rejected);
      }
      const outcome = { ...rebased, rejected };
      // The rebase released its dead journals' events to awaiting; the due
      // ones are projected again at once, for the next block to carry.
      found.heldOrphans = (yield* ingest(dead)).orphans;
      yield* describeHeld;
      if (!keyed) return { outcome, changes: undefined };
      // The rebuild owns these maps and wrote the exact ordinary outputs.
      // Only deposits can change visibility during settlement or ingestion.
      // Check their final spendability together with any restored outrefs.
      for (const key of depositOutRefs) reread.add(key);
      for (const key of reread) {
        keys.add(key);
        ledger.delete(key);
      }
      for (const [key, output] of yield* MempoolLedgerDB.spendableAt(reread))
        ledger.set(key, output);
      return {
        outcome,
        changes: { keys, spendable: ledger } satisfies DurableChanges,
      };
    });

// Advance only after the inclusion marks and the working ledger agree.
export const publishSoftParent = (
  globals: Globals,
  hash: string,
  restart: SoftFeedRestart,
) =>
  Effect.gen(function* () {
    yield* Ref.set(globals.LATEST_LANDED_HEADER_HASH, hash);
    (yield* Ref.get(globals.SOFT_FEED_PUBLISHER))?.rebase(hash, restart);
  });

export type CleanOwnBlockFastPathResult =
  | Readonly<{
      kind: "applied";
      landedTxCount: number;
      landedCommits: ReadonlySet<string>;
      deadCommits: ReadonlySet<string>;
    }>
  | Readonly<{ kind: "fallback" }>;

const FALLBACK: CleanOwnBlockFastPathResult = { kind: "fallback" };

const isCleanOwnStep = (step: {
  readonly depositIds: readonly Buffer[];
  readonly forcedIds: readonly Buffer[];
  readonly withdrawals: readonly unknown[];
  readonly txIds: readonly Buffer[];
  readonly spent: readonly Buffer[];
  readonly produced: readonly unknown[];
}): boolean =>
  step.depositIds.length === 0 &&
  step.forcedIds.length === 0 &&
  step.withdrawals.length === 0 &&
  (step.txIds.length > 0 ||
    (step.spent.length === 0 && step.produced.length === 0));

const cleanOwnTail = (target: RebaseHeads) => {
  if (
    target.rows.some((row) => row.state === "removed") ||
    target.journals.dispose.length > 0
  )
    return undefined;
  const start = target.landed.chain.findIndex((row) => !row.applied);
  if (start < 0 || target.landed.chain.length - start > MAX_COMMIT_BLOCKS)
    return undefined;
  const blocks = target.landed.chain.slice(start);
  if (
    blocks.some((row) => row.kind !== "own" || row.applied) ||
    blocks.at(-1)?.headerHash !== target.tip.headerHash ||
    !target.live.every(isCleanOwnStep)
  )
    return undefined;
  // placeOn checks each live parent and root starting at this tip.
  return {
    landed: blocks.map((row) => row.headerHash),
    live: target.live.map((row) => row.headerHash),
  };
};

const sameHeaders = (a: readonly string[], b: readonly string[]) =>
  a.length === b.length && a.every((header, index) => b[index] === header);

/**
 * Apply a contiguous tail of clean own blocks, optionally followed by an
 * already promoted signed append, without retiring the validation cache or
 * bumping the write-gate epoch. Every miss falls back to full recompute.
 */
export const tryCleanOwnBlockFastPath = (input: {
  readonly prepared: boolean;
  readonly target: RebaseHeads;
  readonly planCurrent: () => Promise<FollowerPlanRead>;
}) =>
  Effect.gen(function* () {
    const { prepared, target } = input;
    if (!prepared) return FALLBACK;
    const globals = yield* Globals;
    const local = yield* Ref.get(globals.FOLLOWER_WRITE_GATE);
    const gate = yield* readFollowerWriteGate;
    if (
      local.recomputing ||
      local.epoch === undefined ||
      gate.pending !== undefined ||
      gate.epoch !== local.epoch
    )
      return FALLBACK;
    const tip = cleanOwnTail(target);
    if (tip === undefined) return FALLBACK;
    const owner = yield* Ref.get(globals.NATIVE_MPF_OWNER);
    if (owner === undefined) return FALLBACK;
    const expectedRoot = targetRoot(target);
    if (owner.currentDurableRoot() !== expectedRoot) return FALLBACK;
    const read = yield* Effect.tryPromise(() => input.planCurrent());
    if (read.kind === "none") return FALLBACK;
    return yield* withDriverView(read.plan.view)(
      withFollowerWrite(
        Effect.gen(function* () {
          if ((yield* readFollowerWriteGate).pending !== undefined)
            return FALLBACK;
          const txPlan = yield* rebasePlan();
          if (txPlan.kind !== "ready") return FALLBACK;
          const txJournals = txPlan.target.journals;
          const txTip = cleanOwnTail(txPlan.target);
          if (
            txTip === undefined ||
            !sameHeaders(txTip.landed, tip.landed) ||
            !sameHeaders(txTip.live, tip.live)
          )
            return FALLBACK;
          const txTargetRoot = targetRoot(txPlan.target);
          if (
            txTargetRoot !== expectedRoot ||
            owner.currentDurableRoot() !== txTargetRoot
          )
            return FALLBACK;
          if ((yield* countOrphansAwaitingRecovery(txJournals.dead)) > 0)
            return FALLBACK;
          const sql = yield* SqlClient.SqlClient;
          const headers = (hashes: readonly string[]) =>
            byteaArray(hashes.map((hash) => Buffer.from(hash, "hex")));
          const landed = headers(tip.landed);
          const live = headers(tip.live);
          const all = headers([...tip.landed, ...tip.live]);
          // Require each member under its own header and one occurrence
          // across all children. Only live members may still be unmarked.
          // A cause edge touching any landed member requires full cleanup.
          const [checkRow] = yield* sql<{
            readonly covered: boolean;
            readonly live_signed: boolean;
            readonly has_rejected: boolean;
            readonly has_stray_marked: boolean;
            readonly landed_count: string;
            readonly prefix_ok: boolean;
          }>`
            WITH
              block_ids AS (
                SELECT DISTINCT header_hash, tx_id FROM node_landed_transactions
                WHERE header_hash = ANY(${landed}::bytea[])
              ),
              clean_blocks AS (
                SELECT 1 FROM node_landed_blocks b
                WHERE b.header_hash = ANY(${landed}::bytea[])
                  AND cardinality(deposit_ids) = 0 AND cardinality(forced_ids) = 0
                  AND withdrawals = '[]'::jsonb
                  AND (EXISTS (SELECT 1 FROM block_ids t WHERE t.header_hash = b.header_hash)
                    OR (cardinality(spent) = 0 AND NOT EXISTS (
                      SELECT 1 FROM node_landed_outputs o WHERE o.header_hash = b.header_hash
                    )))
              ),
              live_ids AS (
                SELECT header_hash, unnest(tx_ids) AS tx_id FROM ${sql(txsTableName)}
                WHERE header_hash = ANY(${live}::bytea[])
              ),
              all_ids AS (
                SELECT header_hash, tx_id, FALSE AS live FROM block_ids
                UNION ALL
                SELECT header_hash, tx_id, TRUE AS live FROM live_ids
              ),
              covered_rows AS (
                SELECT m.tx_id, m.time_stamp_tz, m.accept_seq
                FROM mempool m JOIN all_ids a ON a.tx_id = m.tx_id
                WHERE (m.included_by = ANY(${all}::bytea[]) AND m.included_by = a.header_hash)
                   OR (a.live AND m.included_by IS NULL)
                UNION ALL
                SELECT pm.tx_id, pm.time_stamp_tz, pm.accept_seq
                FROM processed_mempool pm JOIN all_ids a ON a.tx_id = pm.tx_id
                WHERE (pm.included_by = ANY(${all}::bytea[]) AND pm.included_by = a.header_hash)
                   OR (a.live AND pm.included_by IS NULL)
              ),
              covered_tip AS (
                SELECT time_stamp_tz, accept_seq, tx_id FROM covered_rows
                ORDER BY time_stamp_tz DESC, accept_seq DESC, tx_id DESC
                LIMIT 1
              )
            SELECT
              (SELECT COUNT(*) FROM block_ids) AS landed_count,
              ((SELECT COUNT(*) FROM clean_blocks) = ${tip.landed.length}
               AND (SELECT COUNT(DISTINCT tx_id) FROM covered_rows) = (SELECT COUNT(*) FROM all_ids)
              ) AS covered,
              ((SELECT COUNT(*) FROM ${sql(PendingBlockFinalizationsDB.tableName)} p
                WHERE p.header_hash = ANY(${live}::bytea[])
                  AND p.intended_tx_hash IS NOT NULL
              ) = ${tip.live.length}) AS live_signed,
              EXISTS (
                SELECT 1 FROM tx_rejections r JOIN all_ids a ON a.tx_id = r.tx_id
                UNION ALL
                SELECT 1 FROM tx_rejection_causes c JOIN block_ids b ON c.tx_id = b.tx_id
                UNION ALL
                SELECT 1 FROM tx_rejection_causes c JOIN block_ids b ON c.cause_tx_id = b.tx_id
              ) AS has_rejected,
              EXISTS (
                (SELECT included_by, tx_id FROM mempool
                 WHERE included_by = ANY(${all}::bytea[])
                 UNION ALL
                 SELECT included_by, tx_id FROM processed_mempool
                 WHERE included_by = ANY(${all}::bytea[]))
                EXCEPT
                SELECT header_hash, tx_id FROM all_ids
              ) AS has_stray_marked,
              (
                NOT EXISTS (
                  SELECT 1 FROM processed_mempool pm
                  WHERE pm.included_by IS NULL
                    AND NOT EXISTS (SELECT 1 FROM live_ids l WHERE l.tx_id = pm.tx_id)
                )
                AND NOT EXISTS (
                  SELECT 1 FROM mempool m
                  JOIN covered_tip tip
                    ON (m.time_stamp_tz, m.accept_seq, m.tx_id) <=
                       (tip.time_stamp_tz, tip.accept_seq, tip.tx_id)
                  WHERE m.included_by IS NULL
                    AND NOT EXISTS (SELECT 1 FROM live_ids l WHERE l.tx_id = m.tx_id)
                )
              ) AS prefix_ok`;
          if (
            checkRow === undefined ||
            !checkRow.covered ||
            !checkRow.live_signed ||
            checkRow.has_rejected ||
            checkRow.has_stray_marked ||
            !checkRow.prefix_ok
          )
            return FALLBACK;
          const landedCommits = yield* Effect.forEach(
            tip.landed,
            stampOwnLanding,
          );
          yield* markApplied(tip.landed);
          yield* MpfEngineStateDB.stampLedgerRoot(txTargetRoot);
          return {
            kind: "applied",
            landedTxCount: Number(checkRow.landed_count),
            landedCommits: new Set(landedCommits.flat()),
            deadCommits: txJournals.deadCommits,
          } satisfies CleanOwnBlockFastPathResult;
        }),
      ),
    );
  }).pipe(Effect.catchAll(() => Effect.succeed(FALLBACK)));
