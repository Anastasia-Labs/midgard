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
import { byteaArray } from "../database/utils/statement-size.js";
import type { EventRefusal, IngestionPlan } from "../l1-events/driver.js";
import { applyOwnBlocks } from "../landed-blocks/own-blocks.js";
import { ownJournalDisposition } from "../landed-blocks/own-journals.js";
import { rebaseSql } from "../landed-blocks/rebase.js";
import {
  deadJournalsFor,
  type RebaseTarget,
  rebaseTargetOf,
  targetRoot,
} from "../landed-blocks/rebase-target.js";
import { markApplied, retrieveHeads } from "../landed-blocks/store.js";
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
      const keys = new Set<string>();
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
            keys.add(outRef.toString("hex"));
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
      const rebased = yield* rebaseSql(on);
      for (const key of rebased.keys) keys.add(key);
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
        yield* rebaseSql(again.target);
      }
      // The rebase released its dead journals' events to awaiting; the due
      // ones are projected again at once, for the next block to carry.
      found.heldOrphans = (yield* ingest(dead)).orphans;
      yield* describeHeld;
      return {
        outcome: rebased,
        changes: keyed
          ? ({
              keys,
              spendable: yield* MempoolLedgerDB.spendableAt(keys),
            } satisfies DurableChanges)
          : undefined,
      };
    });

export type CleanOwnBlockFastPathResult =
  | Readonly<{
      kind: "applied";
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

const uniqueBuffers = (items: readonly Buffer[]): readonly Buffer[] =>
  items.length === 0
    ? []
    : [...new Map(items.map((id) => [id.toString("hex"), id])).values()];

const singleCleanOwnTip = (target: RebaseTarget) => {
  if (target.removed.length > 0 || target.journals.dispose.length > 0)
    return undefined;
  const unapplied = target.landed.chain.filter((row) => !row.applied);
  if (unapplied.length !== 1) return undefined;
  const block = unapplied[0]!;
  if (
    block.kind !== "own" ||
    target.landed.chain.at(-1)?.headerHash !== block.headerHash ||
    !isCleanOwnStep(block)
  )
    return undefined;
  const live = target.live;
  // `placeOn` already guarantees `live` chains directly off `block` (`tip`)
  // and `liveJournalSql` guarantees `live` is unlanded (distinct from `block`).
  if (live !== undefined && !isCleanOwnStep(live)) return undefined;
  return { block, live };
};

/**
 * Applies a sole unapplied tip own block (optionally with one clean signed
 * pipelined `live` own child commit already promoted directly on top of it)
 * without retiring the validation cache or bumping the write-gate epoch.
 * Any miss or error falls back cleanly to full recompute.
 */
export const tryCleanOwnBlockFastPath = (input: {
  readonly prepared: boolean;
  readonly target: RebaseTarget;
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
    const tip = singleCleanOwnTip(target);
    if (tip === undefined) return FALLBACK;
    const { block, live } = tip;
    const owner = yield* Ref.get(globals.NATIVE_MPF_OWNER);
    if (owner === undefined) return FALLBACK;
    const expectedRoot = targetRoot(target);
    if (owner.currentDurableRoot() !== expectedRoot) return FALLBACK;
    const uniqueBlockIds = uniqueBuffers(block.txIds);
    const uniqueLiveIds = live === undefined ? [] : uniqueBuffers(live.txIds);
    if (uniqueLiveIds.length > 0 && uniqueBlockIds.length > 0) {
      const blockHexes = new Set(
        uniqueBlockIds.map((id) => id.toString("hex")),
      );
      if (uniqueLiveIds.some((id) => blockHexes.has(id.toString("hex"))))
        return FALLBACK;
    }
    const read = yield* Effect.tryPromise(() => input.planCurrent());
    if (read.kind === "none") return FALLBACK;
    const headerBuf = Buffer.from(block.headerHash, "hex");
    const liveHeaderBuf =
      live === undefined ? null : Buffer.from(live.headerHash, "hex");
    return yield* withDriverView(read.plan.view)(
      withFollowerWrite(
        Effect.gen(function* () {
          if ((yield* readFollowerWriteGate).pending !== undefined)
            return FALLBACK;
          const txJournals = yield* ownJournalDisposition;
          const txPlan = yield* rebaseTargetOf(
            yield* retrieveHeads,
            txJournals,
          );
          if (txPlan.kind !== "ready") return FALLBACK;
          const txTip = singleCleanOwnTip(txPlan.target);
          if (
            txTip === undefined ||
            txTip.block.headerHash !== block.headerHash ||
            txTip.live?.headerHash !== live?.headerHash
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
          const blockIdsParam = byteaArray(sql, uniqueBlockIds);
          const liveIdsParam = byteaArray(sql, uniqueLiveIds);
          const [checkRow] = yield* sql<{
            readonly block_count: string;
            readonly live_count: string;
            readonly live_signed: boolean;
            readonly has_rejected: boolean;
            readonly has_stray_marked: boolean;
            readonly prefix_ok: boolean;
          }>`
            WITH
              block_ids AS (
                SELECT UNNEST(${blockIdsParam}::bytea[]) AS tx_id
              ),
              live_ids AS (
                SELECT UNNEST(${liveIdsParam}::bytea[]) AS tx_id
              ),
              all_ids AS (
                SELECT tx_id FROM block_ids
                UNION ALL
                SELECT tx_id FROM live_ids
              ),
              block_rows AS (
                SELECT m.tx_id, m.time_stamp_tz, m.accept_seq
                FROM mempool m
                JOIN block_ids b ON b.tx_id = m.tx_id
                WHERE m.included_by = ${headerBuf}
                UNION ALL
                SELECT pm.tx_id, pm.time_stamp_tz, pm.accept_seq
                FROM processed_mempool pm
                JOIN block_ids b ON b.tx_id = pm.tx_id
                WHERE pm.included_by = ${headerBuf}
              ),
              live_rows AS (
                SELECT m.tx_id, m.time_stamp_tz, m.accept_seq
                FROM mempool m
                JOIN live_ids l ON l.tx_id = m.tx_id
                WHERE m.included_by IS NULL
                   OR (${liveHeaderBuf}::bytea IS NOT NULL AND m.included_by = ${liveHeaderBuf})
                UNION ALL
                SELECT pm.tx_id, pm.time_stamp_tz, pm.accept_seq
                FROM processed_mempool pm
                JOIN live_ids l ON l.tx_id = pm.tx_id
                WHERE pm.included_by IS NULL
                   OR (${liveHeaderBuf}::bytea IS NOT NULL AND pm.included_by = ${liveHeaderBuf})
              ),
              covered_tip AS (
                SELECT time_stamp_tz, accept_seq, tx_id
                FROM (
                  SELECT tx_id, time_stamp_tz, accept_seq FROM block_rows
                  UNION ALL
                  SELECT tx_id, time_stamp_tz, accept_seq FROM live_rows
                ) covered
                ORDER BY time_stamp_tz DESC, accept_seq DESC, tx_id DESC
                LIMIT 1
              )
            SELECT
              (SELECT COUNT(DISTINCT tx_id)::text FROM block_rows) AS block_count,
              (SELECT COUNT(DISTINCT tx_id)::text FROM live_rows) AS live_count,
              (${liveHeaderBuf}::bytea IS NULL OR EXISTS (
                SELECT 1 FROM ${sql(PendingBlockFinalizationsDB.tableName)} p
                WHERE p.header_hash = ${liveHeaderBuf}
                  AND p.intended_tx_hash IS NOT NULL
              )) AS live_signed,
              EXISTS (
                SELECT 1 FROM tx_rejections r
                JOIN all_ids a ON a.tx_id = r.tx_id
              ) AS has_rejected,
              (
                EXISTS (
                  SELECT 1 FROM mempool m
                  WHERE (
                    m.included_by = ${headerBuf}
                    AND NOT EXISTS (SELECT 1 FROM block_ids b WHERE b.tx_id = m.tx_id)
                  ) OR (
                    ${liveHeaderBuf}::bytea IS NOT NULL
                    AND m.included_by = ${liveHeaderBuf}
                    AND NOT EXISTS (SELECT 1 FROM live_ids l WHERE l.tx_id = m.tx_id)
                  )
                )
                OR EXISTS (
                  SELECT 1 FROM processed_mempool pm
                  WHERE (
                    pm.included_by = ${headerBuf}
                    AND NOT EXISTS (SELECT 1 FROM block_ids b WHERE b.tx_id = pm.tx_id)
                  ) OR (
                    ${liveHeaderBuf}::bytea IS NOT NULL
                    AND pm.included_by = ${liveHeaderBuf}
                    AND NOT EXISTS (SELECT 1 FROM live_ids l WHERE l.tx_id = pm.tx_id)
                  )
                )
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
            Number(checkRow.block_count) !== uniqueBlockIds.length ||
            Number(checkRow.live_count) !== uniqueLiveIds.length ||
            !checkRow.live_signed ||
            checkRow.has_rejected ||
            checkRow.has_stray_marked ||
            !checkRow.prefix_ok
          )
            return FALLBACK;
          const landedCommits = yield* applyOwnBlocks([block]);
          yield* markApplied([block.headerHash]);
          yield* MpfEngineStateDB.stampLedgerRoot(txTargetRoot);
          return {
            kind: "applied",
            landedCommits: new Set(landedCommits),
            deadCommits: txJournals.deadCommits,
          } satisfies CleanOwnBlockFastPathResult;
        }),
      ),
    );
  }).pipe(Effect.catchAll(() => Effect.succeed(FALLBACK)));
