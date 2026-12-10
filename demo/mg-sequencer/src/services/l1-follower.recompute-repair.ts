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
  type PendingBlockFinalizationsDB,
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

const singleCleanOwnTip = (target: RebaseTarget) => {
  if (
    target.removed.length > 0 ||
    target.journals.dispose.length > 0 ||
    target.live !== undefined
  )
    return undefined;
  const unapplied = target.landed.chain.filter((row) => !row.applied);
  if (unapplied.length !== 1) return undefined;
  const block = unapplied[0]!;
  if (
    block.kind !== "own" ||
    target.landed.chain.at(-1)?.headerHash !== block.headerHash ||
    block.depositIds.length > 0 ||
    block.forcedIds.length > 0 ||
    block.withdrawals.length > 0
  )
    return undefined;
  return block;
};

/**
 * Applies a sole unapplied tip own block without retiring the validation cache
 * or bumping the write-gate epoch when all 12 clean-prefix preconditions hold.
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
    const block = singleCleanOwnTip(target);
    if (block === undefined) return FALLBACK;
    const owner = yield* Ref.get(globals.NATIVE_MPF_OWNER);
    if (owner === undefined) return FALLBACK;
    if (owner.currentDurableRoot() !== block.utxosRoot) return FALLBACK;
    const read = yield* Effect.tryPromise(() => input.planCurrent());
    if (read.kind === "none") return FALLBACK;
    const headerBuf = Buffer.from(block.headerHash, "hex");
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
          const txBlock = singleCleanOwnTip(txPlan.target);
          if (txBlock === undefined || txBlock.headerHash !== block.headerHash)
            return FALLBACK;
          if ((yield* countOrphansAwaitingRecovery(txJournals.dead)) > 0)
            return FALLBACK;
          const sql = yield* SqlClient.SqlClient;
          const uniqueTxIds =
            block.txIds.length === 0
              ? []
              : [
                  ...new Map(
                    block.txIds.map((id) => [id.toString("hex"), id]),
                  ).values(),
                ];
          if (uniqueTxIds.length === 0) {
            const [emptyCheck] = yield* sql<{
              readonly has_unincluded: boolean;
            }>`
              SELECT EXISTS (
                SELECT 1 FROM processed_mempool WHERE included_by IS NULL
              ) AS has_unincluded`;
            if (emptyCheck?.has_unincluded !== false) return FALLBACK;
          } else {
            const uniqueTxIdsParam = byteaArray(sql, uniqueTxIds);
            const [checkRow] = yield* sql<{
              readonly marked_count: string;
              readonly has_rejected: boolean;
              readonly prefix_ok: boolean;
            }>`
              WITH
                target_ids AS (
                  SELECT UNNEST(${uniqueTxIdsParam}::bytea[]) AS tx_id
                ),
                included_rows AS (
                  SELECT tx_id, time_stamp_tz, accept_seq FROM mempool
                  WHERE included_by = ${headerBuf}
                  UNION ALL
                  SELECT tx_id, time_stamp_tz, accept_seq FROM processed_mempool
                  WHERE included_by = ${headerBuf}
                ),
                included_tip AS (
                  SELECT time_stamp_tz, accept_seq, tx_id
                  FROM included_rows
                  ORDER BY time_stamp_tz DESC, accept_seq DESC, tx_id DESC
                  LIMIT 1
                )
              SELECT
                (SELECT COUNT(DISTINCT r.tx_id)::text
                 FROM included_rows r
                 JOIN target_ids t ON t.tx_id = r.tx_id) AS marked_count,
                EXISTS (
                  SELECT 1 FROM tx_rejections r
                  JOIN target_ids t ON t.tx_id = r.tx_id
                ) AS has_rejected,
                (
                  NOT EXISTS (
                    SELECT 1 FROM processed_mempool WHERE included_by IS NULL
                  )
                  AND NOT EXISTS (
                    SELECT 1 FROM mempool m
                    JOIN included_tip tip
                      ON (m.time_stamp_tz, m.accept_seq, m.tx_id) <=
                         (tip.time_stamp_tz, tip.accept_seq, tip.tx_id)
                    WHERE m.included_by IS NULL
                  )
                ) AS prefix_ok`;
            if (
              checkRow === undefined ||
              Number(checkRow.marked_count) !== uniqueTxIds.length ||
              checkRow.has_rejected ||
              !checkRow.prefix_ok
            )
              return FALLBACK;
          }
          const landedCommits = yield* applyOwnBlocks([block]);
          yield* markApplied([block.headerHash]);
          yield* MpfEngineStateDB.stampLedgerRoot(block.utxosRoot);
          return {
            kind: "applied",
            landedCommits: new Set(landedCommits),
            deadCommits: txJournals.deadCommits,
          } satisfies CleanOwnBlockFastPathResult;
        }),
      ),
    );
  }).pipe(Effect.catchAll(() => Effect.succeed(FALLBACK)));
