import { SqlClient } from "@effect/sql";
import type { Fragment } from "@effect/sql/Statement";
import { Effect } from "effect";

import { openBlockFiles } from "../da/retained-block.js";
import {
  latestMergedHeader,
  liveQueueNodeHeader,
  nonFinalTerminalHeader,
} from "../l1-queue-terminals/reads.js";
import { tableName } from "./block-manifests.js";
import { pruneInBatches, recoveryRelevantJournal } from "./retention-holds.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";

export type RetentionL1View = {
  readonly confirmedHeadHash: Buffer;
  readonly liveQueueHeaderHashes?: readonly Buffer[];
  /**
   * The greatest height deeper than k at the view (`heightAtDepth(tip,
   * k + 1)`): a terminal row at or below it survives every legal rollback.
   * Absent, no terminal row counts as final. Under a later tip or a
   * rollback of at most k it only holds more.
   */
  readonly finalThroughHeight?: number;
  readonly finalThroughTime?: Date;
};

/**
 * True when `headerColumn` is exempted by `view`: either the confirmed head
 * or a live state-queue node (read via the indexed `node_l1_state_queue_outputs`
 * projection unless `view.liveQueueHeaderHashes` is explicitly supplied).
 */
export const viewExemptHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
  view: RetentionL1View,
) => {
  if (view.liveQueueHeaderHashes === undefined) {
    return sql`(${sql(headerColumn)} = ${view.confirmedHeadHash} OR ${liveQueueNodeHeader(sql, headerColumn)})`;
  }
  if (view.liveQueueHeaderHashes.length === 0) {
    return sql`${sql(headerColumn)} = ${view.confirmedHeadHash}`;
  }
  return sql`${sql(headerColumn)} = ANY(${byteaArray(sql, [
    view.confirmedHeadHash,
    ...view.liveQueueHeaderHashes,
  ])}::bytea[])`;
};

/**
 * Holds every payload a rollback could still need, re-read from the
 * follower's facts and the queue-terminal projection in the statement that
 * acts: a header whose node is live in the facts (even one the caller's view
 * missed: a rollback put it back), a header a landed tx took out of the
 * queue that is not final yet, and the newest merged header whose merge is
 * final (the merge boundary a reader at finality sees). Nothing is held
 * without a verified deployment.
 */
export const finalityHeldPayload = (
  sql: SqlClient.SqlClient,
  hubOraclePolicyId: string | undefined,
  headerColumn: string = `${tableName}.header_hash`,
  finalThroughHeight?: number,
) =>
  hubOraclePolicyId === undefined
    ? sql`FALSE`
    : sql`(${liveQueueNodeHeader(sql, headerColumn)}
      OR ${nonFinalTerminalHeader(sql, headerColumn, finalThroughHeight)}
      OR ${latestMergedHeader(sql, headerColumn, finalThroughHeight)})`;

/**
 * Combined SQL predicate for `viewExemptHeader OR finalityHeldPayload` without
 * emitting duplicate `liveQueueNodeHeader` correlated subqueries when both
 * consult the indexed `node_l1_state_queue_outputs` projection.
 */
export const retentionProtectedHeader = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
  view: RetentionL1View,
  hubOraclePolicyId: string | undefined,
) =>
  view.liveQueueHeaderHashes === undefined && hubOraclePolicyId !== undefined
    ? sql`(${sql(headerColumn)} = ${view.confirmedHeadHash}
      OR ${liveQueueNodeHeader(sql, headerColumn)}
      OR ${nonFinalTerminalHeader(sql, headerColumn, view.finalThroughHeight)}
      OR ${latestMergedHeader(sql, headerColumn, view.finalThroughHeight)})`
    : sql`(${viewExemptHeader(sql, headerColumn, view)}
      OR ${finalityHeldPayload(sql, hubOraclePolicyId, headerColumn, view.finalThroughHeight)})`;

/** Remove the references atomically. The second transaction serializes the
 * final name check and unlink with manifest writers. A crash between the two
 * may leave an unreferenced file, never a block without its bytes. */
const removeBlocks = (
  where: (sql: SqlClient.SqlClient) => Fragment,
  limit: number,
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const removed = yield* sql<{ header_hash: Buffer; blob_ids: Buffer[] }>`
      WITH deleted AS (DELETE FROM node_block_manifests
        WHERE header_hash IN (
          SELECT header_hash FROM node_block_manifests WHERE ${where(sql)}
          ORDER BY block_time LIMIT ${limit}
        ) RETURNING header_hash)
      SELECT deleted.header_hash, array_agg(refs.blob_id) AS blob_ids
        FROM deleted JOIN node_block_manifest_blobs refs USING(header_hash)
        GROUP BY deleted.header_hash`;
    if (removed.length === 0) return 0;
    const files = yield* openBlockFiles;
    const ids = removed.flatMap((row) => row.blob_ids);
    yield* sql.withTransaction(
      Effect.gen(function* () {
        yield* sql`LOCK TABLE node_block_manifests IN SHARE ROW EXCLUSIVE MODE`;
        const unclaimed = yield* sql<{ blob_id: Buffer }>`
        SELECT DISTINCT id AS blob_id FROM unnest(${byteaArray(sql, ids)}::bytea[]) AS id
        WHERE NOT EXISTS (SELECT 1 FROM node_block_manifest_blobs refs WHERE refs.blob_id = id)`;
        yield* Effect.try({
          try: () => {
            for (const { blob_id } of unclaimed)
              files.removeStoredSync(blob_id);
          },
          catch: (cause) =>
            new DatabaseError({
              table: tableName,
              message: "Failed to remove expired DA blobs",
              cause,
            }),
        });
      }),
    );
    return removed.length;
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to prune DA block manifests"),
  );

export const removeByHeaderHash = (headerHash: Buffer) =>
  removeBlocks((sql) => sql`header_hash = ${headerHash}`, 1);

/** A seal with no live or terminal node cannot land after its slot is
 * final. Landed blocks stay through the promised history and challenge
 * windows, and every deletion respects rollback and recovery holds. */
export const pruneBeyondRetention = (args: {
  readonly challengeableCutoff: Date;
  readonly retentionCutoff: Date;
  readonly view: RetentionL1View;
  readonly hubOraclePolicyId: string | undefined;
}) =>
  // Bound the time each unlink batch can block new manifest writes.
  pruneInBatches({
    batchLimit: 50,
    maxBatches: 100,
    batch: (limit) =>
      removeBlocks((sql) => {
        const column = "node_block_manifests.header_hash";
        const verified = args.hubOraclePolicyId !== undefined;
        const orphan =
          verified && args.view.finalThroughTime !== undefined
            ? sql`(origin = 'own' AND block_time <= ${args.view.finalThroughTime}
                AND NOT EXISTS (SELECT 1 FROM node_l1_state_queue_outputs q
                  WHERE q.kind = 'node' AND q.header_hash = node_block_manifests.header_hash)
                AND NOT EXISTS (SELECT 1 FROM node_l1_queue_terminals t
                  WHERE t.header_hash = node_block_manifests.header_hash))`
            : sql`FALSE`;
        return sql`((block_time < ${args.challengeableCutoff} AND block_time < ${args.retentionCutoff}) OR ${orphan})
          AND NOT ${retentionProtectedHeader(sql, column, args.view, args.hubOraclePolicyId)}
          AND NOT ${verified ? recoveryRelevantJournal(sql, column) : sql`FALSE`}
          AND NOT EXISTS (SELECT 1 FROM node_l1_state_queue_outputs q WHERE q.kind = 'invalid')`;
      }, limit),
  });
