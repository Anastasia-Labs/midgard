/**
 * Low-level database reads over the landed state-queue projections.
 * Every read runs inside `inFollowerSnapshot` (`REPEATABLE READ, READ ONLY`)
 * so multi-statement reads cannot observe torn state across concurrent blocks.
 */
import { postgresDialect } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { inFollowerSnapshot } from "../database/follower-schema.js";
import {
  hydrateProjectedRowsIn,
  parseProjectedRow,
  PROJECTED_COLUMNS,
} from "../l1-state-queue/landed.core.js";
import {
  type ConfirmedMmrLeafRow,
  formatLandedStateQueue,
  landedElements,
  type LandedStateQueue,
  type LandedStateQueueBoundary,
  type LandedStateQueueBoundaryRead,
  type LandedStateQueueElement,
  landedStateQueueIn,
  type LandedStateQueueRead,
  readConfirmedMmrLeafByHeaderIn,
  readConfirmedMmrLeavesIn,
  readConfirmedMmrPeaksIn,
  readStateQueueBoundaryIn,
  readStateQueueCommitPacingIn,
  readStateQueueHeaderOutRefIn,
  readStateQueueInspectSummaryIn,
  readStateQueuePageIn,
  type StateQueueCommitPacingRead,
  type StateQueueHeaderOutRefRead,
  type StateQueueInspectSummaryRead,
  type StateQueuePageRead,
} from "../l1-state-queue/landed.js";
import { STATE_QUEUE_OUTPUTS_TABLE } from "../l1-state-queue/schema.js";

/** Only follow applied successors, in one follower snapshot. The one-byte
 * indices in the merge redeemer can address at most 255 further nodes. */
export const readMergeSuccessors = (next: string) =>
  readSnapshot(async (tx) => {
    const rows = await tx.query(
      `WITH RECURSIVE prefix(key, depth) AS (
    SELECT ?::text, 1
    UNION ALL
    SELECT q.next_key, p.depth + 1 FROM prefix p
      JOIN ${STATE_QUEUE_OUTPUTS_TABLE} q ON q.node_key = p.key AND q.to_slot IS NULL AND q.kind = 'node'
      JOIN node_landed_blocks b ON b.header_hash = q.header_hash AND b.state = 'processed' AND b.applied
    WHERE q.next_key IS NOT NULL AND p.depth < 255
  )
  SELECT ${PROJECTED_COLUMNS} FROM ${STATE_QUEUE_OUTPUTS_TABLE} q
    JOIN prefix p ON p.key = q.node_key
    WHERE q.to_slot IS NULL AND q.kind = 'node' AND EXISTS (
      SELECT 1 FROM node_landed_blocks b WHERE b.header_hash = q.header_hash AND b.state = 'processed' AND b.applied
    ) ORDER BY p.depth`,
      [next],
    );
    const projected = rows.map(parseProjectedRow);
    const elements = await hydrateProjectedRowsIn(
      tx,
      postgresDialect,
      projected,
    );
    return projected.map((row) => elements.get(row.outRef));
  });

/** The deployment's state queue, as the landed read sees it. */
export type StateQueueContract = Pick<
  SDK.AuthenticatedValidator,
  "spendingScriptAddress" | "policyId"
>;

/** The state queue a fetch config names. */
export const stateQueueContractOf = (
  fetchConfig: SDKStateQueue.StateQueueFetchConfig,
): StateQueueContract => ({
  spendingScriptAddress: fetchConfig.stateQueueAddress,
  policyId: fetchConfig.stateQueuePolicyId,
});

export const queueError = (message: string, cause: unknown) =>
  new SDKStateQueue.StateQueueError({ message, cause });

const readSnapshot = <A>(
  work: Parameters<typeof inFollowerSnapshot<A>>[0],
): Effect.Effect<A, SDKStateQueue.StateQueueError, SqlClient.SqlClient> =>
  inFollowerSnapshot(work).pipe(
    Effect.mapError((cause) =>
      queueError("The landed state queue is unreadable", cause),
    ),
  );

/**
 * The full landed queue at the follower's current view, read from the node
 * database in one snapshot transaction. Prefer `readLandedStateQueueBoundary`
 * unless the caller genuinely needs every element in the queue.
 */
export const readLandedStateQueue = (
  _stateQueue?: StateQueueContract,
): Effect.Effect<
  LandedStateQueueRead,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => landedStateQueueIn(tx, postgresDialect));

/**
 * O(1) boundary read (`root`, `head`, `tail`, `blockCount`, health) of the
 * landed queue at the follower's current view.
 */
export const readLandedStateQueueBoundary = (
  _stateQueue?: StateQueueContract,
): Effect.Effect<
  LandedStateQueueBoundaryRead,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readStateQueueBoundaryIn(tx, postgresDialect));

/**
 * O(1) metadata-only read (`healthy`, `hasProvenFraud`, tail slot and time) for
 * the 1s commit-pacing tick without touching `l1_outputs` or decoding CBOR.
 */
export const readLandedStateQueuePacing = (): Effect.Effect<
  StateQueueCommitPacingRead,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readStateQueueCommitPacingIn(tx, postgresDialect));

/**
 * O(1) indexed inspection summary over `node_l1_state_queue_health` and
 * `node_l1_state_queue_outputs` for operational `inspect`.
 */
export const readLandedStateQueueInspectSummary = (): Effect.Effect<
  StateQueueInspectSummaryRead,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readStateQueueInspectSummaryIn(tx, postgresDialect));

/**
 * O(pageSize) paginated header read for `GET /stateQueue`.
 */
export const readLandedStateQueuePage = (
  _stateQueue: StateQueueContract,
  options: Readonly<{ limit: number; cursorHeaderHex?: string }>,
): Effect.Effect<
  StateQueuePageRead,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readStateQueuePageIn(tx, postgresDialect, options));

/**
 * Reads all confirmed MMR leaves in ascending `leaf_index` order from the
 * follower's rollback-safe `node_l1_confirmed_mmr_leaves` table.
 */
export const readConfirmedMmrLeaves = (): Effect.Effect<
  readonly ConfirmedMmrLeafRow[],
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readConfirmedMmrLeavesIn(tx));

/**
 * Indexed point lookup of a confirmed MMR leaf by `headerHashHex`.
 */
export const readConfirmedMmrLeafByHeader = (
  headerHashHex: string,
): Effect.Effect<
  ConfirmedMmrLeafRow | undefined,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readConfirmedMmrLeafByHeaderIn(tx, headerHashHex));

/**
 * Reads the current live confirmed MMR peaks ($\le 64$ rows) in $O(\log N)$
 * from `node_l1_confirmed_mmr_peaks` without scanning historical leaves.
 */
export const readConfirmedMmrPeaks = (): Effect.Effect<
  SDK.MmrPeakState,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> => readSnapshot((tx) => readConfirmedMmrPeaksIn(tx));

/** Why a read gave no healthy queue, as the error a proposal stops on. */
export const unhealthyQueueError = (
  read: LandedStateQueueRead | LandedStateQueueBoundaryRead,
  purpose: string,
): SDKStateQueue.StateQueueError | null => {
  if (read.kind !== "ok")
    return queueError(
      `The landed state queue is unavailable for ${purpose}`,
      `${read.kind}: ${read.detail}`,
    );
  if (!read.queue.healthy)
    return queueError(
      `The landed state queue is unhealthy (${read.queue.reason ?? "unknown"}); ${purpose} stops`,
      formatLandedStateQueue(read.queue),
    );
  return null;
};

export const unhealthyHeaderOutRefError = (
  read: StateQueueHeaderOutRefRead,
  purpose: string,
): SDKStateQueue.StateQueueError | null => {
  if (read.kind !== "ok")
    return queueError(
      `The landed state queue is unavailable for ${purpose}`,
      `${read.kind}: ${read.detail}`,
    );
  if (!read.healthy)
    return queueError(
      `The landed state queue is unhealthy (${read.reason ?? "unknown"}); ${purpose} stops`,
      formatLandedStateQueue({
        view: read.view,
        healthy: false,
        reason: read.reason,
        detail: read.detail,
        policyOutputCount: read.policyOutputCount,
      }),
    );
  return null;
};

/** The full landed queue, failing unless it is readable and healthy. */
export const requireLandedStateQueue = (
  stateQueue: StateQueueContract,
  purpose: string,
): Effect.Effect<
  LandedStateQueue,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.flatMap(readLandedStateQueue(stateQueue), (read) => {
    const error = unhealthyQueueError(read, purpose);
    return error === null && read.kind === "ok"
      ? Effect.succeed(read.queue)
      : Effect.fail(
          error ?? queueError("The landed state queue is unavailable", purpose),
        );
  });

/** O(1) boundary of the healthy landed queue, failing unless readable and healthy. */
export const requireLandedStateQueueBoundary = (
  stateQueue: StateQueueContract,
  purpose: string,
): Effect.Effect<
  LandedStateQueueBoundary,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.flatMap(readLandedStateQueueBoundary(stateQueue), (read) => {
    const error = unhealthyQueueError(read, purpose);
    return error === null && read.kind === "ok"
      ? Effect.succeed(read.queue)
      : Effect.fail(
          error ?? queueError("The landed state queue is unavailable", purpose),
        );
  });

/** The healthy landed queue's elements, root first, in list order. */
export const landedStateQueueUTxOs = (
  stateQueue: StateQueueContract,
  purpose: string,
): Effect.Effect<
  readonly SDKStateQueue.StateQueueUTxO[],
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.map(requireLandedStateQueue(stateQueue, purpose), (queue) =>
    landedElements(queue).map(({ element }) => element),
  );

/** The healthy landed queue's tail (the root of an empty queue), read in O(1). */
export const landedStateQueueTail = (
  stateQueue: StateQueueContract,
  purpose: string,
): Effect.Effect<
  SDKStateQueue.StateQueueUTxO,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.flatMap(
    requireLandedStateQueueBoundary(stateQueue, purpose),
    (queue) => {
      const tail = queue.tail;
      return tail === null
        ? Effect.fail(queueError("The landed state queue has no root", purpose))
        : Effect.succeed(tail.element);
    },
  );

/** O(1) lookup of `headerHash`'s live outref in a healthy landed queue (null if absent). */
export const findLandedStateQueueHeaderOutRef = (
  headerHash: string,
  purpose: string,
): Effect.Effect<
  string | null,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.flatMap(
    readSnapshot((tx) =>
      readStateQueueHeaderOutRefIn(tx, postgresDialect, headerHash),
    ),
    (read) => {
      const error = unhealthyHeaderOutRefError(read, purpose);
      return error === null && read.kind === "ok"
        ? Effect.succeed(read.outRef)
        : Effect.fail(
            error ??
              queueError("The landed state queue is unavailable", purpose),
          );
    },
  );

/** O(1) check of whether `headerHash` is still live in a healthy landed queue. */
export const isLandedStateQueueHeaderLive = (
  headerHash: string,
  purpose: string,
): Effect.Effect<boolean, SDKStateQueue.StateQueueError, SqlClient.SqlClient> =>
  Effect.map(
    findLandedStateQueueHeaderOutRef(headerHash, purpose),
    (outRef) => outRef !== null,
  );

/** The live node whose header hash is `headerHash`, if it is in the healthy queue. */
export const findLandedBlock = (
  queue: LandedStateQueue,
  headerHash: string,
): LandedStateQueueElement | undefined =>
  queue.nodes.find((node) => node.headerHash === headerHash.toLowerCase());
