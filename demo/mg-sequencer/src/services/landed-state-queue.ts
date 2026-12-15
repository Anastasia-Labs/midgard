/**
 * The node's reads of its landed state queue. Every
 * state-queue read in the node goes through here: the follower's projection at
 * its view, in the node database, never an L1 provider.
 *
 * - Hot-path operations (`readLandedStateQueueBoundary`, `landedStateQueueTail`,
 *   `landedStateQueueSnapshot`, `awaitPostMergeSnapshot`,
 *   `isLandedStateQueueHeaderLive`, `readLandedStateQueuePage`) execute in
 *   O(1) / O(pageSize) over `node_l1_state_queue_outputs` and
 *   `node_l1_state_queue_health`.
 * - Everything that proposes (commit, merge, correction) needs a healthy
 *   queue: `requireLandedStateQueue`, `requireLandedStateQueueBoundary`, and
 *   the snapshot fail with a `StateQueueError` naming the unhealthy reason, so
 *   the proposal stops.
 */
import { postgresDialect } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { Duration, Effect, Ref, Schedule } from "effect";

import { inFollowerSnapshot } from "../database/follower-schema.js";
import {
  formatLandedStateQueue,
  type LandedStateQueue,
  type LandedStateQueueBoundary,
  type LandedStateQueueElement,
  landedTail,
  readStateQueueHeaderOutRefIn,
  stateQueueElementHasProvenFraud,
} from "../l1-state-queue/landed.js";
import { isConnectionClassError } from "../provider-retry.js";
import {
  type SerializedStateQueueUTxO,
  serializeStateQueueUTxO,
} from "../workers/utils/commit-block-header.js";
import type { Globals } from "./globals.js";
import {
  queueError,
  readLandedStateQueue,
  requireLandedStateQueueBoundary,
  type StateQueueContract,
  unhealthyHeaderOutRefError,
  unhealthyQueueError,
} from "./landed-state-queue.reads.js";

export {
  findLandedBlock,
  findLandedStateQueueHeaderOutRef,
  isLandedStateQueueHeaderLive,
  landedStateQueueTail,
  landedStateQueueUTxOs,
  readConfirmedMmrLeafByHeader,
  readConfirmedMmrLeaves,
  readConfirmedMmrPeaks,
  readLandedStateQueue,
  readLandedStateQueueBoundary,
  readLandedStateQueueInspectSummary,
  readLandedStateQueuePacing,
  readLandedStateQueuePage,
  readMergeSuccessors,
  requireLandedStateQueue,
  requireLandedStateQueueBoundary,
  type StateQueueContract,
  stateQueueContractOf,
  unhealthyQueueError,
} from "./landed-state-queue.reads.js";

export type StateQueueSnapshotReason =
  | "startup"
  | "post_merge"
  | "commit_preflight"
  | "commit_revalidation"
  | "readiness"
  | "manual_status"
  | "recovery";

/** The commit base and root of a healthy landed queue at one follower view. */
export type StateQueueSnapshot = {
  /** `reason:generation:slot:root:tail`: equal ids are the same queue. */
  readonly snapshotId: string;
  readonly reason: StateQueueSnapshotReason;
  readonly view: Readonly<{ generation: number; slot: number }>;
  /** Blocks in the queue (the root excluded). */
  readonly blockCount: number;
  /** Whether any live queue node carries a completed fraud proof (`proven_fraud != null`). */
  readonly hasProvenFraud: boolean;
  readonly root: {
    readonly outRef: string;
    readonly headerHash: string;
    readonly utxo: SerializedStateQueueUTxO;
  };
  readonly tailCommitBase: {
    readonly outRef: string;
    readonly headerHash: string;
    readonly utxo: SerializedStateQueueUTxO;
    readonly blockEndTimeMs: number;
    readonly roots: {
      readonly utxosRoot: string;
      readonly transactionsRoot: string;
      readonly depositsRoot: string;
      readonly withdrawalsRoot: string;
    };
  };
};

const tailRoots = (
  tail: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<
  StateQueueSnapshot["tailCommitBase"]["roots"] & {
    readonly blockEndTimeMs: number;
  },
  SDK.DataCoercionError
> =>
  Effect.gen(function* () {
    if (tail.datum.key === "Empty") {
      const { data } =
        yield* SDKStateQueue.getConfirmedStateFromStateQueueDatum(tail.datum);
      return {
        blockEndTimeMs: Number(data.endTime),
        utxosRoot: data.utxoRoot,
        transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      };
    }
    const header = yield* SDK.getHeaderFromStateQueueDatum(tail.datum);
    return {
      blockEndTimeMs: Number(header.endTime),
      utxosRoot: header.utxosRoot,
      transactionsRoot: header.transactionsRoot,
      depositsRoot: header.depositsRoot,
      withdrawalsRoot: header.withdrawalsRoot,
    };
  });

const snapshotFromBoundary = (
  queue: Readonly<{
    view: LandedStateQueueBoundary["view"];
    healthy: boolean;
    reason: LandedStateQueueBoundary["reason"];
    detail: LandedStateQueueBoundary["detail"];
    policyOutputCount: number;
    blockCount: number;
    hasProvenFraud: boolean;
    root: LandedStateQueueElement | null;
    tail: LandedStateQueueElement | null;
  }>,
  reason: StateQueueSnapshotReason,
): Effect.Effect<
  StateQueueSnapshot,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError
> =>
  Effect.gen(function* () {
    const { root, tail } = queue;
    if (!queue.healthy || root === null || tail === null)
      return yield* Effect.fail(
        queueError(
          "Cannot derive a state-queue snapshot from an unhealthy queue",
          formatLandedStateQueue(queue),
        ),
      );
    const [rootUtxo, tailUtxo] = yield* Effect.all([
      serializeStateQueueUTxO(root.element),
      serializeStateQueueUTxO(tail.element),
    ]);
    const { blockEndTimeMs, ...roots } = yield* tailRoots(tail.element);
    const view = {
      generation: queue.view.generation,
      slot: queue.view.point.slot,
    };
    return {
      snapshotId: [
        reason,
        view.generation.toString(),
        view.slot.toString(),
        root.outRef,
        tail.outRef,
      ].join(":"),
      reason,
      view,
      blockCount: queue.blockCount,
      hasProvenFraud: queue.hasProvenFraud,
      root: {
        outRef: root.outRef,
        headerHash: root.headerHash,
        utxo: rootUtxo,
      },
      tailCommitBase: {
        outRef: tail.outRef,
        headerHash: tail.headerHash,
        utxo: tailUtxo,
        blockEndTimeMs,
        roots,
      },
    };
  });

/** The snapshot of a healthy landed queue (full or boundary). */
export const snapshotOfLandedQueue = (
  queue: LandedStateQueue | LandedStateQueueBoundary,
  reason: StateQueueSnapshotReason,
): Effect.Effect<
  StateQueueSnapshot,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError
> =>
  "blockCount" in queue
    ? snapshotFromBoundary(queue, reason)
    : snapshotFromBoundary(
        {
          view: queue.view,
          healthy: queue.healthy,
          reason: queue.reason,
          detail: queue.detail,
          policyOutputCount: queue.policyOutputCount,
          blockCount: queue.nodes.length,
          hasProvenFraud: queue.nodes.some(stateQueueElementHasProvenFraud),
          root: queue.root,
          tail: landedTail(queue),
        },
        reason,
      );

/** The snapshot of the healthy landed queue at the follower's current view (O(1)). */
export const landedStateQueueSnapshot = (
  stateQueue: StateQueueContract,
  reason: StateQueueSnapshotReason,
): Effect.Effect<
  StateQueueSnapshot,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError,
  SqlClient.SqlClient
> =>
  Effect.flatMap(requireLandedStateQueueBoundary(stateQueue, reason), (queue) =>
    snapshotFromBoundary(queue, reason),
  );

/** How often, and how many times, a wait for the follower to land a tx re-reads the queue. */
export const LANDED_QUEUE_VISIBILITY_DELAY = Duration.seconds(1);
export const LANDED_QUEUE_VISIBILITY_RETRIES = 180;
/** How long a landing wait re-reads the queue at most: its retries at their spacing. */
export const LANDED_QUEUE_VISIBILITY_BUDGET_MS =
  Duration.toMillis(LANDED_QUEUE_VISIBILITY_DELAY) *
  LANDED_QUEUE_VISIBILITY_RETRIES;

/** The waits `awaitLandedStateQueueSnapshot` re-reads the queue on. */
const VISIBILITY_WAITS = new WeakSet<object>();

const visibilityWait = (
  error: SDKStateQueue.StateQueueError,
): SDKStateQueue.StateQueueError => {
  VISIBILITY_WAITS.add(error);
  return error;
};

/**
 * The snapshot of the healthy landed queue once `landed` holds of it: after a
 * tx this node saw confirmed, until the follower has the block that holds
 * it. It re-reads the queue every `LANDED_QUEUE_VISIBILITY_DELAY`, at most
 * `LANDED_QUEUE_VISIBILITY_RETRIES` times, only while it waits on the
 * follower (the queue does not show it yet, or is not readable at the
 * follower's view) or the database read failed transiently
 * (`isConnectionClassError`). An unhealthy queue, any other read failure,
 * or a queue that never shows it fails with a `StateQueueError`, and the
 * next tick reads the queue again.
 */
export const awaitLandedStateQueueSnapshot = (
  stateQueue: StateQueueContract,
  reason: StateQueueSnapshotReason,
  landed: (queue: LandedStateQueue) => boolean,
  what: string,
  visibility: Readonly<{
    delay: Duration.DurationInput;
    retries: number;
  }> = {
    delay: LANDED_QUEUE_VISIBILITY_DELAY,
    retries: LANDED_QUEUE_VISIBILITY_RETRIES,
  },
): Effect.Effect<
  StateQueueSnapshot,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError,
  SqlClient.SqlClient
> =>
  readLandedStateQueue(stateQueue).pipe(
    Effect.flatMap((read) => {
      if (read.kind !== "ok")
        return Effect.fail(
          visibilityWait(
            unhealthyQueueError(read, reason) ??
              queueError("The landed state queue is unavailable", reason),
          ),
        );
      const unhealthy = unhealthyQueueError(read, reason);
      if (unhealthy !== null) return Effect.fail(unhealthy);
      return landed(read.queue)
        ? Effect.succeed(read.queue)
        : Effect.fail(
            visibilityWait(
              queueError(
                `The landed state queue does not show ${what} yet`,
                formatLandedStateQueue(read.queue),
              ),
            ),
          );
    }),
    Effect.retry({
      schedule: Schedule.intersect(
        Schedule.spaced(visibility.delay),
        Schedule.recurs(visibility.retries),
      ),
      while: (error) =>
        VISIBILITY_WAITS.has(error) || isConnectionClassError(error),
    }),
    Effect.flatMap((queue) => snapshotOfLandedQueue(queue, reason)),
  );

/**
 * The O(1) snapshot once the merge of `headerHash` has landed (its node left
 * the queue). Probes `node_l1_state_queue_outputs` by `header_hash` index
 * instead of walking the full queue on every retry.
 */
export const awaitPostMergeSnapshot = (
  stateQueue: StateQueueContract,
  headerHash: string,
  visibility: Readonly<{
    delay: Duration.DurationInput;
    retries: number;
  }> = {
    delay: LANDED_QUEUE_VISIBILITY_DELAY,
    retries: LANDED_QUEUE_VISIBILITY_RETRIES,
  },
): Effect.Effect<
  StateQueueSnapshot,
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError,
  SqlClient.SqlClient
> =>
  inFollowerSnapshot((tx) =>
    readStateQueueHeaderOutRefIn(tx, postgresDialect, headerHash),
  ).pipe(
    Effect.mapError((cause) =>
      queueError("The landed state queue is unreadable", cause),
    ),
    Effect.flatMap((read) => {
      if (read.kind !== "ok")
        return Effect.fail(
          visibilityWait(
            unhealthyHeaderOutRefError(read, "post_merge") ??
              queueError("The landed state queue is unavailable", "post_merge"),
          ),
        );
      const unhealthy = unhealthyHeaderOutRefError(read, "post_merge");
      if (unhealthy !== null) return Effect.fail(unhealthy);
      return read.outRef === null
        ? Effect.void
        : Effect.fail(
            visibilityWait(
              queueError(
                `The landed state queue does not show the merge of ${headerHash} yet`,
                `outRef=${read.outRef}`,
              ),
            ),
          );
    }),
    Effect.retry({
      schedule: Schedule.intersect(
        Schedule.spaced(visibility.delay),
        Schedule.recurs(visibility.retries),
      ),
      while: (error) =>
        VISIBILITY_WAITS.has(error) || isConnectionClassError(error),
    }),
    Effect.flatMap(() =>
      requireLandedStateQueueBoundary(stateQueue, "post_merge"),
    ),
    Effect.flatMap((queue) => snapshotFromBoundary(queue, "post_merge")),
  );

/** The node's cached commit base and queue length, from a snapshot. */
export const refreshStateQueueGlobalsFromSnapshot = (
  globals: Globals,
  snapshot: StateQueueSnapshot,
): Effect.Effect<void> =>
  Effect.gen(function* () {
    yield* Ref.set(
      globals.AVAILABLE_CONFIRMED_BLOCK,
      snapshot.tailCommitBase.utxo,
    );
    yield* Ref.set(
      globals.LATEST_LANDED_HEADER_HASH,
      snapshot.tailCommitBase.headerHash,
    );
    yield* Ref.set(
      globals.LATEST_LOCAL_BLOCK_END_TIME_MS,
      snapshot.tailCommitBase.blockEndTimeMs,
    );
    yield* Ref.set(globals.BLOCKS_IN_QUEUE, snapshot.blockCount);
  });
