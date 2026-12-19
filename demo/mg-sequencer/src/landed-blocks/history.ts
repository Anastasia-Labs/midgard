/**
 * The state queue's history at a follower view: every header
 * the retained queue outputs carried, merged or not, read from the follower
 * facts (spent queue outputs stay until the prune passes them, and the
 * landed frontier's prune floor keeps them while the frontier needs them).
 *
 * Processing walks a root's lineage back through it to the last header the
 * node processed, so the blocks a merge passed before the node processed
 * them are processed in order like any other.
 */
import type { FactStore, View } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import type { StateQueueProjectionConfig } from "../l1-state-queue/config.js";
import {
  type LandedStateQueueElement,
  stateQueueHistoryIn,
} from "../l1-state-queue/landed.js";
import type { MergePoint } from "./confirmed-merges.js";
import { ViewMoved } from "./ports.js";

/**
 * A queue node: its header hash, header, block time (its commit time),
 * availability status (whether a committee commitment binds its payload)
 * and the slot its node output entered the facts at.
 */
export type LandedNodeDaState = Readonly<{
  daCommitment: string;
  availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
}>;

export type LandedNode = Readonly<{
  headerHash: string;
  header: SDK.Header;
  blockTime: bigint;
  daCommitment: string;
  availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
  /**
   * The slot of the block that created the node output read (for a header
   * read from the history, its earliest retained one); null for a seeded
   * output, which entered the facts at the origin.
   */
  enteredSlot: number | null;
}>;

/** The landed node a queue node datum carries, its output entered at `enteredSlot`. */
export const landedNodeOf = (
  headerHash: string,
  datum: Parameters<typeof SDK.getStateQueueNodeFromStateQueueDatum>[0],
  enteredSlot: number | null,
) =>
  Effect.map(
    SDK.getStateQueueNodeFromStateQueueDatum(datum),
    (node): LandedNode => ({
      headerHash,
      header: node.header,
      blockTime: node.block_time,
      daCommitment: node.da_commitment,
      availabilityChallenge: node.availability_challenge,
      enteredSlot,
    }),
  );

export type QueueHistory = Readonly<{
  /** Every header a retained queue node carried, by header hash. */
  headers: ReadonlyMap<string, SDK.Header>;
  /** The block time of each node in `headers`. */
  blockTimes: ReadonlyMap<string, bigint>;
  /** Each node's immutable DA commitment and challenge status. */
  statuses: ReadonlyMap<string, LandedNodeDaState>;
  /** Each header's end time, from a node or a root that carried it. */
  endTimes: ReadonlyMap<string, bigint>;
  /**
   * The slot each node's earliest retained output was created at; null when
   * one was seeded.
   */
  enteredSlots: ReadonlyMap<string, number | null>;
  /**
   * The earliest retained root confirming each header. Every member of
   * one batch shares the final member's merge point.
   */
  mergePoints: ReadonlyMap<string, MergePoint>;
}>;

/** The retained queue elements at `view`; fails `ViewMoved` if the follower left it. */
export const readQueueHistory = (
  store: Pick<FactStore, "dialect" | "transaction">,
  _config: StateQueueProjectionConfig,
  view: View,
) =>
  Effect.gen(function* () {
    const read = yield* Effect.tryPromise(() =>
      store.transaction("read", (tx) =>
        stateQueueHistoryIn(tx, store.dialect, view),
      ),
    );
    if (read.kind === "view_moved")
      return yield* Effect.fail(new ViewMoved({}));
    if (read.kind !== "ok")
      return yield* Effect.fail(
        new Error(`the queue history is unreadable: ${read.detail}`),
      );
    return read.elements;
  });

/** Decodes the retained elements; a node whose header does not decode carries no lineage. */
export const decodeHistory = (
  elements: readonly LandedStateQueueElement[],
): QueueHistory => {
  const headers = new Map<string, SDK.Header>();
  const blockTimes = new Map<string, bigint>();
  const statuses = new Map<string, LandedNodeDaState>();
  const endTimes = new Map<string, bigint>();
  const enteredSlots = new Map<string, number | null>();
  const mergePoints = new Map<string, MergePoint>();
  for (const element of elements) {
    if (element.element.datum.key === "Empty") {
      endTimes.set(element.headerHash, element.endTimeMs);
      const known = mergePoints.get(element.headerHash);
      if (
        element.created !== null &&
        (known === undefined || element.created.slot < known.slot)
      )
        mergePoints.set(element.headerHash, {
          slot: element.created.slot,
          outRef: element.outRef,
        });
      continue;
    }
    const node = Effect.runSync(
      Effect.either(
        SDK.getStateQueueNodeFromStateQueueDatum(element.element.datum),
      ),
    );
    if (node._tag === "Left") continue;
    headers.set(element.headerHash, node.right.header);
    blockTimes.set(element.headerHash, node.right.block_time);
    const existing = statuses.get(element.headerHash);
    const nextChallenge = node.right.availability_challenge;
    if (
      existing === undefined ||
      (nextChallenge !== null &&
        (existing.availabilityChallenge === null ||
          ("Published" in nextChallenge &&
            !("Published" in existing.availabilityChallenge))))
    ) {
      statuses.set(element.headerHash, {
        daCommitment: node.right.da_commitment,
        availabilityChallenge: nextChallenge,
      });
    }
    endTimes.set(element.headerHash, node.right.header.endTime);
    // A seeded output entered at the origin, before any created one.
    const entered = enteredSlots.get(element.headerHash);
    const slot = element.created?.slot ?? null;
    if (
      entered === undefined ||
      (entered !== null && (slot === null || slot < entered))
    )
      enteredSlots.set(element.headerHash, slot);
  }
  // Only the last header of a batch appears in a root datum. Fill the
  // gaps between those roots along the authenticated parent chain. Stop
  // at the retention boundary and visit each intermediate header once.
  for (const [tip, point] of mergePoints) {
    let parent = headers.get(tip)?.prevHeaderHash;
    while (parent !== undefined && !mergePoints.has(parent)) {
      const header = headers.get(parent);
      if (header === undefined) break;
      mergePoints.set(parent, point);
      parent = header.prevHeaderHash;
    }
  }
  return { headers, blockTimes, statuses, endTimes, enteredSlots, mergePoints };
};

/** `to` and its ancestors after the first one `stop` accepts, oldest first. */
export type Lineage = Readonly<{
  /** The ancestor `stop` accepted. */
  anchor: string;
  /** The headers after it, `to` last (empty when `stop` accepts `to`). */
  headers: readonly LandedNode[];
}>;

/** Walks back from `to` by parent hash; undefined if the history ends first. */
export const lineageBack = (
  history: QueueHistory,
  to: string,
  stop: (headerHash: string) => boolean,
): Lineage | undefined => {
  const headers: LandedNode[] = [];
  let cursor = to;
  while (!stop(cursor)) {
    const header = history.headers.get(cursor);
    const blockTime = history.blockTimes.get(cursor);
    if (
      header === undefined ||
      blockTime === undefined ||
      headers.length >= history.headers.size
    )
      return undefined;
    const daState = history.statuses.get(cursor);
    headers.unshift({
      headerHash: cursor,
      header,
      blockTime,
      daCommitment: daState?.daCommitment ?? "",
      availabilityChallenge: daState?.availabilityChallenge ?? null,
      enteredSlot: history.enteredSlots.get(cursor) ?? null,
    });
    cursor = header.prevHeaderHash;
  }
  return { anchor: cursor, headers };
};
