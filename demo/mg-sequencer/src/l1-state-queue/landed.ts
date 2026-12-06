/**
 * The node's landed state queue, read from the `node_l1_state_queue_outputs`
 * and `node_l1_state_queue_health` D-t projections at a follower view.
 *
 * - Hot-path readers (`readStateQueueBoundaryIn`,
 *   `readStateQueueCommitPacingIn`, `readStateQueueHeaderOutRefIn`,
 *   `readStateQueuePageIn`, `retainedQueueLedgerRootsIn`) run in O(1) /
 *   O(pageSize) using partial indexes without touching `l1_outputs` for
 *   non-boundary nodes and without re-decoding CBOR or re-hashing headers.
 * - Full-walk reads (`landedStateQueueIn`) and lightweight outline reads
 *   (`readStateQueueOutlineIn`) walk pre-decoded projection rows and hydrate
 *   only the UTxOs the caller needs.
 * - Callers run every reader inside a snapshot transaction
 *   (`store.transaction("read", ...)` or `inFollowerSnapshot`), so multi-query
 *   reads cannot observe torn state across concurrent blocks or rewinds.
 */
import {
  type LinkedQueueEntry,
  type LinkedQueueUnhealthyReason,
  type StoredOutput,
  type View,
  walkLinkedQueue,
} from "@al-ft/midgard-l1-follower";
import { toLucidUtxo } from "@al-ft/midgard-l1-follower/provider";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";

import type { StateQueueProjectionConfig } from "./config.js";
import {
  type LandedStateQueue,
  type LandedStateQueueElement,
  outRefText,
} from "./landed.core.js";

export {
  type LandedStateQueue,
  type LandedStateQueueBoundary,
  type LandedStateQueueBoundaryRead,
  type LandedStateQueueElement,
  landedStateQueueIn,
  type LandedStateQueueOutline,
  type LandedStateQueueOutlineNode,
  type LandedStateQueueOutlineRead,
  type LandedStateQueueRead,
  type LandedStateQueueRefusal,
  readStateQueueNodeDatumIn,
  stateQueueHistoryIn,
  type StateQueueHistoryRead,
  type StateQueuePageRead,
} from "./landed.core.js";
export {
  readStateQueueBoundaryIn,
  readStateQueueCommitPacingIn,
  readStateQueueHeaderOutRefIn,
  readStateQueueOutlineIn,
  readStateQueuePageIn,
  retainedQueueLedgerRootsIn,
  type StateQueueCommitPacingRead,
  type StateQueueHeaderOutRefRead,
} from "./landed.projection-reads.js";

type Entry = LinkedQueueEntry &
  Readonly<{ landed: LandedStateQueueElement | null }>;

/** One live output at the queue address as a walk entry, or null if it is not a queue output. */
const entryOf = (
  stored: StoredOutput,
  config: StateQueueProjectionConfig,
): Entry | null => {
  const decoded = SDKStateQueue.decodeStateQueueOutput(
    stored.output,
    config.policyId,
  );
  if (decoded === null) return null;
  const id = outRefText(stored.outRef.txHash, stored.outRef.index);
  if (
    decoded.kind === "invalid" ||
    decoded.datum === null ||
    decoded.assetName === null
  )
    return { id, kind: "invalid", key: null, next: null, landed: null };
  const landed: LandedStateQueueElement = {
    outRef: id,
    element: {
      utxo: toLucidUtxo(stored.outRef, stored.output),
      datum: SDK.linkedListDatumToNodeView(decoded.datum, decoded.assetName),
      assetName: decoded.assetName,
    },
    headerHash: decoded.headerHash ?? "",
    endTimeMs: decoded.endTimeMs ?? 0n,
    blockTimeMs: decoded.blockTimeMs,
    daStatus: decoded.daStatus,
    problems: decoded.problems,
    created: stored.created,
  };
  return {
    id,
    kind: decoded.kind,
    key: decoded.nodeKey,
    next: decoded.nextKey,
    landed,
  };
};

/** The landed queue from the live outputs at `view`. A pure function. */
export const walkLandedStateQueue = (
  view: View,
  live: readonly StoredOutput[],
  config: StateQueueProjectionConfig,
): LandedStateQueue => {
  const address = Buffer.from(config.address, "hex");
  const entries = live
    .filter((stored) => stored.output.address.equals(address))
    .flatMap((stored) => {
      const entry = entryOf(stored, config);
      return entry === null ? [] : [entry];
    });
  const walk = walkLinkedQueue(entries);
  return {
    view,
    healthy: walk.healthy,
    reason: walk.reason,
    detail: walk.detail,
    root: walk.root?.landed ?? null,
    nodes: walk.nodes.flatMap((entry) =>
      entry.landed === null ? [] : [entry.landed],
    ),
    strays: walk.strays,
    policyOutputCount: entries.length,
  };
};

/** Whether a landed block node carries a completed fraud proof (or undecodable datum). */
export const stateQueueElementHasProvenFraud = (
  element: LandedStateQueueElement,
): boolean => {
  if (element.blockTimeMs === null) return false;
  try {
    return (
      Data.castFrom(element.element.datum.data, SDK.StateQueueNode)
        .proven_fraud !== null
    );
  } catch {
    return true;
  }
};

/** Where a stored output entered the facts: its block's slot, or its seed's. */
export const enteredSlot = (stored: StoredOutput): number =>
  stored.created?.slot ?? stored.seedSlot ?? 0;

/** A stored output as a queue element, or null if it is not a well-formed one. */
export const queueElementOf = (
  stored: StoredOutput,
  config: StateQueueProjectionConfig,
): LandedStateQueueElement | null =>
  stored.output.address.equals(Buffer.from(config.address, "hex"))
    ? (entryOf(stored, config)?.landed ?? null)
    : null;

/** The elements root first, in list order (the root is absent only when unhealthy). */
export const landedElements = (
  queue: LandedStateQueue,
): readonly LandedStateQueueElement[] =>
  queue.root === null ? queue.nodes : [queue.root, ...queue.nodes];

/** The tail: the last node, or the root of an empty queue. */
export const landedTail = (
  queue: Pick<LandedStateQueue, "root" | "nodes">,
): LandedStateQueueElement | null => queue.nodes.at(-1) ?? queue.root;

/** A one-line health summary for logs and refusals. */
export const formatLandedStateQueue = (
  queue: Readonly<{
    view: View;
    healthy: boolean;
    reason: LinkedQueueUnhealthyReason | null;
    detail: string | null;
    policyOutputCount: number;
    blockCount?: number;
    nodes?: readonly unknown[];
  }>,
): string =>
  [
    `view=${queue.view.generation.toString()}:${queue.view.point.slot.toString()}`,
    `policy_outputs=${queue.policyOutputCount.toString()}`,
    `nodes=${(queue.blockCount ?? queue.nodes?.length ?? 0).toString()}`,
    `healthy=${String(queue.healthy)}`,
    ...(queue.reason === null
      ? []
      : [`reason=${queue.reason}`, `detail=${queue.detail ?? ""}`]),
  ].join(",");
