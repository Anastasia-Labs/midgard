/**
 * The landed frontier's floor on the follower prune.
 *
 * Reads directly from indexed columns in `node_l1_state_queue_outputs` without
 * scanning `l1_outputs` or decoding CBOR.
 *
 * - Lagging (the merged root passed the frontier, or a live block waits
 *   unprocessed), the follower keeps every fact from the slot the frontier's
 *   header became the queue root (or, failing that, was appended): the queue
 *   history the walk from the frontier reads, and the events the blocks
 *   after it replay, retired ones included.
 * - Caught up or lagging, it also keeps every fact after `T` of a block
 *   starting at the frontier's end, less one slot (`earliestAdmissionSlot`,
 *   the bound the replay's forced-order coverage checks).
 * - With the frontier's header outside the facts, it sets no floor.
 */
import type {
  FollowerProjection,
  PruneFloor,
} from "@al-ft/midgard-l1-follower";
import { Effect } from "effect";

import type { StateQueueProjectionConfig } from "../l1-state-queue/config.js";
import { stateQueueProjection } from "../l1-state-queue/projection.js";
import { STATE_QUEUE_OUTPUTS_TABLE } from "../l1-state-queue/schema.js";
import type { Database } from "../services/database.js";
import { earliestAdmissionSlot } from "./replay-foreign.complete.js";
import { Frontier, retrieveHeads } from "./store.js";

/** What the floor needs from the node: the frontier and the processed headers. */
export type FrontierNeeds =
  | Readonly<{ frontier: string; processed: ReadonlySet<string> }>
  | undefined;

/** Reads the frontier and the processed rows from the node's tables. */
export const landedFrontierNeeds = Effect.gen(function* () {
  const frontier = yield* Frontier.retrieve;
  if (frontier === undefined) return undefined;
  const rows = yield* retrieveHeads;
  return {
    frontier: frontier.headerHash,
    processed: new Set(
      rows
        .filter((row) => row.state === "processed")
        .map((row) => row.headerHash),
    ),
  } satisfies FrontierNeeds;
});

const asBuffer = (value: unknown): Buffer =>
  Buffer.isBuffer(value) ? value : Buffer.from(value as Uint8Array);

export const landedFrontierPruneFloor = (options: {
  readonly config: StateQueueProjectionConfig;
  /** The node's frontier needs; a failed read holds the prune back. */
  readonly needs: () => Promise<FrontierNeeds>;
  /** The slot holding a POSIX time, as the replay maps it; a throw holds the prune back. */
  readonly slotOf: (unixTimeMs: number) => number;
}): PruneFloor => ({
  name: "landed_frontier",
  floor: async ({ tx }) => {
    const needs = await options.needs().then(
      (value) => ({ ok: true as const, value }),
      () => ({ ok: false as const }),
    );
    // No frontier yet (or the node is unreadable): keep everything.
    if (!needs.ok || needs.value === undefined) return 0;
    const { frontier, processed } = needs.value;
    const frontierBytes = Buffer.from(frontier.toLowerCase(), "hex");
    const carryingRows = await tx.query(
      `SELECT kind, MIN(from_slot) AS min_slot, MAX(end_time_ms) AS end_time_ms
       FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE header_hash = ? AND kind IN ('root', 'node')
       GROUP BY kind`,
      [frontierBytes],
    );
    const rootCarry = carryingRows.find((row) => String(row.kind) === "root");
    const nodeCarry = carryingRows.find((row) => String(row.kind) === "node");
    const headerRow = rootCarry ?? nodeCarry;
    if (headerRow === undefined || headerRow.end_time_ms == null) return null;
    const admitted = earliestAdmissionSlot(
      BigInt(headerRow.end_time_ms as string | number | bigint),
      options.slotOf,
    );
    if (admitted === null) return 0;
    const orders = Math.max(0, admitted - 1);

    const liveRoots = await tx.query(
      `SELECT header_hash FROM ${STATE_QUEUE_OUTPUTS_TABLE}
       WHERE to_slot IS NULL AND kind = 'root'
       LIMIT 1`,
    );
    const liveRootHex =
      liveRoots[0]?.header_hash == null
        ? null
        : asBuffer(liveRoots[0].header_hash).toString("hex");
    if (liveRootHex === frontier.toLowerCase()) {
      const liveNodes = await tx.query(
        `SELECT header_hash FROM ${STATE_QUEUE_OUTPUTS_TABLE}
         WHERE to_slot IS NULL AND kind = 'node'`,
      );
      const allProcessed = liveNodes.every(
        (row) =>
          row.header_hash != null &&
          processed.has(asBuffer(row.header_hash).toString("hex")),
      );
      if (allProcessed) return orders;
    }

    const slot = Number(rootCarry?.min_slot ?? nodeCarry?.min_slot ?? 0);
    return Math.min(orders, Math.max(0, slot - 1));
  },
});

/** The state-queue projection with the landed frontier's floor on its prune. */
export const landedStateQueueProjection = (
  config: StateQueueProjectionConfig,
  run: <A, E>(effect: Effect.Effect<A, E, Database>) => Promise<A>,
  slotOf: (unixTimeMs: number) => number,
): FollowerProjection => ({
  ...stateQueueProjection(config),
  pruneFloor: landedFrontierPruneFloor({
    config,
    needs: () => run(landedFrontierNeeds),
    slotOf,
  }),
});
