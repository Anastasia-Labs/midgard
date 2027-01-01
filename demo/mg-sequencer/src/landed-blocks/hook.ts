/**
 * The driver's landed-block hook: at the view each
 * driver run applies, the landed state queue is processed in order,
 * and what it cannot do yet is the hold it returns. An unhealthy queue is
 * the queue read's own hold (`state_queue_unhealthy`), so this hook waits for it
 * quietly. The run passes the follower's prune boundary to the fold prune,
 * has the native MPF drop the ledgers it no longer needs, then publishes
 * where `confirmed_ledger` stands, with its level. Before the node's ledger
 * is installed (no snapshot anchor) the hook does nothing: the install sets
 * the frontier, and nothing may set it before.
 */
import type {
  DepthParameters,
  FactStore,
  OutRef,
} from "@al-ft/midgard-l1-follower";
import { Effect, Either } from "effect";

import * as SnapshotAnchor from "../database/snapshot-anchor.js";
import type { ForcedAdmissionDivergences } from "../forced-orders/admission-divergence.js";
import type { DriverHook } from "../l1-events/driver.js";
import type { StateQueueProjectionConfig } from "../l1-state-queue/config.js";
import { readLandedStateQueueOutlineFrom } from "../l1-state-queue/hook.js";
import { readStateQueueNodeDatumIn } from "../l1-state-queue/landed.js";
import type { Database } from "../services/database.js";
import { LANDED_BLOCKS_WAITING } from "./holds.js";
import type { LandedBlockPorts } from "./ports.js";
import {
  type ConfirmedLedgerPosition,
  frontierMerge,
  mergeLevel,
} from "./position.js";
import { processLandedQueue } from "./process.js";

export const landedBlockHook =
  <R>(options: {
    readonly store: Pick<FactStore, "dialect" | "transaction" | "cursor">;
    readonly config: StateQueueProjectionConfig;
    readonly ports: LandedBlockPorts<R>;
    readonly run: <A>(
      effect: Effect.Effect<A, never, R | Database>,
    ) => Promise<A>;
    /** Called with each block's header hash once processing committed its
     * row (`ProcessOptions.committed`). */
    readonly committed?: (headerHash: string) => void;
    /** Where processing names a forced row's admission divergence
     * (`ProcessOptions.divergences`). */
    readonly divergences?: ForcedAdmissionDivergences;
    /** Publishes where `confirmed_ledger` stands after each run. */
    readonly publish?: Readonly<{
      depth: DepthParameters;
      position: (position: ConfirmedLedgerPosition) => void;
    }>;
  }): DriverHook =>
  async (change) => {
    const read = await readLandedStateQueueOutlineFrom(
      options.store,
      change.view,
    );
    if (read.kind !== "ok" || !read.queue.healthy) return undefined;
    const installed = await options.run(Effect.either(SnapshotAnchor.retrieve));
    if (Either.isLeft(installed))
      return {
        reason: LANDED_BLOCKS_WAITING,
        detail: installed.left.message,
      };
    if (installed.right === undefined) return undefined;
    // A cursor read that fails only skips this run's fold prune.
    const cursor = await options.store.cursor().catch(() => null);
    const ports: LandedBlockPorts<R> =
      options.ports.readNodeDatum !== undefined
        ? options.ports
        : {
            ...options.ports,
            readNodeDatum: (outRef: OutRef) =>
              Effect.tryPromise(() =>
                options.store.transaction("read", (tx) =>
                  readStateQueueNodeDatumIn(tx, options.store.dialect, outRef),
                ),
              ),
          };
    const held = await options.run(
      processLandedQueue(ports, read.queue, {
        ...(cursor === null
          ? {}
          : { prunedThroughSlot: cursor.prunedThroughSlot }),
        ...(options.committed === undefined
          ? {}
          : { committed: options.committed }),
        ...(options.divergences === undefined
          ? {}
          : { divergences: options.divergences }),
      }),
    );
    if (options.ports.bindRetained !== undefined)
      await options.run(options.ports.bindRetained(read.queue));
    if (options.ports.retainLedgers !== undefined)
      await options.run(options.ports.retainLedgers(read.queue));
    const root = read.queue.root;
    if (options.publish !== undefined && root !== null) {
      const { depth, position } = options.publish;
      // Status only: a failed read keeps the last published position.
      const merge = await options.run(
        frontierMerge(root).pipe(Effect.orElseSucceed(() => undefined)),
      );
      if (merge !== undefined)
        position({
          ...merge,
          level: await mergeLevel(options.store, merge.mergeSlot, depth).catch(
            () => null,
          ),
        });
    }
    return held;
  };
