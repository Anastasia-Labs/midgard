/**
 * The follower-change driver's state-queue hook.
 * It runs first on every driver run, reads the landed queue's O(1) boundary at
 * the view the driver is applying, hands the read to the node (queue length,
 * tail/strike facts, and the head signal that triggers the planner fibers) and
 * holds `/readyz` on `state_queue_unhealthy` while the queue is unhealthy. It
 * never throws for an unhealthy queue and never stops the process: reads keep
 * serving.
 */
import type { FactStore } from "@al-ft/midgard-l1-follower";

import type {
  DriverHold,
  DriverHook,
  FollowerChange,
} from "../l1-events/driver.js";
import type { StateQueueProjectionConfig } from "./config.js";
import {
  formatLandedStateQueue,
  type LandedStateQueueBoundaryRead,
  landedStateQueueIn,
  type LandedStateQueueOutlineRead,
  type LandedStateQueueRead,
  readStateQueueBoundaryIn,
  readStateQueueOutlineIn,
} from "./landed.js";

/** The `/readyz` reason of an unhealthy landed queue (the detail names why). */
export const STATE_QUEUE_UNHEALTHY = "state_queue_unhealthy";

/** The full landed queue at the store's view `at` (the current one by default). */
export const readLandedStateQueueFrom = (
  store: Pick<FactStore, "dialect" | "transaction">,
  _config?: StateQueueProjectionConfig,
  at?: FollowerChange["view"],
): Promise<LandedStateQueueRead> =>
  store.transaction("read", (tx) => landedStateQueueIn(tx, store.dialect, at));

/** The O(1) boundary of the landed queue at `at` (the current view by default). */
export const readLandedStateQueueBoundaryFrom = (
  store: Pick<FactStore, "dialect" | "transaction">,
  at?: FollowerChange["view"],
): Promise<LandedStateQueueBoundaryRead> =>
  store.transaction("read", (tx) =>
    readStateQueueBoundaryIn(tx, store.dialect, at),
  );

/** The lightweight outline of the landed queue at `at` (hydrated root, unhydrated nodes). */
export const readLandedStateQueueOutlineFrom = (
  store: Pick<FactStore, "dialect" | "transaction">,
  at?: FollowerChange["view"],
): Promise<LandedStateQueueOutlineRead> =>
  store.transaction("read", (tx) =>
    readStateQueueOutlineIn(tx, store.dialect, at),
  );

/** The hold a read leaves, if any. */
export const landedStateQueueHold = (
  read: LandedStateQueueRead | LandedStateQueueBoundaryRead,
): DriverHold | undefined =>
  read.kind === "ok" && !read.queue.healthy
    ? {
        reason: STATE_QUEUE_UNHEALTHY,
        detail: formatLandedStateQueue(read.queue),
      }
    : // A refused read means the follower moved off the view while the
      // driver ran: the move triggers the next run, which reads again.
      undefined;

export const landedStateQueueHook =
  (options: {
    readonly store: Pick<FactStore, "dialect" | "transaction">;
    readonly config?: StateQueueProjectionConfig;
    /** Publishes the O(1) boundary read (queue length, head signal); runs before the hold is returned. */
    readonly publish: (
      change: FollowerChange,
      read: LandedStateQueueBoundaryRead,
    ) => Promise<void>;
  }): DriverHook =>
  async (change) => {
    const read = await readLandedStateQueueBoundaryFrom(
      options.store,
      change.view,
    );
    await options.publish(change, read);
    return landedStateQueueHold(read);
  };
