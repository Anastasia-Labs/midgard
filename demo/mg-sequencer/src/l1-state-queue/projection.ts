/**
 * The node's state-queue projection as the follower plugs it in: tracked set,
 * `node_l1_state_queue_outputs` and `node_l1_state_queue_health` D-t tables
 * (rewound and k-deep pruned by the follower's temporal registry), and the S3
 * derivation that decodes each state-queue output once at ingest time.
 */
import type { FollowerProjection } from "@al-ft/midgard-l1-follower";

import {
  type StateQueueProjectionConfig,
  stateQueueTrackedSet,
} from "./config.js";
import { stateQueueDerivation } from "./derive.js";
import { STATE_QUEUE_TABLES, stateQueueSchema } from "./schema.js";

export const stateQueueProjection = (
  config: StateQueueProjectionConfig,
): FollowerProjection => ({
  name: "node_state_queue",
  trackedSet: stateQueueTrackedSet(config),
  temporalTables: STATE_QUEUE_TABLES,
  schema: stateQueueSchema,
  derivations: [stateQueueDerivation(config)],
});
