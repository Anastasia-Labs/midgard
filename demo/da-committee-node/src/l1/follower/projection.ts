import {
  type FollowerProjection,
  type PruneFloor,
  type PruneHook,
  type TrackedSet,
} from "@al-ft/midgard-l1-follower";

import {
  committeeQueueDerivation,
  type CommitteeQueueParameters,
} from "./queue-derivation.js";
import {
  COMMITTEE_QUEUE_TABLE_SPEC,
  COMMITTEE_RETENTION_PINS,
  committeeSchema,
} from "./queue-table.js";

/**
 * What the committee tracks on L1 beside the state queue: raw address
 * bytes, script payment credentials (hex) and policy ids (hex).
 */
export type CommitteeTracked = Readonly<{
  addresses: readonly Buffer[];
  paymentCredentials: readonly string[];
  policies: readonly string[];
}>;

/**
 * The committee's tracked set: the state-queue
 * address and policy, plus every other address and policy the committee
 * reads (`tracked`). The own wallets join through the wallet seeder.
 */
export const committeeTrackedSet = (
  parameters: CommitteeQueueParameters,
  tracked: CommitteeTracked = {
    addresses: [],
    paymentCredentials: [],
    policies: [],
  },
): TrackedSet => ({
  addresses: new Set([
    parameters.stateQueueAddress.toString("hex"),
    ...tracked.addresses.map((address) => address.toString("hex")),
  ]),
  paymentCredentials: new Set(
    tracked.paymentCredentials.map((credential) => credential.toLowerCase()),
  ),
  policies: new Set([
    parameters.stateQueuePolicyId,
    ...tracked.policies.map((policy) => policy.toLowerCase()),
  ]),
});

/**
 * The committee's projections, as the follower store plugs them in, with
 * the member's block retention as its prune hook and floor when `retention`
 * is given.
 */
export const committeeProjection = (
  parameters: CommitteeQueueParameters,
  tracked?: CommitteeTracked,
  retention?: Readonly<{ hook: PruneHook; floor: PruneFloor }>,
): FollowerProjection => ({
  name: "committee",
  trackedSet: committeeTrackedSet(parameters, tracked),
  temporalTables: [COMMITTEE_QUEUE_TABLE_SPEC],
  schema: committeeSchema,
  derivations: [committeeQueueDerivation(parameters)],
  retentionPins: COMMITTEE_RETENTION_PINS,
  ...(retention === undefined
    ? {}
    : { pruneHooks: [retention.hook], pruneFloor: retention.floor }),
});
