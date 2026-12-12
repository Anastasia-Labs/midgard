/**
 * The follower's operator-set wiring: the driver hook that
 * keeps the operator set from the facts (only the rows that changed since
 * its last read) and publishes it, with the landed queue's tail, for the
 * watchdog, and this operator's membership as the liveness reason
 * `operator_removed`. Without a readable operator key there is no hook; the
 * follower runs without it.
 */
import type { DepthParameters, FactStore } from "@al-ft/midgard-l1-follower";
import { Effect, Ref, Runtime } from "effect";

import type { DriverHook } from "../l1-events/driver.js";
import {
  databaseActivityRecord,
  memoryActivityRecord,
  type OperatorActivityRecord,
} from "../l1-operator-set/activity.js";
import type { OperatorSetConfig } from "../l1-operator-set/config.js";
import { operatorSetHook } from "../l1-operator-set/hook.js";
import { publishOperatorMembership } from "../l1-operator-set/membership.js";
import type { NeglectedEventSources } from "../l1-operator-set/neglected-event.js";
import { createOperatorSetMirror } from "../l1-operator-set/set.js";
import {
  publishedOperatorSetOf,
  stateQueueTailOf,
} from "../l1-operator-set/snapshot.js";
import { stateQueueStrikeFactsOf } from "../l1-operator-set/strike-facts.js";
import type {
  LandedStateQueue,
  LandedStateQueueBoundary,
} from "../l1-state-queue/index.js";
import { resolveOwnOperatorKeyHashProgram } from "../transactions/operators/takeover.js";
import type { NodeConfig } from "./config.js";
import type { Database } from "./database.js";
import { Globals } from "./globals.globals.js";
import { Lucid } from "./lucid.js";
import { ContractDeploymentIdentity } from "./midgard-contracts.make-midgard-contract-runtime.js";

export type FollowerOperatorSet = Readonly<{
  /** The driver hook; undefined when the operator key is unreadable. */
  hook: DriverHook | undefined;
  /**
   * Records the landed queue of the current driver run (null when it cannot
   * be read): its tail and the watchdog's strike facts.
   */
  setStateQueue: (
    queue: LandedStateQueue | LandedStateQueueBoundary | null,
  ) => void;
  /** This operator's key hash; undefined when it is unreadable. */
  ownKey: string | undefined;
  /**
   * This operator's activity record, which the follower's prune step also
   * keeps (`operatorSetProjection`); undefined when the key is unreadable.
   */
  activity: OperatorActivityRecord | undefined;
}>;

export const followerOperatorSet = (options: {
  readonly store: FactStore;
  readonly config: OperatorSetConfig;
  readonly depth: DepthParameters;
  /** The policies the neglected-event read finds each kind's live token by. */
  readonly neglectedEvents: NeglectedEventSources;
}) =>
  Effect.gen(function* () {
    const { store, config } = options;
    const identity = yield* ContractDeploymentIdentity;
    const globals = yield* Globals;
    const lucid = yield* Lucid;
    const runtime = yield* Effect.runtime<never>();
    const dbRuntime = yield* Effect.runtime<Database | NodeConfig>();
    let latestStateQueue: LandedStateQueue | LandedStateQueueBoundary | null =
      null;
    const setStateQueue = (
      queue: LandedStateQueue | LandedStateQueueBoundary | null,
    ) => {
      latestStateQueue = queue;
    };
    const ownKey = yield* Effect.either(
      resolveOwnOperatorKeyHashProgram(lucid.operatorMainAddress),
    );
    if (ownKey._tag === "Left") {
      yield* Effect.logWarning(
        `L1 follower: no operator-set hook, the operator key is unreadable: ${ownKey.left.message}`,
      );
      return {
        hook: undefined,
        setStateQueue,
        ownKey: undefined,
        activity: undefined,
      } as FollowerOperatorSet;
    }
    const activity =
      identity.hubOraclePolicyId === undefined
        ? memoryActivityRecord()
        : databaseActivityRecord({
            run: (effect) => Runtime.runPromise(dbRuntime)(effect),
            hubOraclePolicyId: identity.hubOraclePolicyId,
            ownKey: ownKey.right,
          });
    const hook = operatorSetHook({
      store,
      mirror: createOperatorSetMirror({ config, ownKey: ownKey.right }),
      depth: options.depth,
      activity,
      publish: ({ set, membership }) =>
        Runtime.runPromise(runtime)(
          Effect.gen(function* () {
            yield* Ref.set(
              globals.OPERATOR_SET,
              publishedOperatorSetOf({
                set,
                membership,
                stateQueueTail:
                  latestStateQueue === null
                    ? null
                    : stateQueueTailOf(latestStateQueue),
                stateQueueStrikeFacts:
                  latestStateQueue === null
                    ? null
                    : stateQueueStrikeFactsOf(
                        latestStateQueue,
                        set.correctionLock,
                      ),
                store,
                retired: config.retired,
                neglectedEvents: options.neglectedEvents,
              }),
            );
            yield* publishOperatorMembership(membership).pipe(
              Effect.provideService(Globals, globals),
            );
          }),
        ),
    });
    return {
      hook,
      setStateQueue,
      ownKey: ownKey.right,
      activity,
    } as FollowerOperatorSet;
  });
