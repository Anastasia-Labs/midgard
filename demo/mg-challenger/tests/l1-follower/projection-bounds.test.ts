/**
 * Watcher projection bound on the fork simulator: a protocol-init root away
 * from the state-queue address keeps the view unhealthy with a named reason
 * for as long as the init is on the canonical chain.
 */
import {
  type FactStore,
  type FollowerProjection,
} from "@al-ft/midgard-l1-follower";
import {
  forkCorpus,
  type ForkScenario,
  type ForkStep,
  openSqlite,
  runForkScenario,
  type SimOutput,
} from "@al-ft/midgard-l1-follower/testing";
import {
  readWatcherQueueView,
  watcherProjection,
} from "@al-ft/midgard-replica/l1-follower";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { describe, expect, it } from "vitest";

import { createChainFollower } from "../support/l1-follower-chain-oracle.js";
import {
  SIM_DA_ATTESTATION_ADDRESS,
  SIM_WATCHER_DEPLOYMENT,
} from "../support/l1-follower-state-queue-traffic.js";
import { stateQueueTraffic } from "../support/l1-follower-state-queue-traffic.scenario.js";

const K = 6;
const D = SIM_WATCHER_DEPLOYMENT;
const QUEUE_ADDRESS = Buffer.concat([
  Buffer.of(0x70),
  Buffer.from(D.stateQueueSpend, "hex"),
]);
/** A root output at another script address. */
const ELSEWHERE = Buffer.concat([Buffer.of(0x70), Buffer.alloc(28, 0x7e)]);

const protocolAddresses = [D.correctionLockSpend, D.hubOracleMint]
  .map((hash) => Buffer.concat([Buffer.of(0x70), Buffer.from(hash, "hex")]))
  .concat([QUEUE_ADDRESS, SIM_DA_ATTESTATION_ADDRESS, ELSEWHERE]);

/** The protocol's own outputs: no third party spends them. */
const protects = (output: SimOutput): boolean =>
  protocolAddresses.some((address) => address.equals(output.address)) &&
  output.assets !== undefined;

const failure = (outcome: Awaited<ReturnType<typeof runForkScenario>>) =>
  outcome.ok ? "ok" : `step ${outcome.step}: ${outcome.reason}`;

type Check = NonNullable<FollowerProjection["check"]>;
type CheckArgs = Readonly<{ store: FactStore; step: ForkStep }>;

describe("a protocol-init root away from the state-queue address", () => {
  const sequence = forkCorpus(K).find(
    ({ name }) => name === "every shape in sequence",
  )?.scenario as ForkScenario;

  /** The view names the misplaced root exactly while a misplaced init is canonical. */
  const misplacedCheck = (seen: {
    unhealthy: number;
    healthy: number;
    cleared: number;
  }): Check => {
    const follower = createChainFollower();
    let previous = false;
    return async ({ store, step }: CheckArgs) => {
      const blocks = follower.follow(step);
      const cursor = await store.cursor();
      if (cursor === null) return null;
      const misplaced = blocks.some((block) =>
        block.txs.some((tx) =>
          tx.outputs.some(
            (output) =>
              output.assets
                .get(D.stateQueueMint)
                ?.has(SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME) === true &&
              !output.address.equals(QUEUE_ADDRESS),
          ),
        ),
      );
      const view = await store.transaction("read", (tx) =>
        readWatcherQueueView(tx, cursor.point.slot),
      );
      const named =
        !view.healthy &&
        view.reason === "protocol_init_root_not_at_state_queue";
      if (misplaced !== named)
        return `misplaced root on chain ${String(misplaced)}, view ${view.healthy ? "healthy" : view.reason}`;
      if (named) seen.unhealthy += 1;
      else seen.healthy += 1;
      if (previous && !named) seen.cleared += 1;
      previous = named;
      return null;
    };
  };

  /** A rollback deep enough to remove the first blocks, where the init lands. */
  const earlyRollback = (seed: number): ForkScenario => ({
    seed,
    episodes: [0, 1].map((n) => ({
      shape: "new_fork_only" as const,
      depth: K,
      extra: 1,
      landAt: 0,
      variant: n,
      lead: 0,
    })),
  });

  it("keeps the view unhealthy with the named reason while the init is canonical", async () => {
    const seen = { unhealthy: 0, healthy: 0, cleared: 0 };
    for (const scenario of [
      sequence,
      ...[1, 2, 3, 4, 5, 6].map(earlyRollback),
    ]) {
      const outcome = await runForkScenario(scenario, {
        open: openSqlite,
        k: K,
        projections: [
          {
            ...watcherProjection(D),
            traffic: stateQueueTraffic({ rootAddress: ELSEWHERE }),
            protects,
            check: misplacedCheck(seen),
          },
        ],
      });
      expect(failure(outcome)).toBe("ok");
    }
    expect(seen.unhealthy).toBeGreaterThan(10);
    // A rollback that removes the misplaced init clears the reason.
    expect(seen.cleared).toBeGreaterThan(0);
  });

  it("a root at the state-queue address never trips it", async () => {
    const seen = { unhealthy: 0, healthy: 0, cleared: 0 };
    const outcome = await runForkScenario(sequence, {
      open: openSqlite,
      k: K,
      projections: [
        {
          ...watcherProjection(D),
          traffic: stateQueueTraffic({}),
          protects,
          check: misplacedCheck(seen),
        },
      ],
    });
    expect(failure(outcome)).toBe("ok");
    expect(seen.unhealthy).toBe(0);
    expect(seen.healthy).toBeGreaterThan(10);
  });
});
