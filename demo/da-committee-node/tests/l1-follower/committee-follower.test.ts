import {
  FOLLOWER_CATCHING_UP,
  FOLLOWER_NODE_UNAVAILABLE,
  type FollowStatus,
  WALLET_SEED_PENDING,
  type WalletSeeder,
  type WalletSeedStatus,
} from "@al-ft/midgard-l1-follower";
import { describe, expect, it } from "vitest";

import {
  committeeL1Source,
  L1_NODE_HANDSHAKE_FAILED,
} from "../../src/l1/follower/l1-follower.js";
const status = (fields: Partial<FollowStatus>): FollowStatus =>
  ({ readiness: [], cursor: null, ...fields }) as FollowStatus;

/** A seeder answering each step with the next of `answers`, then the last. */
const fakeSeeder = (
  ...answers: WalletSeedStatus[]
): WalletSeeder & { steps: number; seeded: boolean } => {
  let last: WalletSeedStatus = {
    kind: "pending",
    reason: "not_initialized",
    detail: "own wallets not seeded yet",
    wallets: [],
  };
  const seeder = {
    steps: 0,
    seeded: false,
    owed: () => [],
    ready: () => seeder.seeded,
    status: (): WalletSeedStatus => last,
    addWallets: () => undefined,
    step: async () => {
      const answer = answers[Math.min(seeder.steps, answers.length - 1)]!;
      seeder.steps += 1;
      if (answer.kind === "ready") seeder.seeded = true;
      last = answer;
      return answer;
    },
    close: () => undefined,
  };
  return seeder;
};

describe("the committee's L1 source over the follower", () => {
  const source = (current: () => FollowStatus | null, seeder?: WalletSeeder) =>
    committeeL1Source({ status: current, seeder });
  it("is catching up before the follower's first status", async () => {
    const l1 = source(() => null);
    expect(l1.readiness()).toEqual([
      {
        reason: FOLLOWER_CATCHING_UP,
        detail: "the follower has not started",
      },
    ]);
  });

  it("carries the follower's readiness", async () => {
    let current = status({
      readiness: [{ reason: "rollback_beyond_k", detail: "depth 5 > k 4" }],
      cursor: { slot: 77 } as FollowStatus["cursor"],
    });
    const l1 = source(() => current);
    expect(l1.readiness()).toEqual([
      { reason: "rollback_beyond_k", detail: "depth 5 > k 4" },
    ]);
    current = status({ cursor: { slot: 78 } as FollowStatus["cursor"] });
    expect(l1.readiness()).toEqual([]);
  });

  it("owes the wallet seed until a ready follower settles it", async () => {
    const pending = fakeSeeder({
      kind: "pending",
      reason: "seed_query_failed" as never,
      detail: "ledger state unavailable",
      wallets: [],
    });
    let current: FollowStatus | null = null;
    const l1 = source(() => current, pending);
    expect(l1.readiness()).toContainEqual({
      reason: WALLET_SEED_PENDING,
      detail: "not_initialized: own wallets not seeded yet",
    });
    // The follower is not ready: the seed waits for it.
    await expect(l1.seedWallets()).resolves.toBeUndefined();
    expect(pending.steps).toBe(0);

    current = status({});
    await l1.seedWallets();
    expect(pending.steps).toBe(1);
    expect(l1.readiness()).toEqual([
      {
        reason: WALLET_SEED_PENDING,
        detail: "seed_query_failed: ledger state unavailable",
      },
    ]);

    const settling = fakeSeeder({ kind: "ready" });
    const ready = source(() => status({}), settling);
    await ready.seedWallets();
    expect(settling.steps).toBe(1);
    expect(ready.readiness()).toEqual([]);
  });

  it("reports a seed read in flight while it runs, not the previous answer", async () => {
    const inFlight: WalletSeedStatus = {
      kind: "pending",
      reason: "in_flight",
      detail: "seed read in flight at slot 77",
      wallets: [],
    };
    const seeder = { ...fakeSeeder({ kind: "ready" }), status: () => inFlight };
    const l1 = source(() => status({}), seeder);
    expect(l1.readiness()).toEqual([
      {
        reason: WALLET_SEED_PENDING,
        detail: "in_flight: seed read in flight at slot 77",
      },
    ]);
  });
  it("names a refused node handshake an intervention, and any other unavailable node transient", () => {
    const sourceAt = (node: FollowStatus["node"]) =>
      committeeL1Source({
        status: () =>
          status({
            node,
            readiness: [
              {
                reason: FOLLOWER_NODE_UNAVAILABLE,
                detail: `${node!.reason}: ${node!.detail}`,
              },
            ],
          }),
      });
    const refused = sourceAt({
      reason: "node_handshake_failed",
      detail: "node handshake: version mismatch",
    }).readiness();
    expect(refused).toEqual([
      {
        reason: L1_NODE_HANDSHAKE_FAILED,
        detail:
          "the L1 node refused the handshake: node_handshake_failed: node handshake: version mismatch",
      },
    ]);
    const down = sourceAt({
      reason: "node_unreachable",
      detail: "dial unix: no such file",
    }).readiness();
    expect(down).toEqual([
      {
        reason: FOLLOWER_NODE_UNAVAILABLE,
        detail: "node_unreachable: dial unix: no such file",
      },
    ]);
  });
});
