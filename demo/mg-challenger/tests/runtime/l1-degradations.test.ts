/**
 * The follower's L1 degradations, and the own-thread sweep's beside them,
 * reach status and metrics without failing
 * readiness (permanently unresolvable tx inputs included), while the same
 * name as a follower readiness reason makes the watcher not ready; the
 * decision driver's reasons reach readiness the same way.
 */
import {
  FOLLOWER_NODE_BEHIND,
  FOLLOWER_NODE_UNAVAILABLE,
} from "@al-ft/midgard-l1-follower";
import type { WatcherFollowerReadiness } from "@al-ft/midgard-replica/l1-follower";
import {
  L1_TX_INPUTS_UNRESOLVABLE,
  type WatcherL1Degradation,
} from "@al-ft/midgard-replica/l1-follower";
import { describe, expect, it } from "vitest";

import { FAULT_PROOF_OWN_THREAD_UNRECLAIMED } from "../../src/fault-proofs/own-thread-sweep.js";
import { createWatcherOperationsObservability } from "../../src/runtime/operations-observability.js";
import {
  WATCHER_DECISION_PASS_FAILED,
  type WatcherDecisionReadiness,
} from "../../src/runtime/watcher-runtime.decision-driver.js";
import {
  createWatcherL1Readiness,
  PROOF_MATERIALS_SWEEP_CLOSED,
  PROVER_WALLET_EMPTY,
} from "../../src/runtime/watcher-runtime.l1-readiness.js";
import { supervisor } from "./operations-observability.supervisor.js";

const MANIFEST = "11".repeat(28);

const watcher = (
  follower: Readonly<{
    readiness: readonly WatcherFollowerReadiness[];
    degradations: readonly WatcherL1Degradation[];
  }>,
  driver: readonly WatcherDecisionReadiness[] = [],
  /** Degradations beside the follower's, as the own-thread sweep adds. */
  beside: () => readonly WatcherL1Degradation[] = () => [],
  sweepClosed: readonly string[] = [],
  /** The prover wallet's spendable coins, counted; absent, none is read. */
  coins?: () => Promise<number>,
) => {
  const l1 = createWatcherL1Readiness({
    follower: {
      readiness: () => Promise.resolve(follower.readiness),
      degradations: () => Promise.resolve(follower.degradations),
    },
    driver: () => ({ readiness: () => driver }),
    proofMaterials: {
      sweepClosed: () => sweepClosed,
    },
    ...(coins === undefined
      ? {}
      : { proverWallet: { address: "addr_test1_prover", coins } }),
  });
  const observability = createWatcherOperationsObservability({
    hubOraclePolicyId: MANIFEST,
    supervisor: supervisor().runtime,
    launchScopeStatus: () => ({
      installedCategoryCount: 32,
      requiredCategoryCount: 32,
    }),
    retainedDaTransportStatus: () => ({ state: "idle", failure: null }),
    l1Readiness: l1.read,
    l1Degradations: () => [...l1.degradations(), ...beside()],
    nowMs: () => 100_000n,
  });
  observability.sink.recordL1Source({
    sourceIdentityDigest: "22".repeat(32),
    sourceMode: "local_node",
    status: "consistent",
    blockHash: "33".repeat(32),
    blockNo: "50",
    slot: "500",
    observedAtMs: "100000",
  });
  return { l1, api: observability.api };
};

describe("L1 degradations in operations observability", () => {
  it("reports an unpinned unresolvable input in status and metrics and stays ready", async () => {
    const w = watcher({
      readiness: [],
      degradations: [
        { reason: L1_TX_INPUTS_UNRESOLVABLE, count: 3, detail: "no proof" },
      ],
    });
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "ready",
      readinessReasons: [],
      l1Degradations: [
        { reason: L1_TX_INPUTS_UNRESOLVABLE, count: "3", detail: "no proof" },
      ],
    });
    expect(w.api.metrics().l1Degradations).toEqual({
      [L1_TX_INPUTS_UNRESOLVABLE]: "3",
    });
  });

  it("reports the own-thread sweep's degradation beside the follower's and stays ready", async () => {
    const unreclaimed = {
      reason: FAULT_PROOF_OWN_THREAD_UNRECLAIMED,
      count: 1,
      detail: `${"ab".repeat(32)}#0 lovelace=3000000 unfunded: no fee coin`,
    };
    const w = watcher(
      {
        readiness: [],
        degradations: [
          { reason: L1_TX_INPUTS_UNRESOLVABLE, count: 3, detail: "no proof" },
        ],
      },
      [],
      () => [unreclaimed],
    );
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "ready",
      readinessReasons: [],
      l1Degradations: [
        { reason: L1_TX_INPUTS_UNRESOLVABLE, count: "3", detail: "no proof" },
        { ...unreclaimed, count: "1" },
      ],
    });
    expect(w.api.metrics().l1Degradations).toEqual({
      [L1_TX_INPUTS_UNRESOLVABLE]: "3",
      [FAULT_PROOF_OWN_THREAD_UNRECLAIMED]: "1",
    });
  });

  it("reports why the proof-materials sweep is closed in status and stays ready", async () => {
    const detail =
      "addr_test1_materials: the first admission pass at the follower tip has not completed in this process";
    const w = watcher({ readiness: [], degradations: [] }, [], () => [], [
      detail,
    ]);
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "ready",
      readinessReasons: [],
      l1Degradations: [
        { reason: PROOF_MATERIALS_SWEEP_CLOSED, count: "1", detail },
      ],
    });
  });

  it("fails readiness by name when the follower reports a pinned unresolvable input", async () => {
    const w = watcher({
      readiness: [{ reason: L1_TX_INPUTS_UNRESOLVABLE, detail: "pinned" }],
      degradations: [],
    });
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "not_ready",
      readinessReasons: [L1_TX_INPUTS_UNRESOLVABLE],
      l1Degradations: [],
    });
    expect(w.api.metrics().l1Degradations).toEqual({});
  });

  it("fails readiness by name while the follower reports the L1 node unavailable", async () => {
    const lost = {
      reason: FOLLOWER_NODE_UNAVAILABLE,
      detail: "node_connection_lost: node socket closed",
    };
    const w = watcher({ readiness: [lost], degradations: [] });
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "not_ready",
      readinessReasons: [FOLLOWER_NODE_UNAVAILABLE],
      l1Readiness: [lost],
    });
  });

  it("fails readiness by name, with the lag, while the follower reports the L1 node behind", async () => {
    const behind = {
      reason: FOLLOWER_NODE_BEHIND,
      detail:
        "node tip slot 1000 is 600 s behind wall-clock time (bound 300 s)",
    };
    const w = watcher({ readiness: [behind], degradations: [] });
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "not_ready",
      readinessReasons: [FOLLOWER_NODE_BEHIND],
      l1Readiness: [behind],
    });
  });

  it("fails readiness by name while the decision driver reports a failed decision pass", async () => {
    const failed = {
      reason: WATCHER_DECISION_PASS_FAILED,
      detail: "the fact store is locked",
    };
    const w = watcher({ readiness: [], degradations: [] }, [failed]);
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "not_ready",
      readinessReasons: [WATCHER_DECISION_PASS_FAILED],
      l1Readiness: [failed],
    });
  });

  // A watcher that could pay for no proof is not ready, before any fault
  // asks it for one.
  it("is not ready while the prover wallet holds no spendable coin, and ready once it holds one", async () => {
    let coins = 0;
    const healthy = { readiness: [], degradations: [] };
    const w = watcher(
      healthy,
      [],
      () => [],
      [],
      async () => coins,
    );
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "not_ready",
      readinessReasons: [PROVER_WALLET_EMPTY],
      l1Readiness: [
        {
          reason: PROVER_WALLET_EMPTY,
          detail:
            "addr_test1_prover holds no plain-ADA coin: no proof can be paid for",
        },
      ],
    });
    coins = 1;
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "ready",
      readinessReasons: [],
    });
  });

  it("names no empty prover wallet before its coins are read, and keeps a known-empty one through a failed read", async () => {
    let coins: () => Promise<number> = async () => {
      throw new Error("the follower has no view yet");
    };
    const w = watcher(
      { readiness: [], degradations: [] },
      [],
      () => [],
      [],
      () => coins(),
    );
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "ready",
      readinessReasons: [],
    });
    coins = async () => 0;
    await w.l1.refresh();
    coins = async () => {
      throw new Error("the store read failed");
    };
    await w.l1.refresh();
    expect(w.api.status()).toMatchObject({
      readiness: "not_ready",
      readinessReasons: [PROVER_WALLET_EMPTY],
    });
  });
});
