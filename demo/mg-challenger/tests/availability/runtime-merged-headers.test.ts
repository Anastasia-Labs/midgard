import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-core/da-blob";
import type {
  WatcherAuthenticatedStateQueueObservation,
  WatcherMergedHeaderProof,
} from "@al-ft/midgard-replica/state-queue";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { createWatcherAvailabilityRuntime } from "../../src/availability/runtime.create-watcher-availability-runtime.js";
import type { VerifiedWatcherDeploymentIdentity } from "../../src/runtime/deployment-identity.parse-trust-roots.js";
import type { WatcherProcessConfig } from "../../src/runtime/process-config.fault-proof-infrastructure.js";
import {
  availabilityFollowerIo,
  availabilityFollowerL1,
} from "../support/availability-follower-l1.js";

const follower = availabilityFollowerIo();

// The same isolation as runtime.test.ts: real serialized reconciliation, no
// wallet, source admission or chain I/O.
const io = vi.hoisted(() => ({
  reconcile: vi.fn(),
  snapshot: vi.fn(),
  detached: vi.fn(),
  payload: vi.fn(),
}));
vi.mock("@al-ft/midgard-core/availability-operation-journal", () => ({
  openAvailabilityOperationJournal: () => ({
    actorSnapshot: () => ({ retainedAttempts: [] }),
    finalizedAnchors: () => [],
    workflows: () => [],
    unsettledReleases: () => [],
    close() {},
  }),
}));
vi.mock("@al-ft/midgard-sdk/da", async (original) => ({
  ...(await original<typeof import("@al-ft/midgard-sdk/da")>()),
  daAvailabilityOperationLimits: () => ({}),
  reconcileDaAvailabilityOperations: io.reconcile,
  listDaAvailabilityDetachedChallenges: io.detached,
  createDaAvailabilityChallengeSnapshotReader: () => io.snapshot,
}));
vi.mock("@lucid-evolution/lucid", async (original) => ({
  ...(await original<typeof import("@lucid-evolution/lucid")>()),
  Lucid: async () => ({
    selectWallet: { fromSeed() {} },
    wallet: () => ({ address: async () => "availability" }),
  }),
  paymentCredentialOf: (address: string) => ({ hash: address }),
}));
vi.mock("@lucid-evolution/scalus-uplc", () => ({
  createScalusEvaluator: () => ({}),
}));
vi.mock(
  "../../src/runtime/process-config.parse-watcher-process-config.js",
  () => ({
    loadWatcherSecretText: async () => "seed",
  }),
);
vi.mock("@al-ft/midgard-replica/state-queue", () => ({
  assertWatcherStateQueueObservation() {},
}));
vi.mock(
  "../../src/storage/retained-da-runtime.create-watcher-retained-da-runtime-owner.js",
  () => ({
    createWatcherRetainedDaRuntime: async () => ({
      sources: [{ sourceId: "public", fetchPayloadByHeaderHash: io.payload }],
      async close() {},
    }),
  }),
);
vi.mock(
  "../../src/storage/retained-da-runtime.retained-da-request-permits.js",
  () => ({ bindWatcherL1AvailabilityPayloadSource: () => ({ close() {} }) }),
);
vi.mock("../../src/availability/deployment.js", async () => {
  const support = await import("../support/availability-challenge-fixture.js");
  return {
    createWatcherAvailabilityDeployment: async () => ({
      contracts: {
        availabilityChallenge: { spendingScriptAddress: "availability" },
        correctionLock: { spendingScriptAddress: "lock" },
        stateQueue: { policyId: "policy", spendingScriptAddress: "queue" },
        daBondPool: {
          policyId: support.DA_BOND_POOL_POLICY_ID,
          spendingScriptAddress: support.DA_BOND_POOL_ADDRESS,
        },
      },
      parameters: support.parametersFixture(),
    }),
  };
});
vi.mock("../../src/availability/published-payload.js", () => ({
  createWatcherL1AvailabilityPayloadSource: () => ({}),
}));

const observation = (
  slot: number,
  headers: readonly string[],
  finalityDepth = "30",
) =>
  ({
    observationDigest: String(slot),
    hubOraclePolicyId: "deployment",
    nativePoint: {
      slot: String(slot),
      blockNo: String(slot),
      blockHash: "11".repeat(32),
      finalityDepth,
    },
    finalizedHeaders: headers.map((headerHash) => ({
      headerHash,
      daCommitment: "44".repeat(32),
      availabilityChallenge: null,
    })),
    finalizedCorrectionLock: { datum: "Idle" },
  }) as unknown as WatcherAuthenticatedStateQueueObservation;

const proof = (headerHash: string): WatcherMergedHeaderProof => ({
  headerHash,
  mergeTransactionHash: "4d".repeat(32),
  mergeBlockHash: "4e".repeat(32),
  mergeSlot: "1200",
  mergeBlockNo: "120",
  confirmationDepth: "3",
});

const fixture = (
  mergedHeaders: readonly string[] | undefined,
  currentObservation?: () => WatcherAuthenticatedStateQueueObservation,
) =>
  createWatcherAvailabilityRuntime({
    config: {
      watcherConfig: {
        l1: {
          requestTimeoutMs: 10_000,
          source: {
            sourceMode: "local_node",
          },
        },
      },
      availability: { keySource: {}, journalPath: "unused" },
    } as unknown as WatcherProcessConfig,
    identity: {
      network: "Custom",
      hubOraclePolicyId: "deployment",
    } as VerifiedWatcherDeploymentIdentity,
    l1: {
      ...availabilityFollowerL1(follower),
      ledgerTipSlot: async () => 1,
    },
    confirmationDepth: 17,
    ...(currentObservation === undefined
      ? {}
      : {
          faultProofObservation: {
            currentObservation,
          },
        }),
    ...(mergedHeaders === undefined
      ? {}
      : {
          mergedHeaders: async () =>
            new Map(mergedHeaders.map((hash) => [hash, proof(hash)])),
        }),
    proverWalletAddress: "prover",
    onDaBondPool: () => undefined,
    onDaBondPoolReadFailure: () => undefined,
    pinJournalTransactions: async () => undefined,
  });

beforeEach(() => {
  follower.address.mockReset().mockResolvedValue([]);
  io.reconcile.mockReset().mockResolvedValue([]);
  io.detached.mockReset().mockReturnValue([]);
  io.payload.mockReset().mockResolvedValue({ ok: true });
  // Stop reconciliation at the snapshot read: which headers reach it is the
  // subject, and a failed read reports the pending set as blocked.
  io.snapshot.mockReset().mockRejectedValue(new Error("snapshot stopped"));
});

describe("availability runtime behind an L1 merge", () => {
  it.each([
    ["merged", ["merged"], ["live"]],
    ["unmerged", [], ["merged", "live"]],
  ] as const)(
    "snapshots only unmerged pending headers (%s)",
    async (_label, merged, snapshotted) => {
      const runtime = await fixture(merged);
      await runtime.reconcile(observation(1, ["merged", "live"]), false);
      expect(io.snapshot.mock.calls.map(([headerHash]) => headerHash)).toEqual(
        snapshotted,
      );
      expect(runtime.status()).toMatchObject({
        phase: "blocked",
        pendingHeaders: snapshotted,
      });
      await runtime.close();
    },
  );

  it("shares one queue read across unmerged headers, then retries with fresh reads even at the same point", async () => {
    const runtime = await fixture(undefined);
    const point = observation(1, ["first", "second"]);
    for (const pass of [1, 2]) {
      await runtime.reconcile(point, false);
      expect(io.snapshot).toHaveBeenCalledTimes(2 * pass);
      expect(
        follower.address.mock.calls.filter(
          ([{ address }]) => address === "queue",
        ),
      ).toHaveLength(pass);
    }
    await runtime.close();
  });

  it("finds detached records without a pending header and scans the queue only when needed", async () => {
    const watcher = await fixture(["removed"]);
    try {
      await watcher.reconcile(observation(1, []), false);
      const calls = (name: string) =>
        follower.address.mock.calls.filter(([{ address }]) => address === name);
      expect(calls("availability")).toHaveLength(1);
      expect(calls("queue")).toHaveLength(0);
      io.detached.mockReturnValueOnce([
        { headerHash: "removed", challengeAssetName: "first" },
        { headerHash: "removed", challengeAssetName: "second" },
      ]);
      await watcher.reconcile(observation(2, []), false);
      expect(io.snapshot.mock.calls).toEqual([
        ["removed", "first"],
        ["removed", "second"],
      ]);
      expect(calls("availability")).toHaveLength(2);
      expect(calls("queue")).toHaveLength(1);
      expect(io.payload).not.toHaveBeenCalled();
    } finally {
      await watcher.close();
    }
  });

  it("rotates inclusion probes while keeping unseen headers pending through cold catch-up", async () => {
    const template = observation(2, ["new"], "1");
    const headers = Array.from(
      { length: MAX_COMMIT_BLOCKS * 3 },
      (_, index) => ({
        ...template.finalizedHeaders[0]!,
        headerHash: String(index),
      }),
    );
    const included = { ...template, finalizedHeaders: headers };
    const watcher = await fixture([], () => included);
    try {
      await watcher.reconcile(observation(1, []), false);
      const unseen = headers.slice(MAX_COMMIT_BLOCKS, 2 * MAX_COMMIT_BLOCKS);
      expect(await watcher.pendingAvailabilityHeaders(included)).toEqual(
        new Map(unseen.map(({ headerHash }) => [headerHash, "pending"])),
      );
      expect((await watcher.pendingAvailabilityHeaders(included)).size).toBe(0);
      io.payload.mockClear();
      expect((await watcher.pendingAvailabilityHeaders(included)).size).toBe(0);
      expect(io.payload).toHaveBeenCalledTimes(MAX_COMMIT_BLOCKS);
    } finally {
      await watcher.close();
    }
  });

  it("never carries a public read across a changed DA commitment", async () => {
    const template = observation(2, ["new"], "1");
    const headers = Array.from(
      { length: 2 * MAX_COMMIT_BLOCKS },
      (_, index) => ({
        ...template.finalizedHeaders[0]!,
        headerHash: String(index),
      }),
    );
    let included = { ...template, finalizedHeaders: headers };
    const watcher = await fixture([], () => included);
    try {
      await watcher.reconcile(observation(1, []), false);
      expect((await watcher.pendingAvailabilityHeaders(included)).size).toBe(0);
      const tail = headers.at(-1)!;
      included = {
        ...included,
        finalizedHeaders: [
          ...headers.slice(0, -1),
          { ...tail, daCommitment: "changed" },
        ],
      };
      io.payload.mockImplementation(async (hash) => ({
        ok: hash !== tail.headerHash,
      }));
      expect(await watcher.pendingAvailabilityHeaders(included)).toEqual(
        new Map([[tail.headerHash, "pending"]]),
      );
      io.payload.mockResolvedValue({ ok: true });
      expect((await watcher.pendingAvailabilityHeaders(included)).size).toBe(0);
    } finally {
      await watcher.close();
    }
  });
  it("does not defer classification or fetch public DA for a merged inclusion header", async () => {
    const included = observation(2, ["merged"], "1");
    const runtime = await fixture([], () => included);
    await runtime.reconcile(observation(1, []), false);
    io.payload.mockResolvedValue({
      ok: false,
      attempts: [{ status: "not_found" }],
    });
    expect(
      await runtime.pendingAvailabilityHeaders(included, new Set(["merged"])),
    ).toEqual(new Map());
    expect(io.payload).not.toHaveBeenCalled();
    // Unmerged, the same pruned payload still defers classification.
    expect(await runtime.pendingAvailabilityHeaders(included)).toEqual(
      new Map([["merged", "pending"]]),
    );
    expect(io.payload).toHaveBeenCalledOnce();
    await runtime.close();
  });
});

vi.mock("../../src/storage/retained-da-runtime.read-scope.js", () => ({
  withWatcherRetainedDaReadScope: async (
    input: { scope: SDKScope },
    read: () => Promise<unknown>,
  ) => input.scope.read(read),
}));
type SDKScope = import("@al-ft/midgard-sdk").DaAvailabilityReadScope;
vi.mock("../../src/availability/runtime.read-attempt.js", async (original) => ({
  ...(await original<
    typeof import("../../src/availability/runtime.read-attempt.js")
  >()),
  watcherAvailabilityAuthenticatedOpenDeadline: () => Date.now() + 2_400_000,
}));
