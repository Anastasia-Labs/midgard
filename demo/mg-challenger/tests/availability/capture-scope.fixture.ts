import type { WatcherAuthenticatedStateQueueObservation } from "@al-ft/midgard-replica/state-queue";
import type * as SDK from "@al-ft/midgard-sdk/da";
import { beforeEach, vi } from "vitest";

import { createWatcherAvailabilityObservation } from "../../src/availability/observation.js";
import type { VerifiedWatcherDeploymentIdentity } from "../../src/runtime/deployment-identity.parse-trust-roots.js";
import {
  availabilityFollowerIo,
  availabilityFollowerL1,
} from "../support/availability-follower-l1.js";
import { deferredAvailabilityRead } from "../support/availability-operation-intent.js";

const sdk = vi.hoisted(() => ({
  snapshot: vi.fn<(...args: any[]) => any>(),
}));
vi.mock("@al-ft/midgard-sdk/da", async (original) => ({
  ...(await original<typeof import("@al-ft/midgard-sdk/da")>()),
  createDaAvailabilityChallengeSnapshotReader: (d: unknown) => (hash: string) =>
    sdk.snapshot(d, hash),
}));
// Observation admission is a separate tested boundary. This fixture keeps
// the actual scope, sibling settling and canonical check of a capture.
vi.mock("@al-ft/midgard-replica/state-queue", () => ({
  assertWatcherStateQueueObservation: () => undefined,
}));
vi.mock(
  "../../src/runtime/deployment-identity.verify-watcher-user-event-script-binding.js",
  () => ({
    assertVerifiedWatcherDeploymentIdentity: () => undefined,
  }),
);

export const io = { ...availabilityFollowerIo(), snapshot: sdk.snapshot };
export const l1 = availabilityFollowerL1(io);

export const identity = {
  hubOraclePolicyId: "11".repeat(28),
  blueprintHash: "22".repeat(32),
} as VerifiedWatcherDeploymentIdentity;
export const deployment = {
  contracts: {
    availabilityChallenge: { spendingScriptAddress: "availability" },
    stateQueue: { spendingScriptAddress: "queue" },
    correctionLock: { spendingScriptAddress: "lock" },
    daBondPool: { spendingScriptAddress: "pool" },
  },
} as SDK.DaAvailabilityDeployment;
export const observation = {
  hubOraclePolicyId: identity.hubOraclePolicyId,
  observationDigest: "point",
  nativePoint: {
    blockNo: "7",
    slot: "10",
    blockHash: "66".repeat(32),
    finalityDepth: "30",
  },
  finalizedHeaders: [],
} as unknown as WatcherAuthenticatedStateQueueObservation;
export const nextTurn = () =>
  new Promise<void>((resolve) => setImmediate(resolve));
export const deferred = deferredAvailabilityRead;
export const intake = (scope: SDK.DaAvailabilityReadScope) =>
  createWatcherAvailabilityObservation({
    identity,
    deployment,
    l1,
    confirmationDepth: 30,
    scope,
  });
beforeEach(() => {
  for (const mock of Object.values(io)) mock.mockReset();
  io.address.mockResolvedValue([]);
  io.snapshot.mockImplementation(async (_deployment, headerHash) => ({
    headerHash,
  }));
});
