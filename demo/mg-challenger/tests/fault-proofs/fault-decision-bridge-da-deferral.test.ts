import { TransitionTraceChallengerError } from "@al-ft/midgard-fault-proofs/transition-trace/errors";
import { RetainedDaPayloadUnavailableError } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import { FraudProofL1RefusedError } from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import { describe, expect, it } from "vitest";

import type { WatcherFaultProofSupervisor } from "../../src/fault-proofs/fault-proof-supervisor.validate-job.js";
import { createWatcherOperationsObservability } from "../../src/runtime/operations-observability.js";
import { harness as anyTimeHarness } from "./fault-decision-bridge.harness.js";
import {
  DEPLOYMENT,
  headerFixture,
  observation,
} from "./fault-decision-bridge.observation.js";

/**
 * The fixture headers end at 2 ms. A wall clock just after that keeps every
 * header inside its challengeability window, so a missing payload fails closed
 * rather than skipping past the horizon.
 */
const harness = (input: Parameters<typeof anyTimeHarness>[0]) =>
  anyTimeHarness({ nowMs: () => 3n, ...input });

const unavailable = (headerHash: string) =>
  new RetainedDaPayloadUnavailableError(
    headerHash,
    `no public retained-DA source served header ${headerHash}`,
  );

const operations = () =>
  createWatcherOperationsObservability({
    hubOraclePolicyId: DEPLOYMENT,
    supervisor: {
      status: () => ({
        phase: "accepting",
        recovered: true,
        queuedJobCount: 0,
        activeJob: null,
        blockedJob: null,
        deadlineHealth: "safe",
        earliestDeadlineJob: null,
        remainingSafeStartMs: "1000",
        journalDecisionMissing: [],
        objectiveCleanupFailures: [],
      }),
    } as unknown as WatcherFaultProofSupervisor,
    launchScopeStatus: () => ({
      installedCategoryCount: 54,
      requiredCategoryCount: 54,
    }),
    retainedDaTransportStatus: () => ({ state: "idle", failure: null }),
  });

const verifications = (observability: ReturnType<typeof operations>) =>
  observability.api
    .diagnostics({ kind: "verification" })
    .records.map((record) => ({
      headerHash: (record as { headerHash?: string }).headerHash,
      outcome: (record as { outcome: string }).outcome,
    }));

describe("fault decision bridge public-DA fail-closed behavior", () => {
  it("targets a committed header immediately when its faulty payload is served", async () => {
    const current = observation([headerFixture("01")]);
    const [faulty] = current.finalizedHeaders;
    const h = harness({
      current,
      categoryByHeader: { [faulty!.headerHash]: "doubleSpend" },
    });
    expect((await h.bridge.reconcileAndDispatch(current)).target).toEqual(
      expect.objectContaining({ headerHash: faulty!.headerHash }),
    );
    expect(h.enqueued.map(({ headerHash }) => headerHash)).toEqual([
      faulty!.headerHash,
    ]);
  });

  it("classifies a late attestation on its first served copy and keeps an unavailable one pending without blocking its sibling", async () => {
    const current = observation([headerFixture("01"), headerFixture("02")]);
    const [late, live] = current.finalizedHeaders;
    const observability = operations();
    let served = false;
    const h = harness({
      current,
      categoryByHeader: {
        [late!.headerHash]: "doubleSpend",
        [live!.headerHash]: "transitionTrace",
      },
      operationsSink: observability.sink,
      pendingAvailabilityHeaders: () =>
        new Map([[late!.headerHash, "open_expired"]]),
      classifyOverride: (fresh) => {
        if (fresh.headerHash !== late!.headerHash)
          return { ...fresh, decision: "healthy" };
        if (!served) throw unavailable(fresh.headerHash);
        return fresh;
      },
    });
    expect((await h.bridge.reconcileAndDispatch(current)).target).toBeNull();
    expect(verifications(observability)).toEqual(
      expect.arrayContaining([
        { headerHash: late!.headerHash, outcome: "pending_da" },
        { headerHash: live!.headerHash, outcome: "verified" },
      ]),
    );
    h.bridge.invalidateForRollback();
    served = true;
    expect(
      (await h.bridge.reconcileAndDispatch(current)).target?.headerHash,
    ).toBe(late!.headerHash);
  });

  it.each([
    {
      label: "the committed header's own payload is unavailable",
      afterOpen: false,
      error: (headerHash: string) => unavailable(headerHash),
    },
    {
      label: "the error names another header after Open",
      afterOpen: true,
      error: () => unavailable("ee".repeat(28)),
    },
    {
      label: "the failure is a plain fetchFailed after Open",
      afterOpen: true,
      error: () =>
        new TransitionTraceChallengerError(
          "fetchFailed",
          "retained-DA source answered conflict",
        ),
    },
  ])("fails closed when $label", async ({ error, afterOpen }) => {
    const current = observation([headerFixture("01")]);
    const [header] = current.finalizedHeaders;
    const failure = error(header!.headerHash);
    const observability = operations();
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "doubleSpend" },
      operationsSink: observability.sink,
      pendingAvailabilityHeaders: () =>
        afterOpen ? new Map([[header!.headerHash, "open_expired"]]) : new Map(),
      classifyOverride: () => {
        throw failure;
      },
    });
    await expect(h.bridge.reconcileAndDispatch(current)).rejects.toBe(failure);
    expect(h.enqueued).toEqual([]);
    expect(verifications(observability)).toEqual([
      { headerHash: header!.headerHash, outcome: "failed" },
    ]);
    // A failure is not a deferral: the next pass fails closed again.
    await expect(h.bridge.reconcileAndDispatch(current)).rejects.toBe(failure);
    expect(h.enqueued).toEqual([]);
  });
});

it("defers a header whose follower facts are refused, names the refusal in readiness, and retries it when they return", async () => {
  const current = observation([headerFixture("01")]);
  const header = current.finalizedHeaders[0]!;
  let available = false;
  let clock = 0;
  const h = harness({
    current,
    categoryByHeader: { [header.headerHash]: "transitionTrace" },
    monotonicNowMs: () => clock,
    classifyOverride: (fresh) => {
      if (!available)
        throw new FraudProofL1RefusedError(
          "point_beyond_retention",
          "replay admission is unavailable",
        );
      return {
        ...fresh,
        decision: "fault_detected",
      };
    },
  });
  expect((await h.bridge.reconcileAndDispatch(current)).target).toBeNull();
  expect(h.enqueued).toEqual([]);
  expect(h.bridge.readiness()).toEqual([
    {
      reason: "classification_l1_refused:point_beyond_retention",
      detail: `${header.headerHash}: replay admission is unavailable`,
    },
  ]);
  available = true;
  clock += 10_000;
  expect((await h.bridge.reconcileAndDispatch(current)).target).toEqual(
    expect.objectContaining({ headerHash: header.headerHash }),
  );
  expect(h.enqueued.map(({ headerHash }) => headerHash)).toEqual([
    header.headerHash,
  ]);
  expect(h.bridge.readiness()).toEqual([]);
});

describe("the readiness hold of a refused read", () => {
  const refusal = () =>
    new FraudProofL1RefusedError(
      "point_beyond_retention",
      "replay admission is unavailable",
    );
  const held = (headerHash: string) => [
    {
      reason: "classification_l1_refused:point_beyond_retention",
      detail: `${headerHash}: replay admission is unavailable`,
    },
  ];

  it("ends when the header's earlier healthy finding is reused", async () => {
    const current = observation([headerFixture("01")]);
    const { headerHash } = current.finalizedHeaders[0]!;
    let refused = false;
    const h = harness({
      current,
      categoryByHeader: { [headerHash]: "transitionTrace" },
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => {
          if (refused) throw refusal();
          return () => "policies";
        },
      },
      classifyOverride: (fresh) => ({ ...fresh, decision: "healthy" }),
    });
    await h.bridge.reconcileAndDispatch(current);
    refused = true;
    await h.bridge.reconcileAndDispatch(current);
    expect(h.bridge.readiness()).toEqual(held(headerHash));
    refused = false;
    await h.bridge.reconcileAndDispatch(current);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(1);
    expect(h.bridge.readiness()).toEqual([]);
  });

  it("ends when the next attempt fails for another reason", async () => {
    const current = observation([headerFixture("01")]);
    const { headerHash } = current.finalizedHeaders[0]!;
    const failure = new Error("replay threw");
    let error: Error = refusal();
    const h = harness({
      current,
      categoryByHeader: { [headerHash]: "transitionTrace" },
      classifyOverride: () => {
        throw error;
      },
    });
    await h.bridge.reconcileAndDispatch(current);
    expect(h.bridge.readiness()).toEqual(held(headerHash));
    error = failure;
    await expect(h.bridge.reconcileAndDispatch(current)).rejects.toBe(failure);
    expect(h.bridge.readiness()).toEqual([]);
  });

  it("ends when the header only waits for its payload to be served", async () => {
    const current = observation([headerFixture("01"), headerFixture("02")]);
    const [late, live] = current.finalizedHeaders;
    let error: Error = refusal();
    const h = harness({
      current,
      categoryByHeader: {
        [late!.headerHash]: "doubleSpend",
        [live!.headerHash]: "transitionTrace",
      },
      pendingAvailabilityHeaders: () =>
        new Map([[late!.headerHash, "open_expired"]]),
      classifyOverride: (fresh) => {
        if (fresh.headerHash === late!.headerHash) throw error;
        return { ...fresh, decision: "healthy" };
      },
    });
    await h.bridge.reconcileAndDispatch(current);
    expect(h.bridge.readiness()).toEqual(held(late!.headerHash));
    error = unavailable(late!.headerHash);
    const pass = await h.bridge.reconcileAndDispatch(current);
    expect(pass.decisionDigests).toHaveLength(1);
    expect(h.bridge.readiness()).toEqual([]);
  });
});
