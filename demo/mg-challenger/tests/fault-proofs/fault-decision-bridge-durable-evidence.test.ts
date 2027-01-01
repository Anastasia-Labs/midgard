import type { HeaderDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import { watcherSha256CanonicalJson } from "@al-ft/midgard-replica/canonical-json";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_IDS } from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import type { WatcherPersistedFaultDecisionRecord } from "../../src/fault-proofs/fault-decision-journal.exact-record.js";
import { WATCHER_INSTALLED_WORKFLOW_CATEGORIES } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import { harness } from "./fault-decision-bridge.harness.js";
import {
  decision,
  DEPLOYMENT,
  headerFixture,
  observation,
  OBSERVATION_DIGEST,
} from "./fault-decision-bridge.observation.js";

/** A healthy decision whose replay context (and so digest) varies. */
const healthy = (
  headerHash: string,
  replayByte: string,
  authenticatedObservationDigest = OBSERVATION_DIGEST,
): HeaderDecision => {
  const launchScope = [...WATCHER_INSTALLED_WORKFLOW_CATEGORIES];
  const content = {
    schemaVersion: "midgard-production-header-decision-v1" as const,
    classifierVersion: "midgard-production-header-classifier-v1" as const,
    hubOraclePolicyId: DEPLOYMENT,
    headerHash,
    authenticatedObservationDigest,
    payloadEnvelopeSha256: "26".repeat(32),
    payloadSha256: "27".repeat(32),
    replayVersion: "midgard-complete-canonical-replay-v1" as const,
    replayDigest: replayByte.repeat(32),
    launchScope,
    launchScopeDigest: watcherSha256CanonicalJson(launchScope),
    classificationDigest: "2a".repeat(32),
    decision: "healthy" as const,
  };
  return Object.freeze({
    ...content,
    decisionDigest: watcherSha256CanonicalJson(content),
  }) as HeaderDecision;
};

const record = (
  value: HeaderDecision,
  revision: number,
): WatcherPersistedFaultDecisionRecord =>
  Object.freeze({
    schemaVersion: "midgard-watcher-production-fault-decision-record-v1",
    revision: revision.toString(),
    priorRecordSha256: null,
    decision: value,
  });

describe("fault decision bridge durable evidence", () => {
  it("does not journal a healthy decision", async () => {
    const current = observation([headerFixture("01")]);
    const [header] = current.finalizedHeaders;
    const fresh = healthy(header!.headerHash, "32");
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "doubleSpend" },
      records: [],
      classifyOverride: () => fresh,
    });
    const prepared = await h.bridge.reconcileAndDispatch(current);
    expect(prepared.target).toBeNull();
    expect(prepared.decisionDigests).toEqual([fresh.decisionDigest]);
    expect(h.appended).toEqual([]);
  });

  it("classifies a journaled transitionTrace fault again on a fresh process's recovery and dispatches that decision", async () => {
    const current = observation([headerFixture("01")]);
    const [header] = current.finalizedHeaders;
    const journaled = decision(header!.headerHash, "transitionTrace");
    // A restarted watcher: the journal holds the decision, the process holds
    // no target, no admitted decision and no replay context.
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "transitionTrace" },
      records: [record(journaled, 0)],
    });
    await h.bridge.prepareForRecovery(current);
    expect(await h.bridge.recoverExisting()).toBe(1);
    // Recovery runs the classifier, which installs the replay context, before
    // the supervisor is asked to progress the fault.
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(1);
    const [classified] = h.application.classifyHeader.mock.results;
    const fresh = (await classified!.value) as HeaderDecision;
    expect(fresh.decisionDigest).toBe(journaled.decisionDigest);
    expect(h.retainedDecisionAuthorities.at(-1)).toBe(fresh.decisionDigest);
    // The journal answers an equal digest with the record it already holds.
    expect(h.appended).toHaveLength(1);
    expect(h.appended[0]).toBe(fresh);
    expect(h.progressRequests).toHaveLength(1);
    expect(h.progressRequests[0]!.fault?.decision).toBe(fresh);
    expect(h.progressRequests[0]!.fault?.decision).not.toBe(journaled);
  });

  it("supersedes a journaled withdrawalMistag with a fresh doubleWithdraw and dispatches it", async () => {
    const current = observation([headerFixture("01")]);
    const [header] = current.finalizedHeaders;
    const journaled = decision(header!.headerHash, "withdrawalMistag");
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "doubleWithdraw" },
      records: [record(journaled, 0)],
      supersede: async () => ({ kind: "superseded" }),
    });
    const result = await h.bridge.reconcileAndDispatch(current);
    expect(h.supersessions).toEqual([
      {
        prior: journaled.decisionDigest,
        fresh: decision(header!.headerHash, "doubleWithdraw").decisionDigest,
      },
    ]);
    expect(result.target).toMatchObject({
      category: "doubleWithdraw",
      headerHash: header!.headerHash,
    });
    expect(h.enqueued.map(({ category }) => category)).toEqual([
      "doubleWithdraw",
    ]);
    expect(h.bridge.readiness()).toEqual([]);
  });

  it("requires fresh evidence to displace a durable fault even when the event window remains empty", async () => {
    const current = observation([headerFixture("01")]);
    const { headerHash } = current.finalizedHeaders[0]!;
    const journaled = decision(headerHash, "doubleSpend");
    const records: WatcherPersistedFaultDecisionRecord[] = [];
    let healthyOnChain = true;
    const h = harness({
      current,
      records,
      categoryByHeader: { [headerHash]: "doubleSpend" },
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => () => "policies",
      },
      classifyOverride: (fresh) =>
        healthyOnChain ? healthy(headerHash, "31") : fresh,
    });
    expect((await h.bridge.prepareForRecovery(current)).target).toBeNull();
    records.push(record(journaled, 0));
    healthyOnChain = false;
    expect(
      (await h.bridge.prepareForRecovery(current)).target?.decisionDigest,
    ).toBe(journaled.decisionDigest);
    expect(h.supersessions).toEqual([]);
  });

  it("reaches a fault behind a header it must classify on every pass, however long that takes", async () => {
    const current = observation(["01", "02", "03"].map(headerFixture));
    const [stale, , last] = current.finalizedHeaders;
    let clock = 0;
    const h = harness({
      current,
      monotonicNowMs: () => clock,
      // An older observation's fault, so no fresh decision supersedes it.
      records: [
        record(
          {
            ...decision(stale!.headerHash, "doubleSpend"),
            authenticatedObservationDigest: "32".repeat(32),
          },
          0,
        ),
      ],
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => () => "policies",
      },
      categoryByHeader: Object.fromEntries(
        current.finalizedHeaders.map(({ headerHash }) => [
          headerHash,
          "doubleSpend",
        ]),
      ),
      classifyOverride: (fresh) => {
        clock += 11_000;
        return fresh.headerHash === last!.headerHash
          ? fresh
          : { ...fresh, decision: "healthy" };
      },
    });
    let passes = 0;
    while (passes++ < 3 && h.enqueued.length === 0)
      await h.bridge.reconcileAndDispatch(current);
    expect(h.enqueued.map(({ headerHash }) => headerHash)).toEqual([
      last!.headerHash,
    ]);
  });

  it("ends a pass that made progress at a header whose payload is unconfirmed, and passes it on the next", async () => {
    const current = observation(["01", "02", "03"].map(headerFixture));
    const [first, unconfirmed, last] = current.finalizedHeaders;
    const h = harness({
      current,
      pendingAvailabilityHeaders: async () =>
        new Map([[unconfirmed!.headerHash, "pending" as const]]),
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => () => "policies",
      },
      categoryByHeader: Object.fromEntries(
        current.finalizedHeaders.map(({ headerHash }) => [
          headerHash,
          "doubleSpend",
        ]),
      ),
      classifyOverride: (fresh) => ({ ...fresh, decision: "healthy" }),
    });
    const classified = () =>
      h.application.classifyHeader.mock.calls.map(
        ([request]) => request.header.headerHash,
      );
    // Skipping ahead here would replay the gap's whole ledger in one pass.
    expect((await h.bridge.prepareForRecovery(current)).more).toBe(true);
    expect(classified()).toEqual([first!.headerHash]);
    expect((await h.bridge.prepareForRecovery(current)).more).toBeUndefined();
    expect(classified()).toEqual([first!.headerHash, last!.headerHash]);
  });

  it("supersedes a journaled fault the fresh replay finds healthy and dispatches the other headers", async () => {
    const current = observation([headerFixture("01"), headerFixture("02")]);
    const [first, second] = current.finalizedHeaders;
    const journaled = decision(first!.headerHash, "doubleSpend");
    const fresh = healthy(first!.headerHash, "31");
    const h = harness({
      current,
      categoryByHeader: {
        [first!.headerHash]: "doubleSpend",
        [second!.headerHash]: "invalidRange",
      },
      classifyOverride: (value) =>
        value.headerHash === first!.headerHash ? fresh : value,
      records: [record(journaled, 0)],
      supersede: async () => ({ kind: "superseded" }),
    });
    const result = await h.bridge.reconcileAndDispatch(current);
    expect(h.supersessions).toEqual([
      { prior: journaled.decisionDigest, fresh: fresh.decisionDigest },
    ]);
    expect(result.target).toMatchObject({
      category: "invalidRange",
      headerHash: second!.headerHash,
    });
    expect(h.enqueued.map(({ headerHash }) => headerHash)).toEqual([
      second!.headerHash,
    ]);
    expect(h.appended.map(({ headerHash }) => headerHash)).toEqual([
      second!.headerHash,
    ]);
  });

  it("holds a header whose journaled fault still has a job pending, dispatches the rest, and supersedes once it clears", async () => {
    const current = observation([headerFixture("01"), headerFixture("02")]);
    const [first, second] = current.finalizedHeaders;
    const journaled = decision(first!.headerHash, "withdrawalMistag");
    let pending = true;
    const warnings: unknown[] = [];
    const h = harness({
      current,
      categoryByHeader: {
        [first!.headerHash]: "doubleWithdraw",
        [second!.headerHash]: "invalidRange",
      },
      records: [record(journaled, 0)],
      warn: (warning) => void warnings.push(warning),
      supersede: async () =>
        pending
          ? {
              kind: "held",
              reason: "job_pending",
              detail: `withdrawalMistag/${first!.headerHash}`,
            }
          : { kind: "superseded" },
    });
    const held = await h.bridge.reconcileAndDispatch(current);
    expect(held.target).toMatchObject({
      category: "invalidRange",
      headerHash: second!.headerHash,
    });
    expect(h.appended.map(({ headerHash }) => headerHash)).toEqual([
      second!.headerHash,
    ]);
    expect(h.bridge.readiness()).toEqual([
      {
        reason: "fault_decision_supersede_held",
        detail: `${first!.headerHash}: job_pending: withdrawalMistag/${first!.headerHash}`,
      },
    ]);
    expect(warnings).toEqual([
      {
        event: "fault_decision_supersede_held",
        headerHash: first!.headerHash,
        cause: "job_pending",
      },
    ]);

    pending = false;
    const superseded = await h.bridge.reconcileAndDispatch(current);
    expect(superseded.target).toMatchObject({
      category: "doubleWithdraw",
      headerHash: first!.headerHash,
    });
    expect(h.enqueued.at(-1)).toMatchObject({
      category: "doubleWithdraw",
      headerHash: first!.headerHash,
    });
    expect(h.bridge.readiness()).toEqual([]);
  });

  it("holds a journaled fault the CorrectionLock is Locked under without superseding it", async () => {
    const headers = [headerFixture("01")];
    const [header] = observation(headers).finalizedHeaders;
    const journaled = decision(header!.headerHash, "withdrawalMistag");
    const assetName = `${FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.withdrawalMistag}${header!.headerHash}`;
    const current = observation(headers, {
      Locked: {
        target_header_hash: header!.headerHash,
        correction_identity: {
          FraudProof: { fraud_proof_asset_name: assetName },
        },
      },
    });
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "doubleWithdraw" },
      records: [record(journaled, 0)],
      supersede: async () => ({ kind: "superseded" }),
    });
    expect((await h.bridge.reconcileAndDispatch(current)).target).toBeNull();
    expect(h.supersessions).toEqual([]);
    expect(h.appended).toEqual([]);
    expect(h.enqueued).toEqual([]);
    expect(h.bridge.readiness()).toEqual([
      {
        reason: "fault_decision_supersede_held",
        detail: `${header!.headerHash}: correction_locked: ${assetName}`,
      },
    ]);
  });

  it("finishes the removal a held journaled fault left Locked from its proven record", async () => {
    const headers = [headerFixture("01")];
    const [header] = observation(headers).finalizedHeaders;
    const journaled = decision(header!.headerHash, "withdrawalMistag");
    const assetName = `${FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.withdrawalMistag}${header!.headerHash}`;
    const current = observation(headers, {
      Locked: {
        target_header_hash: header!.headerHash,
        correction_identity: {
          FraudProof: { fraud_proof_asset_name: assetName },
        },
      },
    });
    const finished: unknown[] = [];
    const record0 = `${"31".repeat(32)}#0`;
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "doubleWithdraw" },
      records: [record(journaled, 0)],
      supersede: async () => ({ kind: "superseded" }),
      driveProvenRemoval: async (locked) => {
        finished.push(locked);
        return {
          kind: "proven",
          fraudProofOutRef: record0,
          removal: new Promise(() => undefined),
        };
      },
    });
    expect((await h.bridge.reconcileAndDispatch(current)).target).toBeNull();
    expect(h.supersessions).toEqual([]);
    expect(finished).toEqual([
      { headerHash: header!.headerHash, fraudProofAssetName: assetName },
    ]);
    expect(h.bridge.readiness()).toEqual([
      {
        reason: "fault_decision_supersede_held",
        detail: `${header!.headerHash}: correction_locked: ${assetName}`,
      },
      {
        reason: "correction_lock_finishing_removal",
        detail: `${assetName}: locked: finishing removal from the proven record ${record0}`,
      },
    ]);
  });

  it("still refuses two durable faults under one observation identity", async () => {
    const current = observation([headerFixture("01")]);
    const [header] = current.finalizedHeaders;
    const fault = decision(header!.headerHash, "doubleSpend");
    const h = harness({
      current,
      categoryByHeader: { [header!.headerHash]: "doubleSpend" },
      records: [
        record(fault, 0),
        record({ ...fault, decisionDigest: "ff".repeat(32) }, 1),
      ],
    });
    await expect(h.bridge.reconcileAndDispatch(current)).rejects.toThrow(
      "repeats a header observation identity",
    );
  });
});
