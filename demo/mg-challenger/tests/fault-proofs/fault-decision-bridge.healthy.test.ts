import { FRAUD_PROOF_CATALOGUE_CATEGORY_IDS } from "@al-ft/midgard-sdk/core";
import { describe, expect, it, vi } from "vitest";

import { canonicalDigest } from "../../src/fault-proofs/fault-decision-journal.exact-record.js";
import { harness } from "./fault-decision-bridge.harness.js";
import {
  encodedHeader,
  headerFixture,
  observation,
  OBSERVATION_DIGEST,
} from "./fault-decision-bridge.observation.js";

// Every read of the clock is a whole pass budget after the last.
const slowClock = () => {
  let ms = 0;
  return () => (ms += 10_000);
};

describe("healthy header replay", () => {
  it("checks the entire queue against one fresh event capture and lets a newly due event displace a later fault", async () => {
    const current = observation([
      headerFixture("01"),
      headerFixture("02"),
      headerFixture("03"),
    ]);
    const [first, second, last] = current.finalizedHeaders;
    let due = false;
    const capture = vi.fn(
      async () => (header: ReturnType<typeof headerFixture>) =>
        due && header.blockSlot === 1n ? "a newly due event" : "policies",
    );
    const h = harness({
      current,
      monotonicNowMs: slowClock(),
      replayEventWindows: { verified: () => () => "policies", capture },
      categoryByHeader: {
        [first!.headerHash]: "transitionTrace",
        [second!.headerHash]: "transitionTrace",
        [last!.headerHash]: "transitionTrace",
      },
      classifyOverride: (fresh) =>
        fresh.headerHash === last!.headerHash ||
        (due && fresh.headerHash === first!.headerHash)
          ? fresh
          : { ...fresh, decision: "healthy" },
    });
    // The two healthy headers each extend the prefix by one on the way
    // to the fault. Then recheck both with a single fresh capture.
    expect((await h.bridge.prepareForRecovery(current)).more).toBe(true);
    expect((await h.bridge.prepareForRecovery(current)).more).toBe(true);
    const cold = await h.bridge.prepareForRecovery(current);
    expect(cold.target?.headerHash).toBe(last!.headerHash);
    capture.mockClear();
    expect(await h.bridge.prepareForRecovery(current)).toEqual(cold);
    expect(capture).toHaveBeenCalledTimes(1);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(3);
    due = true;
    expect(
      (await h.bridge.prepareForRecovery(current)).target?.headerHash,
    ).toBe(first!.headerHash);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(4);
    expect(h.controllerGenerations).toHaveLength(2);
    expect(h.revocations).toEqual(["fault_target_changed"]);
  });

  it("dispatches the first fault during cold catch-up and completes the suffix under one permit", async () => {
    const current = observation(["01", "02", "03"].map(headerFixture));
    const headers = current.finalizedHeaders;
    const fault = headers[0]!.headerHash;
    const h = harness({
      current,
      monotonicNowMs: slowClock(),
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => () => "policies",
      },
      categoryByHeader: Object.fromEntries(
        headers.map(({ headerHash }) => [headerHash, "doubleSpend"]),
      ),
      classifyOverride: (fresh) =>
        fresh.headerHash === fault ? fresh : { ...fresh, decision: "healthy" },
    });
    const first = await h.bridge.reconcileAndDispatch(current);
    expect(first.decisionDigests).toHaveLength(2);
    expect(first.more).toBe(true);
    expect(h.enqueued.map(({ headerHash }) => headerHash)).toEqual([fault]);

    const last = await h.bridge.reconcileAndDispatch(current);
    expect(last.decisionDigests).toHaveLength(headers.length);
    expect(last.more).toBeUndefined();
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(headers.length);
    expect(h.controllerGenerations).toEqual(["1"]);
  });

  it("rechecks the prefix and reaches a newly Locked fault in the suffix on a forward observation", async () => {
    const blocks = Array.from({ length: 10 }, (_, i) =>
      headerFixture(i.toString(16)),
    );
    const current = observation(blocks.slice(0, -1));
    const fault = encodedHeader(blocks.at(-1)!).hash;
    const next = observation(blocks, {
      Locked: {
        target_header_hash: fault,
        correction_identity: {
          FraudProof: {
            fraud_proof_asset_name: `${FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.doubleSpend}${fault}`,
          },
        },
      },
    });
    const advanced = {
      ...next,
      nativePoint: { ...next.nativePoint, blockNo: "101", slot: "1001" },
      observationDigest: "29".repeat(32),
    };
    const h = harness({
      current,
      monotonicNowMs: slowClock(),
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => () => "policies",
      },
      categoryByHeader: Object.fromEntries(
        next.finalizedHeaders.map(({ headerHash }) => [
          headerHash,
          "doubleSpend",
        ]),
      ),
      classifyOverride: (fresh) =>
        fresh.headerHash === fault ? fresh : { ...fresh, decision: "healthy" },
    });
    h.admitted.add(advanced);
    await h.bridge.reconcileAndDispatch(current);
    expect(h.progressRequests).toHaveLength(0);
    const result = await h.bridge.reconcileAndDispatch(advanced);
    expect(result.target?.headerHash).toBe(fault);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(blocks.length);
    expect(h.bridge.readiness()).toEqual([]);
  });

  it("keeps a verified mint across a relink and binds its summary to the new depth", async () => {
    const parent = headerFixture("01");
    const initial = observation([parent]);
    const [mint] = initial.finalizedHeaders;
    const current = {
      ...initial,
      finalizedHeaders: [{ ...mint!, finalityDepth: "1" }],
    };
    const next = observation([
      parent,
      { ...headerFixture("02"), prevHeaderHash: mint!.headerHash },
    ]);
    const outRef = "ab".repeat(32) + "#0";
    const appended = {
      ...next,
      finalizedQueue: next.finalizedQueue.map((node) =>
        node.headerHash === mint!.headerHash ? { ...node, outRef } : node,
      ),
      finalizedHeaders: next.finalizedHeaders.map((h, index) =>
        index ? h : { ...h, queueOutRef: outRef, finalityDepth: "1" },
      ),
    };
    const released = {
      ...appended,
      finalizedHeaders: appended.finalizedHeaders.map((h) => ({
        ...h,
        finalityDepth: "30",
      })),
    };
    let parentDigest = OBSERVATION_DIGEST;
    const h = harness({
      current,
      replayEventWindows: {
        verified: () => () => "policies",
        capture: async () => () => "policies",
      },
      categoryByHeader: Object.fromEntries(
        next.finalizedHeaders.map(({ headerHash }) => [
          headerHash,
          "doubleSpend",
        ]),
      ),
      observationDigestOverride: async ({ observation }) =>
        observation.confirmationDepth === 1
          ? OBSERVATION_DIGEST
          : "31".repeat(32),
      classifyOverride: ({ decisionDigest: _digest, ...fresh }) => {
        const body = {
          ...fresh,
          decision: "healthy" as const,
          authenticatedObservationDigest:
            fresh.headerHash === mint!.headerHash
              ? parentDigest
              : "31".repeat(32),
        };
        return { ...body, decisionDigest: canonicalDigest(body) };
      },
    });
    const first = await h.bridge.prepareForRecovery(current);
    h.admitted.add(appended);
    const linked = await h.bridge.prepareForRecovery(appended);
    expect(linked.decisionDigests[0]).toBe(first.decisionDigests[0]);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(2);
    parentDigest = "31".repeat(32);
    h.admitted.add(released);
    const settled = await h.bridge.prepareForRecovery(released);
    expect(settled.decisionDigests[0]).not.toBe(linked.decisionDigests[0]);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(2);

    // A different mint at the same point invalidates this finding, not its
    // child's: the child commits the parent's ledger root itself.
    const replaced = {
      ...released,
      finalizedHeaders: released.finalizedHeaders.map((header, index) =>
        index
          ? header
          : { ...header, observedTransactionHash: "ca".repeat(32) },
      ),
    };
    h.admitted.add(replaced);
    const cold = await h.bridge.prepareForRecovery(replaced);
    expect(cold.decisionDigests).toEqual(settled.decisionDigests);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(3);
    expect(h.appended).toEqual([]);
  });

  it("keeps prior success across a rollback that left the mint alone, and drops it on a changed policy, commitment or block", async () => {
    const one = headerFixture("01");
    const current = observation([one]);
    const hash = current.finalizedHeaders[0]!.headerHash;
    let policies = "initial";
    let pending = false;
    const h = harness({
      current,
      replayEventWindows: {
        verified: () => () => policies,
        capture: async () => () => policies,
      },
      categoryByHeader: { [hash]: "doubleSpend" },
      classifyOverride: (fresh) => ({ ...fresh, decision: "healthy" }),
      pendingAvailabilityHeaders: () =>
        pending ? new Map([[hash, "pending" as const]]) : new Map(),
    });
    const prepare = async () => await h.bridge.prepareForRecovery(current);
    await prepare();
    policies = "governed";
    await prepare();
    pending = true;
    expect((await prepare()).decisionDigests).toHaveLength(0);
    pending = false;
    await prepare();
    // One block came off the tip: the same mint, one confirmation shallower.
    const [header] = current.finalizedHeaders;
    const shallower = {
      ...current,
      finalizedHeaders: [{ ...header!, finalityDepth: "29" }],
    };
    h.admitted.add(shallower);
    h.bridge.invalidateForRollback();
    const kept = await h.bridge.prepareForRecovery(shallower);
    expect(kept.decisionDigests).toHaveLength(1);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(2);
    // The same mint, its node rewritten by a later transaction.
    const changed = observation([one], "Idle", [], [], [], ["cd".repeat(32)]);
    h.admitted.add(changed);
    await h.bridge.prepareForRecovery(changed);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(3);
    // The same transaction landed again in another L1 block.
    const landedAgain = {
      ...changed,
      finalizedHeaders: [
        {
          ...changed.finalizedHeaders[0]!,
          observedChainPointId: "ca".repeat(32),
        },
      ],
    };
    h.admitted.add(landedAgain);
    h.bridge.invalidateForRollback();
    await h.bridge.prepareForRecovery(landedAgain);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(4);
    expect(h.appended).toEqual([]);
    expect(h.controllerGenerations).toEqual([]);
  });
});
