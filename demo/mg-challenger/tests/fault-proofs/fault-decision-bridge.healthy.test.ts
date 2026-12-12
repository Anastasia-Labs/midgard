import { FRAUD_PROOF_CATALOGUE_CATEGORY_IDS } from "@al-ft/midgard-sdk/core";
import { describe, expect, it, vi } from "vitest";

import { harness } from "./fault-decision-bridge.harness.js";
import {
  encodedHeader,
  headerFixture,
  observation,
} from "./fault-decision-bridge.observation.js";

describe("event-free healthy header replay", () => {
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
        due && header.blockSlot === 1n ? undefined : "policies",
    );
    const h = harness({
      current,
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
    const cold = await h.bridge.prepareForRecovery(current);
    expect(cold.target?.headerHash).toBe(last!.headerHash);
    expect(await h.bridge.prepareForRecovery(current)).toEqual(cold);
    expect(capture).toHaveBeenCalledTimes(1);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(3);
    due = true;
    expect(
      (await h.bridge.prepareForRecovery(current)).target?.headerHash,
    ).toBe(first!.headerHash);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(4);
    expect(h.controllerGenerations).toEqual(["1", "2"]);
  });

  it("dispatches the first fault during cold catch-up and completes the suffix under one permit", async () => {
    const current = observation(
      ["01", "02", "03", "04", "05", "06"].map(headerFixture),
    );
    const headers = current.finalizedHeaders;
    const fault = headers[0]!.headerHash;
    const h = harness({
      current,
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
    expect(first.decisionDigests.length).toBeLessThan(headers.length);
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

  it("drops prior success on rollback, a missing payload, or changed policy or commitment", async () => {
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
    h.bridge.invalidateForRollback();
    await prepare();
    const changed = observation([one], "Idle", [], [], [], ["cd".repeat(32)]);
    h.admitted.add(changed);
    await h.bridge.prepareForRecovery(changed);
    expect(h.application.classifyHeader).toHaveBeenCalledTimes(5);
    expect(h.appended).toEqual([]);
    expect(h.controllerGenerations).toEqual([]);
  });
});
