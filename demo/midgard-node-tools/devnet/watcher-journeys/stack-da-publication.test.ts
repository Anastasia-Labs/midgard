import {
  headerHash,
  scenario,
} from "mg-challenger/tests/published-da-target-consumption.scenario";
import { reconcilePublishedDaTargetConsumption } from "mg-challenger/tests/support/published-da-target-consumption";
import { describe, expect, it } from "vitest";

import {
  readStackDaOutcome,
  type StackDaTarget,
} from "./stack-da-publication.js";

describe("committee proofs carried by the commit", () => {
  const read = (target: StackDaTarget, role: "history" | "fault") =>
    readStackDaOutcome(headerHash, role, {
      readTarget: async () => target,
      readRemoval: async () => {
        throw new Error("unexpected removal");
      },
    });
  const txHash = "ab".repeat(32);
  it("recognizes a committed or merged history block", async () => {
    const attested = { kind: "attested", txHash } as const;
    await expect(read(attested, "history")).resolves.toEqual(attested);
    await expect(read({ kind: "merged", txHash }, "history")).resolves.toEqual(
      attested,
    );
  });
  it("fails if a fault escaped its fraud proof", async () => {
    await expect(read({ kind: "merged", txHash }, "fault")).rejects.toThrow(
      `Fault ${headerHash} merged into the confirmed state`,
    );
  });
  it("accepts a vanished fault only with its authenticated correction", async () => {
    const { input, removal, proof } = scenario();
    await expect(
      readStackDaOutcome(headerHash, "fault", {
        readTarget: async () => ({ kind: "absent" }),
        readRemoval: () => reconcilePublishedDaTargetConsumption(input),
      }),
    ).resolves.toMatchObject({
      kind: "corrected",
      removalTxHash: removal.txHash,
      fraudProofOutRef: `${proof.txHash}#0`,
    });
  });
  it("never treats a removal without a fraud proof as a successful refusal", async () => {
    const { input } = scenario({});
    await expect(
      readStackDaOutcome(headerHash, "fault", {
        readTarget: async () => ({ kind: "absent" }),
        readRemoval: () => reconcilePublishedDaTargetConsumption(input),
      }),
    ).rejects.toThrow(/no fraud proof/u);
  });
});
