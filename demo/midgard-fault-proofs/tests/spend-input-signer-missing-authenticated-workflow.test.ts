import { describe, expect, it } from "vitest";

import { createSpendInputSignerMissingRawL1StageResolver } from "../src/spend-input-signer-missing/authenticated-workflow.create-spend-input-signer-missing-raw-l1-stage-resolver.js";

/** Stands in for the subject event's openings; the resolver only relays it. */
const PRE_STATE = { header: "pre-state source" } as never;

describe("spendInputSignerMissing production workflow", () => {
  it("derives pre-state, scanning and final stages only from authenticated raw L1", async () => {
    let stage = {
      kind: "step" as const,
      step: 2,
      threadOutRef: `${"a".repeat(64)}#0`,
      stateQueueBlockOutRef: `${"b".repeat(64)}#0`,
    };
    const resolver = createSpendInputSignerMissingRawL1StageResolver({
      config: {
        binding: { definition: { headerHash: "c".repeat(56) } },
      } as never,
      l1: { observe: async () => ({ stage }) } as never,
      source: {
        nativeTxCompactCbor: "aa",
        witnessSetCompactCbor: "bb",
        preState: PRE_STATE,
      },
    });
    await expect(
      resolver({ action: "submitStep01PreState", evidence: {} as never }),
    ).resolves.toEqual(
      expect.objectContaining({
        threadOutRef: `${"a".repeat(64)}#0`,
        preState: PRE_STATE,
      }),
    );
    await expect(
      resolver({ action: "submitScan", evidence: {} as never }),
    ).rejects.toThrow(/differs from authenticated raw-L1 stage/u);
    stage = { ...stage, step: 4 };
    await expect(
      resolver({ action: "submitScan", evidence: {} as never }),
    ).resolves.toEqual(
      expect.objectContaining({
        threadOutRef: `${"a".repeat(64)}#0`,
        fraudulentBlockOutRef: `${"b".repeat(64)}#0`,
      }),
    );
    stage = { ...stage, step: 5 };
    await expect(
      resolver({ action: "submitTerminal", evidence: {} as never }),
    ).resolves.toEqual(
      expect.objectContaining({ threadOutRef: `${"a".repeat(64)}#0` }),
    );
    await expect(
      resolver({ action: "submitScan", evidence: {} as never }),
    ).rejects.toThrow(/differs from authenticated raw-L1 stage/u);
  });
});
