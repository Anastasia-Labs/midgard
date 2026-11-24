/**
 * A forced rejection for a missing spend signer is judged against the ledger
 * before its own event: an output an earlier forced transaction of the same
 * block created is resolvable, and an input no ledger holds names no fault
 * of this family.
 */
import { describe, expect, it } from "vitest";

import { SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { CHRONOLOGY_SEED_VALUE } from "./helpers/input-existence-chronology-seed.js";
import {
  ABSENT,
  type ChainEvent,
  chainTransaction,
  createdBy,
  OWNED_OUTPUT,
  SEED,
  spendSignerEventChain,
} from "./helpers/spend-input-signer-event-chain.js";

const CREATOR: ChainEvent = {
  kind: "forced",
  verdict: "ForcedTxValid",
  signed: true,
  input: { spendInputs: [SEED], outputs: [OWNED_OUTPUT], fee: 0n },
};

const rejectedSpend = (spent: Buffer, signed: boolean): ChainEvent => ({
  kind: "forced",
  verdict: {
    ForcedTxInvalid: {
      reason: { SpendInputSignerMissing: { input_index: 0n } },
    },
  },
  signed,
  input: { spendInputs: [spent], fee: CHRONOLOGY_SEED_VALUE },
});

const detected = async (chain: readonly ChainEvent[]) => {
  const block = await spendSignerEventChain(chain);
  const { detections } = await block.replay([
    SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  ]);
  return {
    block,
    found: detections.map(({ violationId, position }) => ({
      violationId,
      position,
    })),
  };
};

describe("spend-input-signer-missing forced rejections", () => {
  it("convicts a rejection whose input an earlier forced transaction created, when its owner signed", async () => {
    const created = createdBy(chainTransaction(CREATOR));
    const { block, found } = await detected([
      CREATOR,
      rejectedSpend(created, true),
    ]);
    expect(found).toEqual([
      {
        violationId: "spend-input-signer-missing",
        position: block.position(1),
      },
    ]);
  });

  it("finds nothing in a rejection whose same-block input its owner did not sign", async () => {
    const created = createdBy(chainTransaction(CREATOR));
    const { found } = await detected([CREATOR, rejectedSpend(created, false)]);
    expect(found).toEqual([]);
  });

  it("finds nothing in a rejection whose input no ledger holds", async () => {
    const { found } = await detected([rejectedSpend(ABSENT, true)]);
    expect(found).toEqual([]);
  });
});
