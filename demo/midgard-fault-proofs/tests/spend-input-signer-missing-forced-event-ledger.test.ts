/**
 * A forced transaction is judged against the ledger
 * before its own event: an output an earlier forced transaction of the same
 * block created is resolvable, and an input no ledger holds names no fault
 * of this family.
 */
import { PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE } from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { prepareSpendInputSignerMissingRecoveryMaterial } from "../src/spend-input-signer-missing/authenticated-workflow.derive-spend-input-signer-missing-authenticated-source.js";
import { SPEND_INPUT_SIGNER_MISSING_FAMILY_DEFINITION } from "../src/spend-input-signer-missing/authenticated-workflow.spend-input-signer-missing-family-definition.js";
import { classifyCanonicalBlockViolations } from "../src/workflow/classification.classify-canonical-block-violations.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { prerequisites } from "./helpers/event-ledger-committed-steps.js";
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

describe("spend-input-signer-missing forced transactions", () => {
  it("recovers an unsigned forced acceptance before a later missing input blocks replay", async () => {
    const { replayer } = SPEND_INPUT_SIGNER_MISSING_FAMILY_DEFINITION;
    const recovery = replayer({} as Parameters<typeof replayer>[0]);
    const chain = (signed: boolean) => {
      const creator = { ...CREATOR, signed };
      const spend = (input: Buffer): ChainEvent => ({
        kind: "normal",
        signed: true,
        input: { spendInputs: [input], outputs: [OWNED_OUTPUT], fee: 0n },
      });
      return spendSignerEventChain([
        creator,
        spend(ABSENT),
        spend(createdBy(chainTransaction(creator))),
      ]);
    };
    // The final spend needs the effect of the missing input. Only a
    // provable earlier fault can discharge that prerequisite.
    const honest = await chain(true);
    expect(await prerequisites(() => honest.replay([recovery]))).toEqual([
      { eventKey: honest.keys[1], prerequisite: "present_spend_input" },
    ]);
    const block = await chain(false);
    const { detections } = await block.replay([recovery]);
    const classification = await classifyCanonicalBlockViolations({
      evidence: block.evidence,
      detections,
      minimumConfirmationDepth: 1,
    });
    if (classification.decision !== "fault_detected")
      throw new Error("Expected a provable spend-input signer fault");
    const { evidence, source } =
      await prepareSpendInputSignerMissingRecoveryMaterial(
        block.evidence,
        classification.selected,
        completeCanonicalReplayPredecessorStoreLedger(block),
      );
    expect(evidence.subject.rejection_reason).toBeNull();
    expect(evidence.subject.direction).toBe(
      PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
    );
    expect(source.preState.stepMembership.key).toBe(0n);
    expect(source.forcedMembership?.key).toEqual(block.order(0));
    expect(source.forcedMembership?.value.verdict).toBe("ForcedTxValid");
  });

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
