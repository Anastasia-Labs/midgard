/**
 * An accepted transaction that spends a key-locked output an earlier
 * transaction of the same block created, with no witness from its key, is a
 * spend-input-signer-missing fault exactly as a spend of a predecessor output
 * is.
 */
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { describe, expect, it, vi } from "vitest";

import type { Ledger } from "../src/ledger-store/index.js";
import { prepareSpendInputSignerMissingRecoveryMaterial } from "../src/spend-input-signer-missing/authenticated-workflow.derive-spend-input-signer-missing-authenticated-source.js";
import { spendInputSignerWorkflowEvidenceIdentity } from "../src/spend-input-signer-missing/workflow.js";
import { SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import {
  buildFixtureTransaction,
  type FixtureTransactionInput,
} from "./helpers/canonical-block-evidence-fixture.js";
import { block, SPENT } from "./helpers/event-ledger-committed-steps.js";
import { outRef } from "./helpers/event-ledger-seeded-blocks.js";

const observeProofs = (predecessor: Ledger) => {
  const read = predecessor.read.bind(predecessor);
  const prove = vi.fn();
  vi.spyOn(predecessor, "read").mockImplementation(async (keys) => {
    const entries = await read(keys);
    for (const entry of entries.values()) {
      const proof = entry.proof;
      vi.spyOn(entry, "proof").mockImplementation(() => {
        prove();
        return proof();
      });
    }
    return entries;
  });
  return prove;
};

describe("spend-input-signer-missing", () => {
  it("opens membership only when preparing the classified fault for proof", async () => {
    const fixture = await block([
      {
        input: { spendInputs: [SPENT.outRef], fee: 2_000_000n },
        applied: true,
      },
    ]);
    const predecessor = await fixture.before(0);
    const prove = observeProofs(predecessor);
    const { detections } = await fixture.replay([
      SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
    ]);
    expect(prove).not.toHaveBeenCalled();
    await expect(
      prepareSpendInputSignerMissingRecoveryMaterial(
        fixture.evidence,
        {
          ...detections[0]!,
          detectionId: `spend-input-signer-missing:${"00".repeat(32)}`,
        },
        predecessor,
      ),
    ).rejects.toThrow(/classification changed detection/u);
    expect(prove).not.toHaveBeenCalled();
    const { evidence } = await prepareSpendInputSignerMissingRecoveryMaterial(
      fixture.evidence,
      detections[0]!,
      predecessor,
    );
    expect(prove).toHaveBeenCalledOnce();
    expect(detections[0]!.detectionId).toBe(
      `spend-input-signer-missing:${spendInputSignerWorkflowEvidenceIdentity(evidence)}`,
    );
  });

  it("convicts an unsigned spend of a key-locked output created earlier in the block", async () => {
    // Neither transaction carries an address witness.
    const creating: FixtureTransactionInput = {
      spendInputs: [SPENT.outRef],
      outputs: [makeOutput(1_999_993n)],
      fee: 7n,
    };
    const fixture = await block([
      { input: creating, applied: true },
      {
        input: {
          spendInputs: [outRef(buildFixtureTransaction(creating).txId, 0)],
          outputs: [makeOutput(1_999_986n)],
          fee: 7n,
        },
        applied: true,
      },
    ]);
    const { detections } = await fixture.replay([
      SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
    ]);
    const byPosition = (
      left: { position: bigint },
      right: { position: bigint },
    ) => (left.position < right.position ? -1 : 1);
    expect(
      detections
        .map(({ violationId, position }) => ({ violationId, position }))
        .sort(byPosition),
    ).toEqual(
      [0, 1]
        .map((index) => ({
          violationId: "spend-input-signer-missing",
          position: fixture.position(index),
        }))
        .sort(byPosition),
    );
    const predecessor = await fixture.before(0);
    const proveFirst = observeProofs(predecessor);
    const selected = detections.find(
      ({ position }) => position === fixture.position(1),
    )!;
    await expect(
      prepareSpendInputSignerMissingRecoveryMaterial(
        fixture.evidence,
        { ...selected, position: fixture.position(0) },
        predecessor,
      ),
    ).rejects.toThrow(/classification changed source event/u);
    const { evidence } = await prepareSpendInputSignerMissingRecoveryMaterial(
      fixture.evidence,
      selected,
      predecessor,
    );
    expect(proveFirst).not.toHaveBeenCalled();
    expect(evidence.subject.transaction_id).toBe(fixture.txs[1]!.txId);
    expect(evidence.resolved?.membershipProof).toBeDefined();
  });
});
