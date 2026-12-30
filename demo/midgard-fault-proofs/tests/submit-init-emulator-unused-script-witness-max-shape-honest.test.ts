/** `unusedScriptWitness` consensus-maximum shape: honest refusal when every
 * witness is used. */
import { describe, expect, it } from "vitest";

import {
  requireConvictingUnusedScriptWitnessProof,
  UnusedScriptWitnessHonestLeaf,
} from "../src/unused-script-witness/prover.js";
import { expectWithinBounds } from "./support/direct-walk-emulator.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { maximumShape } from "./support/script-purpose-max-shape.js";
import {
  driveUnusedWitnessMaxShape,
  honestMaximum,
  witnessCount,
} from "./support/unused-script-witness-max-shape.js";

describe("unused-script-witness consensus-maximum shape (honest refusal)", () => {
  it("refuses the same purposes when every witness is used, auditing the last", async () => {
    const dimensions = maximumShape();
    const shape = honestMaximum(dimensions);
    const scriptIndex = BigInt(witnessCount(shape) - 1);
    const { harness, scenario, run } = await driveUnusedWitnessMaxShape(
      shape,
      scriptIndex,
    );
    await expect(
      requireConvictingUnusedScriptWitnessProof({
        material: scenario.material,
        contracts: harness.direct,
        prover: harness.proverSigner.paymentKeyHash,
        scriptIndex,
      }),
    ).rejects.toThrow(UnusedScriptWitnessHonestLeaf);
    expect(run.prepared.unused).toBe(false);
    expect(run.prepared.convicts).toBe(false);
    expectWithinBounds(run.steps);
    await expectOnchainRefusal(() => run.terminal(false), {
      refusedBy: "fraud_proofs/unused_script_witness/terminal",
      check: /^Validator returned false$/u,
    });
  }, 3_600_000);
});
