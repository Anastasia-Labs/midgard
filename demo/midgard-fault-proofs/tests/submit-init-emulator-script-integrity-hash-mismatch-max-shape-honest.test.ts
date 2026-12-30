/** `scriptIntegrityHashMismatch` consensus-maximum purpose shape: refuses the
 * same shape carrying the expected hash. */
import { describe, expect, it } from "vitest";

import {
  requireConvictingScriptIntegrityHashMismatchProof,
  ScriptIntegrityHashMismatchHonestLeaf,
} from "../src/script-integrity-hash-mismatch/prover.js";
import { expectWithinBounds } from "./support/direct-walk-emulator.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { expectedHash } from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import { driveIntegrityMaxShape } from "./support/script-integrity-hash-mismatch-max-shape.js";
import { maximumShape, shapeOf } from "./support/script-purpose-max-shape.js";

describe("script-integrity-hash-mismatch consensus-maximum purpose shape (honest refusal)", () => {
  it("refuses the same shape carrying the expected hash", async () => {
    const dimensions = maximumShape();
    const { harness, scenario, run } = await driveIntegrityMaxShape(
      shapeOf(dimensions, expectedHash("PlutusV3")),
    );
    await expect(
      requireConvictingScriptIntegrityHashMismatchProof({
        material: scenario.material,
        contracts: harness.direct,
        prover: harness.proverSigner.paymentKeyHash,
      }),
    ).rejects.toThrow(ScriptIntegrityHashMismatchHonestLeaf);
    expect(run.prepared.convicts).toBe(false);
    expectWithinBounds(run.steps);
    await expectOnchainRefusal(() => run.terminal(false), {
      refusedBy: "fraud_proofs/script_integrity_hash_mismatch/terminal",
      check: /^Validator returned false$/u,
    });
  }, 3_600_000);
});
