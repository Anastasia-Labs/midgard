/** The validation-trace dispute runner at the input-sets step after state
 * 11 of our trace, which reads the failing transaction's one spent input:
 * driven through the phase resolver and the input-sets item semantic
 * resolver, beside the spend-input field carried inline, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "input-sets",
    from: 11,
    phase: "inputSets",
    semantic: 1,
    evidence: { fieldIndex: 0 },
    at: "inputSetsItemSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the input-sets item semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy: "fraud_proofs/validation_trace/input_sets_item_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
