/** The validation-trace dispute runner at the resolve-inputs membership step whose output proof stage is the structure finish stage
 * after state 21 of our trace, driven through the phase resolver and the
 * resolve-inputs membership step semantic resolver, beside the structure finish yield, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "resolve-inputs membership step whose output proof stage is the structure finish stage",
    from: 21,
    phase: "resolveInputs",
    semantic: 3,
    evidence: {
      auxiliary: 30,
      yieldList: ["ledgerOutputProofStructureFinish"],
    },
    at: "resolveInputsMembershipStepSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the resolve-inputs membership step semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);

    it("refuses the step invoking a yield other than its stage's", async () => {
      const refused = await drive.otherYieldList([
        "ledgerOutputProofStructure",
      ]);
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1",
        check: /^expect candidate_role == role_asset_name/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
