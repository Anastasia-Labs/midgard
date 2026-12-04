/** The validation-trace dispute runner at the script-sources stage-three finish
 * step after state 57 of our trace, driven through the phase
 * resolver and the script-sources non-output semantic resolver, which
 * invokes the stage-three finish yield beside the step, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-three finish",
    from: 57,
    phase: "scriptSources",
    semantic: 0,
    evidence: {
      auxiliary: 0,
      role: 2,
      itemYield: { name: "scriptSourcesStageThreeFinish" },
    },
    at: "scriptSourcesNonOutputSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources non-output semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_non_output_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);

    it("refuses the step beside another role's yield, at the script-sources non-output semantic resolver's role check", async () => {
      const refused = await drive.otherYield({
        name: "scriptSourcesStageTwoAdvance",
      });
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_non_output_semantic_v1",
        check: /^expect candidate_role == role_asset_name/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
