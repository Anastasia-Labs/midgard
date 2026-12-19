/** The validation-trace dispute runner at the script-sources stage-zero finish
 * step after state 47 of our trace, driven through the phase resolver and
 * the script-sources stage-zero finish semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-zero finish",
    from: 47,
    phase: "scriptSources",
    semantic: 6,
    at: "scriptSourcesStageZeroFinishSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-zero finish semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_zero_finish_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
