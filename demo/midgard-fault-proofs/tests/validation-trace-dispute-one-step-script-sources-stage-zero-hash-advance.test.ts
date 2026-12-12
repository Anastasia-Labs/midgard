/** The validation-trace dispute runner at the script-sources stage-zero hash advance
 * step after state 33 of our trace, driven through the phase resolver and
 * the script-sources stage-zero hash advance semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-zero hash advance",
    from: 33,
    phase: "scriptSources",
    semantic: 8,
    at: "scriptSourcesStageZeroHashAdvanceSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-zero hash advance semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_zero_hash_advance_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
