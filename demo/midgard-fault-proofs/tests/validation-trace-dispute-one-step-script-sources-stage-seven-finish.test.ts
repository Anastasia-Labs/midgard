/** The validation-trace dispute runner at the script-sources stage-seven finish
 * step after state 74 of our trace, driven through the phase resolver and
 * the script-sources stage-seven finish semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-seven finish",
    from: 74,
    phase: "scriptSources",
    semantic: 27,
    at: "scriptSourcesStageSevenFinishSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-seven finish semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_seven_finish_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
