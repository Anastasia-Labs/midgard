/** The validation-trace dispute runner at the script-sources stage-nine effectful match
 * step after state 76 of our trace, driven through the phase resolver and
 * the script-sources stage-nine effectful match semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-nine effectful match",
    from: 76,
    phase: "scriptSources",
    semantic: 12,
    evidence: { auxiliary: 9 },
    at: "scriptSourcesStageNineEffectfulMatchSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-nine effectful match semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_nine_effectful_match_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
