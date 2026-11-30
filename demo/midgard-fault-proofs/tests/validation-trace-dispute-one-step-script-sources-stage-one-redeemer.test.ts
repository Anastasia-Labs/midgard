/** The validation-trace dispute runner at the script-sources stage-one redeemer
 * step after state 48 of our trace, driven through the phase resolver and
 * the script-sources stage-one redeemer semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-one redeemer",
    from: 48,
    phase: "scriptSources",
    semantic: 15,
    evidence: { auxiliary: 27 },
    at: "scriptSourcesStageOneRedeemerSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-one redeemer semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
