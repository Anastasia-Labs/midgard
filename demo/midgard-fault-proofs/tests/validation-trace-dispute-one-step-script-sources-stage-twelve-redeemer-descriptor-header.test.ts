/** The validation-trace dispute runner at the script-sources redeemer descriptor header
 * step after state 84 of our trace, driven through the phase resolver
 * and the script-sources stage-twelve redeemer semantic resolver, which invokes the redeemer item-step yield beside the step, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources redeemer descriptor header",
    from: 84,
    phase: "scriptSources",
    semantic: 19,
    evidence: {
      auxiliary: 18,
      opens: "header",
      itemYield: { name: "scriptSourcesRedeemerDescriptor" },
    },
    at: "scriptSourcesStageTwelveRedeemerSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-twelve redeemer semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);

    it("refuses a descriptor step claim that opens the other end of the item, at the script-sources stage-twelve redeemer semantic resolver", async () => {
      const refused = await drive.otherOpening();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
