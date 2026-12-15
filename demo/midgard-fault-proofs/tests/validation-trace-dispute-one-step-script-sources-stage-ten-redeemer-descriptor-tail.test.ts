/** The validation-trace dispute runner at the script-sources redeemer descriptor tail
 * step after state 79 of our trace, driven through the phase resolver
 * and the script-sources stage-ten match semantic resolver, which invokes the redeemer item-step yield beside the step, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources redeemer descriptor tail",
    from: 79,
    phase: "scriptSources",
    semantic: 22,
    evidence: {
      auxiliary: 18,
      opens: "tail",
      itemYield: { name: "scriptSourcesRedeemerDescriptor" },
    },
    at: "scriptSourcesStageTenMatchSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-ten match semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);

    it("refuses a descriptor step claim that opens the other end of the item, at the script-sources stage-ten match semantic resolver", async () => {
      const refused = await drive.otherOpening();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
