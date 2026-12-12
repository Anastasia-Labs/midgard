/** The validation-trace dispute runner at the script-sources stage-eleven source
 * step after state 81 of our trace, driven through the phase resolver and
 * the script-sources stage-eleven source semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources stage-eleven source",
    from: 81,
    phase: "scriptSources",
    semantic: 17,
    evidence: { auxiliary: 9 },
    at: "scriptSourcesStageElevenSourceSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-eleven source semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_eleven_source_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
