/** The validation-trace dispute runner at the script-sources redeemer scan begin
 * step after state 77 of our trace, driven through the phase resolver
 * and the script-sources stage-ten mismatch semantic resolver whose redeemer scan begin it verifies alone, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources redeemer scan begin",
    from: 77,
    phase: "scriptSources",
    semantic: 21,
    action: 1,
    evidence: { auxiliary: 10 },
    at: "scriptSourcesStageTenMismatchSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources stage-ten mismatch semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_stage_ten_mismatch_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
