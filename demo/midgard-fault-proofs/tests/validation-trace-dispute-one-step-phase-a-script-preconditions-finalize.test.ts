/** The validation-trace dispute runner at the phase-A script-preconditions
 * step after state 16 of our trace, driven through the phase resolver and
 * the phase-A script-preconditions finalize semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "phase-A script-preconditions",
    from: 16,
    phase: "phaseAScriptPreconditions",
    at: "phaseAScriptPreconditionsFinalizeSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the phase-A script-preconditions finalize semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
