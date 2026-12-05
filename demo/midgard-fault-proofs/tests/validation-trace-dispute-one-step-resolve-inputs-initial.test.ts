/** The validation-trace dispute runner at the resolve-inputs initial step
 * after state 17 of our trace, driven through the phase resolver and the
 * resolve-inputs initial semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "resolve-inputs initial",
    from: 17,
    phase: "resolveInputs",
    at: "resolveInputsInitialSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the resolve-inputs initial semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
