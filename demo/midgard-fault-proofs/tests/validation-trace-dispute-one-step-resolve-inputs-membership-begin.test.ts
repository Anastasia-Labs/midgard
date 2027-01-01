/** The validation-trace dispute runner at the resolve-inputs membership begin step
 * after state 18 of our trace, driven through the phase resolver and the
 * resolve-inputs membership begin semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "resolve-inputs membership begin",
    from: 18,
    phase: "resolveInputs",
    semantic: 2,
    evidence: { auxiliary: 5 },
    at: "resolveInputsMembershipBeginSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the resolve-inputs membership begin semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
